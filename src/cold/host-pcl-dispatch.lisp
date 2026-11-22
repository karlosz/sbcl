;;;; Host PCL's generic functions dispatched by the host's CLOS
;;;;
;;;; PCL's objects on the host are proxies (host-pcl.lisp): structures that
;;;; the host's CLOS cannot tell apart by their PCL classes.  So each PCL
;;;; class C has an empty host class D(C), its dispatch class, with the
;;;; dispatch classes of C's direct superclasses as its own, and each object
;;;; is represented in a call by a key: the prototype of D(its PCL class).
;;;; A PCL generic function F has a host generic function on keys, whose
;;;; lambda list is (K1 ... Kn &REST ARGS) for F's n required arguments; its
;;;; methods are PCL's DEFMETHODs and DEFCLASS accessors, translated from the
;;;; source, which run their bodies on the real arguments ARGS.
;;;;
;;;; So PCL's generic functions work on the host without PCL's own dispatch,
;;;; which is what PCL's bootstrap builds.

(in-package "SB-PCL")

;;; make-host-2's and genesis's records, and host PCL's generic functions,
;;; which it makes as it builds
(declaim (special sb-cold::*host-pcl-record* sb-fasl::*hp-fasl*)
         (ftype function add-slot-accessors class-wrapper
                create-gf-lambda-list parse-specialized-lambda-list
                generic-function-initial-methods (setf generic-function-initial-methods)
                method-qualifiers method-specializers))

(unless (find-package "SB-PCL-DISPATCH")
  (make-package "SB-PCL-DISPATCH" :use nil))

;;; The host symbol naming the dispatch class or generic function for NAME.
(defun dispatch-symbol (name)
  (if (consp name) ; (setf ...)
      (cons (car name)
            (mapcar #'dispatch-symbol (cdr name)))
      (values (intern (symbol-name name) "SB-PCL-DISPATCH"))))

;;;; Dispatch classes

(defvar *dispatch-classes* (make-hash-table :test 'eq)) ; name -> (class . prototype)

(defun dispatch-class-supers (name)
  (let ((ecd (find name *!early-class-definitions* :key #'ecd-class-name))
        (classoid (sb-kernel:find-classoid name nil)))
    (cond (ecd (or (ecd-superclass-names ecd) (if (eq name t) nil '(standard-object))))
          ;; another file's, of which there is a class
          ((typep classoid 'sb-kernel:standard-classoid)
           (mapcar (lambda (super) (dispatch-call 'class-name super))
                   (dispatch-call 'sb-mop:class-direct-superclasses (find-class name))))
          ;; the cross-compiler's: built-in, structure, condition
          (classoid (mapcar #'sb-kernel:classoid-name
                            (sb-kernel:classoid-direct-superclasses classoid)))
          (t (error "host PCL: no class ~S to dispatch on" name)))))

(defun dispatch-class (name)
  (car (dispatch-class-entry name)))
(defun dispatch-class-entry (name)
  (or (gethash name *dispatch-classes*)
      (let* ((supers (unless (eq name t)
                       (or (mapcar #'dispatch-class (dispatch-class-supers name))
                           (list (dispatch-class t)))))
             (symbol (dispatch-symbol name))
             (class (eval `(cl:defclass ,symbol ,(mapcar #'cl:class-name supers) ()))))
        (setf (gethash name *dispatch-classes*) (cons class (cl:make-instance class))))))

;;; The PCL class name of X, as host PCL sees it
(defun dispatch-class-name-of (x)
  ;; T for the host's own objects, such as its lexical environments
  (if (and (typep x 'structure-object) (not (host-%instancep x)))
      t
      (sb-kernel::layout-classoid-name (sb-kernel:layout-of x))))

(defun dispatch-key (x)
  (cdr (dispatch-class-entry (dispatch-class-name-of x))))

;;;; Dispatch generic functions

;;; PCL name -> lambda list, noted as the source is read; the host generic
;;; functions are made by BUILD-DISPATCH
(defvar *dispatch-gfs* (make-hash-table :test 'equal))
(defvar *dispatch-gf-names* nil)        ; last first
(defun map-dispatch-gfs (function)      ; of names and lambda lists, as noted
  (dolist (name (reverse *dispatch-gf-names*))
    (funcall function name (gethash name *dispatch-gfs*))))
;;; ... so the functions the host's compile of PCL proper calls, which
;;; host PCL defines: known to the host, as compiling their definitions
;;; would have made them (CL:PROCLAIM, not the cross-compiler's)
(defun proclaim-dispatch-gfs ()
  (map-dispatch-gfs
   (lambda (name lambda-list)
     (declare (ignore lambda-list))
     (cl:proclaim `(ftype function ,name)))))

(defun dispatch-required-count (lambda-list)
  (or (position-if (lambda (x) (member x lambda-list-keywords)) lambda-list)
      (length lambda-list)))

(defun note-dispatch-gf (name lambda-list)
  (unless (gethash name *dispatch-gfs*)
    (push name *dispatch-gf-names*))
  (setf (gethash name *dispatch-gfs*) lambda-list))
(defun make-dispatch-gf (name lambda-list)
  (eval `(cl:defgeneric ,(dispatch-symbol name)
             (,@(loop repeat (dispatch-required-count lambda-list) collect (gensym "K"))
              &rest args)
           ;; the only one with another
           ,@(when (eq name 'make-specializer-form-using-class)
               '((:method-combination or))))))

;;; Call the PCL generic function NAME on ARGS through the host's dispatch
(defun dispatch-call (name &rest args)
  (let ((nreq (dispatch-required-count
               (or (gethash name *dispatch-gfs*)
                   (error "host PCL: no dispatch for ~S" name)))))
    (apply (fdefinition (dispatch-symbol name))
           (nconc (loop for arg in args repeat nreq collect (dispatch-key arg)) args))))

;;;; Translating PCL's definitions

;;; A host method of the dispatch generic function of NAME: PCL's
;;; QUALIFIERS, specialized LAMBDA-LIST and BODY
(defun dispatch-method-form (name qualifiers lambda-list body)
  (let* ((nreq (dispatch-required-count lambda-list))
         (required (subseq lambda-list 0 nreq))
         (vars (mapcar (lambda (p) (if (consp p) (car p) p)) required))
         (keys (loop for i below nreq collect (gensym (format nil "K~D" i))))
         (args (gensym "ARGS"))
         (specializers (mapcar (lambda (p) (if (consp p) (second p) t)) required)))
    ;; a generic function without a DEFGENERIC has its first method's lambda
    ;; list, as ENSURE-GENERIC-FUNCTION gives it (calls of it cross-compiled
    ;; before the method is made need it)
    (unless (gethash name *dispatch-gfs*)
      (note-dispatch-gf
       name (create-gf-lambda-list (nth-value 1 (parse-specialized-lambda-list lambda-list)))))
    ;; An EQL specializer (defcombin.lisp's on *STANDARD-METHOD-COMBINATION*):
    ;; the host's dispatch is on classes, and its bootstrap needs no such
    ;; method; the method itself is PCL's, made as any other
    (when (some #'consp specializers)
      (return-from dispatch-method-form '(progn)))
    `(progn
       (mapc #'dispatch-class ',specializers)
       (cl:defmethod ,(dispatch-symbol name) ,@qualifiers
           (,@(mapcar (lambda (key specializer) `(,key ,(dispatch-symbol specializer)))
                      keys specializers)
            &rest ,args)
         (declare (ignore ,@keys))
         ;; a method's keywords are checked by its generic function
         (apply (lambda (,@vars ,@(nthcdr nreq lambda-list)
                         ,@(and (member '&key lambda-list)
                                (not (member '&allow-other-keys lambda-list))
                                '(&allow-other-keys)))
                  (declare (ignorable ,@vars))
                  ,@(multiple-value-bind (forms declarations) (parse-body body t)
                      `(,@declarations
                        ;; as DEFMETHOD's, named by the generic function
                        (block ,(if (consp name) (second name) name) ,@forms))))
                ,args)))))

;;; The accessors' methods of a class of the meta-braid
(defun dispatch-accessor-forms (ecd &aux (class (ecd-class-name ecd)))
  (loop for slot in (ecd-canonical-slots ecd)
        for name = (getf slot :name)
        nconc (loop for reader in (getf slot :readers)
                    collect (dispatch-method-form reader nil `((object ,class))
                                                  `((slot-value object ',name))))
        nconc (loop for writer in (getf slot :writers)
                    collect (dispatch-method-form writer nil `(new-value (object ,class))
                                                  `((setf (slot-value object ',name) new-value))))))

;;; The host forms for one of PCL's definitions, KIND as recorded
(defun dispatch-forms (kind form)
  (case kind
    (:generic-function
     (destructuring-bind (name lambda-list &rest options) (cdr form)
       (note-dispatch-gf name lambda-list)
       (loop for (option . rest) in options
             when (eq option :method)
               append (dispatch-forms :method `(defmethod ,name ,@rest)))))
    (:method
     (destructuring-bind (name &rest rest) (cdr form)
       (let ((qualifiers (loop until (listp (car rest)) collect (pop rest))))
         (list (dispatch-method-form name qualifiers (car rest) (cdr rest))))))))

;;; The dispatch generic functions, and FORMS, the host's forms for PCL
;;; proper's accessors, DEFGENERICs and DEFMETHODs in order
(defun build-dispatch (forms)
  (map-dispatch-gfs #'make-dispatch-gf)
  (mapc #'eval forms))

;;; Proxies by their classes (they are circular)
(defun dispatch-printable (x &optional (depth 3))
  (cond ((or (host-instance-p x) (host-funcallable-record x))
         (list :a (dispatch-class-name-of x)))
        ((and (consp x) (plusp depth))
         (loop for y in x repeat 6 collect (dispatch-printable y (1- depth))))
        ((consp x) :more)
        (t x)))

;;;; PCL proper's definitions
;;;;
;;;; make-host-1 loads PCL proper's files, which defines its functions,
;;;; macros, variables and structures; the cross-compiler records its
;;;; classes, generic functions and methods.  Once PCL's generic functions dispatch on the host
;;;; (above), pass 2 runs those in order: DEFCLASS, DEFGENERIC and DEFMETHOD
;;;; by PCL's real protocol, whose generic functions all have their methods
;;;; already.  So PCL needs no early versions of its generic functions.

;;; The methods of the files before boot.lisp are early, their generic
;;; functions being called in cold init before PCL's toplevel forms.
(defvar *host-pcl-boot-seen* nil)
;;; The generic functions of those files' methods (PRINT-OBJECT, CLOSE, ...),
;;; and their classes, of which cold init may make instances
(defvar *early-method-gfs* nil)
(defvar *early-classes* nil)
;;; A class, which genesis knows as a type from where the file's fasl says
;;; so on, as the cross-compiler does (the target's constants of it):
;;; its object host PCL writes once it is built (src/cold/host-pcl-dump.lisp)
(defun note-class-for-genesis (name)
  (let ((file sb-c::*compile-object*))
    (when (typep file 'sb-c::fasl-output)
      (sb-c::dump-object 'sb-fasl::host-pcl-op file)
      (sb-c::dump-object :declare-classoid file)
      (sb-c::dump-object name file)
      (sb-c::dump-fop 'sb-fasl::fop-funcall-for-effect file 2))))

;;;; A file's classes, generic functions and methods are host PCL's as the
;;;; cross-compiler compiles it, as the target's are as it loads the file.

;;; Host PCL makes those that the cross-compiler processes as top level
;;; forms, as each build mode does: those anywhere else would be the
;;; target's only, once cold init got to them, not CLOS as cold init begins.
(defun check-xc-top-level (operator name)
  (unless sb-kernel:*top-level-form-p*
    (error "host PCL: ~S ~S is not a top level form" operator name)))

;;; A cross-compiled DEFCLASS's class, of its DEFINITION, and its accessors'
;;; methods, so there is nothing to compile
(defun host-pcl-defclass (name definition)
  (note-class-for-genesis name)
  (call-as-host-pcl
   (lambda ()
     (evaluate-definition definition)
     (let ((class (find-class name)))
       ;; as the target's would be before it makes methods' caches (lazy
       ;; finalization would invalidate the layouts cached)
       (funcall 'sb-mop:finalize-inheritance class)
       (unless *host-pcl-boot-seen*
         (push class *early-classes*)
         (dolist (slotd (funcall 'sb-mop:class-direct-slots class))
           (dolist (name (append (funcall 'sb-mop:slot-definition-readers slotd)
                                 (funcall 'sb-mop:slot-definition-writers slotd)))
             (pushnew name *early-method-gfs* :test #'equal))))))))

;;; A cross-compiled DEFGENERIC's generic function, of its DEFINITION (PCL
;;; proper's again, which host PCL has made of their lambda lists)
(defun host-pcl-defgeneric (definition)
  (call-as-host-pcl (lambda () (evaluate-definition definition))))
;;; (it has no others yet)
(defun host-pcl-set-initial-methods (name)
  (call-as-host-pcl
   (lambda ()
     (let ((gf (fdefinition name)))
       (set-initial-methods (reverse (generic-function-methods gf)) gf)))))

;;; What a DEFMETHOD's DEFINITION is when cross-compiled: host PCL evaluates
;;; it, and the method's function, which genesis knows by its name, is all
;;; there is to compile
(defun xc-defmethod-form (definition)
  (cond ((cross-compiling-p)
         (check-xc-top-level 'defmethod *method-name*)
         (aver *xc-method-function*)
         `(progn (eval-when (:compile-toplevel)
                   (host-pcl-defmethod ',(car *method-name*) ',definition))
                 #',*xc-method-function*))
        (t definition)))
(defun host-pcl-defmethod (name definition)
  (unless *host-pcl-boot-seen*
    (pushnew name *early-method-gfs* :test #'equal))
  (call-as-host-pcl (lambda () (evaluate-definition definition))))

;;; The cell where a cross-compiled method's function finds its method, for
;;; NO-NEXT-METHOD, is one that genesis makes and knows by the function's
;;; name.  Host PCL puts the method in its own, CELL, for genesis to put in
;;; that one.
(defvar *xc-method-cells* nil)          ; (name . cell), last first
(defun xc-method-cell (method-name cell)
  (when (and (cross-compiling-p) method-name)
    (let ((name (copy-tree `(fast-method ,@method-name))))
      (push (cons name cell) *xc-method-cells*)
      (sb-c::make-deferred-dump
       (lambda (file)
         (let ((sb-fasl::*hp-fasl* file))
           (sb-fasl::hp-op t :method-cell (list name))))))))

;;; (target functions that macro bodies mention, which the host compiles)
(declaim (ftype function sb-mop:method-function class-wrapper))

;;; The source of a meta-braid class's early definition, where the
;;; cross-compiler compiles it (make-host-1 has none), with its slots' (its
;;; accessor methods'): pass 2 makes the class again
;;; (REDEFINE-BRAID-CLASSES)
(defun note-host-pcl-source (name)
  (let ((location (sb-c::make-definition-source-location))
        (ecd (find name *!early-class-definitions* :key #'ecd-class-name)))
    (when ecd
      (setf (nth 2 ecd) location)       ; (ECD-SOURCE-LOCATION)
      (dolist (slot (ecd-canonical-slots ecd))
        (setf (getf slot 'source) location)))))

;;; A function of NAME that calls its host generic function
(defun dispatch-trampoline (name) (lambda (&rest args) (apply #'dispatch-call name args)))

;;; CLASS's slots' initfunctions, as (location . function)s
(defun slot-initfunctions (class)
  (loop for slotd in (dispatch-call 'sb-mop:class-slots class)
        for function = (dispatch-call 'sb-mop:slot-definition-initfunction slotd)
        when function
          collect (cons (dispatch-call 'sb-mop:slot-definition-location slotd) function)))
;;; PCL's generic functions, as MAKE-INSTANCE makes them but in two steps:
;;; allocated and named first, so that each is a generic function by its
;;; name (#'INITIALIZE-INSTANCE ...) while any of them is initialized.
;;; (MAKE-INSTANCE's initarg checks need those.)  Pass 2's DEFGENERICs
;;; reinitialize them.
(defun make-pcl-generic-functions ()
  (let ((class (find-class 'standard-generic-function))
        (name-index (!bootstrap-slot-index 'standard-generic-function 'name))
        (gfs nil))
    ;; Initializing one reads others' slots (their methods, ...): all get
    ;; their slots' initial values first.
    (let ((initial (slot-initfunctions class)))
      (map-dispatch-gfs
       (lambda (name lambda-list)
         (let* ((gf (dispatch-call 'allocate-instance class))
                (record (host-fin-record gf))
                (slots (host-fin-slots record)))
           (loop for (location . function) in initial
                 do (setf (svref slots location) (funcall function)))
           (setf (svref slots name-index) name
                 (host-fin-host-function record) (fdefinition name)
                 (fdefinition name) gf)
           (push (list* gf name lambda-list) gfs)))))
    (!link-classoids) ; which initializing them needs
    (!make-dfun-constructors)
    ;; (what they cache of COMPUTE-APPLICABLE-METHODS, which has no methods
    ;; yet, RUN-PASS-2 computes again)
    (let ((defaults (dispatch-call 'sb-mop:class-default-initargs class)))
      (loop for (gf name . lambda-list) in gfs
            do (apply #'dispatch-call 'initialize-instance gf
                      (default-initargs (list* :name name
                                               (and lambda-list (list :lambda-list lambda-list)))
                                        defaults))))))

;;; The accessors of the classes of the meta-braid, as DEFCLASS makes them,
;;; of their slot definitions with what the braid left unbound
(defun make-braid-accessors ()
  (dolist (ecd *!early-class-definitions*)
    (when (member (ecd-metaclass ecd) '(standard-class funcallable-standard-class))
      (let* ((class (find-class (ecd-class-name ecd)))
             (slotds (dispatch-call 'sb-mop:class-direct-slots class)))
        (mapc #'fill-unbound-slots slotds)
        (add-slot-accessors class slotds)))))

;;; Methods for the host only: FIND-METHOD-COMBINATION's answers for what
;;; host PCL makes before defcombin.lisp's table of method combinations has
;;; them.  STANDARD and OR are the meta-braid's (class-init.lisp).
(defun host-only-methods ()
  (dispatch-class 'generic-function)
  ;; (:AROUND defcombin.lisp's, whose table has them once its toplevel
  ;; forms have run)
  (eval `(cl:defmethod ,(dispatch-symbol 'find-method-combination) :around
             ((k0 ,(dispatch-symbol 'generic-function)) k1 k2 &rest args)
           (declare (ignore k0 k1 k2))
           (destructuring-bind (gf name options) args
             (declare (ignore gf))
             (or (and (next-method-p) (call-next-method))
                 (and (null options)
                      (cond ((string= name "STANDARD") *standard-method-combination*)
                            ((string= name "OR") *or-method-combination*)))
                 (error "host PCL: no method combination ~S ~S" name options))))))

;;; PCL proper's definitions, RECORDS, as PCL's protocol makes them.  A
;;; DEFMETHOD is the dispatch layer's only: the method itself is made of what
;;; the cross-compiler notes of it (MAKE-METHODS), as any other's.
(defun make-pcl-definitions (records)
  (host-only-methods)
  (setq *host-pcl-ready* t)
  ;; until they are made: PCL's generic functions' names call the host's dispatch
  (map-dispatch-gfs
   (lambda (name lambda-list)
     (declare (ignore lambda-list))
     (setf (fdefinition name) (dispatch-trampoline name))))
  (make-pcl-generic-functions)
  (make-braid-accessors)
  (loop for (kind package form) in records
        when (eq kind :method-combination)
          do (let ((*package* package))
               (evaluate-definition form))))
;;; One of PCL proper's or another file's, whose source is where the
;;; cross-compiler compiles it, as SB-C:SOURCE-LOCATION is in compiled code
(defun evaluate-definition (form)
  (eval `(macrolet ((sb-c:source-location () '(sb-c::make-definition-source-location)))
           ,form)))

;;; A condition, as its DEFINE-CONDITION is cross-compiled: the host's
;;; (unless it has one, as cross-condition.lisp's), as host code may signal
;;; it, and host PCL's, which FORM makes
(defun host-pcl-define-condition (name parent-types form)
  (unless (cl:find-class name nil)
    (handler-bind ((warning #'muffle-warning))
      (eval `(cl:define-condition ,name ,parent-types ()))))
  (call-as-host-pcl (lambda () (evaluate-definition form))))

;;; The rest, as make-host-2 ends (HOST-PCL-BUILD)
(defun run-pass-2 ()
  (aver (null sb-cold::*host-pcl-record*)) ; (HOST-PCL-BUILD-PROPER took all)
  (format t "~&; host PCL dispatch: ~D generic functions, ~D dispatch classes~%"
          (hash-table-count *dispatch-gfs*) (hash-table-count *dispatch-classes*))
  (redefine-braid-classes)
  (make-structure-classes)
  ;; what each generic function caches of COMPUTE-APPLICABLE-METHODS, now
  ;; that it has its methods
  (map-dispatch-gfs
   (lambda (name lambda-list)
     (declare (ignore lambda-list))
     (let ((gf (fdefinition name)))
       (when (funcall 'generic-function-p gf)
         (update-c-a-m-gf-info gf)))))
  ;; SEQUENCE's prototype, which is not in *BUILT-IN-CLASSES*
  (eval '(setf (slot-value (find-class 'sequence) 'sb-pcl::prototype) #()))
  ;; ctor.lisp's
  (eval '(setq sb-pcl::*the-system-si-method*
                (find-method #'shared-initialize
                             () (list sb-pcl::*the-class-slot-object* sb-pcl::*the-class-t*))
                sb-pcl::*the-system-ii-method*
                (find-method #'initialize-instance
                             () (list sb-pcl::*the-class-slot-object*))))
  (make-dfuns)
  (make-cold-init-dfuns)
  (clear-host-emfs))

;;; Every generic function's discriminating function, as PCL makes it once
;;; it is booted (COMPUTE-DISCRIMINATING-FUNCTION: the final one of PCL's
;;; own, the initial one of the others): PCL is bootstrapped on the host,
;;; and genesis writes them
(defun make-dfuns ()
  (let ((gfs (sb-fasl::host-pcl-generic-functions)))
    (mapc #'update-dfun gfs)
    (format t "~&; host PCL: discriminating functions of ~D generic functions~%"
            (length gfs))))

;;; Their discriminating functions: caches for every class host PCL knows,
;;; or dispatch nets (on EQL specializers) of all their methods: cold init prints (its first is (WRITE 'T)) and uses streams before
;;; the type system, the classoids or PCL's toplevel forms are set up, and a
;;; cache hit needs only the argument's layout.  A miss (a class made at run
;;; time) can only be handled once PCL's toplevel forms have run.
(defun make-cold-init-dfuns ()
  (let* ((finalized-p 'sb-mop:class-finalized-p)
         (classes (loop for (nil . class) in (host-pcl-classes)
                        when (funcall finalized-p class)
                          collect class)))
    (labels ((applicable-p (gf class)
               (let ((cpl (funcall 'sb-mop:class-precedence-list class)))
                 (some (lambda (method)
                         (every (lambda (specializer) (member specializer cpl))
                                (remove *the-class-t* (safe-method-specializers method))))
                       (safe-generic-function-methods gf))))
             (make-dfun (name classes &aux (gf (fdefinition name)))
               (multiple-value-bind (dfun cache info)
                   (if (= (nth-value 3 (get-generic-fun-info gf)) 1)
                       (make-final-dfun-internal
                        gf (loop for class in classes
                                 when (applicable-p gf class) collect (list class)))
                       ;; DOCUMENTATION's dispatch on EQL specializers, which a
                       ;; cache of classes cannot tell apart: the dispatch net
                       ;; of all its methods
                       (make-dispatch-dfun gf))
                 (update-dfun gf dfun cache info))))
      (dolist (name *early-method-gfs*)
        (make-dfun name classes))
      ;; What makes an early class's instance: its effective methods check
      ;; keywords, for which PCL needs the compiler.
      (make-dfun 'make-instance
                 (mapcar #'find-class '(symbol standard-class)))
      (make-dfun 'allocate-instance (list (find-class 'standard-class)))
      (make-dfun 'initialize-instance *early-classes*)
      (make-dfun 'shared-initialize *early-classes*))
    (format t "~&; host PCL: caches for ~D classes~%" (length classes))))

;;; The classes of the meta-braid (class-init.lisp), made again by PCL's
;;; protocol as DEFCLASS would: they keep their wrappers (%UPDATE-SLOTS)
;;; when the slots come out as the braid laid them out, so what was made
;;; with the braid's stays valid.  Anything else is an error.
(defun fill-unbound-slots (object)
  (let ((slots (host-instance-slots object)))
    (loop for (location . function)
            in (slot-initfunctions (wrapper-class (host-instance-wrapper object)))
          when (and (integerp location) (eq (svref slots location) +slot-unbound+))
            do (setf (svref slots location) (funcall function)))))

(defvar *redefining-braid* nil)

(defun redefine-braid-classes ()
  ;; The braid's superclasses are PCL's design (SLOT-OBJECT, a SLOT-CLASS,
  ;; is STANDARD-OBJECT's), which its own rules would not allow.
  (eval `(cl:defmethod ,(dispatch-symbol 'sb-mop:validate-superclass) :around
             (k0 k1 &rest args)
           (declare (ignore k0 k1 args))
           (or *redefining-braid* (call-next-method))))
  (let ((*redefining-braid* t))
    (redefine-braid-classes-1)))

(defun redefine-braid-classes-1 ()
  (dolist (ecd *!early-class-definitions*)
    ;; the other classes (T, STREAM, CONDITION, ...) are not made again
    (unless (member (ecd-metaclass ecd) '(standard-class funcallable-standard-class))
      (setf (slot-value (find-class (ecd-class-name ecd)) 'source) (ecd-source-location ecd))))
  (let ((redefined 0))
    (dolist (ecd *!early-class-definitions*)
      (when (member (ecd-metaclass ecd) '(standard-class funcallable-standard-class))
        (let* ((name (ecd-class-name ecd))
               (class (find-class name))
               (wrapper (class-wrapper class)))
          (if (eq name (ecd-metaclass ecd))
              ;; STANDARD-CLASS, which ENSURE-CLASS refuses to make its own
              ;; metaclass: what ENSURE-CLASS-USING-CLASS would do
              (apply #'dispatch-call 'reinitialize-instance class
                     :direct-superclasses (mapcar #'find-class (ecd-superclass-names ecd))
                     :direct-slots (ecd-canonical-slots ecd)
                     'source (ecd-source-location ecd)
                     (ecd-other-initargs ecd))
              (apply 'sb-mop:ensure-class name
                     :metaclass (ecd-metaclass ecd)
                     :direct-superclasses (ecd-superclass-names ecd)
                     :direct-slots (ecd-canonical-slots ecd)
                     'source (ecd-source-location ecd)
                     (ecd-other-initargs ecd)))
          (unless (and (eq (find-class name) class) (eq (class-wrapper class) wrapper))
            (error "host PCL: ~S came out unlike the meta-braid's" name))
          (incf redefined))))
    ;; what the braid set to its slot definitions (std-class.lisp)
    (setq *the-eslotd-standard-class-slots*
          (find-slot-definition (find-class 'standard-class) 'slots)
          *the-eslotd-funcallable-standard-class-slots*
          (find-slot-definition (find-class 'funcallable-standard-class) 'slots))
    (format t "~&; host PCL: ~D classes of the meta-braid made again by PCL's protocol~%"
            redefined)))

;;; The classes of the structures and conditions the cross-compiler knows,
;;; as make-host-2 ends, but for those made when first asked for
;;; (FIND-CLASS)
(defun make-structure-classes ()
  (dolist (root '(sb-kernel::condition function structure-object))
    (let ((classoids nil))
      (sb-kernel::do-subclassoids ((classoid layout) (sb-kernel:find-classoid root))
        (declare (ignore layout))
        (push classoid classoids))
      (dolist (classoid (sort classoids #'string<
                              :key (lambda (x)
                                     (host-symbol-sort-key (sb-kernel:classoid-name x)))))
        (unless (sb-kernel:classoid-pcl-class classoid)
          (ensure-non-standard-class (sb-kernel:classoid-name classoid) classoid))))))

;;;; Before host PCL boots its meta-braid (class-init.lisp)

;;; The classoids of the meta-braid's classes, as the cross-compiler sees
;;; them once defs.lisp has made their early definitions: their names are
;;; types it knows, with their superclasses, for TYPEP and type inference.
;;; Host PCL gives them their classes and layouts (host-pcl.lisp).
(labels ((layout-named (name)
           (let ((classoid (find-classoid name nil)))
             (if classoid
                 (classoid-layout classoid)
                 (let* ((supers (mapcar #'layout-named
                                        (ecd-superclass-names (!early-class-definition name))))
                        (inherits (remove-duplicates
                                   (loop for super in supers
                                         append (coerce (layout-inherits super) 'list)
                                         collect super)
                                   :from-end t))
                        (classoid (make-standard-classoid :name name))
                        (layout (make-layout (hash-layout-name name) classoid
                                             :depthoid -1 :length 0 :invalid nil
                                             :inherits (coerce inherits 'simple-vector))))
                   (register-layout layout :invalidate nil) ; (its subclassoids)
                   (setf (classoid-cell-classoid (find-classoid-cell name :create t)) classoid
                         (info :type :kind name) :instance)
                   layout)))))
  (dolist (ecd *!early-class-definitions*)
    (layout-named (ecd-class-name ecd))))
