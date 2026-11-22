;;;; The dispatch layer: the host's CLOS dispatches bridge PCL's generic
;;;; functions, since PCL's own dispatch is what bridge PCL builds.
;;;;
;;;; The host can't tell PCL's proxies apart by their PCL classes, so each
;;;; PCL class gets an empty host class (its dispatch class), and an object is
;;;; represented in a call by a key: its dispatch class's prototype.  Each PCL
;;;; generic function gets a host generic function on keys, (K1 ... Kn &REST
;;;; ARGS), whose methods are PCL's, translated from source, run on ARGS.

(in-package "SB-PCL")

(unless (find-package "SB-PCL-DISPATCH")
  (make-package "SB-PCL-DISPATCH" :use nil))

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
          ;; a class bridge PCL made for some other file
          ((typep classoid 'sb-kernel:standard-classoid)
           (mapcar (lambda (super) (dispatch-call 'class-name super))
                   (dispatch-call 'sb-mop:class-direct-superclasses (find-class name))))
          ;; a built-in class, structure or condition
          (classoid (mapcar #'sb-kernel:classoid-name
                            (sb-kernel:classoid-direct-superclasses classoid)))
          (t (error "bridge PCL: no class ~S to dispatch on" name)))))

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

(defun dispatch-class-name-of (x)
  ;; T for the host's own structures, such as its lexical environments
  (if (and (typep x 'structure-object) (not (host-target-structure-p x)))
      t
      (sb-kernel::layout-classoid-name (sb-kernel:layout-of x))))

(defun dispatch-key (x)
  (cdr (dispatch-class-entry (dispatch-class-name-of x))))

;;;; Dispatch generic functions

;;; name -> lambda list, noted as PCL's source is read
(defvar *dispatch-gfs* (make-hash-table :test 'equal))
(defvar *dispatch-gf-names* nil)        ; last first
(defun dispatch-gf-names () (reverse *dispatch-gf-names*)) ; as noted
;;; make-host-1 compiles calls of PCL's generic functions, never their
;;; definitions.
(defun proclaim-dispatch-gfs ()
  (dolist (name (dispatch-gf-names))
    (cl:proclaim `(ftype function ,name))))

(defun dispatch-required-count (lambda-list)
  (or (position-if (lambda (x) (member x lambda-list-keywords)) lambda-list)
      (length lambda-list)))

(defun note-dispatch-gf (name lambda-list)
  (unless (gethash name *dispatch-gfs*)
    (push name *dispatch-gf-names*))
  (setf (gethash name *dispatch-gfs*) lambda-list))
(defun make-dispatch-gf (name)
  (eval `(cl:defgeneric ,(dispatch-symbol name)
             (,@(loop repeat (dispatch-required-count (gethash name *dispatch-gfs*))
                      collect (gensym "K"))
              &rest args)
           ;; (the only non-standard method combination)
           ,@(when (eq name 'make-specializer-form-using-class)
               '((:method-combination or))))))

(defun dispatch-call (name &rest args)
  (let ((nreq (dispatch-required-count
               (or (gethash name *dispatch-gfs*)
                   (error "bridge PCL: no dispatch for ~S" name)))))
    (apply (fdefinition (dispatch-symbol name))
           (nconc (loop for arg in args repeat nreq collect (dispatch-key arg)) args))))

;;;; Translating PCL's definitions

(defun dispatch-method-form (name qualifiers lambda-list body)
  (let* ((nreq (dispatch-required-count lambda-list))
         (required (subseq lambda-list 0 nreq))
         (vars (mapcar (lambda (p) (if (consp p) (car p) p)) required))
         (keys (loop for i below nreq collect (gensym (format nil "K~D" i))))
         (args (gensym "ARGS"))
         (specializers (mapcar (lambda (p) (if (consp p) (second p) t)) required)))
    ;; Without a DEFGENERIC, its first method's lambda list, as
    ;; ENSURE-GENERIC-FUNCTION would give (calls compiled earlier need it)
    (unless (gethash name *dispatch-gfs*)
      (note-dispatch-gf
       name (create-gf-lambda-list (nth-value 1 (parse-specialized-lambda-list lambda-list)))))
    ;; Bridge PCL needs no EQL-specialized method (defcombin.lisp's), and
    ;; this layer only dispatches on classes.
    (when (some #'consp specializers)
      (return-from dispatch-method-form '(progn)))
    `(progn
       (mapc #'dispatch-class ',specializers)
       (cl:defmethod ,(dispatch-symbol name) ,@qualifiers
           (,@(mapcar (lambda (key specializer) `(,key ,(dispatch-symbol specializer)))
                      keys specializers)
            &rest ,args)
         (declare (ignore ,@keys))
         ;; (the generic function checks keywords)
         (apply (lambda (,@vars ,@(nthcdr nreq lambda-list)
                         ,@(and (member '&key lambda-list)
                                (not (member '&allow-other-keys lambda-list))
                                '(&allow-other-keys)))
                  (declare (ignorable ,@vars))
                  ,@(multiple-value-bind (forms declarations) (parse-body body t)
                      `(,@declarations
                        (block ,(if (consp name) (second name) name) ,@forms))))
                ,args)))))

;;; a meta-braid class's accessors, from its early definition
(defun dispatch-accessor-forms (ecd &aux (class (ecd-class-name ecd)))
  (loop for slot in (ecd-canonical-slots ecd)
        for name = (getf slot :name)
        nconc (loop for reader in (getf slot :readers)
                    collect (dispatch-method-form reader nil `((object ,class))
                                                  `((slot-value object ',name))))
        nconc (loop for writer in (getf slot :writers)
                    collect (dispatch-method-form writer nil `(new-value (object ,class))
                                                  `((setf (slot-value object ',name) new-value))))))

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

(defun build-dispatch (forms)
  (mapc #'make-dispatch-gf (dispatch-gf-names))
  (mapc #'eval forms))
