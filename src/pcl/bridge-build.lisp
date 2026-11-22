;;;; Bridge PCL: PCL builds CLOS on the host while the cross-compiler is built,
;;;; and genesis writes the result into the cold core.
;;;;
;;;;  1. make-host-1 loads PCL like the rest of the cross-compiler.  PCL's
;;;;     objects are proxies (src/code/cross-pcl.lisp).  class-init.lisp
;;;;     boots the meta-braid.
;;;;  2. PCL's own DEFGENERICs, DEFMETHODs and DEFINE-METHOD-COMBINATIONs are
;;;;     only recorded (cross-early.lisp).  As fixup.lisp loads, the records
;;;;     make the generic functions and method combinations.  The host calls
;;;;     PCL's generic functions through its own CLOS (bridge-dispatch.lisp),
;;;;     never through PCL's dispatch.
;;;;  3. make-host-2 evaluates each file's definitions as it cross-compiles
;;;;     the file.  Of a method, only the function is compiled.
;;;;  4. At the last file, bridge-objects.lisp, BRIDGE-BUILD finishes and
;;;;     bridge-dump.lisp writes everything into that file's fasl.
;;;;
;;;; The target makes what genesis can't write, such as hash tables
;;;; (DEFINE-COLD-INIT-GLOBAL).
;;;;
;;;; The host's versions of PCL's functions are next to the target's
;;;; (#+SB-XC-HOST).  This file has steps 2 to 4.

(in-package "SB-PCL")

;;;; 2. As fixup.lisp loads: PCL's generic functions and method combinations,
;;;; made from the records by PCL's own protocol, so PCL needs no early
;;;; versions of them.  The methods are made in step 3.

;;; While bridge PCL runs, DEFMETHOD and the like are PCL's macros,
;;; CROSS-COMPILING-P is false, and warnings from host code are muffled.
(defun call-in-bridge (function)
  (handler-bind ((warning #'muffle-warning))
    (cl:with-compilation-unit (:override t) ; (the host's)
      (let ((*bridge-running* t)
            (sb-xc:*features* (remove :sb-xc sb-xc:*features*))
            ;; (PCL's objects are circular)
            (*print-circle* t) (*print-length* 6) (*print-level* 3))
        (funcall function)))))
;;; PCL's macros for the cross-compiler, as the host has them: earlier
;;; files' DEFMETHODs expand into them.  A file's DEFMACRO replaces one
;;; only at top level, so WITH-SLOTS (in an FLET) keeps the host's.
(defun install-pcl-macros ()
  (flet ((install (symbol)
           (let ((expander (cl:macro-function symbol)))
             (when (and expander (not (sb-xc:macro-function symbol)))
               (setf (sb-xc:macro-function symbol) expander)))))
    (do-symbols (symbol "SB-PCL")
      (when (eq (cl:symbol-package symbol) (find-package "SB-PCL"))
        (install symbol)))
    (dolist (string sb-cold::*pcl-shadows*)
      (install (find-symbol string "SB-XC")))))
;;; The host's SB-C:SOURCE-LOCATION returns NIL.
(defun evaluate-definition (form)
  (call-in-bridge
   (lambda ()
     (eval `(macrolet ((sb-c:source-location () '(sb-c::make-definition-source-location)))
              ,form)))))

(defun bridge-build-proper ()
  (call-in-bridge
   (lambda ()
     (let ((records (reverse (shiftf sb-cold::*bridge-record* nil))))
       (build-dispatch (append (mapcan #'dispatch-accessor-forms
                                       (reverse *!early-class-definitions*)) ; (in defs.lisp's order)
                               (loop for (kind . form) in records
                                     append (dispatch-forms kind form))))
       (install-pcl-macros)
       (setq *bridge-ready* t)
       ;; until the generic functions exist
       (mapc (lambda (name)
               (setf (fdefinition name) (lambda (&rest args) (apply #'dispatch-call name args))))
             (dispatch-gf-names))
       (make-pcl-generic-functions)
       (make-braid-accessors)
       ;; (DEFMETHOD records only fed the dispatch layer: XC-DEFMETHOD-FORM
       ;; makes the methods.)
       (loop for (kind . form) in records
             when (eq kind :method-combination)
               do (evaluate-definition form)))))
  (proclaim-dispatch-gfs)
  (compute-standard-slot-locations)
  ;; CLASS-PROTOTYPE for FUNCTION should not use ALLOCATE-INSTANCE.
  (setf (slot-value (find-class 'function) 'prototype) (!global-function identity))
  (!hook-in-or-method-combination)      ; (defcombin.lisp)
  (!proclaim-incompatible-classes))     ; (methods.lisp)

;;; Slots the braid or ALLOCATE-INSTANCE left unbound get their initforms.
(defun fill-unbound-slots (slots class)
  (dolist (slotd (dispatch-call 'sb-mop:class-slots class))
    (let ((function (dispatch-call 'sb-mop:slot-definition-initfunction slotd))
          (location (dispatch-call 'sb-mop:slot-definition-location slotd)))
      (when (and function (integerp location) (eq (svref slots location) +slot-unbound+))
        (setf (svref slots location) (funcall function))))))
;;; All are allocated and named before any is initialized: MAKE-INSTANCE's
;;; initarg checks call them by name.  make-host-2's DEFGENERICs
;;; reinitialize them.
(defun make-pcl-generic-functions ()
  (let ((class (find-class 'standard-generic-function))
        (name-index (!bootstrap-slot-index 'standard-generic-function 'name))
        (gfs nil))
    ;; Initializing one reads the others' slots.
    (dolist (name (dispatch-gf-names))
      (let* ((gf (dispatch-call 'allocate-instance class))
             (record (host-fin-record gf))
             (slots (host-fin-slots record)))
        (fill-unbound-slots slots class)
        (setf (svref slots name-index) name
              (host-fin-host-function record) (fdefinition name)
              (fdefinition name) gf)
        (push (list* gf name (gethash name *dispatch-gfs*)) gfs)))
    (!link-classoids) ; (initializing needs it)
    (!make-dfun-constructors)
    ;; (BRIDGE-BUILD redoes what they cache of COMPUTE-APPLICABLE-METHODS.)
    (let ((defaults (dispatch-call 'sb-mop:class-default-initargs class)))
      (loop for (gf name . lambda-list) in gfs
            do (apply #'dispatch-call 'initialize-instance gf
                      (default-initargs (list* :name name
                                               (and lambda-list (list :lambda-list lambda-list)))
                                        defaults))))))

(defun make-braid-accessors ()
  (dolist (ecd *!early-class-definitions*)
    (when (member (ecd-metaclass ecd) '(standard-class funcallable-standard-class))
      (let* ((class (find-class (ecd-class-name ecd)))
             (slotds (dispatch-call 'sb-mop:class-direct-slots class)))
        (dolist (slotd slotds)
          (fill-unbound-slots (host-instance-slots slotd)
                              *the-class-standard-direct-slot-definition*))
        (add-slot-accessors class slotds)))))

;;;; 3. Each file's definitions, as make-host-2 cross-compiles it.  They
;;;; must be top level forms: elsewhere they would only take effect when the
;;;; target ran them, too late for cold init.

;;; Files before boot.lisp are early: cold init calls their methods before
;;; PCL's top level forms run.  boot.lisp sets this.
(defvar *bridge-boot-seen* nil)
;;; their generic functions and classes
(defvar *early-method-gfs* nil)
(defvar *early-classes* nil)
;;; From here on in the fasl, genesis knows NAME as a type (for constants).
(defun note-class-for-genesis (name)
  (when (typep sb-c::*compile-object* 'sb-c::fasl-output)
    (sb-fasl::bridge-op nil :declare-classoid (list name) sb-c::*compile-object*)))

(defun bridge-defclass (name definition)
  (note-class-for-genesis name)
  (evaluate-definition definition)
  (call-in-bridge
   (lambda ()
     (let ((class (find-class name)))
       ;; now: lazy finalization would invalidate cached layouts
       (sb-mop:finalize-inheritance class)
       (unless *bridge-boot-seen*
         (push class *early-classes*)
         (dolist (slotd (sb-mop:class-direct-slots class))
           (dolist (name (append (sb-mop:slot-definition-readers slotd)
                                 (sb-mop:slot-definition-writers slotd)))
             (pushnew name *early-method-gfs* :test #'equal))))))))

;;; (its only methods so far)
(defun bridge-set-initial-methods (name)
  (call-in-bridge
   (lambda ()
     (let ((gf (fdefinition name)))
       (set-initial-methods (reverse (generic-function-methods gf)) gf)))))

;;; Bridge PCL evaluates DEFINITION at compile time.  Only the method's function
;;; is compiled, and genesis finds it by name.
(defun xc-defmethod-form (definition)
  (cond ((cross-compiling-p)
         (aver sb-kernel:*top-level-form-p*)
         (aver *xc-method-function*)
         `(progn (eval-when (:compile-toplevel)
                   (bridge-defmethod ',(car *method-name*) ',definition))
                 #',*xc-method-function*))
        (t definition)))
(defun bridge-defmethod (name definition)
  (unless *bridge-boot-seen*
    (pushnew name *early-method-gfs* :test #'equal))
  (evaluate-definition definition))

;;; A method function finds its method in a cell (for NO-NEXT-METHOD).
;;; Genesis makes the cell of a cross-compiled one and copies the method
;;; into it from CELL.
(defvar *xc-method-cells* nil)          ; (name . cell), latest first
(defun xc-method-cell (method-name cell)
  (when (and (cross-compiling-p) method-name)
    (let ((name (copy-tree `(fast-method ,@method-name))))
      (push (cons name cell) *xc-method-cells*)
      (sb-c::make-deferred-dump
       (lambda (file) (sb-fasl::bridge-op t :method-cell (list name) file))))))

;;; Where a meta-braid class's DEFCLASS is (make-host-1 doesn't know), for
;;; the class and its accessor methods
(defun note-bridge-source (name)
  (let ((class (find-class name))
        (location (sb-c::make-definition-source-location)))
    (setf (slot-value class 'source) location)
    (dolist (method (specializer-direct-methods class))
      (when (and (standard-accessor-method-p method)
                 (eq (car (last (method-specializers method))) class)) ; (not a writer's T)
        (setf (slot-value method 'source) location)))))

;;;; 4. As make-host-2 compiles its last file, bridge-objects.lisp

(defun bridge-generic-functions ()
  (remove-if-not (lambda (x)
                   (and (host-fin-record x)
                        (standard-generic-function-p x)
                        (slot-boundp x 'name))) ; not anonymous
                 (reverse *host-funcallable-closures*)))

;;; A string to sort by, the same on every host (unlike a hash table's order)
(defun bridge-sort-key (x)
  (cond ((symbolp x)
         (let ((package (sb-xc:symbol-package x))) ; (the target's)
           (concatenate 'string (symbol-name x) " "
                        (if package (sb-xc:package-name package) ""))))
        ((integerp x) (format nil "~D" x))
        ((consp x)
         (concatenate 'string "(" (bridge-sort-key (car x))
                      " . " (bridge-sort-key (cdr x)) ")"))
        ((classp x) (concatenate 'string "class " (bridge-sort-key (class-name x))))
        ((typep x 'layout)
         (concatenate 'string "layout " (bridge-sort-key (classoid-name (layout-classoid x)))))
        ((or (bridge-instance-p x) (typep x 'structure-object))
         (concatenate 'string "a " (bridge-sort-key (dispatch-class-name-of x))))
        (t (error "bridge PCL: can't sort by a ~S" (type-of x)))))

(defun bridge-build ()
  (aver (null sb-cold::*bridge-record*)) ; (BRIDGE-BUILD-PROPER used them all)
  (call-in-bridge
   (lambda ()
     (make-structure-classes)
     ;; now that they have methods
     (dolist (name (dispatch-gf-names))
       (update-c-a-m-gf-info (fdefinition name)))
     ;; (SEQUENCE isn't in *BUILT-IN-CLASSES*)
     (setf (slot-value (find-class 'sequence) 'prototype) #())
     (setf *the-system-si-method*
           (find-method #'shared-initialize () (list *the-class-slot-object* *the-class-t*))
           *the-system-ii-method*
           (find-method #'initialize-instance () (list *the-class-slot-object*)))
     ;; As PCL does once booted: final dfuns for its own generic functions,
     ;; initial ones for the rest
     (mapc #'update-dfun (bridge-generic-functions))
     (make-cold-init-dfuns)
     (clear-host-emfs)
     (drop-dead-fgens))))

;;; *FGENS*'s tests holding gensyms: no lookup on the target matches them.
(defun drop-dead-fgens ()
  (labels ((holds-gensym-p (x)
             (if (consp x)
                 (or (holds-gensym-p (car x)) (holds-gensym-p (cdr x)))
                 (and (symbolp x) (not (cl:symbol-package x))))))
    (maphash (lambda (test generator)
               (declare (ignore generator))
               (when (holds-gensym-p test) (remhash test *fgens*)))
             *fgens*)))

(defun make-structure-classes ()
  (dolist (root '(sb-kernel::condition function structure-object))
    (let ((names nil))
      (sb-kernel::do-subclassoids ((classoid layout) (sb-kernel:find-classoid root))
        (declare (ignore layout))
        (push (sb-kernel:classoid-name classoid) names))
      (dolist (name (sort names #'string< :key #'bridge-sort-key))
        (find-class name)))))

;;; Cold init prints and uses streams before PCL can handle a cache miss,
;;; which needs the compiler.  So those generic functions get caches filled
;;; for every class bridge PCL knows, or a dispatch net for EQL specializers.
(defun make-cold-init-dfuns ()
  (let ((classes nil))
    (map-all-classes (lambda (class)
                       (when (sb-mop:class-finalized-p class) (push class classes))))
    (labels ((applicable-p (gf class)
               (let ((cpl (sb-mop:class-precedence-list class)))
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
                       ;; (DOCUMENTATION, on EQL specializers)
                       (make-dispatch-dfun gf))
                 (update-dfun gf dfun cache info))))
      (dolist (name *early-method-gfs*)
        (make-dfun name classes))
      ;; Instances of the early classes: their effective methods check
      ;; keywords, which needs the compiler.
      (make-dfun 'make-instance
                 (mapcar #'find-class '(symbol standard-class)))
      (make-dfun 'allocate-instance (list (find-class 'standard-class)))
      (make-dfun 'initialize-instance *early-classes*)
      (make-dfun 'shared-initialize *early-classes*))))

;;; The target computes its own.
(defun clear-host-emfs ()
  (dolist (gf (bridge-generic-functions))
    (setf (gf-info-static-c-a-m-emf (gf-arg-info gf)) nil)
    (dolist (method (generic-function-methods gf))
      (setf (method-em-cache method) nil))))
