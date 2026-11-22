;;;; The dispatch layer: the host's CLOS dispatches PCL's generic functions
;;;; on the host, since PCL's own dispatch is what the host braid builds.
;;;;
;;;; The host can't tell PCL's proxies apart by their PCL classes, so each
;;;; PCL class gets an empty host class (its dispatch class), and an object is
;;;; represented in a call by a key: its dispatch class's prototype.  Each PCL
;;;; generic function gets a host generic function on keys, (K1 ... Kn &REST
;;;; ARGS), whose methods are PCL's, translated from source, run on ARGS.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is in the public domain and is provided with absolutely no
;;;; warranty. See the COPYING and CREDITS files for more information.

(in-package "SB-PCL")

(unless (find-package "SB-PCL-DISPATCH")
  (make-package "SB-PCL-DISPATCH" :use nil))

(defun dispatch-symbol (name)
  (if (consp name) ; (setf ...)
      (cons (car name)
            (mapcar #'dispatch-symbol (cdr name)))
      (values (intern (symbol-name name) "SB-PCL-DISPATCH"))))

;;;; Dispatch classes

(defvar *dispatch-keys* (make-hash-table :test 'eq)) ; name -> prototype

(defun dispatch-class-supers (name)
  (let ((ecd (find name *!early-class-definitions* :key #'ecd-class-name))
        (classoid (sb-kernel:find-classoid name)))
    (cond (ecd (ecd-superclass-names ecd))
          ;; a class the host braid made for some other file
          ((typep classoid 'sb-kernel:standard-classoid)
           (mapcar #'class-name (class-direct-superclasses (find-class name))))
          (t (mapcar #'sb-kernel:classoid-name
                     (sb-kernel:classoid-direct-superclasses classoid))))))

;;; The dispatch classes of NAMES and their superclasses that lack them,
;;; superclasses first, and their keys
(defun dispatch-class-definitions (names &aux done)
  (labels ((walk (name &aux (symbol (dispatch-symbol name)))
             (unless (or (member name done) (gethash name *dispatch-keys*))
               (push name done)
               (let ((supers (unless (eq name t) (or (dispatch-class-supers name) '(t)))))
                 `(,@(mapcan #'walk supers)
                   (cl:defclass ,symbol ,(mapcar #'dispatch-symbol supers) ())
                   (setf (gethash ',name *dispatch-keys*) (cl:make-instance ',symbol)))))))
    (mapcan #'walk names)))

(defun dispatch-class-name-of (x)
  ;; T for the host's own structures, such as its lexical environments
  (if (and (typep x 'structure-object) (not (host-target-structure-p x)))
      t
      (sb-kernel::layout-classoid-name (sb-kernel:layout-of x))))

;;; The dispatch layer has the keys of PCL's classes and the built-in
;;; classes.  Another class gets its dispatch class when first met.
(defun dispatch-key (x &aux (name (dispatch-class-name-of x)))
  (or (gethash name *dispatch-keys*)
      (progn (eval `(progn ,@(dispatch-class-definitions (list name))))
             (gethash name *dispatch-keys*))))

;;;; Dispatch generic functions

;;; name -> lambda list, noted as PCL's source is read
(defvar *dispatch-gfs* (make-hash-table :test 'equal))
(defvar *dispatch-gf-names* nil)        ; last first
(defun dispatch-gf-names () (reverse *dispatch-gf-names*)) ; as noted

(defun dispatch-required-count (lambda-list)
  (or (position-if (lambda (x) (member x lambda-list-keywords)) lambda-list)
      (length lambda-list)))

(defun note-dispatch-gf (name lambda-list)
  (unless (gethash name *dispatch-gfs*)
    (push name *dispatch-gf-names*))
  (setf (gethash name *dispatch-gfs*) lambda-list))

(defun dispatch-call (name &rest args)
  (let ((nreq (dispatch-required-count
               (or (gethash name *dispatch-gfs*)
                   (error "host braid: no dispatch for ~S" name)))))
    (apply (fdefinition (dispatch-symbol name))
           (nconc (loop for arg in args repeat nreq collect (dispatch-key arg)) args))))

;;;; Translating PCL's definitions

;;; the host's method for PCL's
(defun dispatch-method-form (name qualifiers lambda-list body)
  (binding* (((nil unspecialized specializers) (parse-specialized-lambda-list lambda-list))
             (nreq (length specializers))
             (vars (subseq unspecialized 0 nreq))
             (keys (loop for i below nreq collect (gensym (format nil "K~D" i))))
             (args (gensym "ARGS")))
    ;; Without a DEFGENERIC, its first method's lambda list, as
    ;; ENSURE-GENERIC-FUNCTION would give (calls compiled earlier need it)
    (unless (gethash name *dispatch-gfs*)
      (note-dispatch-gf name (create-gf-lambda-list unspecialized)))
    ;; The host braid needs no EQL-specialized method (defcombin.lisp's), and
    ;; this layer only dispatches on classes.
    (when (some #'consp specializers)
      (return-from dispatch-method-form '(progn)))
    `(cl:defmethod ,(dispatch-symbol name) ,@qualifiers
         (,@(mapcar (lambda (key specializer) `(,key ,(dispatch-symbol specializer)))
                    keys specializers)
          &rest ,args)
       (declare (ignore ,@keys))
       ;; (the generic function checks keywords)
       (apply (lambda (,@unspecialized
                       ,@(and (member '&key lambda-list)
                              (not (member '&allow-other-keys lambda-list))
                              '(&allow-other-keys)))
                (declare (ignorable ,@vars))
                ,@(multiple-value-bind (forms declarations) (parse-body body t)
                    `(,@declarations
                      (block ,(if (consp name) (second name) name) ,@forms))))
              ,args))))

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

;;; The dispatch layer, as top level forms, from DISPATCH-METHOD-FORM's METHODS
(defun dispatch-layer (methods &aux (names (dispatch-gf-names)))
  `(;; (make-host-1 compiles calls of PCL's generic functions, never their definitions.)
    (cl:declaim (ftype function ,@names))
    ,@(loop for name in names
            for lambda-list = (gethash name *dispatch-gfs*)
            collect `(note-dispatch-gf ',name ',lambda-list)
            collect `(cl:defgeneric ,(dispatch-symbol name)
                         (,@(loop repeat (dispatch-required-count lambda-list) collect (gensym "K"))
                          &rest args)
                       ;; (the only non-standard method combination)
                       ,@(when (eq name 'make-specializer-form-using-class)
                           '((:method-combination or)))))
    ;; (Every specializer is one of these.)
    ,@(dispatch-class-definitions (append (mapcar #'ecd-class-name *!early-class-definitions*)
                                          (mapcar #'car *built-in-classes*)))
    ,@methods))
