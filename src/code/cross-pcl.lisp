;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMU CL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

;;;; Bridge PCL's proxies for PCL's objects (src/pcl/bridge-build.lisp), and
;;;; the cross-compiler's operators on them.  Loaded early.

(in-package "SB-PCL")

;;; A standard instance.  Not a structure: a standard instance is not a
;;; STRUCTURE-OBJECT.
(cl:defclass host-instance ()
  ((wrapper :initarg :wrapper :accessor host-instance-wrapper)
   (slots :initarg :slots :accessor host-instance-slots)))
(defun host-instance-p (x) (typep x 'host-instance))

;;; A function that genesis can write: a host closure that calls its
;;; record's FUNCTION, and the record, which says what the target's function
;;; is.  Nothing is learned from the host's functions themselves.
(defstruct (host-function (:constructor %make-host-function (function name values)))
  function
  name                                  ; (TEMPLATE ...), (FAST-METHOD ...) or a global name
  values                                ; vector of a template's variables' values
  (fun-name nil))                       ; (SET-FUN-NAME)
;;; Its FUNCTION is the funcallable instance function.
(defstruct (host-funcallable (:include host-function) (:constructor nil)))
(defstruct (host-fin (:include host-funcallable)
                     (:constructor %make-host-fin (wrapper slots hash)))
  wrapper slots hash
  (host-function nil)) ; what the host calls instead (a generic function's)

(defvar *host-functions* (make-hash-table :test 'eq)) ; closure -> record
;;; Latest first.  Genesis writes objects in this order, never in that of a
;;; hash table or package, which differs between hosts.
(defvar *host-funcallable-closures* nil)
;;; A generic function's funcallable instance function is the target's, so
;;; the host calls what had its name before (ENSURE-GENERIC-FUNCTION).
(defun host-function-closure (record)
  (let ((closure (lambda (&rest args)
                   (apply (or (and (host-fin-p record) (host-fin-host-function record))
                              (host-function-function record)
                              (error "bridge PCL: funcallable object without a function"))
                          args))))
    (when (host-funcallable-p record)
      (push closure *host-funcallable-closures*))
    (setf (gethash closure *host-functions*) record)
    closure))
(defun make-host-function (name values function)
  (host-function-closure (%make-host-function function name values)))
(defun host-function-record (x) (and (functionp x) (values (gethash x *host-functions*))))
;;; A bridge PCL function's name is the one SET-FUN-NAME gave it, not the host's.
(defun sb-kernel:%fun-name (f)
  (let ((record (host-function-record f)))
    (if record
        (host-function-fun-name record)
        (nth-value 2 (function-lambda-expression f)))))
(defun host-funcallable-record (x)
  (let ((record (host-function-record x))) (and (host-funcallable-p record) record)))
(defun host-fin-record (x)
  (let ((record (host-function-record x))) (and (host-fin-p record) record)))

;;; (in PCL's DEFMETHODs, which the host may evaluate)
(cl:proclaim '(declaration sb-c::source-form sb-c::current-defmethod))

(defvar *host-global-functions* (make-hash-table :test 'equal)) ; name -> closure
(defun host-global-function (name)
  (or (gethash name *host-global-functions*)
      (setf (gethash name *host-global-functions*)
            (make-host-function name nil (lambda (&rest args)
                                           (apply (fdefinition name) args))))))

;;; Note FORM for the cross-compiler to compile into bridge-objects.lisp's
;;; fasl.  Return the target function's name, by which genesis finds it,
;;; and if FORM makes closures, their function's name and the name a
;;; NAMED-LAMBDA gives them.  FORM's parameters are their variables.
(defvar *bridge-cold-compiles* nil) ; (name . lambda), last first
(defun bridge-cold-compile (form)
  (when (eq (car form) 'sb-int:named-lambda)      ; (it is named NAME instead)
    (setq form `(lambda ,@(cddr form))))
  (assert (eq (car form) 'lambda))
  (let* ((name `(template :cold-compile ,(1+ (length *bridge-cold-compiles*))))
         (parameters (second form))
         (body (cddr form))
         (inner (car (last body)))
         ;; (FUNCTION (LAMBDA ...)), (LAMBDA ...) or (NAMED-LAMBDA ...)
         (lambda (if (typep inner '(cons (eql function) (cons cons null))) (second inner) inner))
         (closure-name nil)
         (closure-fun-name nil))
    (when (typep lambda '(cons (member lambda sb-int:named-lambda)))
      (setq closure-name (append name '(:closure)))
      (when (eq (car lambda) 'sb-int:named-lambda)
        (setq closure-fun-name (second lambda)
              lambda `(lambda ,@(cddr lambda))))
      (setq form `(lambda ,parameters ,@(butlast body)
                    #'(sb-int:named-lambda ,closure-name ,@(cdr lambda)))))
    (push (cons name form) *bridge-cold-compiles*)
    (values name closure-name closure-fun-name)))
;;; FUNCTION on the host, FORM compiled for the target
(defun host-initfunction (form function)
  (make-host-function (values (bridge-cold-compile `(lambda () ,form))) nil function))

;;; the cross-compiler's (layouts, classoids, ...) or PCL's (caches, ...)
(defun host-target-structure-p (x)
  (and (typep x 'structure-object)
       (sb-kernel:find-classoid (type-of x) nil)
       t))

(defun host-built-in-class-name (x)
  (etypecase x
    (null 'null)
    (symbol 'symbol)
    (cons 'cons)
    (fixnum 'fixnum)
    (integer 'bignum)
    (ratio 'ratio)
    (single-float 'single-float)
    (double-float 'double-float)
    (complex 'complex)
    (character 'character)
    (simple-vector 'simple-vector)
    (simple-base-string 'simple-base-string)
    (simple-string #+sb-unicode 'simple-character-string
                   #-sb-unicode 'simple-base-string) ; (as the target's strings dump)
    (hash-table 'hash-table)
    (simple-bit-vector 'simple-bit-vector)
    (vector 'vector)
    (function 'function)))

;;; (LAYOUT and CLASSOID are defined later: their accessors can't be inline.)
(defun sb-kernel:layout-of (x)
  (declare (notinline sb-kernel:classoid-layout))
  (let ((record (host-funcallable-record x)))
    (cond ((host-instance-p x) (host-instance-wrapper x))
          ((host-fin-p record) (host-fin-wrapper record))
          (t (sb-kernel:classoid-layout
              (sb-kernel:find-classoid
               (cond (record '%method-function)
                     ((host-target-structure-p x) (type-of x))
                     (t (host-built-in-class-name x)))))))))

(defun (setf sb-kernel:%funcallable-instance-fun) (function x)
  (setf (host-funcallable-function
         (or (host-funcallable-record x) (error "bridge PCL: not funcallable: ~S" x)))
        function))
;;; (low.lisp's FSC-INSTANCE-SLOTS)
(defun sb-kernel:%funcallable-instance-info (fin index)
  (assert (= index 0))
  (host-fin-slots (host-fin-record fin)))

(defun sb-kernel::%new-instance (layout size)
  (declare (ignore size))
  (cl:make-instance 'host-instance :wrapper layout :slots nil))
(defun sb-kernel:%instance-set (instance index value)
  (declare (ignore index))
  (assert (host-instance-p instance))
  (setf (host-instance-slots instance) value))

(defun sb-kernel::set-layout-inherits (layout inherits structurep this-id)
  (declare (ignore structurep this-id)
           (notinline (setf sb-kernel:layout-inherits)))
  (setf (sb-kernel:layout-inherits layout) inherits))
(defun sb-kernel:%raw-instance-set/signed-word (layout index value) ; the bitmap
  (declare (ignore index) (notinline (setf sb-kernel::layout-%bitmap)))
  (setf (sb-kernel::layout-%bitmap layout) value))

;;;; Target functions on the host

;;; The host is single-threaded here.  (More locks in cross-misc.lisp.)
(defvar sb-kernel::**world-lock** nil)
(defun sb-thread:holding-mutex-p (mutex) (declare (ignore mutex)) t)

(defun sb-int:hash-table-lock (table) (declare (ignore table)) nil)

(defun sb-int:sys-tlab-append (a b) (append a b))
(defun sb-int:sys-tlab-adjoin-eq (item list) (adjoin item list :test #'eq))

;;; (slots.lisp's LOAD-TIME-VALUE)
(defun sb-int:make-unprintable-object (string) (list :unprintable string))

;;; mentioned by PCL's code, never called or read by bridge PCL
(declaim (ftype function
                sb-kernel:%fun-layout (setf sb-kernel:%fun-layout)
                (setf sb-kernel:%funcallable-instance-info) (setf sb-kernel:%instance-layout)
                sb-kernel:%pcl-instance-p sb-impl::%putf sb-c::%structure-is-a
                sb-kernel:find-caller-frame sb-kernel:fsc-instance-hash
                sb-ext:make-weak-pointer sb-ext:weak-pointer-value
                sb-kernel:function-with-layout-p sb-c::%odd-key-args-error
                sb-impl::instance-sxhash sb-kernel::layout-slot-mapper
                sb-vm:list-allocated-objects sb-sys:nlx-protect sb-int:read-evaluated-form
                sb-kernel::raw-slot-data-accessor-fun search-struct-slot-name-vector
                %make-ctor ctor-type ctor-class-or-name ctor-class (setf ctor-class)
                ctor-initargs ctor-state (setf ctor-state) ctor-safe-p)
         (special sb-impl::*ignored-package-locks*))

;;; PCL's class names as host types
(defun bridge-instance-p (x) (or (host-instance-p x) (and (host-fin-record x) t)))
(defun bridge-typep (x name)
  (declare (notinline sb-kernel:layout-classoid))
  (and (bridge-instance-p x)
       (let ((classoid (sb-kernel:layout-classoid (sb-kernel:layout-of x)))
             (super (sb-kernel:find-classoid name nil)))
         (and super
              (or (eq classoid super) (sb-kernel::get-subclassoid classoid super))
              t))))
(defun define-bridge-class-type (name)
  (let ((predicate (intern (format nil "BRIDGE-TYPEP/~A:~A"
                                   (cl:package-name (cl:symbol-package name)) (symbol-name name))
                           "SB-PCL")))
    (setf (fdefinition predicate) (lambda (x) (bridge-typep x name)))
    (eval `(deftype ,name () '(satisfies ,predicate)))
    name))
(mapc #'define-bridge-class-type
      '(sb-xc:standard-object sb-xc:generic-function sb-xc:standard-generic-function
        sb-xc:method sb-xc:standard-method sb-xc:method-combination sb-xc:class
        sb-xc:built-in-class sb-xc:standard-class sb-xc:structure-class))
