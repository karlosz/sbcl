;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

;;;; The host braid's proxies for PCL's objects (src/pcl/boot.lisp), and
;;;; the cross-compiler's operators on them.  Loaded early.

(in-package "SB-PCL")

;;; A standard instance.
(cl:defclass host-instance ()
  ((wrapper :initarg :wrapper :accessor host-instance-wrapper)
   (slots :initarg :slots :accessor host-instance-slots)))
(defun host-instance-p (x) (typep x 'host-instance))

(defstruct (host-function (:constructor %make-host-function (function key values)))
  function
  key
  values
  (fun-name nil))

(defstruct (host-funcallable (:include host-function)
                             (:constructor %make-host-funcallable (info)))
  (layout nil) info (hash nil)
  (host-function nil))

(defvar *host-functions* (make-hash-table :test 'eq)) ; closure -> record
(defvar *host-funcallable-closures* nil)
(defun host-closure (record)
  (lambda (&rest args)
    (apply (or (and (host-funcallable-p record) (host-funcallable-host-function record))
               (host-function-function record)
               (error "host braid: funcallable object without a function"))
           args)))
(defun host-function-closure (record)
  (let ((closure (host-closure record)))
    (when (host-funcallable-p record)
      (push closure *host-funcallable-closures*))
    (setf (gethash closure *host-functions*) record)
    closure))
(defun make-host-function (key values function)
  (host-function-closure (%make-host-function function key values)))
(defun host-function-record (x) (and (functionp x) (values (gethash x *host-functions*))))
(defun sb-kernel:%fun-name (f)
  (let ((record (host-function-record f)))
    (if record
        (host-function-fun-name record)
        ;; host reflection only used for :FOPTRACE-FILE.
        (nth-value 2 (function-lambda-expression f)))))
(defun host-funcallable-record (x)
  (let ((record (host-function-record x))) (and (host-funcallable-p record) record)))
(defun host-structure-instance-p (x)
  (and (host-funcallable-record x) (not (sb-kernel:%pcl-instance-p x))))
(defmacro sb-kernel:!defstruct-with-alternate-metaclass (&whole form name &rest options)
  (declare (ignore options))
  `(progn (deftype ,name () '(satisfies host-structure-instance-p))
          ,(funcall (sb-xc:macro-function (car form)) form nil)))
(defmacro sb-c:xdefun (name snippet source-form lambda-list &body body)
  (declare (ignore snippet source-form))
  `(defun ,name ,lambda-list ,@body))

(defvar *host-global-functions* (make-hash-table :test 'equal)) ; name -> closure
(defun host-global-function (name)
  (or (gethash name *host-global-functions*)
      (setf (gethash name *host-global-functions*)
            (make-host-function name nil (lambda (&rest args)
                                           (apply (fdefinition name) args))))))
(defvar *bridge-cold-compiles* nil)
(defun declare-closure-template (lambda key &optional vars)
  (let ((n (if (eq (car lambda) 'sb-int:named-lambda) 2 1)))
    (values `(,@(subseq lambda 0 (1+ n))
              (declare (sb-c::closure-template ,key ,@vars))
              ,@(nthcdr (1+ n) lambda))
            (nth n lambda))))
(defun pcl-compile (expr safety &optional host-function)
  (declare (ignore safety))
  (let* ((key (1+ (length *bridge-cold-compiles*)))
         (last (car (last expr)))
         (closure (if (typep last '(cons (eql function) (cons cons null))) (second last) last))
         (closurep (typep closure '(cons (member lambda sb-int:named-lambda)))))
    (multiple-value-bind (lambda parameters) (declare-closure-template expr key)
      (push (if closurep
                `(,@(butlast lambda) #',(declare-closure-template closure (- key) parameters))
                lambda)
            *bridge-cold-compiles*))
    (make-host-function key nil
                        (cond (host-function)
                              (closurep
                               (lambda (&rest values)
                                 (make-host-function (- key) values #'error)))
                              (t #'error)))))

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
                   #-sb-unicode 'simple-base-string)
    (hash-table 'hash-table)
    (simple-bit-vector 'simple-bit-vector)
    (vector 'vector)
    (function 'function)))

(defun sb-kernel:layout-of (x)
  (declare (notinline sb-kernel:classoid-layout))
  (cond ((host-instance-p x) (host-instance-wrapper x))
        ((funcallable-instance-p x) (sb-kernel:%fun-layout x))
        (t (sb-kernel:classoid-layout
            (sb-kernel:find-classoid
             (if (host-target-structure-p x) (type-of x) (host-built-in-class-name x)))))))

(defun (setf sb-kernel:%funcallable-instance-fun) (function x)
  (setf (host-funcallable-function
         (or (host-funcallable-record x) (error "host braid: not funcallable: ~S" x)))
        function))

(defun sb-kernel:%funcallable-instance-info (x index)
  (svref (host-funcallable-info (host-funcallable-record x)) index))
(defun (setf sb-kernel:%funcallable-instance-info) (value x index)
  (setf (svref (host-funcallable-info (host-funcallable-record x)) index) value))
(defun sb-kernel:%set-funcallable-instance-info (x index value)
  (setf (sb-kernel:%funcallable-instance-info x index) value)
  (values))
(defun sb-kernel:%make-funcallable-instance (length)
  (host-function-closure (%make-host-funcallable (make-array length))))
(defun sb-kernel:function-with-layout-p (x) (funcallable-instance-p x))
(defun sb-kernel:%fun-layout (x) (host-funcallable-layout (host-funcallable-record x)))
(defun (setf sb-kernel:%fun-layout) (layout x)
  (setf (host-funcallable-layout (host-funcallable-record x)) layout))
(defun sb-vm::write-funinstance-prologue (x) x)
(defun sb-kernel:fsc-instance-hash (fin)
  #+executable-funinstances (sb-vm::compact-fsc-instance-hash fin)
  #-executable-funinstances (sb-kernel:%funcallable-instance-info fin 1))
#+executable-funinstances
(progn
  (defun sb-vm::compact-fsc-instance-hash (fin)
    (host-funcallable-hash (host-funcallable-record fin)))
  (defun (setf sb-vm::compact-fsc-instance-hash) (hash fin)
    (setf (host-funcallable-hash (host-funcallable-record fin)) hash)))

(defun sb-kernel::quasi-random-address-based-hash (state mask)
  (declare (ignore state) (notinline sb-impl::murmur-hash-word/+fixnum))
  (logand (sb-impl::murmur-hash-word/+fixnum (1+ (length *host-funcallable-closures*))) mask))

(defun sb-kernel::%new-instance (layout size)
  (declare (ignore size))
  (cl:make-instance 'host-instance :wrapper layout :slots nil))
(defun sb-kernel:%instance-set (instance index value)
  (declare (ignore index))
  (assert (host-instance-p instance))
  (setf (host-instance-slots instance) value))

;;;; Target functions on the host

(defun sb-thread:holding-mutex-p (mutex) (declare (ignore mutex)) t)

(defun sb-int:hash-table-lock (table) (declare (ignore table)) nil)

(defun sb-int:sys-tlab-append2 (a b) (append a b))
(defun sb-int:sys-tlab-adjoin-eq (item list) (adjoin item list :test #'eq))

(defun sb-int:make-unprintable-object (string) (list :unprintable string))

(declaim (ftype function
                (setf sb-kernel:%instance-layout) sb-impl::%putf sb-c::%structure-is-a
                sb-kernel:%make-instance sb-kernel:allocate-condition sb-kernel:find-caller-frame
                sb-ext:make-weak-pointer sb-ext:weak-pointer-value sb-c::%odd-key-args-error
                sb-impl::instance-sxhash sb-kernel::layout-slot-mapper
                sb-vm:list-allocated-objects sb-sys:nlx-protect sb-int:read-evaluated-form
                sb-kernel::raw-slot-data-accessor-fun search-struct-slot-name-vector)
         (special sb-impl::*ignored-package-locks*))

(defun sb-kernel:%pcl-instance-p (x)
  (declare (notinline sb-kernel::layout-for-pcl-obj-p))
  (let ((layout (and (or (host-instance-p x) (funcallable-instance-p x)) (layout-of x))))
    (and layout (sb-kernel::layout-for-pcl-obj-p layout))))
