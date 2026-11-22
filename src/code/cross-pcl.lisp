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

;;;; PCL's generic functions on the host, until PCL's own dispatch exists,
;;;; which is what the host braid builds.  Methods are specialized on the names
;;;; of classes.

(defstruct (host-gf (:constructor make-host-gf (name)))
  name
  lambda-list
  (nreq 0)
  (methods nil)                         ; ((qualifiers specializers . function) ...)
  (effective-methods (make-hash-table :test 'equal))) ; by class names
(defvar *host-gfs* nil)                 ; latest first

(defun host-class-name (x)
  (declare (notinline sb-kernel::layout-classoid-name))
  ;; T for the host's own structures, such as its lexical environments
  (if (and (typep x 'structure-object) (not (host-target-structure-p x)))
      t
      (sb-kernel::layout-classoid-name (sb-kernel:layout-of x))))
(defun host-class-precedence-list (x &aux (name (host-class-name x)))
  (declare (notinline sb-kernel::layout-classoid-name sb-kernel:layout-inherits
                      sb-kernel:layout-classoid sb-kernel:classoid-pcl-class))
  (if (eq name t)
      '(t)
      (let* ((layout (sb-kernel:layout-of x))
             (class (sb-kernel:classoid-pcl-class (sb-kernel:layout-classoid layout))))
        (if class
            (mapcar (lambda (class) (slot-value class 'name))
                    (slot-value class '%class-precedence-list))
            ;; PCL has not made this structure's class.
            `(,name ,@(butlast (reverse (map 'list #'sb-kernel::layout-classoid-name
                                             (sb-kernel:layout-inherits layout))))
                    slot-object t)))))

;;; A method's function takes the arguments and the next methods' functions.
(defun host-call-method (functions args)
  (if functions
      (funcall (car functions) args (cdr functions))
      (error "host braid: no applicable or next method for ~S" args)))
(defun host-effective-method (gf args)
  (let* ((cpls (loop for arg in args repeat (host-gf-nreq gf)
                     collect (host-class-precedence-list arg)))
         (methods (sort (loop for (qualifiers specializers . function) in (host-gf-methods gf)
                              for ranks = (mapcar #'position specializers cpls)
                              unless (member nil ranks)
                                collect (list ranks qualifiers function))
                        (lambda (a b)
                          (loop for x in a for y in b
                                unless (= x y) return (< x y)))
                        :key #'first)))
    (flet ((qualified (&rest qualifiers)
             (loop for (nil q function) in methods
                   when (equal q qualifiers) collect function)))
      (let ((before (qualified :before))
            (after (reverse (qualified :after)))
            (or (qualified 'or))        ; (the only other method combination)
            (primary (qualified)))
        (append (qualified :around)
                (cond (or
                       (list (lambda (args next)
                               (declare (ignore next))
                               (some (lambda (f) (funcall f args nil)) or))))
                      ((or before after)
                       (list (lambda (args next)
                               (declare (ignore next))
                               (dolist (f before) (funcall f args nil))
                               (multiple-value-prog1 (host-call-method primary args)
                                 (dolist (f after) (funcall f args nil))))))
                      (t primary)))))))

(defun host-gf (name)
  (or (find name *host-gfs* :key #'host-gf-name :test #'equal)
      (let ((gf (make-host-gf name)))
        (push gf *host-gfs*)
        (setf (fdefinition name)
              (lambda (&rest args)
                (let ((names (loop for arg in args repeat (host-gf-nreq gf)
                                   collect (host-class-name arg)))
                      (effective (host-gf-effective-methods gf)))
                  (host-call-method (or (gethash names effective)
                                        (setf (gethash names effective)
                                              (host-effective-method gf args)))
                                    args))))
        gf)))
(defun set-host-gf-lambda-list (gf lambda-list)
  (setf (host-gf-lambda-list gf) lambda-list
        (host-gf-nreq gf)
        (or (position-if (lambda (x) (member x cl:lambda-list-keywords)) lambda-list)
            (length lambda-list))))
(defun add-host-method (name qualifiers specializers lambda-list function &aux (gf (host-gf name)))
  ;; Without a DEFGENERIC, its first method's lambda list, as
  ;; ENSURE-GENERIC-FUNCTION would give (calls compiled earlier need it)
  (unless (host-gf-lambda-list gf)
    (set-host-gf-lambda-list
     gf (loop for x in lambda-list
              collect (if (consp x) (list (car x)) x)
              until (eq x '&key))))
  (clrhash (host-gf-effective-methods gf))
  (setf (host-gf-methods gf)
        (cons (list* qualifiers specializers function)
              (remove-if (lambda (method)
                           (and (equal (first method) qualifiers)
                                (equal (second method) specializers)))
                         (host-gf-methods gf)))))

(defmacro host-defgeneric (name lambda-list &rest options)
  `(progn
     (declaim (ftype function ,name))
     (set-host-gf-lambda-list (host-gf ',name) ',lambda-list)
     ,@(loop for (option . rest) in options
             when (eq option :method)
               collect `(host-defmethod ,name ,@rest))))
(defmacro host-defmethod (name &rest rest)
  (let* ((qualifiers (loop until (listp (car rest)) collect (pop rest)))
         (lambda-list (pop rest))
         (tail (member-if (lambda (x) (member x cl:lambda-list-keywords)) lambda-list))
         (required (ldiff lambda-list tail))
         (vars (mapcar (lambda (x) (if (consp x) (first x) x)) required))
         (specializers (mapcar (lambda (x) (if (consp x) (second x) t)) required)))
    `(progn
       (declaim (ftype function ,name))
       ;; The host braid needs no EQL-specialized method (defcombin.lisp's).
       ,@(unless (some #'consp specializers)
           `((add-host-method
              ',name ',qualifiers ',specializers ',(append vars tail)
              (lambda (args next)
                (declare (ignorable next))
                (flet ((sb-xc:call-next-method (&rest new) (host-call-method next (or new args)))
                       (sb-xc:next-method-p () (and next t)))
                  (declare (ignorable #'sb-xc:call-next-method #'sb-xc:next-method-p))
                  ;; (the generic function checks keywords)
                  (apply (lambda (,@vars ,@tail
                                  ,@(and (member '&key tail)
                                         (not (member '&allow-other-keys tail))
                                         '(&allow-other-keys)))
                           (declare (ignorable ,@vars))
                           ,@(multiple-value-bind (forms declarations)
                                 (sb-int:parse-body rest t)
                               `(,@declarations
                                 (block ,(if (consp name) (second name) name) ,@forms))))
                         args)))))))))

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

(defun sb-int:sys-tlab-append2 (a b) (append a b))

(defun sb-int:make-unprintable-object (string) (list :unprintable string))

(declaim (ftype function
                (setf sb-kernel:%instance-layout) sb-impl::%putf sb-c::%structure-is-a
                sb-kernel:%make-instance sb-kernel:allocate-condition sb-kernel:find-caller-frame
                sb-ext:make-weak-pointer sb-ext:weak-pointer-value sb-c::%odd-key-args-error
                sb-impl::instance-sxhash sb-kernel::layout-slot-mapper
                sb-vm:list-allocated-objects sb-sys:nlx-protect sb-int:read-evaluated-form
                sb-kernel::raw-slot-data-accessor-fun search-struct-slot-name-vector
                ;; dlisp2.lisp's
                emit-reader/writer-function emit-one-or-n-index-reader/writer-function
                emit-checking-or-caching-function emit-default-only-function)
         (special sb-impl::*ignored-package-locks*))

(defun sb-kernel:%pcl-instance-p (x)
  (declare (notinline sb-kernel::layout-for-pcl-obj-p))
  (let ((layout (and (or (host-instance-p x) (funcallable-instance-p x)) (layout-of x))))
    (and layout (sb-kernel::layout-for-pcl-obj-p layout))))
