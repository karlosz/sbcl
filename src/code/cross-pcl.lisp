;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMU CL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-PCL")

;;; A standard instance: its layout (one of PCL's, see
;;; src/code/early-classoid.lisp) and its slots.  Not a host structure, as
;;; a standard instance is no STRUCTURE-OBJECT.
(cl:defclass host-instance ()
  ((wrapper :initarg :wrapper :accessor host-instance-wrapper)
   (slots :initarg :slots :accessor host-instance-slots)))
(defun host-instance-p (x) (typep x 'host-instance))

;;; A funcallable object of the target (funcallable instance or funcallable
;;; structure) is a host closure that calls the FUNCTION of its record.
(defstruct (host-funcallable (:constructor nil))
  (function nil))

(defstruct (host-fin (:include host-funcallable)
                     (:constructor %make-host-fin (wrapper slots hash)))
  wrapper slots hash
  (host-function nil)) ; a generic function's, for the host's calls of it

;;; closure -> record
(defvar *host-funcallables* (make-hash-table :test 'eq))
;;; ... and the closures, last first.  What host PCL makes and genesis writes
;;; is in an order of host PCL's own: hosts differ in those of their hash
;;; tables and packages.
(defvar *host-funcallable-closures* nil)
(defun map-host-funcallables (function) ; of those so far, as it may make more
  (dolist (closure (reverse *host-funcallable-closures*))
    (funcall function closure (gethash closure *host-funcallables*))))
;;; A string to sort SYMBOL by.  (CL's symbols needn't be at home in CL.)
(defun host-symbol-sort-key (symbol)
  (concatenate 'string (symbol-name symbol) " "
               (cond ((eq symbol (find-symbol (symbol-name symbol) "COMMON-LISP"))
                      "COMMON-LISP")
                     ((cl:symbol-package symbol)
                      (cl:package-name (cl:symbol-package symbol)))
                     (t ""))))
(defun host-funcallable-record (x) (and (functionp x) (gethash x *host-funcallables*)))
(defun host-fin-record (x)
  (let ((record (host-funcallable-record x))) (and (host-fin-p record) record)))

;;; The cross-compiler's declarations in PCL's DEFMETHODs (boot.lisp), which
;;; the host evaluates
(cl:proclaim '(declaration sb-c::source-form sb-c::current-defmethod))

;;; A function that genesis can write: host PCL's own closure over a record
;;; that says what the target's is.  Nothing is found out from the host's
;;; functions: it need not know their names, and may give one function for
;;; several lambda expressions.  Closures of two records are two functions,
;;; as what each calls can be set.
(defstruct (host-function (:constructor %make-host-function (function name values)))
  function                              ; the host's, which the closure calls
  ;; of the target's function: (TEMPLATE ...), (FAST-METHOD ...) or a global
  ;; function's name
  name
  values                                ; alist of a template's variables
  (fun-name nil))                       ; the target closure's (SET-FUN-NAME)
(defvar *host-functions* (make-hash-table :test 'eq)) ; closure -> record
(defun host-function-record (x) (and (functionp x) (values (gethash x *host-functions*))))
(defun make-host-function (name values function)
  (let* ((record (%make-host-function function name values))
         (closure (lambda (&rest args) (apply (host-function-function record) args))))
    (setf (gethash closure *host-functions*) record)
    closure))
;;; The global function NAME
(defvar *host-global-functions* (make-hash-table :test 'equal)) ; name -> closure
(defun host-global-function (name)
  (or (gethash name *host-global-functions*)
      (setf (gethash name *host-global-functions*)
            (make-host-function name nil (lambda (&rest args)
                                           (apply (fdefinition name) args))))))

;;; SB-XC:COMPILE: called with what PCL compiles, it names the target's
;;; function of it (TEMPLATE-LAMBDA), (TEMPLATE :COLD-COMPILE n), and, if
;;; FORM is a generator (LAMBDA parameters ... #'(LAMBDA ...)), its closures'
;;; function, (TEMPLATE :COLD-COMPILE n :CLOSURE), which genesis
;;; cross-compiles into the cold core (COLD-COMPILE): those are what the
;;; dump refers to.  Also return the closures' parameters, and the name that
;;; a NAMED-LAMBDA gives them.
;;; FORM with its numbered gensyms (SB-XC:GENSYM's) numbered again from 1,
;;; rather than by how many the host has made so far
(defun renumber-gensyms (form)
  (let ((new nil) (n 0))
    (labels ((walk (x)
               (cond ((consp x) (cons (walk (car x)) (walk (cdr x))))
                     ((and (symbolp x) (not (cl:symbol-package x))
                           (digit-char-p (char (symbol-name x) (1- (length (symbol-name x))))))
                      (or (cdr (assoc x new))
                          (let ((symbol (make-symbol
                                         (format nil "~A~D"
                                                 (string-right-trim "0123456789" (symbol-name x))
                                                 (incf n)))))
                            (push (cons x symbol) new)
                            symbol)))
                     (t x))))
      (walk form))))
(defvar *host-pcl-cold-compiles* nil) ; (name . lambda), last first
(defun host-pcl-cold-compile (form)
  (setq form (renumber-gensyms form))
  (let* ((name `(template :cold-compile ,(1+ (length *host-pcl-cold-compiles*))))
         (parameters nil)
         (closure-name nil)
         (closure-fun-name nil))
    (when (eq (car form) 'sb-int:named-lambda)      ; its name is NAME
      (setq form `(lambda ,@(cddr form))))
    (assert (eq (car form) 'lambda))
    (setq parameters (second form))
    (let* ((body (cddr form))
           (inner (car (last body)))
           ;; the closure it makes: (FUNCTION (LAMBDA ...)), or (LAMBDA ...) or
           ;; (NAMED-LAMBDA ...) (fngen.lisp's)
           (lambda (if (typep inner '(cons (eql function) (cons cons null))) (second inner) inner)))
      (when (typep lambda '(cons (member lambda sb-int:named-lambda)))
        (setq closure-name (append name '(:closure)))
        (when (eq (car lambda) 'sb-int:named-lambda)
          (setq closure-fun-name (second lambda)))
        (setq form `(lambda ,(second form)
                      ,@(butlast body)
                      (function (sb-int:named-lambda ,closure-name
                                  ,@(if (eq (car lambda) 'lambda)
                                        (cdr lambda)
                                        (cddr lambda))))))))
    (push (cons name form) *host-pcl-cold-compiles*)
    (values name closure-name parameters closure-fun-name)))
;;; FORM's initfunction or default-initarg function, FUNCTION being the host's
(defun host-initfunction (form function)
  (make-host-function (values (host-pcl-cold-compile `(lambda () ,form))) nil function))

;;; host instances of target structures: the cross-compiler's own (layouts,
;;; classoids, ...) and PCL's (caches, ...)
(defun host-target-structure-p (x)
  (and (typep x 'structure-object)
       (not (host-instance-p x))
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
    (simple-string 'simple-character-string)
    (hash-table 'hash-table)
    (simple-bit-vector 'simple-bit-vector)
    (vector 'vector)
    (function 'function)))

(defun sb-kernel:layout-of (x)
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
         (or (host-funcallable-record x) (error "host PCL: not funcallable: ~S" x)))
        function))
;;; The slot vector of a funcallable proxy, as low.lisp's FSC-INSTANCE-SLOTS
;;; reads it (a standard instance's: %INSTANCE-REF in defstruct.lisp)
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
  (declare (ignore structurep this-id))
  (setf (sb-kernel:layout-inherits layout) inherits))
(defun sb-kernel:%raw-instance-set/signed-word (layout index value) ; the bitmap
  (declare (ignore index))
  (setf (sb-kernel::layout-%bitmap layout) value))

;;; PCL's code walker works on the cross-compiler's lexical environments, and
;;; host code has host environments.  Method bodies on the host need only be
;;; correct, not optimized: the target gets its own, cross-compiled method
;;; functions.  So the host walks a method body as a tree: it rewrites
;;; CALL-NEXT-METHOD and notices SETQs, without expanding macros, and tells
;;; nothing about declarations, which keeps slot access unoptimized.  fngen.lisp
;;; walks the same way, over generated code, which has no macros of its own.
(defun host-walk-form (form env walk-function)
  (labels ((walk (form)
             (cond ((atom form) form)
                   ((eq (car form) 'quote) form)
                   ((and (eq (car form) 'setq) (consp (cdr form)))
                    (loop for (var value) on (cdr form) by #'cddr
                          do (funcall walk-function var :set env))
                    (cons 'setq (walk-list (cdr form))))
                   ;; slot access stays unoptimized
                   ((member (car form) '(sb-xc:slot-value set-slot-value
                                         sb-xc:slot-boundp sb-xc:slot-makunbound))
                    (cons (car form) (walk-list (cdr form))))
                   (t
                    ;; a true second value means "don't walk the result"
                    (multiple-value-bind (new done) (funcall walk-function form :eval env)
                      (if (and (consp new) (not done))
                          ;; a LET binding, ((LAMBDA ...) ...): a form too
                          (cons (if (consp (car new)) (walk (car new)) (car new))
                                (walk-list (cdr new)))
                          new)))))
           (walk-list (list)
             (if (consp list)
                 (cons (walk (car list)) (walk-list (cdr list)))
                 list)))
    (walk form)))

;;;; Target functions that PCL's code calls, which the host lacks

;;; Target instances, not the host's own structures (its lexical
;;; environments, ...), which the cross-compiler's %INSTANCEP counts too
(defun host-%instancep (x) (or (host-instance-p x) (host-target-structure-p x)))

;;; Locks: the host is single-threaded here.  (More in cross-misc.lisp,
;;; for the cross-compiler's copy of PCL's files too.)
(defvar sb-kernel::**world-lock** nil)
(defun sb-thread:holding-mutex-p (mutex) (declare (ignore mutex)) t)

(defun sb-int:hash-table-lock (table) (declare (ignore table)) nil)

(defun sb-int:sys-tlab-append (a b) (append a b))
(defun sb-int:sys-tlab-adjoin-eq (item list) (adjoin item list :test #'eq))

;;; Weak pointers only the target can make: genesis writes none.
(defstruct (host-weak-pointer (:constructor %make-host-weak-pointer (value)))
  value)
(defun sb-ext:make-weak-pointer (value) (%make-host-weak-pointer value))
(defun sb-ext:weak-pointer-value (wp)
  (let ((value (host-weak-pointer-value wp))) (values value (and value t))))

;;; for restarts' :INTERACTIVE (std-class.lisp), which the cross-compiler lacks
(defun sb-int:read-evaluated-form (&optional (prompt-control nil promptp) &rest prompt-args)
  (apply #'format *query-io* (if promptp prompt-control "~&Type a form to be evaluated: ")
         prompt-args)
  (finish-output *query-io*)
  (list (eval (read *query-io*))))

;;; The target's unprintable markers, as PCL proper makes them (slots.lisp's
;;; LOAD-TIME-VALUE) when the host loads it
(defun sb-int:make-unprintable-object (string) (list :unprintable string))

;;; The types of PCL's classes, to the host: host PCL's objects only, as
;;; the cross-compiler's classoids of their classes say
(defun host-pcl-instance-p (x) (or (host-instance-p x) (and (host-fin-record x) t)))
(defun host-pcl-typep (x name)
  (and (host-pcl-instance-p x)
       (let ((classoid (sb-kernel:layout-classoid (sb-kernel:layout-of x)))
             (super (sb-kernel:find-classoid name nil)))
         (and super
              (or (eq classoid super) (sb-kernel::get-subclassoid classoid super))
              t))))
(defun define-host-pcl-class-type (name)
  (let ((predicate (intern (format nil "HOST-PCL-TYPEP/~A:~A"
                                   (cl:package-name (cl:symbol-package name)) (symbol-name name))
                           "SB-PCL")))
    (setf (fdefinition predicate) (lambda (x) (host-pcl-typep x name)))
    (eval `(deftype ,name () '(satisfies ,predicate)))
    name))
(mapc #'define-host-pcl-class-type
      '(sb-xc:standard-object sb-xc:generic-function sb-xc:standard-generic-function
        sb-xc:method sb-xc:standard-method sb-xc:method-combination sb-xc:class
        sb-xc:built-in-class sb-xc:standard-class sb-xc:structure-class))
