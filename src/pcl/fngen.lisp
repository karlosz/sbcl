;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is derived from software originally released by Xerox
;;;; Corporation. Copyright and release statements follow. Later modifications
;;;; to the software are in the public domain and are provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for more
;;;; information.

;;;; copyright information from original PCL sources:
;;;;
;;;; Copyright (c) 1985, 1986, 1987, 1988, 1989, 1990 Xerox Corporation.
;;;; All rights reserved.
;;;;
;;;; Use and copying of this software and preparation of derivative works based
;;;; upon this software are permitted. Any distribution of this software or
;;;; derivative works must comply with all applicable United States export
;;;; control laws.
;;;;
;;;; This software is made available AS IS, and Xerox Corporation makes no
;;;; warranty about the software, its performance or its conformity to any
;;;; specification.

(in-package "SB-PCL")

(defun pcl-compile (expr safety)
  (unless *compiler-present-p*
    (return-from pcl-compile
      (sb-vm:without-arena "pcl-compile"
        (form-value expr))))
  (labels ((strictly-heap-p (x)
             (or (atom x)
                 (and (heap-allocated-p x) (strictly-heap-p (cdr x)))))
           (maybe-copy-expr ()
             ;; The lambda list goes into a code component as-is.
             ;; To avoid creating a heap->arena pointer we might have to copy it.
             #-system-tlabs expr
             #+system-tlabs
             (destructuring-bind (args . body) (cdr expr)
               (if (strictly-heap-p args)
                   expr
                   `(lambda ,(copy-list args) . ,body)))))
    (sb-vm:without-arena "pcl-compile"
     (let* ((base-policy sb-c::*policy*)
            (pcl-policy
             (sb-c::process-optimize-decl
              '(optimize (sb-c:store-source-form 0) (sb-c::store-xref-data 0))
              base-policy))
            (lexenv
             (sb-c::make-almost-null-lexenv
              (ecase safety
                ;; Stepping invokes the printer on forms, which might
                ;; invoke print-object, which might require dispatch
                ;; function recompilation.
                (:safe (if (sb-c:policy pcl-policy (= sb-c:insert-step-conditions 0))
                           pcl-policy
                           (sb-c::process-optimize-decl '(optimize (sb-c:insert-step-conditions 0))
                                                        pcl-policy)))
                (:unsafe (sb-c::process-optimize-decl
                          '(optimize (space 1) (compilation-speed 1)
                            (speed 3) (safety 0) (sb-ext:inhibit-warnings 3) (debug 0))
                          pcl-policy)))
              ;; I suspect that INHIBIT-WARNINGS precludes them from happening
              (list (cons (sb-kernel:find-classoid 'style-warning) 'muffle-warning)
                    (cons (sb-kernel:find-classoid 'compiler-note) 'muffle-warning))
              nil nil nil
              '((:declare sb-c::tlab :system)))))
       (sb-c:compile-in-lexenv (maybe-copy-expr) lexenv nil nil nil nil nil)))))

;;; Return TREE, or a copy if part of it is in an arena.
(defun ensure-heap-tree (tree)
  (labels ((heap-p (tree)
             (or (atom tree)
                 (and (heap-allocated-p tree)
                      (heap-p (car tree))
                      (heap-p (cdr tree))))))
    (if (or (eql (sb-vm:thread-current-arena) 0)
            (heap-p tree))
        tree
        (sb-vm:without-arena "ensure-heap-tree"
          (copy-tree tree)))))

;;; FUNCTION-MAKER is the main user interface to this code. It is like
;;; COMPILE, only more efficient. It achieves this efficiency by
;;; reducing the number of times that the compiler needs to be called.
;;; Lambda forms that differ only by constants can use the same piece of
;;; compiled code. (For example, dispatch dfuns and combined method functions
;;; can often be shared, if they differ only by referring to different methods.)
;;; Functions start as closures and are compiled when they have been called
;;; often.
;;;
;;; There are three internal functions which operate on the lambda argument
;;; to FUNCTION-MAKER:
;;;   COMPUTE-TEST converts the lambda into a key to be used for lookup,
;;;   COMPUTE-CODE is used to generate the actual lambda to be compiled, and
;;;   COMPUTE-CONSTANTS is used to generate the argument list that is
;;;             to be passed to the compiled function.

;;; Closures of the same shape are called this often in all before the shape is
;;; compiled. While PCL is built, it is compiled at once, for
;;; PRECOMPILE-FUNCTION-GENERATORS to find it.
(declaim (fixnum *calls-before-compiling*))
(define-load-time-global *calls-before-compiling* 0)

(defstruct (fgen (:constructor make-fgen ()) (:copier nil))
  ;; NIL if it is not compiled yet
  generator
  generator-lambda
  (calls-left (list *calls-before-compiling*)))
(declaim (freeze-type fgen))

;;; *FGENS* stores all the function generators we have so far. The keys are
;;; tests from COMPUTE-TEST, and (<generator> <metatypes> <applyp>) for dfuns.
;;; Don't ever touch this table by hand, use FIND-FGEN and ENSURE-FGEN.
;;; We use explicit locking for properly scoped R/M/W operation without
;;; recursion on the mutex. So the table is not specified as :SYNCHRONIZED.
(define-load-time-global *fgens* (make-hash-table :test #'equal))

(defun find-fgen (test)
  (let ((table *fgens*))
    (with-system-mutex ((hash-table-lock table))
      (or (gethash test table)
          (let ((test (ensure-heap-tree test)))
            (sb-vm:without-arena "find-fgen"
              (setf (gethash test table) (make-fgen))))))))

(defun ensure-fgen (test generator)
  (let ((fgen (find-fgen test)))
    (setf (fgen-generator fgen) generator
          ;; It is in a fasl already.
          (fgen-generator-lambda fgen) nil)))

(defun fgen-hot-p (fgen)
  (or (fgen-generator fgen)
      (<= (the fixnum (car (fgen-calls-left fgen))) 0)))

;;; Return the generator of FGEN. If there is none yet, compile the lambda
;;; expression that MAKE-LAMBDA returns, but return NIL if that means waiting for
;;; another thread.
(defun compile-fgen (fgen make-lambda)
  (declare (function make-lambda))
  (or (fgen-generator fgen)
      (when *compiler-present-p*
        (sb-thread:with-recursive-lock (sb-kernel::**world-lock** :wait-p nil)
          (or (fgen-generator fgen)
              (let ((lambda (funcall make-lambda)))
                (setf (fgen-generator-lambda fgen) lambda
                      (fgen-generator fgen) (pcl-compile lambda :safe))))))))

;;; Return a function that calls FUNCTION. When the functions with the same
;;; CALLS-LEFT, a list of a number, have been called often, it calls REPLACE with
;;; itself. If that returns a function, it calls that one from then on.
(defun function-until-hot (function calls-left replace)
  (declare (optimize (sb-c::store-closure-debug-pointer 3))
           (function function) (cons calls-left)
           (type (or null function) replace))
  (if *compiler-present-p*
      (labels ((self (&rest args)
                 (declare #.*optimize-speed*)
                 (let ((replacer replace)) ; another thread can set it to NIL
                   (when replacer
                     (if (plusp (the fixnum (car calls-left)))
                         (decf (the fixnum (car calls-left)))
                         (let ((new (progn
                                      ;; The compiler may call functions of the
                                      ;; same shape.
                                      (setf (car calls-left)
                                            *calls-before-compiling*)
                                      (sb-vm:without-arena "function-until-hot"
                                        (funcall replacer #'self)))))
                           (when new
                             (sb-thread:barrier (:write))
                             (setf (car calls-left) 0
                                   function new
                                   replace nil))))))
                 (apply function args)))
        #'self)
      function))

;;; Return a function that makes functions for LAMBDA, a lambda expression. It
;;; takes a function that converts a constant, and one that replaces a closure with
;;; the compiled function. MAKE-GENERAL returns a generator of such closures and
;;; its constants.
(defun function-maker (name lambda make-general
                       test-converter code-converter constant-converter)
  (declare (function make-general))
  (let ((lambda (ensure-heap-tree lambda))
        (fgen (find-fgen (compute-test lambda test-converter)))
        (compiled nil)
        (general nil))
    (labels ((maker (generator constants)
               (declare (function generator))
               (lambda (convert &optional replace)
                 (declare (function convert) (ignore replace))
                 (sb-vm:without-arena "function-maker"
                   (set-fun-name (apply generator (mapcar convert constants))
                                 name))))
             (publish (maker)
               (sb-thread:barrier (:write))
               maker)
             (compiled ()
               (or compiled
                   (let ((generator (compile-fgen fgen #'generator-lambda)))
                     (when generator
                       (setq compiled
                             (publish (maker generator
                                             (compute-constants
                                              lambda constant-converter))))))))
             (general ()
               (or general
                   (setq general
                         (publish (multiple-value-call #'maker
                                    (funcall make-general))))))
             (generator-lambda ()
               (multiple-value-bind (code gensyms)
                   (let ((*rebound-effective-method-gensyms*
                           *global-effective-method-gensyms*))
                     (compute-code lambda code-converter))
                 `(lambda ,gensyms
                    (declare (optimize (sb-c:store-source-form 0)
                                       (sb-c::store-xref-data 0)))
                    (function ,code)))))
      (sb-vm:without-arena "function-maker"
        (or (when (fgen-hot-p fgen)
              (compiled))
            (lambda (convert replace)
              (declare (function replace))
              (sb-vm:without-arena "function-maker"
                (let ((compiled (when (fgen-hot-p fgen)
                                  (compiled))))
                  (if compiled
                      (funcall (the function compiled) convert)
                      (function-until-hot
                       (funcall (the function (general)) convert)
                       (fgen-calls-left fgen)
                       (lambda (old)
                         (let ((compiled (compiled)))
                           (when compiled
                             (let ((new (funcall (the function compiled)
                                                 convert)))
                               (funcall replace old new)
                               new))))))))))))))

(defun default-constantp (form)
  (and (constantp form)
       (not (typep (constant-form-value form) '(or symbol fixnum cons layout
                                                sb-c::restart-location)))))

(defun default-test-converter (form)
  (if (default-constantp form)
      '.constant.
      form))

(defun default-code-converter  (form)
  (if (default-constantp form)
      (let ((gensym (gensym))) (values gensym (list gensym)))
      form))

(defun default-constant-converter (form)
  (if (default-constantp form)
      (list (constant-form-value form))
      nil))

(defun compute-test (lambda test-converter)
  (let ((*walk-form-expand-macros-p* t))
    (walk-form lambda
               nil
               (lambda (f c e)
                 (declare (ignore e))
                 (if (neq c :eval)
                     f
                     (let ((converted (funcall test-converter f)))
                       (values converted (neq converted f))))))))

(defun compute-code (lambda code-converter)
  (let ((*walk-form-expand-macros-p* t)
        (gensyms ()))
    (values (walk-form lambda
                       nil
                       (lambda (f c e)
                         (declare (ignore e))
                         (if (neq c :eval)
                             f
                             (multiple-value-bind (converted gens)
                                 (funcall code-converter f)
                               (when gens
                                 (setq gensyms (append gensyms gens)))
                               (values converted (neq converted f))))))
            gensyms)))

(defun compute-constants (lambda constant-converter)
  (let ((*walk-form-expand-macros-p* t)) ; doesn't matter here.
   (collect ((res))
    (walk-form lambda
               nil
               (lambda (f c e)
                 (declare (ignore e))
                 (if (neq c :eval)
                     f
                     (let ((consts (funcall constant-converter f)))
                       (if consts
                           (dolist (x consts (values f t)) (res x))
                           f)))))
    (res))))

;;; A list of the values of FUNCTIONS, which are FUNCTION forms. The code of
;;; the enclosing toplevel form is not kept with them.
(defmacro functions-in-one-component (&rest functions)
  (let ((groups (loop while functions
                      collect (loop repeat 4
                                    while functions
                                    collect (pop functions)))))
    `(load-time-value
      (flet ((functions (&aux list)
               ;; All functions in a component have a stack frame of the same
               ;; size, so don't pass all of them to LIST, which would need a
               ;; large one.
               ,@(loop for group in (reverse groups)
                       collect `(setq list (list* ,@group list)))
               list))
        (declare (notinline functions))
        (functions)))))

(defmacro precompile-function-generators ()
  (let ((conses (make-hash-table :test #'equal))
        groups)
    (labels ((share (x) ; The tests have most of their conses in common.
               (if (atom x)
                   x
                   (let ((cons (cons (share (car x)) (share (cdr x)))))
                     (ensure-gethash cons conses cons)))))
      ;; In single threaded code, only at system build time, and not used after.
      (maphash (lambda (test fgen)
                 (when (fgen-generator-lambda fgen)
                   ;; Functions with the same arguments need stack frames of
                   ;; about the same size.
                   (let* ((lambda (fgen-generator-lambda fgen))
                          (lambda-list (second (second (car (last lambda)))))
                          (group (assoc lambda-list groups :test #'equal)))
                     (unless group
                       (setq group (list lambda-list () ()))
                       (push group groups))
                     (push (share test) (second group))
                     (push `(function ,lambda) (third group)))))
               *fgens*))
    `(progn
       ,@(loop for (nil tests functions) in groups
               collect
               `(loop for test in ',tests
                      for generator in (functions-in-one-component ,@functions)
                      do (ensure-fgen test generator))))))

(defstruct (codegen-parms (:conc-name nil)
                          (:constructor make-codegen-parms ())
                          (:predicate nil))
  (compute-std-cpl-class->entry-table-size 60 :type fixnum)
  ;;
  (non-system-typep-cost   100 :type fixnum)
  (structure-typep-cost     15 :type fixnum)
  (system-typep-cost         5 :type fixnum)
  ;;
  (cache-lookup-cost        30 :type fixnum)
  (wrapper-of-cost          15 :type fixnum)
  (secondary-dfun-call-cost 30 :type fixnum)
  ;;
  (eq-case-table-limit      15 :type fixnum)
  (case-table-limit         10 :type fixnum))
(define-load-time-global *codegen-parms* (make-codegen-parms))
(declaim (codegen-parms *codegen-parms*))
