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

#-sb-xc-host
(defun pcl-compile (expr safety)
  (labels ((strictly-heap-p (x)
             (or (atom x)
                 (and (heap-allocated-p x) (strictly-heap-p (cdr x)))))
           (maybe-copy-expr ()
             ;; The lambda list goes into a code component as-is.
             ;; To avoid creating a heap->arena pointer we might have to copy it.
             #-system-tlabs expr
             #+system-tlabs
             (multiple-value-bind (name rest)
                 (ecase (car expr)
                   (named-lambda (values (cadr expr) (cddr expr)))
                   (lambda (values nil (cdr expr))))
               (destructuring-bind (args . body) rest
                   (if (strictly-heap-p args)
                       expr
                       (let ((args-copy (copy-list args)))
                         (if name
                             `(named-lambda ,name ,args-copy . ,body)
                             `(lambda ,args-copy . ,body))))))))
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
;;; A stand-in for the target's function, which the cross-compiler compiles
;;; later (BRIDGE-COLD-COMPILE).  The host never calls it.
#+sb-xc-host
(defun pcl-compile (expr safety)
  (declare (ignore safety))
  (multiple-value-bind (name closure-name closure-fun-name)
      (bridge-cold-compile expr)
    (flet ((target-only (&rest args)
             (declare (ignore args))
             (error "bridge PCL: ~S is the target's only" name)))
      (if closure-name
          ;; stand-ins for the target's closures over the same values
          (make-host-function
           name nil
           (lambda (&rest arguments)
             (set-fun-name (make-host-function closure-name
                                               (coerce arguments 'simple-vector)
                                               #'target-only)
                           closure-fun-name)))
          (set-fun-name (make-host-function name nil #'target-only)
                        (and (typep expr '(cons (eql sb-int:named-lambda) (cons t list)))
                             (second expr)))))))

;;; GET-FUN is the main user interface to this code. It is like
;;; COMPILE, only more efficient. It achieves this efficiency by
;;; reducing the number of times that the compiler needs to be called.
;;; Calls to GET-FUN in which the lambda forms differ only by
;;; constants can use the same piece of compiled code. (For example,
;;; dispatch dfuns and combined method functions can often be shared,
;;; if they differ only by referring to different methods.)
;;;
;;; If GET-FUN is called with a lambda expression only, it will return
;;; a corresponding function. The optional constant-converter argument
;;; can be a function which will be called to convert each constant appearing
;;; in the lambda to whatever value should appear in the function.
;;;
;;; There are three internal functions which operate on the lambda argument
;;; to GET-FUN:
;;;   COMPUTE-TEST converts the lambda into a key to be used for lookup,
;;;   COMPUTE-CODE is used by GET-NEW-FUN-GENERATOR-INTERNAL to
;;;             generate the actual lambda to be compiled, and
;;;   COMPUTE-CONSTANTS is used to generate the argument list that is
;;;             to be passed to the compiled function.
;;;
(defun get-fun (lambda &optional
                 (test-converter #'default-test-converter)
                 (code-converter #'default-code-converter)
                 (constant-converter #'default-constant-converter))
  (values (the function
            (get-fun-generator lambda test-converter code-converter))
          (compute-constants lambda constant-converter)))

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

;;; *FGENS* stores all the function generators we have so far, by their
;;; tests. Don't ever touch this table by hand, use GET-FUN-GENERATOR.
;;; We use explicit locking for properly scoped R/M/W operation without
;;; recursion on the mutex. So the table is not specified as :SYNCHRONIZED.
(define-cold-init-global *fgens* (make-hash-table :test #'equal))

(defun get-fun-generator (lambda test-converter code-converter)
  (let* ((test (compute-test lambda test-converter))
         (table *fgens*))
    (or (with-system-mutex ((hash-table-lock table))
          (gethash test table))
        (get-new-fun-generator lambda test code-converter))))

(defun get-new-fun-generator (lambda test code-converter)
  (multiple-value-bind (code gensyms) (compute-code lambda code-converter)
    (let ((generator (pcl-compile `(lambda ,gensyms
                                     (declare (optimize (sb-c:store-source-form 0)
                                                        (sb-c::store-xref-data 0)))
                                     (function ,code))
                                  :safe))
          (table *fgens*))
      (with-system-mutex ((hash-table-lock table))
        (setf (gethash (if (eql (sb-vm:thread-current-arena) 0)
                           test
                           (sb-vm:without-arena (copy-tree test)))
                       table)
              generator)))))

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

(defstruct (codegen-parms (:conc-name nil)
                          (:constructor make-codegen-parms ())
                          (:predicate nil))
  ;; If this is NIL, then the whole mechanism for caching dfun constructors is
  ;; turned off. The only time that makes sense is when debugging LAP code.
  (enable-dfun-constructor-caching t)
  (raise-metatypes-to-class-p t)
  ;; Should PCL call compile at runtime to optimize cache functions?
  (optimize-cache-functions-p t)
  ;;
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
