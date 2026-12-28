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

(defun emit-reader/writer-function (reader/writer 1-or-2-class class-slot-p)
  (macrolet ((select ()
               `(ecase reader/writer
                  ,@(loop for type in '(:reader :writer :boundp :makunbound)
                          collect
                       `(,type
                         (ecase 1-or-2-class
                           (1 (if class-slot-p
                                  (emit-reader/writer-macro ,type 1 t)
                                  (emit-reader/writer-macro ,type 1 nil)))
                           (2 (if class-slot-p
                                  (emit-reader/writer-macro ,type 2 t)
                                  (emit-reader/writer-macro ,type 2 nil)))))))))
    (select)))

(defun emit-one-or-n-index-reader/writer-function
    (reader/writer cached-index-p class-slot-p)
  (macrolet ((select ()
               `(ecase reader/writer
                  ,@(loop for type in '(:reader :writer :boundp :makunbound)
                          collect
                       `(,type
                         (cond (cached-index-p ; never for class slots
                                (emit-one-or-n-index-reader/writer-macro
                                 ,type t nil))
                               (class-slot-p
                                (emit-one-or-n-index-reader/writer-macro
                                 ,type nil t))
                               (t
                                (emit-one-or-n-index-reader/writer-macro
                                 ,type nil nil))))))))
    (select)))

;;;; The rest of this file is for shapes that are not compiled yet.

;;; Return a function like #'(LAMBDA (&REST ARGS) FORM), but which checks the
;;; number of arguments.
(defmacro general-dfun ((args nreq applyp name) form)
  `(lambda (&rest ,args)
     (declare #.*optimize-speed*)
     (if (let ((count (length ,args)))
           (if ,applyp (>= count ,nreq) (= count ,nreq)))
         ,form
         (wrong-argument-count ,name ,args))))

;;; Let a function with NAME check the number of ARGS, for the error, its
;;; restarts and the backtrace to be those of a compiled function.
(defun wrong-argument-count (name args)
  (declare (optimize (sb-c::store-closure-debug-pointer 3)))
  (apply (the function
              (set-fun-name (if args
                                (lambda () name)
                                (lambda (arg) (declare (ignore arg)) name))
                            name))
         args))

(defun emit-checking-or-caching-function
    (cached-emf-p return-value-p metatypes applyp name)
  (let ((nreq (length metatypes)))
    (declare (index nreq))
    (macrolet ((dfun (hit-form)
                 `(general-dfun (args nreq applyp name)
                    (with-dfun-wrappers (args metatypes)
                      (dfun-wrappers invalid-wrapper-p)
                      (apply miss-fn args)
                      (multiple-value-bind (hit-p value)
                          (unless invalid-wrapper-p
                            (probe-cache cache dfun-wrappers))
                        (declare (ignorable value))
                        (if hit-p
                            ,hit-form
                            (apply miss-fn args)))))))
      (if cached-emf-p
          (lambda (cache miss-fn)
            (declare (type function miss-fn))
            (if return-value-p
                (dfun value)
                (dfun (invoke-emf value args))))
          (lambda (cache emf miss-fn)
            (declare (type function miss-fn))
            (if return-value-p
                (dfun t)
                (dfun (invoke-emf emf args))))))))

(defun emit-default-only-function (metatypes applyp name)
  (let ((nreq (length metatypes)))
    (declare (index nreq))
    (lambda (emf)
      (general-dfun (args nreq applyp name)
        (invoke-emf emf args)))))

;;; Return a function that does what the one from (<generator> <metatypes>
;;; <applyp>) does, for a generic function with NAME.
(defun general-dfun-constructor (generator metatypes applyp name)
  (ecase generator
    (emit-default-only
     (emit-default-only-function metatypes applyp `(default-only ,name)))
    (emit-checking
     (emit-checking-or-caching-function nil nil metatypes applyp
                                        `(gf-dispatch ,name)))
    (emit-caching
     (emit-checking-or-caching-function t nil metatypes applyp
                                        `(gf-dispatch ,name)))
    (emit-constant-value
     (emit-checking-or-caching-function t t metatypes applyp
                                        `(gf-dispatch ,name)))))
