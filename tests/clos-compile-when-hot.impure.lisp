;;;; dispatch functions and effective methods are compiled when they have been
;;;; called often

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; While most of SBCL is derived from the CMU CL system, the test
;;;; files (like this one) were written from scratch after the fork
;;;; from CMU CL.
;;;;
;;;; This software is in the public domain and is provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for
;;;; more information.

#+interpreter (invoke-restart 'run-tests::skip-file)

(defvar *compiled* 0)
(defvar *while-compiling* nil)
(sb-int:encapsulate 'sb-c::%compile-in-lexenv 'count
                    (lambda (compile form &rest args)
                      ;; not forms in LOAD-TIME-VALUE
                      (when (typep form '(cons (eql lambda)))
                        (incf *compiled*)
                        (when *while-compiling*
                          (funcall *while-compiling*)))
                      (apply compile form args)))

(defconstant +calls+ sb-pcl::*calls-before-compiling*)

(defmacro compiles (&body body)
  `(let ((before *compiled*))
     ,@body
     (- *compiled* before)))

(defclass a () ())
(defclass b (a) ())
(defclass c (b) ())
(defvar *a* (make-instance 'a))
(defvar *b* (make-instance 'b))
(defvar *c* (make-instance 'c))

(defmacro check-calls (times &rest forms+results)
  `(dotimes (i ,times)
     ,@(loop for (form result) on forms+results by #'cddr
             collect `(assert (equal ,form ,result)))))

;;; The shapes of generic functions in this file occur nowhere else.
(defmacro define-checking (name)
  `(progn
     (defmethod ,name ((p a) (q a) (r a) (s a) u v w x) (list u v w x))
     (defun ,(sb-int:symbolicate "CALL-" name) (n)
       (check-calls n
         (,name *a* *a* *a* *a* 1 2 3 4) '(1 2 3 4)
         (,name *b* *c* *a* *b* 1 2 3 4) '(1 2 3 4)))))
(define-checking checking-1)
(define-checking checking-2)

(with-test (:name :checking)
  (assert (= 0 (compiles (call-checking-1 5))))
  ;; Both functions count.
  (assert (= 0 (compiles (call-checking-2 5))))
  (assert (= 1 (compiles (call-checking-1 +calls+))))
  (assert (= 0 (compiles (call-checking-1 5) (call-checking-2 +calls+)))))

(defmacro define-caching (name)
  `(progn
     (defmethod ,name ((p a) (q a) (r a) u v (s a)) (list :a u v))
     (defmethod ,name ((p b) (q a) (r a) u v (s a)) (list :b u v))
     (defmethod ,name ((p c) (q a) (r a) u v (s b)) (list :c u v))
     (defun ,(sb-int:symbolicate "CALL-" name) (n)
       (check-calls n
         (,name *a* *a* *a* 1 2 *a*) '(:a 1 2)
         (,name *b* *a* *a* 1 2 *a*) '(:b 1 2)
         (,name *c* *a* *a* 1 2 *a*) '(:b 1 2)
         (,name *c* *a* *a* 1 2 *b*) '(:c 1 2)))))
(define-caching caching-1)
(define-caching caching-2)

(with-test (:name :caching)
  (assert (= 0 (compiles (call-caching-1 3) (call-caching-2 3))))
  (assert (= 1 (compiles (call-caching-1 +calls+))))
  (assert (= 0 (compiles (call-caching-2 +calls+)))))

;;; The compiled function takes the place of the closure, so that later calls
;;; don't go through it.
(with-test (:name (:caching :replaced))
  (dolist (name '(caching-1 caching-2))
    (let ((dfun (sb-pcl::gf-dfun-state (fdefinition name))))
      (assert (not (search "SELF" (princ-to-string
                                   (sb-kernel:%fun-name (car dfun)))))))))

(defmethod constants ((p a) (q a) (r a) (s a) (u a)) t)
(defmethod constants ((p b) (q a) (r a) (s a) (u a)) nil)
(with-test (:name :constants)
  (flet ((test (n)
           (check-calls n
             (constants *a* *a* *a* *a* *a*) t
             (constants *b* *a* *a* *a* *a*) nil)))
    (assert (= 0 (compiles (test 3))))
    (assert (= 1 (compiles (test +calls+))))
    (assert (= 0 (compiles (test +calls+))))))

(defmethod dispatching (p) (list p))
(defmethod dispatching ((p (eql :x))) (list :eql (call-next-method)))
(defmethod dispatching ((p (eql 8))) (list 8 (call-next-method)))
(defmethod dispatching ((p symbol)) (list 'symbol (call-next-method)))
(defmethod dispatching ((p integer)) (list 'integer (call-next-method)))
(defmethod dispatching ((p character)) (list 'character (call-next-method)))
(with-test (:name :dispatching)
  (flet ((test (n)
           (check-calls n
             (dispatching :x) '(:eql (symbol (:x)))
             (dispatching 'y) '(symbol (y))
             (dispatching 8) '(8 (integer (8)))
             (dispatching 9) '(integer (9))
             (dispatching #\a) '(character (#\a))
             (dispatching "a") '("a"))))
    (assert (= 0 (compiles (test 3))))
    (assert (= 1 (compiles (test +calls+))))
    (assert (= 0 (compiles (test +calls+))))
    ;; The new function is used from here on.
    (defmethod dispatching ((p (eql 9))) :nine)
    (assert (eq (dispatching 9) :nine))
    (assert (equal (dispatching :x) '(:eql (symbol (:x)))))))

;;; Macros that make symbols, like PUSH, would keep functions from sharing code.
(define-method-combination collecting ()
  ((first (first)) (others () :order :most-specific-last))
  `(let ((results (list ,@(loop for method in first
                                collect `(call-method ,method))))
         (n 0))
     (tagbody
      next
        (setq n (+ n 1)
              results (append results
                              (list ,@(loop for method in others
                                            collect `(list n (call-method ,method))))))
        (when (< n 2)
          (go next)))
     results))
(defmacro define-collecting (name)
  `(progn
     (defgeneric ,name (p) (:method-combination collecting))
     (defmethod ,name ((p a)) :a)
     (defmethod ,name ((p b)) :b)
     (defmethod ,name first ((p b)) :first)
     (defun ,(sb-int:symbolicate "CALL-" name) (n)
       (check-calls n
         (,name *b*) '(:first (1 :a) (1 :b) (2 :a) (2 :b))))))
(define-collecting collecting-1)
(define-collecting collecting-2)
(with-test (:name :effective-methods)
  (assert (= 0 (compiles (call-collecting-1 5) (call-collecting-2 5))))
  (assert (= 1 (compiles (call-collecting-1 +calls+))))
  (assert (= 0 (compiles (call-collecting-1 +calls+)
                         (call-collecting-2 +calls+)))))

;;; Errors look the same before and after compiling.
(defmethod wrong-count ((p (eql 1)) q r s) (list q r s))
(defmethod wrong-count ((p symbol) q r s) (list p q r s))
(defmethod wrong-count-default (p q r s u v w x y z) (list z))
(with-test (:name :wrong-argument-count)
  (flet ((test (function &rest args)
           (handler-bind
               ((program-error
                  (lambda (condition)
                    (return-from test
                      (list (princ-to-string condition)
                            (first (sb-debug:list-backtrace
                                    :from :interrupted-frame))
                            (mapcar #'restart-name
                                    (compute-restarts condition)))))))
             (apply function args))))
    (assert (equal (wrong-count 1 2 3 4) '(2 3 4)))
    (let ((results (list (test 'wrong-count)
                         (test 'wrong-count 1)
                         (test 'wrong-count 1 2 3 4 5))))
      (assert (equal (mapcar #'second results)
                     '((wrong-count) (wrong-count 1)
                       (wrong-count 1 2 3 4 5))))
      (assert (= 1 (compiles (check-calls (* 2 +calls+)
                               (wrong-count 1 2 3 4) '(2 3 4)))))
      (assert (equal results
                     (list (test 'wrong-count)
                           (test 'wrong-count 1)
                           (test 'wrong-count 1 2 3 4 5)))))
    (assert (equal (wrong-count-default 0 1 2 3 4 5 6 7 8 9) '(9)))
    (assert (equal (second (test 'wrong-count-default 1))
                   '((sb-pcl::default-only wrong-count-default) 1)))))

;;; With the compiler gone, nothing is compiled however often it is called.
(defgeneric never (p) (:method-combination collecting))
(defmethod never ((p a)) :a)
(defmethod never first ((p a)) :first)
(defmethod never first ((p b)) :first-b)
(with-test (:name :no-compiler)
  (let ((sb-pcl::*compiler-present-p* nil))
    (assert (= 0 (compiles
                   (check-calls (* 3 +calls+)
                     (never *b*) '(:first-b :first (1 :a) (2 :a))))))))

;;; A dfun that was replaced while its code was compiled doesn't come back.
(defmethod changing ((p a) q r s u v w x y (z a)) :a)
(with-test (:name :method-added-while-compiling)
  (flet ((test () (changing *b* 1 2 3 4 5 6 7 8 *a*)))
    (dotimes (i 5)
      (assert (eq (test) :a)))
    (let* ((n 0)
           (*while-compiling*
             (lambda ()
               (when (= (incf n) 1)
                 (funcall
                  (compile nil '(lambda ()
                                 (defmethod changing
                                     ((p b) q r s u v w x y (z a))
                                   :b))))
                 (assert (eq (test) :b))))))
      (loop repeat (* 2 +calls+)
            until (plusp n)
            do (test))
      (assert (plusp n)))
    (dotimes (i (* 2 +calls+))
      (assert (eq (test) :b)))))

;;; The compiler may call a function that is waiting to be compiled.
(defmethod recursive ((p a) q r s u v w x y z (z2 a)) :a)
(with-test (:name :called-while-compiling)
  (flet ((test () (recursive *a* 1 2 3 4 5 6 7 8 9 *a*)))
    (let* ((n 0)
           (*while-compiling* (lambda ()
                                (incf n)
                                (dotimes (i 5) (assert (eq (test) :a))))))
      (dotimes (i (* 2 +calls+))
        (assert (eq (test) :a)))
      (assert (= n 1)))))

(defmethod waiting ((p a) q r s u v w x y z z2 (z3 a)) :a)
(with-test (:name :compiler-busy :skipped-on (not :sb-thread))
  (flet ((test () (waiting *a* 1 2 3 4 5 6 7 8 9 0 *a*)))
    (test)
    (let* ((ready (sb-thread:make-semaphore))
           (done (sb-thread:make-semaphore))
           (thread (sb-thread:make-thread
                    (lambda ()
                      (sb-kernel::with-world-lock ()
                        (sb-thread:signal-semaphore ready)
                        (sb-thread:wait-on-semaphore done))))))
      (sb-thread:wait-on-semaphore ready)
      ;; This doesn't wait for the other thread.
      (assert (= 0 (compiles (dotimes (i (* 3 +calls+))
                               (assert (eq (test) :a))))))
      (sb-thread:signal-semaphore done)
      (sb-thread:join-thread thread)
      (assert (= 1 (compiles (dotimes (i (* 2 +calls+))
                               (assert (eq (test) :a)))))))))

(defmethod shared ((p a) q r s u v w x y z z2 z3 (z4 a)) (list :a q))
(defmethod shared ((p b) q r s u v w x y z z2 z3 (z4 a)) (list :b q))
(defmethod shared ((p b) q r s u v w x y z z2 z3 (z4 b)) (list :bb q))
(with-test (:name :threads :skipped-on (not :sb-thread))
  (flet ((test ()
           (check-calls (* 3 +calls+)
             (shared *a* i 2 3 4 5 6 7 8 9 0 1 *a*) (list :a i)
             (shared *b* i 2 3 4 5 6 7 8 9 0 1 *a*) (list :b i)
             (shared *c* i 2 3 4 5 6 7 8 9 0 1 *b*) (list :bb i))))
    (assert (>= 2 (compiles
                    (mapc #'sb-thread:join-thread
                          (loop repeat 4
                                collect (sb-thread:make-thread #'test))))))))

(defgeneric traced (p) (:method-combination collecting))
(defmethod traced first ((p a)) 1)
(defmethod traced first ((p b)) 2)
(defmethod traced first ((p c)) 3)
(defmethod traced ((p a)) 4)
(with-test (:name :trace)
  (trace traced :methods t)
  (unwind-protect
       (let ((lengths '()))
         (dotimes (i (+ +calls+ 10))
           (push (count #\Newline
                        (with-output-to-string (*trace-output*)
                          (assert (equal (traced *c*) '(3 2 1 (1 4) (2 4))))))
                 lengths))
         (assert (= 1 (length (remove-duplicates lengths)))))
    (untrace)))
