;;;; CLOS tests with no side effects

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

;;; not really a test for observable behaviour, but: make sure that
;;; all generic functions on startup have lambda lists known to the
;;; system, because some functionality (e.g. &key argument checking)
;;; depends on it.  The basic functionality is tested elsewhere, but
;;; this is to investigate the internals for possible inconsistency.
(with-test (:name (:builtin-generic-functions :known :lambda-list))
  (let ((collect '()))
    (sb-pcl::map-all-generic-functions
     (lambda (gf)
       (let ((arg-info (sb-pcl::gf-arg-info gf)))
         (when (eq (sb-pcl::arg-info-lambda-list arg-info)
                   :no-lambda-list)
           (push gf collect)))))
    (assert (null collect))))

;;; Regressing test for invalid slot specification error printing
(with-test (:name (defclass :slot :syntax-error print))
  (multiple-value-bind (value err)
      (ignore-errors (macroexpand '(defclass foo () (frob (frob bar)))))
    (declare (ignore value))
    (assert (typep err 'simple-condition))
    (multiple-value-bind (value format-err)
        (ignore-errors (apply #'format nil
                              (simple-condition-format-control err)
                              (simple-condition-format-arguments err)))
      (declare (ignore value))
      (assert (not format-err)))))

(with-test (:name (defclass :initform type-error))
  (mapc (lambda (form)
          (assert (nth-value 1 (checked-compile
                                `(lambda () ,form) :allow-warnings t))))
        '(;; Special-cased initforms
          (defclass foo () ((%bar :type integer :initform t)))
          (defclass foo () ((%bar :type integer :initform nil)))
          (defclass foo () ((%bar :type boolean :initform 0)))
          ;; Ordinary initforms
          (defclass foo () ((%bar :type integer :initform (lisp-implementation-version))))
          (defclass foo () ((%bar :type boolean :initform (random 2)))))))

;;; another not (user-)observable behaviour: make sure that
;;; sb-pcl::map-all-classes calls its function on each class once and
;;; exactly once.
(with-test (:name (sb-pcl::map-all-classes :no-duplicates))
  (let ((result '()))
    (sb-pcl::map-all-classes (lambda (c) (push c result)))
    (assert (equal result (remove-duplicates result)))))

;;; this one's user-observable
(with-test (:name (type-of (setf class-name)))
  (assert (typep #'(setf class-name) 'generic-function)))

(with-test (:name (class-name :unsafely-flushable))
  (assert (not (ctu:find-named-callees
                (checked-compile '(lambda (x)
                                   (declare (optimize (safety 0)))
                                   (class-name x)
                                   1))
                :name 'class-name))))

;;; CLHS 1.4.4.5.  We could test for this by defining methods
;;; (i.e. portably) but it's much easier using the MOP and
;;; MAP-ALL-CLASSES.
(with-test (:name :check-standard-superclasses)
  (flet ((standardized-class-p (c)
           (and (class-name c)
                (eq (symbol-package (class-name c))
                    (find-package :cl)))))
    (let (result)
      (sb-pcl::map-all-classes
       (lambda (c) (when (standardized-class-p c)
                     (let* ((cpl (sb-mop:class-precedence-list c))
                            (std (position (find-class 'standard-object) cpl))
                            (str (position (find-class 'structure-object) cpl))
                            (last (position-if
                                   #'standardized-class-p (butlast cpl)
                                   :from-end t)))
                       (when (and std str)
                         (push `(:and ,c) result))
                       (when (and str (< str last))
                         (push `(:str ,c) result))
                       (when (and std (< std last))
                         (push `(:std ,c) result))))))
      (assert (null result)))))

;; No compiler-notes for non-constant slot-names in default policy.
(with-test (:name (slot-value :no sb-ext:compiler-note))
  (checked-compile '(lambda (x y z)
                     (setf (slot-value x z) (slot-value y z)))
                   :allow-notes nil))

(defun assert-no-such-slot (obj slot-name)
  (dolist (method '(slot-value slot-boundp))
    (assert (eq :win
                ;; the error that I want is about a missing slot,
                ;; not a missing method, so don't let the compiler turn
                ;; this into (funcall #'(SLOT-ACCESSOR :GLOBAL A READER)...)
                (handler-case (eval `(,method ',obj ',slot-name))
                  (simple-condition (c)
                    (and (search "slot ~S is missing"
                                 (simple-condition-format-control c))
                         :win))))))
  ;; and of course SLOT-EXISTS-P should just return NIL
  (assert (not (slot-exists-p obj slot-name))))

(with-test (:name :slot-table-of-builtin-classoids)
  (assert-no-such-slot 'some-symbol 'some-slot)
  (assert-no-such-slot #P"foo" 'some-slot)
  (let ((lpn #p"sys:contrib;"))
    (assert (typep lpn 'logical-pathname))
    (assert-no-such-slot lpn 'some-slot)))

(with-test (:name :funcallable-instance-sxhash)
  (assert
   (/= (sxhash (make-instance 'sb-mop:funcallable-standard-object))
       (sxhash (make-instance 'sb-mop:funcallable-standard-object))
       42)))

(with-test (:name (typep :literal-class))
  (checked-compile-and-assert ()
      `(lambda (x)
         (typep x #.(find-class 'symbol)))
    (('x) t)))

(with-test (:name :slot-value-on-not-slot-object)
  (checked-compile-and-assert ()
                              `(lambda (x)
                                 (slot-value x 'm))
    ((nil) (condition 'sb-pcl::missing-slot)))
  (checked-compile-and-assert ()
                              `(lambda (x)
                                 (slot-boundp x 's))
    ((1) (condition 'sb-pcl::missing-slot)))
  (checked-compile-and-assert ()
                              `(lambda (x)
                                 (setf (slot-value x 'j) 30))
    ((1.0) (condition 'sb-pcl::missing-slot)))
  (checked-compile-and-assert ()
                              `(lambda (x)
                                 (slot-makunbound x 'l))
    ((#\a) (condition 'sb-pcl::missing-slot))))


(with-test (:name :illegal-class-name)
  (checked-compile-and-assert
   ()
   `(lambda (x)
      (find-class x))
   (('(t)) (condition 'sb-kernel::illegal-class-name-error))))

;;; The prototypes PCL gives the system classes (T has none)
(with-test (:name :system-class-prototypes)
  (assert (not (slot-boundp (find-class 't) 'sb-pcl::prototype)))
  (assert (typep (sb-mop:class-prototype (find-class 'sequence)) 'sequence))
  (sb-pcl::map-all-classes
   (lambda (c)
     (when (and (typep c 'sb-pcl::system-class) (slot-boundp c 'sb-pcl::prototype))
       (assert (typep (slot-value c 'sb-pcl::prototype) c))))))

;;; Where PCL's definitions are, as on any Lisp: classes, generic
;;; functions, and the accessor methods of the classes' slots
(with-test (:name :pcl-definition-sources)
  (flet ((file (x)
           (sb-c:definition-source-location-namestring (sb-pcl::definition-source x))))
    (assert (search "DEFS.LISP" (file (find-class 'standard-class))))
    (assert (search "DEFS.LISP" (file (find-method #'sb-mop:class-slots ()
                                                   (list (find-class 'sb-pcl::slot-class))))))
    (assert (search "GENERIC-FUNCTIONS.LISP" (file #'add-method)))
    (assert (search "PRINT-OBJECT.LISP" (file #'print-object)))
    (assert (search "GRAY-STREAMS-CLASS.LISP" (file (find-class 'sb-gray:fundamental-stream))))))

;;; A system method's function knows its method, for NO-NEXT-METHOD.
(with-test (:name :no-next-method-of-system-method)
  (let ((method (find-method #'documentation '(:around)
                             (list (find-class t) (find-class t)))))
    (assert-error (funcall (sb-mop:method-function method) '(car function) nil)
                  sb-pcl::no-next-method-error)))
