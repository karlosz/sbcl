;;; A program that defines classes, functions and methods while it runs, although it
;;; doesn't evaluate anything
(defpackage "PROGRAM" (:use "CL" "SB-ALIEN" "SB-EXT"))
(in-package "PROGRAM")

(defclass animal () ((name :initarg :name :initform "nobody" :reader name)))
(defgeneric sound (x) (:method (x) (declare (ignore x)) :none))

(defun define ()
  (defclass dog (animal) ((age :initarg :age :initform 3 :accessor age)))
  (defmethod sound ((x animal)) (list (name x) (call-next-method)))
  (defgeneric twice (x) (:method ((x number)) (* 2 x)))
  (define-condition bad-dog (error) ((dog :initarg :dog :reader dog))))

(defun main ()
  (let ((*print-pretty* nil))
    (print (sound (make-instance 'animal :name "a")))
    (define)
    (print (sound (make-instance 'dog :name "b")))
    (print (list (age (make-instance 'dog)) (twice 4)))
    (print (handler-case (error 'bad-dog :dog 1) (bad-dog (c) (dog c))))
    (remove-method #'sound (find-method #'sound '() (list (find-class 'animal))))
    (print (sound (make-instance 'dog)))
    (print (mapcar #'class-name (sb-mop:class-precedence-list (find-class 'dog))))
    (terpri)))
