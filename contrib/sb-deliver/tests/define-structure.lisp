;;; A program that defines a structure while it runs, which compiles its functions
(defpackage "PROGRAM" (:use "CL" "SB-ALIEN" "SB-EXT"))
(in-package "PROGRAM")

(defun define () (defstruct thing (size 1)))

(defun main ()
  (define)
  (print (funcall 'thing-size (funcall 'make-thing :size 5)))
  (terpri))
