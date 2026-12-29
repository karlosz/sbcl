;;; A program that needs the compiler
(defpackage "PROGRAM" (:use "CL" "SB-ALIEN" "SB-EXT"))
(in-package "PROGRAM")

(defun main ()
  (print (funcall (compile nil (read-from-string "(lambda (x) (* x 2))")) 4))
  (terpri))
