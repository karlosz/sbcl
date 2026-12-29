;;; What needs a part of the system
(defpackage "PROGRAM" (:use "CL" "SB-ALIEN" "SB-EXT"))
(in-package "PROGRAM")

(defvar *settings* '())
(defun setting (name value) (push (list name value) *settings*))
(defun by-name () :found)
(defun by-tilde (stream &rest arguments) (declare (ignore arguments)) (princ :tilde stream))
(defclass thing () ())

;;; What nothing else should refer to
(defvar *inside*
  (append (loop for name in '("IR1-CONVERT-LAMBDA" "IR1-OPTIMIZE" "EMIT-AND-INSERT-VOP"
                              "COMPILE-COMPONENT")
                collect (make-weak-pointer (fdefinition (find-symbol name "SB-C"))))
          (loop for name in '(sb-c:move sb-c:call sb-vm::+/fixnum=>fixnum)
                collect (make-weak-pointer (sb-c:template-or-lose name)))
          (loop for name in '("ENSURE-NON-STANDARD-CLASS" "REAL-ADD-METHOD")
                collect (make-weak-pointer (fdefinition (find-symbol name "SB-PCL"))))
          (loop for (class name) in '((sb-kernel:ansi-stream "MISC")
                                      (type-error "CONTEXT"))
                collect (make-weak-pointer
                         (find name (sb-mop:class-slots (find-class class))
                               :key #'sb-mop:slot-definition-name :test #'string=)))))

(defun evaluate (string) (eval (let ((*package* (find-package "PROGRAM"))) (read-from-string string))))

(defun main ()
  (let ((*print-pretty* nil) (part (second sb-ext:*posix-argv*)))
    (flet ((is (x) (string= part x)))
      (cond ((is "eval")
             (dolist (string '("(setting :sum (let ((x 4)) (+ (* x x) 1)))"
                               "(setting :loop (loop for i below 3 collect (expt 2 i)))"
                               "(setting :fun (funcall (lambda (&key (a 1)) (+ a 1)) :a 5))"
                               "(setting :sort (sort (list 3 1 2) #'<))"
                               "(setting :class (class-name (class-of (make-instance 'thing))))"))
               (evaluate string))
             (print *settings*))
            ((is "tilde") (format t "~/program::by-tilde/~%" 1))
            ((is "name") (print (funcall (intern (concatenate 'string "BY-" "NAME") "PROGRAM"))))
            ((is "format")
             (print (length (sb-ext:string-to-octets (string (code-char 1071)) :external-format :koi8-r))))
            ((is "inside") (print (remove nil (mapcar #'weak-pointer-value *inside*))))
            ((is "char") (print (code-char 233)))
            ((is "error") (error "Something is wrong"))))
    (terpri)))
