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


;;; DEFCLASS before the braid (!EARLY-LOAD-DEFCLASS) just collects up
;;; all the class definitions in a list, and braid.lisp makes the classes.

;;; Each entry in *!EARLY-CLASS-DEFINITIONS* is an EARLY-CLASS-DEFINITION.
(define-load-time-global *!early-class-definitions* ())

(defun !early-class-definition (class-name)
  (or (find class-name *!early-class-definitions* :key #'ecd-class-name)
      (error "~S is not a class in *!early-class-definitions*." class-name)))

(defun !make-early-class-definition
       (name metaclass superclass-names canonical-slots other-initargs)
  (list 'early-class-definition
        name metaclass superclass-names canonical-slots other-initargs))

(defun ecd-class-name        (ecd) (nth 1 ecd))
(defun ecd-metaclass         (ecd) (nth 2 ecd))
(defun ecd-superclass-names  (ecd) (nth 3 ecd))
(defun ecd-canonical-slots   (ecd) (nth 4 ecd))
(defun ecd-other-initargs    (ecd) (nth 5 ecd))

(defun canonical-slot-name (canonical-slot)
  (getf canonical-slot :name))

(defun !early-class-slots (class-name)
  (mapcar #'canonical-slot-name (!early-collect-slots (!early-collect-cpl class-name))))

(defun !early-collect-slots (cpl)
  (let* ((definitions (mapcar #'!early-class-definition cpl))
         (super-slots (mapcar #'ecd-canonical-slots definitions))
         (slots (apply #'append (reverse super-slots))))
    (dolist (s1 slots)
      (let ((name1 (canonical-slot-name s1)))
        (dolist (s2 (cdr (memq s1 slots)))
          (when (eq name1 (canonical-slot-name s2))
            (error "More than one early class defines a slot with the~%~
                    name ~S. This can't work because the bootstrap~%~
                    object system doesn't know how to compute effective~%~
                    slots."
                   name1)))))
    slots))

(defun !early-collect-cpl (class-name)
  (remove-duplicates
   (cons class-name
         (apply #'append (mapcar #'!early-collect-cpl
                                 (ecd-superclass-names (!early-class-definition class-name)))))
   :test #'eq))

(defun !bootstrap-slot-index (class-name slot-name)
  (or (position slot-name (!early-class-slots class-name))
      (error "~S not found" slot-name)))

;;; A slot of a meta-braid object of class TYPE, where the full object
;;; system finds it later: it must compute the same layouts.
(defmacro !bootstrap-get-slot (type object slot-name)
  `(clos-slots-ref (get-slots ,object)
                   (!bootstrap-slot-index ,type ,slot-name)))
(defun !bootstrap-set-slot (type object slot-name new-value)
  (setf (!bootstrap-get-slot type object slot-name) new-value))

;;; DEFCLASS's LOAD-DEFCLASS until the braid is complete
(defun !early-load-defclass (name metaclass supers canonical-slots canonical-options
                             readers writers slot-names source-location &optional safe-p)
  ;; SAFE-P is for (SAFETY 3) DEFCLASSes, which PCL's own aren't.  The host
  ;; has no source locations (NOTE-XC-SOURCE).
  (declare (ignore safe-p source-location))
  (sb-kernel::%%compiler-defclass name readers writers slot-names)
  (let ((ecd (!make-early-class-definition name
                                          metaclass
                                          (copy-tree supers)
                                          (copy-tree canonical-slots)
                                          (copy-tree canonical-options)))
        (existing
         (find name *!early-class-definitions* :key #'ecd-class-name)))
    (setq *!early-class-definitions*
          (cons ecd (remove existing *!early-class-definitions*)))
    (dolist (slot canonical-slots ecd)
      (let ((slot-name (canonical-slot-name slot)))
        (dolist (reader (getf slot :readers))
          (add-host-method reader nil (list name) '(object)
                           (lambda (args next)
                             (declare (ignore next))
                             (slot-value (first args) slot-name))))
        (dolist (writer (getf slot :writers))
          (add-host-method writer nil (list t name) '(new-value object)
                           (lambda (args next)
                             (declare (ignore next))
                             (setf (slot-value (second args) slot-name) (first args)))))))))

;;; defs.lisp's DEFCLASSes, loaded by make-host-1, make early definitions.
;;; (PCL's macros consult the policy, which make-host-2 sets again.)
(sb-c::init-xc-policy)
(setf (cl:macro-function 'defclass)
      (lambda (form env)
        (declare (ignore env))
        (funcall (macro-function 'defclass) form nil)))
