;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is in the public domain and is provided with absolutely no
;;;; warranty. See the COPYING and CREDITS files for more information.

(in-package "SB-PCL")

;;; PCL's own macros and compiler macros for the cross-compiler, as the
;;; host has them, and the declarations of macros.lisp: earlier files'
;;; DEFMETHODs expand into them.  (CLOS's, such as WITH-SLOTS, it gets
;;; from PCL's DEFMACROs.)
(sb-xc:proclaim '(declaration %class %parameter %variable-rebinding))
(do-symbols (symbol "SB-PCL")
  (when (eq (cl:symbol-package symbol) (find-package "SB-PCL"))
    (when (cl:macro-function symbol)
      (setf (sb-xc:macro-function symbol) (cl:macro-function symbol)))
    (when (cl:compiler-macro-function symbol)
      (setf (sb-xc:compiler-macro-function symbol)
            (cl:compiler-macro-function symbol)))))

;;; Classes' default initargs, as FINALIZE-INHERITANCE computes them, and
;;; types and class-eq specializers, as SHARED-INITIALIZE :BEFORE (CLASS)
;;; sets them
(map-all-classes
 (lambda (class)
   (when (slot-class-p class)
     (setf (plist-value class 'default-initargs) (compute-default-initargs class)))
   (setf (slot-value class '%type) (if (eq class *the-class-t*) t `(class ,class))
         (slot-value class 'class-eq-specializer)
         (make-instance 'class-eq-specializer :class class))))

(setf *standard-method-combination*
      (make-instance 'standard-method-combination
                     :type-name 'standard :options ()
                     :documentation "The standard method combination.")
      (gethash 'standard **method-combinations**)
      (make-method-combination-info
       :constructor (standard-method-combination-constructor)
       :cache (list (cons nil *standard-method-combination*))))
(let ((class (find-class 'standard-generic-function))
      (names (reverse (mapcar #'host-gf-name *host-gfs*))))
  ;; All are allocated and named before any is initialized, which looks at
  ;; the methods of COMPUTE-APPLICABLE-METHODS and MAKE-METHOD-LAMBDA.
  ;; make-host-2's DEFGENERICs reinitialize them.
  (dolist (name names)
    (let ((gf (allocate-instance class)))
      ;; Run the initforms of the slots of GF left unbound by
      ;; ALLOCATE-INSTANCE.
      (dolist (slotd (class-slots (class-of gf)))
        (let ((function (slot-definition-initfunction slotd))
              (name (slot-definition-name slotd)))
          (when (and function (not (slot-boundp gf name)))
            (setf (slot-value gf name) (funcall function)))))
      (setf (slot-value gf 'name) name
            (host-funcallable-host-function (host-funcallable-record gf)) (fdefinition name)
            (fdefinition name) gf)))
  (dolist (name names)
    ;; (a copy: hosts differ in which equal literals they merge)
    (let ((lambda-list (copy-tree (host-gf-lambda-list (host-gf name)))))
      (apply #'initialize-instance (fdefinition name)
             (default-initargs `(:name ,name
                                 ,@(and lambda-list `(:lambda-list ,lambda-list)))
                               (class-default-initargs class))))))

;;; The meta-braid's standard classes' direct slots and accessors, as
;;; SHARED-INITIALIZE makes them
(dolist (ecd *!early-class-definitions*)
  (when (member (ecd-metaclass ecd) '(standard-class funcallable-standard-class))
    (let ((class (find-class (ecd-class-name ecd))))
      (add-slot-accessors class (setf (slot-value class 'direct-slots)
                                      (mapcar (lambda (slot) (make-direct-slotd class slot))
                                              (ecd-canonical-slots ecd)))))))

(!proclaim-incompatible-classes)
