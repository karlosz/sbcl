;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is in the public domain and is provided with absolutely no
;;;; warranty. See the COPYING and CREDITS files for more information.

(in-package "SB-PCL")

;;; The records become the dispatch layer, as force-delayed-defbangstructs.lisp
;;; replays DEF!STRUCTs.  Then the braid is complete.
(macrolet ((do-delayed-definitions ()
             `(progn
                ,@(dispatch-layer
                   (append (mapcan #'dispatch-accessor-forms
                                   (reverse *!early-class-definitions*)) ; (in defs.lisp's order)
                           (loop for (kind . form) in (reverse *recorded-definitions*)
                                 append (dispatch-forms kind form)))))))
  (do-delayed-definitions)
  (setq *recorded-definitions* nil **boot-state** 'complete))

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

;;; The generic functions, which call the dispatch layer until they exist.
;;; All are allocated and named before any is initialized: MAKE-INSTANCE's
;;; initarg checks call them by name.  make-host-2's DEFGENERICs
;;; reinitialize them.
(mapc (lambda (name)
        (setf (fdefinition name) (lambda (&rest args) (apply #'dispatch-call name args))))
      (dispatch-gf-names))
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
;;; the method combinations of PCL's generic functions
(setq *standard-method-combination*
      (make-instance 'standard-method-combination
                     :type-name 'standard :options ()
                     :documentation "The standard method combination.")
      *or-method-combination*
      (make-instance 'short-method-combination
                     :type-name 'or :options '(:most-specific-first)
                     :operator 'or :identity-with-one-argument t))
(let ((class (find-class 'standard-generic-function)))
  ;; Initializing one reads the others' slots.
  (dolist (name (dispatch-gf-names))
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
  (dolist (name (dispatch-gf-names))
    ;; (a copy: hosts differ in which equal literals they merge)
    (let ((lambda-list (copy-tree (gethash name *dispatch-gfs*))))
      (apply #'initialize-instance (fdefinition name)
             (default-initargs `(:name ,name
                                 ,@(and lambda-list `(:lambda-list ,lambda-list))
                                 ;; (as generic-functions.lisp's DEFGENERIC)
                                 ,@(and (eq name 'make-specializer-form-using-class)
                                        `(:method-combination ,*or-method-combination*)))
                               (class-default-initargs class))))))

;;; The meta-braid's standard classes' direct slots and accessors, as
;;; SHARED-INITIALIZE makes them
(dolist (ecd *!early-class-definitions*)
  (when (member (ecd-metaclass ecd) '(standard-class funcallable-standard-class))
    (let ((class (find-class (ecd-class-name ecd))))
      (add-slot-accessors class (setf (slot-value class 'direct-slots)
                                      (mapcar (lambda (slot) (make-direct-slotd class slot))
                                              (ecd-canonical-slots ecd)))))))

(!make-method-combinations)
(compute-standard-slot-locations)
(!proclaim-incompatible-classes)
