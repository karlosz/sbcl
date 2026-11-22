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

;;; Genesis writes these (bridge-dump.lisp): the entries of hash tables made
;;; on the host, ((name key value ...) ...), and the generic functions.
(define-load-time-global *!genesis-table-entries* nil)
(define-load-time-global *!genesis-generic-functions* nil)

;;; What genesis can't write, after cold init's top level forms
(defun !finish-genesis-braid ()
  (loop for (name . entries) in (shiftf *!genesis-table-entries* nil)
        do (loop for (key value) on entries by #'cddr
                 do (setf (gethash key (symbol-value name)) value)))
  (macrolet ((prototypes ()
               `(list ,@(loop for (name . options) in sb-kernel::*builtin-classoids*
                              when (typep (find-class name) 'built-in-class)
                                collect `(cons ',name ,(getf options :prototype-form))))))
    (loop for (name . prototype) in (prototypes)
          do (setf (slot-value (find-class name) 'prototype) prototype)))
  ;; slot mappers, as when PCL makes a class
  (dolist (s '(function structure-object))
    (sb-kernel::do-subclassoids ((classoid layout) (find-classoid s))
      (when (structure-class-p (find-class (classoid-name classoid)))
        (sb-kernel::install-struct-slot-mapper layout))))
  ;; FTYPEs don't hold for generic functions (NOTE-GF-SIGNATURE).
  (dolist (name (shiftf *!genesis-generic-functions* nil))
    (setf (info :function :type name) :generic-function
          (info :function :where-from name) :defined-method)
    (let* ((gf (fdefinition name))
           (mc (generic-function-method-combination gf)))
      (unless (method-combination-%generic-functions mc)
        (setf (slot-value mc '%generic-functions) (make-gf-hashset)))
      (add-to-weak-hashset gf (method-combination-%generic-functions mc))
      ;; DEFMETHODs' function names, as INITIALIZE-METHOD-FUNCTION gives them
      (dolist (method (generic-function-methods gf))
        (unless (standard-accessor-method-p method)
          (let ((spec (make-method-spec gf (method-qualifiers method)
                                        (method-specializers method))))
            (set-fun-name (method-function method) spec)
            (set-fun-name (safe-method-fast-function method)
                          `(fast-method ,@(cdr spec))))))
      ;; Drop cold init's cache (MAKE-COLD-INIT-DFUN).  PCL's own functions
      ;; have their final dfuns.
      (unless (gf-precompute-dfun-and-emf-p (gf-arg-info gf))
        (update-dfun gf)))))

;;; consistency check: all our standard SLOT-VALUE-USING-CLASS methods are available
;;; and distinct from each other.  (On the host they are made as their file
;;; is cross-compiled.)
(let (set)
  (dolist (type '(reader writer boundp makunbound))
    (dolist (fun '(standard-svuc-method structure-svuc-method condition-svuc-method))
      (pushnew (funcall fun type) set)))
  (assert (= (length set) 12)))

(dolist (symbol '(add-method allocate-instance class-name compute-applicable-methods
                  ensure-generic-function make-instance method-qualifiers
                  remove-method add-dependent add-direct-method add-direct-subclass
                  class-default-initargs class-direct-default-initargs
                  class-direct-slots class-direct-subclasses
                  class-direct-superclasses class-finalized-p class-precedence-list
                  class-prototype class-slots
                  compute-applicable-methods-using-classes
                  compute-class-precedence-list compute-default-initargs
                  compute-discriminating-function compute-effective-method
                  compute-effective-slot-definition compute-slots
                  direct-slot-definition direct-slot-definition-class
                  effective-slot-definition effective-slot-definition-class
                  ensure-class ensure-class-using-class
                  ensure-generic-function-using-class eql-specializer
                  eql-specializer-object extract-lambda-list
                  extract-specializer-names finalize-inheritance
                  find-method-combination forward-referenced-class
                  funcallable-standard-class funcallable-standard-instance-access
                  funcallable-standard-object
                  generic-function-argument-precedence-order
                  generic-function-declarations generic-function-lambda-list
                  generic-function-method-class generic-function-method-combination
                  generic-function-methods generic-function-name
                  intern-eql-specializer make-method-lambda map-dependents
                  method-function method-generic-function method-lambda-list
                  method-specializers accessor-method-slot-definition
                  reader-method-class remove-dependent remove-direct-method
                  remove-direct-subclass set-funcallable-instance-function
                  slot-boundp-using-class slot-definition slot-definition-allocation
                  slot-definition-initargs slot-definition-initform
                  slot-definition-initfunction slot-definition-location
                  slot-definition-name slot-definition-readers
                  slot-definition-writers slot-definition-type
                  slot-makunbound-using-class slot-value-using-class specializer
                  specializer-direct-generic-functions specializer-direct-methods
                  standard-accessor-method standard-direct-slot-definition
                  standard-effective-slot-definition standard-instance-access
                  standard-reader-method standard-slot-definition
                  standard-writer-method update-dependent validate-superclass
                  writer-method-class))
  (sb-impl::deprecate-export *package* symbol :late "2.0.7"))

(in-package "SB-KERNEL")
(defun slot-object-p (x) (typep x '(or structure-object standard-object condition)))
