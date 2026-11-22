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

;;; The methods of functions that are called as such, too
(defmethod add-method ((generic-function standard-generic-function) (method method))
  (real-add-method generic-function method))
(defmethod get-method ((generic-function standard-generic-function)
                       qualifiers specializers &optional (errorp t))
  (real-get-method generic-function qualifiers specializers errorp))
(defmethod make-method-lambda
    ((proto-generic-function standard-generic-function)
     (proto-method standard-method)
     lambda-expression environment)
  (real-make-method-lambda proto-generic-function proto-method
                           lambda-expression environment))
(defmethod make-method-initargs-form
    ((proto-generic-function standard-generic-function)
     (proto-method standard-method)
     lambda-expression lambda-list environment)
  (real-make-method-initargs-form proto-generic-function proto-method
                                  lambda-expression lambda-list environment))
(defmethod compute-effective-method
    ((generic-function generic-function)
     (combin standard-method-combination) applicable-methods)
  (standard-compute-effective-method generic-function combin applicable-methods))
(defmethod compute-effective-method
    ((generic-function generic-function)
     (combin short-method-combination) applicable-methods)
  (short-compute-effective-method generic-function combin applicable-methods))

(defun ensure-accessor (fun-name) ; Make FUN-NAME exist as a GF if it doesn't
  (destructuring-bind (slot-name method) (cddr fun-name)
    (let ((reader-specializers (load-time-value (list (find-class 'slot-object)) t))
          (writer-specializers (load-time-value (list (find-class 't)
                                                      (find-class 'slot-object)) t))
          (fallback-reader-specializers
            (load-time-value (list (find-class 't)) t))
          (fallback-writer-specializers
            (load-time-value (list (find-class 't) (find-class 't)) t)))
      (multiple-value-bind (lambda-list specializers method-class initargs doc
                            fallback-initargs
                            fallback-specializers)
          (ecase method
            (reader
             (values '(object) reader-specializers 'global-reader-method
                     (make-std-reader-method-function 'slot-object slot-name)
                     "automatically-generated reader method"
                     (make-fallback-reader-method-function slot-name)
                     fallback-reader-specializers))
            (writer
             (values '(new-value object) writer-specializers
                     'global-writer-method
                     (make-std-writer-method-function 'slot-object slot-name)
                     "automatically-generated writer method"
                     (make-fallback-writer-method-function slot-name)
                     fallback-writer-specializers))
            (boundp
             (values '(object) reader-specializers 'global-boundp-method
                     (make-std-boundp-method-function 'slot-object slot-name)
                     "automatically-generated boundp method"
                     (make-fallback-boundp-method-function slot-name)
                     fallback-reader-specializers))
            (makunbound
             (values '(object) reader-specializers 'global-makunbound-method
                     (make-std-makunbound-method-function 'slot-object slot-name)
                     "automatically-generated makunbound method"
                     (make-fallback-makunbound-method-function slot-name)
                     fallback-reader-specializers)))
        (let ((gf (ensure-generic-function fun-name :lambda-list lambda-list)))
          (add-method gf (make-a-method method-class ()
                                        lambda-list fallback-specializers
                                        fallback-initargs doc :slot-name slot-name))
          (add-method gf (make-a-method method-class ()
                                        lambda-list specializers
                                        initargs doc :slot-name slot-name)))))))

;;; PCL proper's classes, generic functions and methods so far, on the host
;;; (where the target's PCL, booted, would fix its early generic functions),
;;; and what is made of them below
#+sb-xc-host (host-pcl-build-proper)

#+sb-xc-host (compute-standard-slot-locations)

;;; As cold init begins: the globals that CLOS may need before the toplevel
;;; forms that would set them (DEFINE-COLD-INIT-GLOBAL), the hash tables with
;;; host PCL's entries, which genesis writes
#-sb-xc-host
(macrolet ((def ()
             `(defun !pcl-globals-cold-init ()
                ,@(loop for (name form) in (reverse *cold-init-globals*)
                        collect `(setq ,name ,form))
                (loop for (name . entries) in (shiftf *!genesis-table-entries* nil)
                      do (loop for (key value) on entries by #'cddr
                               do (setf (gethash key (symbol-value name)) value))))))
  (def))

;;; What genesis could not write (src/cold/host-pcl-dump.lisp), after cold
;;; init's toplevel forms
#-sb-xc-host
(defun !finish-genesis-braid ()
  (loop for (name nil nil nil prototype) in *built-in-classes*
        do (setf (slot-value (find-class name) 'prototype) prototype))
  ;; Structures' slot mappers, as when PCL makes a class
  (dolist (s '(function structure-object))
    (sb-kernel::do-subclassoids ((classoid layout) (find-classoid s))
      (when (structure-class-p (find-class (classoid-name classoid)))
        (sb-kernel::install-struct-slot-mapper layout))))
  ;; What cold init's DEFKNOWNs and FTYPE declarations say of a function
  ;; isn't true of a generic one (NOTE-GF-SIGNATURE), as anyone may add
  ;; methods to it.
  (dolist (name (shiftf *!genesis-generic-functions* nil))
    (setf (info :function :type name) :generic-function
          (info :function :where-from name) :defined-method
          (info :function :info name) nil)
    ;; Its method combination's set of generic functions is not written.
    (let* ((gf (fdefinition name))
           (mc (generic-function-method-combination gf)))
      (unless (method-combination-%generic-functions mc)
        (setf (slot-value mc '%generic-functions) (make-gf-hashset)))
      (add-to-weak-hashset gf (method-combination-%generic-functions mc)))))

;;; What host PCL has computed of effective methods, as its build ends
;;; (RUN-PASS-2): the target computes its own
#+sb-xc-host
(defun clear-host-emfs ()
  (dolist (gf (sb-fasl::host-pcl-generic-functions))
    (setf (gf-info-static-c-a-m-emf (gf-arg-info gf)) nil)
    (dolist (method (generic-function-methods gf))
      (setf (method-em-cache method) nil))))

;;; CLASS-PROTOTYPE for FUNCTION should not use ALLOCATE-INSTANCE.
;;;
#+sb-xc-host
(let ((class (find-class 'function)))
  (setf (slot-value class 'prototype) (!global-function identity)))

#+sb-xc-host (!hook-in-or-method-combination) ; (defcombin.lisp)

#+sb-xc-host (!proclaim-incompatible-classes) ; (methods.lisp)

;;; consistency check: all our standard SLOT-VALUE-USING-CLASS methods are available
;;; and distinct from each other.  (On the host they are made as their file
;;; is cross-compiled.)
#-sb-xc-host
(let (set)
  (dolist (type '(reader writer boundp makunbound))
    (dolist (fun '(standard-svuc-method structure-svuc-method condition-svuc-method))
      (pushnew (funcall fun type) set)))
  (assert (= (length set) 12)))

#-sb-xc-host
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

#-sb-xc-host
(flet ((set-predicate (classoid-name pred)
         (let ((c (find-classoid classoid-name)))
           (%instance-set c (get-dsd-index built-in-classoid predicate)
                 pred))))
  (set-predicate 't #'constantly-t)
  (set-predicate 'random-class #'constantly-nil)
  (set-predicate 'sb-pcl::slot-object #'slot-object-p))
