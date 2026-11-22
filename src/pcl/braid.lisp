;;;; bootstrapping the meta-braid
;;;;
;;;; The code in this file takes the early definitions that have been
;;;; saved up and actually builds those class objects. This work is
;;;; largely driven off of those class definitions, but the fact that
;;;; STANDARD-CLASS is the class of all metaclasses in the braid is
;;;; built into this code pretty deeply.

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

(defun make-class-symbol (class-name)
  (pcl-symbolicate "*THE-CLASS-" class-name "*"))

(defconstant-eqx +standard-method-class-names+
  '(standard-method standard-reader-method
    standard-writer-method
    global-reader-method global-writer-method
    global-boundp-method
    global-makunbound-method)
  #'equal)

(defun !bootstrap-meta-braid ()
  (flet ((slotd-reader (slot-name)
           (lambda (slotd)
             (!bootstrap-get-slot 'standard-effective-slot-definition slotd slot-name))))
    (dolist (definition *!early-class-definitions*)
      (setf (find-class (ecd-class-name definition))
            (allocate-standard-instance (find-layout (ecd-metaclass definition)))))
    (dolist (definition *!early-class-definitions*)
      (let* ((name (ecd-class-name definition))
             (meta (ecd-metaclass definition))
             (cpl (!early-collect-cpl name))
             (slots (!early-collect-slots cpl))
             (class (find-class name))
             (wrapper (find-layout name)))
        (set (make-class-symbol name) class)
        (dolist (slot slots)
          (unless (eq (getf slot :allocation :instance) :instance)
            (error "Slot allocation ~S is not supported in bootstrap."
                   (getf slot :allocation))))
        (let ((proto (case meta
                       ((structure-class condition-class) nil) ; (CLASS-PROTOTYPE makes it)
                       (funcallable-standard-class
                        (allocate-standard-funcallable-instance wrapper name))
                       (t (case name
                            ((t) +slot-unbound+)
                            (function (!global-function identity))
                            (sequence #())
                            (t (allocate-standard-instance wrapper))))))
              (slots (loop for slot in slots
                           for index from 0
                           collect (!bootstrap-make-slot-definition class slot index))))
          (setf (layout-slot-table wrapper)
                (make-slot-table class slots (slotd-reader 'name)
                                 (slotd-reader 'location) (slotd-reader 'info)))
          (when (layout-for-pcl-obj-p wrapper)
            (setf (wrapper-slot-list wrapper) slots))
          (apply #'!bootstrap-initialize-class
                 meta class name (ecd-superclass-names definition)
                 (loop for sub in *!early-class-definitions*
                       when (memq name (ecd-superclass-names sub))
                         collect (ecd-class-name sub))
                 cpl wrapper proto slots
                 (ecd-other-initargs definition))))))

  (setq **standard-method-classes** (mapcar #'find-class +standard-method-class-names+)))

(defun !bootstrap-built-in-classes ()
  ;; all the classes first, as they refer to each other
  (loop for (name) in *built-in-classes*
        do (setf (find-class name) (allocate-standard-instance (find-layout 'built-in-class))))
  (loop for (name supers subs cpl) in *built-in-classes*
        do (!bootstrap-initialize-class 'built-in-class (find-class name) name
                                        supers subs (cons name cpl)
                                        (find-layout name)
                                        +slot-unbound+ ; (!FINISH-GENESIS-BRAID)
                                        nil)))

;;; Initialize a class metaobject.
(defun !bootstrap-initialize-class
       (metaclass-name class name direct-supers direct-subclasses cpl wrapper proto slots
        ;; (the only DEFCLASS option the meta-braid's classes may have)
        &key direct-default-initargs)
  (flet ((classes (names) (mapcar #'find-class names))
         (set-slot (slot-name value)
           (!bootstrap-set-slot metaclass-name class slot-name value)))
    (set-slot 'name name)
    (set-slot 'finalized-p t)
    (set-slot 'source nil)              ; (NOTE-XC-SOURCE)
    (set-slot 'safe-p nil)
    (set-slot '%class-precedence-list (classes cpl))
    (set-slot 'cpl-available-p t)
    (set-slot 'can-precede-list (classes (cdr cpl)))
    (set-slot 'incompatible-superclass-list nil)
    (set-slot 'direct-superclasses (classes direct-supers))
    (set-slot 'direct-subclasses (classes direct-subclasses))
    (set-slot 'direct-methods (cons nil nil))
    (set-slot 'wrapper wrapper)
    (setf (wrapper-class wrapper) class)
    (set-slot '%documentation nil)
    (set-slot 'plist (and direct-default-initargs
                          `(direct-default-initargs ,direct-default-initargs)))
    (when (memq metaclass-name '(standard-class funcallable-standard-class
                                 structure-class condition-class
                                 slot-class))
      (set-slot 'direct-slots ()) ; (braid-build.lisp makes the standard classes')
      (set-slot 'slots slots))

    ;; For all direct superclasses SUPER of CLASS, make sure CLASS is
    ;; a direct subclass of SUPER.  Note that METACLASS-NAME doesn't
    ;; matter here for the slot DIRECT-SUBCLASSES, since every class
    ;; inherits the slot from class CLASS.
    (dolist (super direct-supers)
      (let* ((super (find-class super))
             (subclasses (!bootstrap-get-slot metaclass-name super
                                              'direct-subclasses)))
        (cond ((unbound-marker-p subclasses)
               (!bootstrap-set-slot metaclass-name super 'direct-subclasses
                                    (list class)))
              ((not (memq class subclasses))
               (!bootstrap-set-slot metaclass-name super 'direct-subclasses
                                    (cons class subclasses))))))

    (set-slot 'prototype proto)
    (when (eq metaclass-name 'structure-class)
      (let ((constructor-sym '|STRUCTURE-OBJECT class constructor|))
        (set-slot 'defstruct-form
                  `(defstruct (structure-object (:constructor
                                                 ,constructor-sym)
                                                (:copier nil))))
        (set-slot 'defstruct-constructor constructor-sym)
        (set-slot 'from-defclass-p t)))
    class))

;;; an effective slot definition
(defun !bootstrap-make-slot-definition (class slot index)
  (let ((slotd (allocate-standard-instance (find-layout 'standard-effective-slot-definition)))
        (slot-name (getf slot :name)))
    (flet ((get-val (name) (getf slot name))
           (set-val (name val)
             (!bootstrap-set-slot 'standard-effective-slot-definition slotd name val)))
      (set-val 'name         slot-name)
      (set-val 'initform     (get-val :initform))
      (set-val 'initfunction (get-val :initfunction))
      (set-val 'initargs     (get-val :initargs))
      (set-val 'allocation   :instance)
      (set-val '%type        (or (get-val :type) t))
      (set-val '%documentation (or (get-val :documentation) ""))
      (set-val '%class   class)
      (set-val 'location index)
      (set-val 'accessor-flags 7)
      (set-val
       'info
       (make-slot-info
        :reader
        (make-optimized-std-reader-method-function nil nil slot-name index)
        :writer
        (make-optimized-std-writer-method-function nil nil slot-name index)
        :boundp
        (make-optimized-std-boundp-method-function nil nil slot-name index)
        :makunbound
        (make-optimized-std-makunbound-method-function nil nil slot-name index)))
      slotd)))

;;; Each file's definitions, as make-host-2 cross-compiles it.  They must be
;;; top level forms: elsewhere they would only take effect when the target
;;; ran them, too late for cold init.

;;; Files before boot.lisp are early: cold init calls their methods before
;;; PCL's top level forms run.  boot.lisp notes the generic functions and
;;; classes so far.
(defvar *method-gfs* nil)
(defvar *xc-classes* nil)
(defvar *early-definitions*)            ; (method-gfs . classes)
(defun note-early-definitions ()
  (setq *early-definitions* (cons *method-gfs* *xc-classes*)))
(defun xc-defclass (name)
  (let ((class (find-class name)))
    ;; now: lazy finalization would invalidate cached layouts
    (sb-mop:finalize-inheritance class)
    (push class *xc-classes*)
    (dolist (slotd (sb-mop:class-direct-slots class))
      (dolist (name (append (sb-mop:slot-definition-readers slotd)
                            (sb-mop:slot-definition-writers slotd)))
        (pushnew name *method-gfs* :test #'equal)))))

;;; (its only methods so far)
(defun xc-set-initial-methods (name)
  (let ((gf (fdefinition name)))
    (set-initial-methods (reverse (generic-function-methods gf)) gf)))

;;; The host braid evaluates DEFINITION at compile time.  Only the method's
;;; function is compiled, and genesis finds it by name.
(defvar *xc-method-function* nil) ; XC-METHOD-FUNCTION's, until taken here
(defun xc-defmethod-form (definition &aux (fmf (shiftf *xc-method-function* nil)))
  (aver sb-kernel:*top-level-form-p*)
  (aver fmf)
  `(progn (eval-when (:compile-toplevel)
            (pushnew ',(car *method-name*) *method-gfs* :test #'equal)
            (braid-definition ,definition))
          #',fmf))
;;; The stand-in for FMF, a method's NAMED-LAMBDA, which XC-DEFMETHOD-FORM compiles
(defun xc-method-function (fmf)
  (setq *xc-method-function* (declare-closure-template fmf (second fmf)))
  `(make-host-function ',(second fmf) nil #'error))

;;; A method function finds its method in a cell (for NO-NEXT-METHOD).
;;; Genesis makes the cell of a cross-compiled one and copies the method
;;; into it from CELL.
(defvar *xc-method-cells* nil)          ; (name . cell), latest first
(defun xc-method-cell (method-name cell)
  (when method-name
    (let ((name `(fast-method ,@method-name)))
      (push (cons name cell) *xc-method-cells*)
      (sb-c::make-deferred-dump
       (lambda (file) (sb-fasl::bridge-op t :method-cell (list name) file))))))

;;; Where a meta-braid class's DEFCLASS is (make-host-1 doesn't know), for
;;; the class, its direct slots and its accessor methods
(defun note-xc-source (name)
  (let ((class (find-class name))
        (location (sb-c::make-definition-source-location)))
    (setf (slot-value class 'source) location)
    (dolist (slotd (class-direct-slots class))
      (setf (slot-value slotd 'source) location))
    (dolist (method (specializer-direct-methods class))
      (when (and (standard-accessor-method-p method)
                 (eq (car (last (method-specializers method))) class)) ; (not a writer's T)
        (setf (slot-value method 'source) location)))))

;;; Cold init prints and uses streams before PCL can handle a cache miss,
;;; which needs the compiler.  So those generic functions get caches filled
;;; for each of CLASSES that a method applies to, or a dispatch net for EQL
;;; specializers.
(defun make-cold-init-dfun (name classes &aux (gf (fdefinition name)))
  (multiple-value-bind (dfun cache info)
      (if (= (nth-value 3 (get-generic-fun-info gf)) 1)
          (make-final-dfun-internal
           gf (loop for class in classes
                    for cpl = (sb-mop:class-precedence-list class)
                    when (some (lambda (method)
                                 (every (lambda (specializer) (member specializer cpl))
                                        (remove *the-class-t* (safe-method-specializers method))))
                               (safe-generic-function-methods gf))
                      collect (list class)))
          ;; (DOCUMENTATION, on EQL specializers)
          (make-dispatch-dfun gf))
    (update-dfun gf dfun cache info)))

(!bootstrap-meta-braid)
(!bootstrap-built-in-classes)
