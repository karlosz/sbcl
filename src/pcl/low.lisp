;;;; This file contains portable versions of low-level functions and macros
;;;; which are ripe for implementation specific customization. None of the code
;;;; in this file *has* to be customized for a particular Common Lisp
;;;; implementation. Moreover, in some implementations it may not make any
;;;; sense to customize some of this code.
;;;;
;;;; The original version was intended to support portable customization to
;;;; lotso different Lisp implementations. This functionality is gone in the
;;;; current version, and it now runs only under SBCL. (Now that ANSI Common
;;;; Lisp has mixed CLOS into the insides of the system (e.g. error handling
;;;; and printing) so deeply that it's not very meaningful to bootstrap Common
;;;; Lisp without CLOS, the old functionality is of dubious use. -- WHN
;;;; 19981108)

;;;; This software is part of the SBCL system. See the README file for more
;;;; information.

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


(declaim (inline defstruct-classoid-p))
(defun defstruct-classoid-p (classoid)
  ;; It is non-obvious to me why STRUCTURE-CLASSOID-P doesn't
  ;; work instead of this. -- NS 2008-03-14
  (typep (sb-kernel::layout-%info (classoid-layout classoid))
         'defstruct-description))

;;; This excludes structure types created with the :TYPE option to
;;; DEFSTRUCT. It also doesn't try to deal with types created by
;;; hairy DEFTYPEs, e.g.
;;;   (DEFTYPE CACHE-STRUCTURE (SIZE)
;;;     (IF (> SIZE 11) 'BIG-CS 'SMALL-CS)).
;;; KLUDGE: In fact, it doesn't seem to deal with DEFTYPEs at all. Perhaps
;;; it needs a more mnemonic name. -- WHN 19991204
(defun structure-type-p (type)
  (and (symbolp type)
       (let ((classoid (find-classoid type nil)))
         (and classoid
              (not (condition-classoid-p classoid))
              (defstruct-classoid-p classoid)))))

;;; Symbol contruction utilities
(defun pkg-format-symbol (package format-string &rest format-arguments)
  ;; It's unclear to me why ignoring package locks here is a good thing.
  (symbolicate! package (apply #'format nil format-string format-arguments)))
;; Like the preceding, but always use PCL package, and override the package lock
;; in a more elegant way than using WITHOUT-PACKAGE-LOCKS.
(defun pcl-symbolicate (&rest things)
  (apply #'symbolicate! #.(find-package "SB-PCL") things))

(defun condition-type-p (type)
  (and (symbolp type)
       (condition-classoid-p (find-classoid type nil))))


(defun set-funcallable-instance-function (fin new-value)
  (declare (type function new-value))
  ;; It's not worth bothering to teach the compiler to efficiently transform
  ;; a type test involving FUNCALLABLE-STANDARD-OBJECT, not the least
  ;; of the problems being that the type isn't known during make-host-2.
  #-sb-xc-host
  (unless (and (function-with-layout-p fin)
               (logtest (layout-flags (%fun-layout fin))
                        +pcl-object-layout-flag+))
    (error 'type-error :datum fin :expected-type 'funcallable-standard-object))
  (setf (%funcallable-instance-fun fin) new-value))


;;; A closure genesis can make: its function is named (TEMPLATE VARS . NAME)
;;; and may close over VARS.  The host only records VARS' values: it never
;;; calls it.
(defmacro template-lambda ((&rest name) (&rest vars) lambda-list &body body)
  #+sb-xc-host (declare (ignore lambda-list body))
  #+sb-xc-host
  `(make-host-function '(template ,vars ,@name) ,(and vars `(vector ,@vars)) #'error)
  #-sb-xc-host
  `(named-lambda (template ,vars ,@name) ,lambda-list ,@body))
;;; #'NAME, which genesis can write
(defmacro !global-function (name)
  #+sb-xc-host `(host-global-function ',name)
  #-sb-xc-host `#',name)

;;; Set first in cold init (!PCL-GLOBALS-COLD-INIT); a hash table gets
;;; bridge PCL's entries too.
#+sb-xc-host (defvar *cold-init-globals* nil) ; (name form), latest first
(defmacro define-cold-init-global (name form)
  `(progn
     #+sb-xc-host (push '(,name ,form) *cold-init-globals*)
     (define-load-time-global ,name
       ;; (the host lacks some of the target's options; FORM keeps them)
       ,(or #+sb-xc-host
            (when (typep form '(cons (eql make-hash-table)))
              `(sb-impl::make-system-hash-table ,@(cdr form)))
            form))))

;;; The cross-compiler only learns of %METHOD-FUNCTION from pre-warm.lisp,
;;; too late for bridge PCL.
#+sb-xc-host
(progn
(let ((dd (sb-kernel::make-dd-with-alternate-metaclass
           :class-name '%method-function :slot-names '(fast-function)
           :superclass-name 'function :metaclass-name 'sb-kernel:static-classoid
           :metaclass-constructor 'sb-kernel::make-static-classoid
           :dd-type 'sb-kernel:funcallable-structure)))
  (sb-kernel::%compiler-defstruct dd (sb-kernel::!inherits-for-structure dd)))
(defstruct (host-method-function (:include host-funcallable)
                                 (:constructor %make-host-method-function (fast-function)))
  fast-function)
(defun %make-method-function (fast-function)
  (host-function-closure (%make-host-method-function fast-function)))
(defun %method-function-p (x) (host-method-function-p (host-funcallable-record x)))
(deftype %method-function () '(satisfies %method-function-p))
(defun %method-function-fast-function (x)
  (host-method-function-fast-function (host-funcallable-record x)))
) ; end PROGN

;;; When given a funcallable instance, SET-FUN-NAME *must* side-effect
;;; that FIN to give it the name. When given any other kind of
;;; function SET-FUN-NAME is allowed to return a new function which is
;;; "the same" except that it has the name.
;;;
;;; In all cases, SET-FUN-NAME must return the new (or same)
;;; function. (Unlike other functions to set stuff, it does not return
;;; the new value.)
;; This is an absolutely terrible name for a function which both assigns
;; the name slot of a function, and _sometimes_ binds a name to a function.
#-sb-xc-host
(defun set-fun-name (fun new-name)
  "Set the name of a compiled function object. Return the function."
  (when (valid-function-name-p fun)
    (setq fun (fdefinition fun)))
  (typecase fun
    (%method-function fun)
    ;; a closure potentially becomes a different closure
    (closure (setq fun (set-closure-name fun t new-name)))
    (t (setf (%fun-name fun) new-name)))
  ;; Fixup name-to-function mappings in cases where the function
  ;; hasn't been defined by DEFUN.  (FIXME: is this right?  This logic
  ;; comes from CMUCL).  -- CSR, 2004-12-31
  ;;
  ;; Now, given this logic is somewhat suspect to begin with, and is the final
  ;; remaining contributor to the immortalization of EQL-specialized methods,
  ;; I'm going to say that we don't create an fdefn for anything
  ;; whose specializers are not symbols.
  ;; Otherwise, adding+removing N methods named
  ;;  (SLOW-METHOD BLAH ((EQL <HAIRY-LIST-OBJECT>)))
  ;; makes them all permanent because FDEFNs are compared by name EQUALity,
  ;; so each gets its own FDEFN. This is bad, and pretty much useless anyway.
  (when (and (consp new-name)
             (or (eq (car new-name) 'slot-accessor)
                 (and (member (car new-name) '(slow-method fast-method))
                      ;; name is: ({SLOW|FAST}-METHOD root <qual>* spec+)
                      (every #'symbolp (car (last new-name))))))
    (setf (fdefinition new-name) fun))
  fun)
;;; Only the names of functions that genesis writes matter.
#+sb-xc-host
(defun set-fun-name (fun new-name)
  (let ((record (host-function-record fun)))
    (when record (setf (host-function-fun-name record) new-name)))
  fun)

;;; This definition is for interpreted code.
;;; FIXME: (1) is EXPLICIT-CHECK really doing anything here?
;;;        (2) why isn't this named STANDARD-OBJECT-P?
(defun pcl-instance-p (x) (declare (explicit-check)) (%pcl-instance-p x))

(sb-impl:define-thread-local *compiling-optimized-constructor* nil)
(sb-impl:define-thread-local *rebound-effective-method-gensyms*)
(sb-impl:define-thread-local *typecheck-stack* nil)
(sb-impl:define-thread-local *allow-forward-referenced-classes-in-cpl-p* nil)
(sb-impl:define-thread-local *in-obsolete-instance-trap* nil)

;;; These are used to communicate the method name and lambda-list to
;;; MAKE-METHOD-LAMBDA-INTERNAL.
(sb-impl:define-thread-local *method-name* nil)
(sb-impl:define-thread-local *method-lambda-list* nil)
