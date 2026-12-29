;;;; Parts of the system that a program can be built without. The analysis
;;;; can't find that out: ERROR really refers to the debugger, which refers
;;;; to the evaluator. So the functions by which a part is entered are
;;;; replaced, unless the program itself calls one of them.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-DELIVER")

(defun no-op (&rest arguments)
  (declare (ignore arguments))
  nil)

(defun no-values (&rest arguments)
  (declare (ignore arguments))
  (values))

;;; Replacements for the functions that know the names of all characters

(defconstant-eqx +char-names+
    '#.(append (loop for code to 160
                     for name = (char-name (code-char code))
                     unless (or (graphic-char-p (code-char code)) (null name))
                     collect (cons name code))
               (list (cons "Space" 32))
               (loop for name in '("Linefeed" "Escape" "Null" "Bell" "Delete")
                     collect (cons name (char-code (name-char name)))))
  #'equal)

(defun base-char-name (char)
  (or (car (rassoc (char-code char) +char-names+))
      (format nil "U~X" (char-code char))))

(defun base-name-char (name)
  (let* ((name (string name))
         (entry (assoc name +char-names+ :test #'string-equal)))
    (cond (entry (code-char (cdr entry)))
          ((and (> (length name) 1) (char-equal (char name 0) #\U))
           (let ((code (parse-integer name :start (if (char= (char name 1) #\+) 2 1)
                                           :radix 16 :junk-allowed t)))
             (and code (< -1 code char-code-limit) (code-char code)))))))

(define-condition part-missing (error)
  ((name :initarg :name :reader part-missing-name)
   (part :initarg :part :reader part-missing-part))
  (:report (lambda (condition stream)
             (format stream "~A was called, but this program was delivered without it. ~
                             Use :KEEP '(:~A)."
                     (part-missing-name condition) (part-missing-part condition)))))

(defun make-stub (name part)
  (let ((name (princ-to-string name)) (part (string part)))
    (lambda (&rest arguments)
      (declare (ignore arguments))
      (error 'part-missing :name name :part part))))

;;; Each part, then functions, each a name or a list of name and replacement
(defparameter *parts*
  '(;; The rest of the compiler is found by COMPILER-CUTS.
    (:compiler
     compile compile-file disassemble sb-kernel::%compiler-defstruct
     ;; These are called in normal operation, for the compiler.
     (sb-c::record-macroexpand-source-path no-op)
     (sb-c:%compiler-defun no-values)
     (sb-kernel::preinform-compiler-about-accessors no-op)
     (sb-disassem::get-random-tn-name no-op))
    (:evaluator
     eval sb-impl::%simple-eval sb-impl::eval-tlf sb-int:simple-eval-in-lexenv
     sb-eval:eval-in-native-environment sb-eval::eval-in-environment
     sb-int:make-macro-lambda load require)
    (:names)
    ;; Making and changing classes, generic functions and methods
    (:class-definition
     sb-mop:ensure-class sb-mop:ensure-class-using-class sb-pcl::load-defclass
     sb-pcl::ensure-non-standard-class sb-pcl::ensure-deffoo-class
     ensure-generic-function sb-mop:ensure-generic-function-using-class
     sb-pcl::load-defmethod sb-pcl::load-defgeneric
     add-method remove-method sb-pcl::real-add-method sb-pcl::real-remove-method
     sb-pcl::same-specializer-p sb-pcl:make-specializer-form-using-class
     sb-mop:add-direct-method sb-mop:remove-direct-method
     sb-mop:add-direct-subclass sb-mop:remove-direct-subclass
     sb-mop:validate-superclass sb-pcl::invalid-superclass
     sb-mop:add-dependent sb-mop:remove-dependent
     sb-mop:finalize-inheritance sb-mop:compute-class-precedence-list
     sb-mop:compute-slots sb-mop:compute-effective-slot-definition
     sb-mop:effective-slot-definition-class sb-mop:direct-slot-definition-class
     sb-mop:find-method-combination)
    ;; These read the debug info, which NEEDED-DEBUG-INFO leaves out.
    (:debug-info
     (sb-di:error-context no-op)
     (sb-debug:print-backtrace no-values) (sb-debug:map-backtrace no-op))
    (:external-formats)
    (:character-names (char-name base-char-name) (name-char base-name-char))))

;;; Calls that need a part, besides those of the functions above. Calls of the
;;; alien functions remain only where the type isn't known to the compiler. Those
;;; for :NAMES can return a symbol to which nothing refers.
(defparameter *more-entries*
  '((:compiler load sb-alien:alien-funcall sb-alien::alien-funcall-into
     asdf:operate asdf:oos asdf:load-system asdf:load-systems asdf:compile-system
     asdf:require-system asdf:make)
    (:evaluator sb-alien:deref sb-alien::%set-deref sb-alien:slot sb-alien::%set-slot
     sb-alien::%alien-value sb-alien::naturalize sb-alien::deport
     sb-alien::deport-alloc)
    (:class-definition sb-kernel::%define-condition)
    (:names intern sb-impl::intern2 find-symbol sb-impl::find-symbol2 find-all-symbols
     read read-preserving-whitespace read-from-string sb-impl::%read-from-string
     sb-impl::%read-from-string/safe read-delimited-list
     sb-impl::package-iter-step apropos-list)))

;;; What the compiler makes of a call, and what the program has
(defparameter *source-names*
  '((sb-impl::intern2 . intern) (sb-impl::find-symbol2 . find-symbol)
    (sb-impl::%read-from-string . read-from-string)
    (sb-impl::%read-from-string/safe . read-from-string)
    (sb-impl::package-iter-step . do-symbols)))

;;; The part on the left makes no sense without that on the right.
(defparameter *implied-parts*
  '((:compiler . :evaluator) (:evaluator . :names) (:evaluator . :class-definition)))

;;;; The compiler

;;; A function is the compiler's if its name is in one of these packages. For one that
;;; has no name of its own, such as a method, it's the package it was compiled in.
(defparameter *compiler-packages*
  (list "SB-C" "SB-REGALLOC" "SB-ASSEM" "SB-DISASSEM"
        (package-name sb-assem::*backend-instruction-set-package*)))

;;; Everything that leads to this function is left out.
(defparameter *compiler-core* 'sb-c::compile-component)

;;; But the interpreter needs these.
(defparameter *interpreter-needs*
  '(sb-c::%proclaim sb-c::process-decls sb-c::ir1-convert-combination-args
    sb-c::funcall-in-macrolet-lexenv))

(defun compiler-code-p (code)
  (let* ((name (code-name code))
         (symbol (if (typep name '(cons (member setf macro-function sb-impl::type-expander
                                         specialized-xep)))
                     (second name)
                     name))
         (package (if (and symbol (symbolp symbol))
                      (symbol-package symbol)
                      (sb-c::compiled-debug-info-package (%code-debug-info code)))))
    (and package
         (member (package-name package) *compiler-packages* :test #'string=))))

;;; The code of the functions that CODE calls. In a macro they are symbols, since its
;;; expansion calls them, which takes the interpreter.
(defun callees (code)
  (let ((macro-p (and (typep (code-name code) '(cons (eql macro-function)))
                      (not (without-p :evaluator))))
        (callees '()))
    (labels ((visit (x)
               (typecase x
                 (fdefn (visit (fdefn-fun x)))
                 (simple-fun (push (fun-code-header x) callees))
                 (cons (when macro-p (visit (car x)) (visit (cdr x))))
                 (symbol
                  (when (and macro-p (fboundp x))
                    (visit (or (macro-function x) (%symbol-function x))))))))
      (loop for i from sb-vm:code-constants-offset below (code-header-words code)
            do (visit (code-header-ref code i))))
    callees))

(defun reachable (list function)
  "Return a table of the members of LIST and what repeated calls of FUNCTION return."
  (let ((table (make-hash-table :test 'eq)))
    (loop while list
          do (let ((x (pop list)))
               (unless (gethash x table)
                 (setf (gethash x table) t)
                 (setq list (append (funcall function x) list)))))
    table))

;;; The compiler's functions that a program without it doesn't have, and the names of
;;; those that other code uses. What other code uses stays, with what that uses, unless
;;; it leads to the core: much of the compiler is useful to others, such as the parser
;;; of lambda lists. The rest is only in tables: transforms, templates and the like.
(defun compiler-cuts ()
  (flet ((map-code (function)
           (sb-vm:map-allocated-objects
            (lambda (x type size)
              (declare (ignore size))
              (when (and (= type sb-vm:code-header-widetag) (plusp (code-n-entries x)))
                (funcall function x)))
            :all))
         (code (name) (fun-code-header (%symbol-function name))))
    (let ((compiler (make-hash-table :test 'eq))
          (callers (make-hash-table :test 'eq))
          ;; Calls of static functions don't refer to the FDEFN, and VALID-FUNCTION-NAME-P
          ;; has its functions in a list.
          (entries (remove-if-not
                    #'compiler-code-p
                    (append (map 'list #'code sb-vm:+static-fdefns+)
                            (loop for (nil . function) in sb-impl::*valid-fun-names-alist*
                                  collect (fun-code-header function))))))
      (map-code (lambda (code)
                  (when (compiler-code-p code) (setf (gethash code compiler) t))))
      (map-code (lambda (code)
                  (cond ((gethash code compiler)
                         (dolist (callee (callees code)) (push code (gethash callee callers))))
                        ((neq (sb-c::compiled-debug-info-package (%code-debug-info code))
                              #.*package*)
                         (dolist (callee (callees code))
                           (when (gethash callee compiler) (pushnew callee entries)))))))
      (let* ((core (reachable (list (code *compiler-core*)) (lambda (x) (gethash x callers))))
             (kept (reachable (append (unless (without-p :evaluator)
                                       (mapcar #'code *interpreter-needs*))
                                      (remove-if (lambda (x) (gethash x core)) entries))
                              (lambda (x)
                                (remove-if-not (lambda (y)
                                                 (and (gethash y compiler)
                                                      (not (gethash y core))))
                                               (callees x))))))
        (values (loop for x being each hash-key of compiler
                      unless (gethash x kept) collect x)
                (loop for x in entries
                      unless (gethash x kept) collect (code-name x)))))))

(defun part-entries (part)
  (append (mapcar (lambda (item) (if (consp item) (car item) item))
                  (cdr (assoc part *parts*)))
          (cdr (assoc part *more-entries*))
          (when (eq part :compiler) (nth-value 1 (compiler-cuts)))))

;;; How many values FUNCTION returns according to its derived type, NIL if it
;;; doesn't return, T if that isn't known
(defun value-count (function)
  (let* ((type (%simple-fun-type (%fun-fun function)))
         (values (if (consp type) (third type) '*)))
    (cond ((eq values nil) nil)
          ((typep values '(cons (eql values)))
           (let ((end (position '&optional values)))
             (if (and end (null (nthcdr (1+ end) values))) (1- end) t)))
          (t t))))

;;; Compiled calls rely on the derived type: a caller doesn't look at how many
;;; values it got if that is fixed.
(defun check-replacement (name old new)
  (let ((old (value-count old)) (new (value-count new)))
    (unless (or (null new) (eq old t) (eql old new))
      (error "The replacement of ~S must return ~D value~:P like the original."
             name old))))

(defun compute-cuts (without)
  (setq *cuts* (make-hash-table :test 'equal))
  (when (memq :compiler without)
    (dolist (code (compiler-cuts))
      (dotimes (i (code-n-entries code))
        (let* ((function (%code-entry-point code i))
               (name (%simple-fun-name function))
               (stub (make-stub name :compiler)))
          (setf (gethash function *cuts*) stub)
          (when (legal-fun-name-p name) (setf (gethash name *cuts*) stub))))))
  (dolist (part without)
    (dolist (item (cdr (assoc part *parts*)))
      (destructuring-bind (name &optional replacement) (ensure-list item)
        (let ((old (%symbol-function name))
              (new (cond (replacement
                          (check-replacement name (fdefinition name) (fdefinition replacement))
                          (%symbol-function replacement))
                         (t (make-stub name part)))))
          (setf (gethash name *cuts*) new)
          (when (simple-fun-p old) (setf (gethash old *cuts*) new)))))))
