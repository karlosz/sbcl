;;;; Running PCL's own bootstrap code on the host, so that genesis can dump
;;;; the objects it builds.
;;;;
;;;; PCL's construction code (src/pcl/ecd.lisp, defs.lisp, class-init.lisp) is
;;;; loaded into the host unmodified, over a small substrate:
;;;;
;;;;  - PCL objects are host proxies: HOST-INSTANCE (a standard instance),
;;;;    a host closure with a HOST-FIN record (a funcallable standard
;;;;    instance, callable on the host like the target's) and the
;;;;    cross-compiler's layouts.  Genesis turns them into the corresponding
;;;;    target objects without knowing anything about PCL.
;;;;
;;;;  - Closures are made of templates, and what else the target must make
;;;;    itself it makes when it needs it (prototypes), or first of all
;;;;    (hash tables: DEFINE-COLD-INIT-GLOBAL).
;;;;
;;;;  - It lives in SB-PCL, and runs PCL's files as make-host-1 compiles and
;;;;    loads them, as any of the cross-compiler's.  CL's names that PCL
;;;;    defines are SB-XC's (*PCL-SHADOWS*, set-up-cold-packages.lisp).

(in-package "SB-PCL")

;;;; Proxies (their structures are the cross-compiler's: cross-pcl.lisp)

;;; A generic function's own function is the target's: the host's calls are
;;; of the function that had its name (ENSURE-GENERIC-FUNCTION)
(defun host-make-funcallable (record)
  (let ((closure (lambda (&rest args)
                   (apply (or (and (host-fin-p record) (host-fin-host-function record))
                              (host-funcallable-function record)
                              (error "host PCL: funcallable object without a function"))
                          args))))
    (push closure *host-funcallable-closures*)
    (setf (gethash closure *host-funcallables*) record)
    closure))

;;; %METHOD-FUNCTION: the target's structure, as the cross-compiler knows it
;;; once it compiles pre-warm.lisp's !DEFSTRUCT-WITH-ALTERNATE-METACLASS
;;; (host PCL builds before then), and the host's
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
  (host-make-funcallable (%make-host-method-function fast-function)))
(defun %method-function-p (x) (host-method-function-p (host-funcallable-record x)))
(deftype %method-function () '(satisfies %method-function-p))
(defun %method-function-fast-function (x)
  (host-method-function-fast-function (host-funcallable-record x)))

;;; A layout of a PCL class: the cross-compiler's LAYOUT structure, made by
;;; host PCL (MAKE-LAYOUT)
(defun host-wrapper-p (x)
  (and (typep x 'sb-kernel:layout)
       (sb-kernel::standard-classoid-p (sb-kernel:layout-classoid x))))

;;;; The substrate.  These definitions replace the target ones (low.lisp,
;;;; wrapper.lisp and the allocation functions of class-init.lisp).  (Of
;;;; low.lisp's operators on instances, the cross-compiler's copy works on
;;;; proxies: src/code/cross-pcl.lisp.)

;;; Function names are the target's business; the host keeps those of the
;;; functions genesis writes
(defun set-fun-name (fun new-name)
  (let ((record (host-function-record fun)))
    (when record (setf (host-function-fun-name record) new-name)))
  fun)

(defun !boot-make-wrapper (length name &optional (bitmap sb-kernel::+layout-all-tagged+))
  ;; A class whose classoid exists already (T, FUNCTION,
  ;; CONDITION, STRUCTURE-OBJECT, ...) uses that classoid's layout.  The
  ;; cross-compiler's classoid of a class of the meta-braid (class-init.lisp),
  ;; which cross-compiled code may refer to, becomes the class's.
  (let ((found (sb-kernel:find-classoid name nil)))
    (when (and found (not (typep found 'sb-kernel:standard-classoid)))
      (return-from !boot-make-wrapper (sb-kernel:classoid-layout found))))
  ;; its type, to the host (cross-pcl.lisp, which has CL's names' already)
  (unless (or (eq (cl:symbol-package name) (find-package "SB-XC"))
              (cl:find-class name nil))
    (define-host-pcl-class-type name))
  ;; like the target's: a fresh STANDARD-CLASSOID, not entered in its cell
  (make-layout (hash-layout-name name)
               (or (sb-kernel:find-classoid name nil)
                   (sb-kernel:make-standard-classoid :name name))
               :length length :bitmap bitmap :invalid nil
               ;; as MAKE-LAYOUT is called in wrapper.lisp
               :flags (logior sb-kernel::+pcl-object-layout-flag+
                              sb-kernel::+strictly-boxed-flag+)))

(defun allocate-standard-funcallable-instance (wrapper name)
  (declare (ignore name))
  (let* ((record (%make-host-fin wrapper (make-array (sb-kernel:layout-length wrapper)
                                                     :initial-element +slot-unbound+)
                                 ;; SXHASH: as quasi-random as the target's,
                                 ;; but the same in every build
                                 (logand (sb-impl::murmur3-fmix-word
                                          (1+ (hash-table-count *host-funcallables*)))
                                         sb-xc:most-positive-fixnum)))
         (fin (host-make-funcallable record)))
    (setf (host-funcallable-function record) (!unset-funcallable-instance-function fin))
    fin))

;;; PCL's classes, as (name . class)
(defun host-pcl-classes ()
  (let ((cells nil))
    ;; (a cell is SB-XC's name's and its CL namesake's)
    (do-all-symbols (s)
      (let ((cell (sb-int:info :type :classoid-cell s)))
        (when (and cell (sb-kernel:classoid-cell-pcl-class cell))
          (pushnew cell cells))))
    (sort (mapcar (lambda (cell)
                    (cons (sb-kernel::classoid-cell-name cell)
                          (sb-kernel:classoid-cell-pcl-class cell)))
                  cells)
          #'string< :key (lambda (x) (host-symbol-sort-key (car x))))))


;;; A method combination's set of generic functions; the target's hashes
;;; them, so cold init makes it (!FINISH-GENESIS-BRAID).
(defstruct (host-gf-hashset (:constructor make-gf-hashset ())) (members nil))
(defun add-to-weak-hashset (key set) (pushnew key (host-gf-hashset-members set)))
(defun remove-from-weak-hashset (key set)
  (setf (host-gf-hashset-members set) (remove key (host-gf-hashset-members set))))
(defun weak-hashset-memberp (key set) (member key (host-gf-hashset-members set)))

;;;; Target operators that the host lacks

;;; ... and the target's functions and variables that PCL proper's code
;;; mentions, which host PCL never calls or reads
(declaim (ftype function
                sb-kernel:%fun-layout (setf sb-kernel:%fun-layout)
                (setf sb-kernel:%funcallable-instance-info) (setf sb-kernel:%instance-layout)
                sb-kernel:%pcl-instance-p sb-impl::%putf sb-c::%structure-is-a
                sb-kernel:find-caller-frame sb-kernel:fsc-instance-hash
                sb-kernel:function-with-layout-p sb-c::%odd-key-args-error
                sb-impl::instance-sxhash sb-kernel::layout-slot-mapper
                sb-vm:list-allocated-objects sb-sys:nlx-protect
                sb-kernel::raw-slot-data-accessor-fun search-struct-slot-name-vector
                %make-ctor ctor-type ctor-class-or-name ctor-class (setf ctor-class)
                ctor-initargs ctor-state (setf ctor-state) ctor-safe-p)
         (special sb-impl::*ignored-package-locks*))

;;; Dispatch functions and the like, generated while the host runs PCL, are
;;; the host's, and SB-XC:COMPILE makes the target's of the same code.
(defun pcl-compile (expr safety)
  (declare (ignore safety))
  (multiple-value-bind (name closure-name parameters closure-fun-name)
      (host-pcl-cold-compile expr)
    (flet ((target-only (&rest args)
             (declare (ignore args))
             (error "host PCL: ~S is the target's only" name)))
      (if closure-name
          ;; the closures it makes are the target's closures of CLOSURE-NAME
          ;; over the same values
          (make-host-function
           name nil
           (lambda (&rest arguments)
             (set-fun-name (make-host-function closure-name
                                               (mapcar #'cons parameters arguments)
                                               #'target-only)
                           closure-fun-name)))
          (set-fun-name (make-host-function name nil #'target-only)
                        (and (typep expr '(cons (eql sb-int:named-lambda) (cons t list)))
                             (second expr)))))))

;;;; Loading target sources into the host

;;; PCL's macros of CLOS's names (SB-XC:DEFMACRO, boot.lisp's) are the host's:
;;; the cross-compiler's
(defun host-pcl-clos-macro (name)
  (let ((expander (sb-int:info :function :macro-function name)))
    (setf (cl:macro-function name) (lambda (form env) (funcall expander form env)))))
;;; ... while host PCL runs PCL's DEFMETHODs, DEFGENERICs and
;;; DEFINE-METHOD-COMBINATIONs: on the host otherwise they are host code's,
;;; or queue PCL proper's (cross-early.lisp).
;;; FUNCTION's call as host PCL, not the cross-compiler (CROSS-COMPILING-P),
;;; whenever host PCL runs: what the host compiles of it warns as host code,
;;; not as the file's being cross-compiled, and the code host PCL makes has
;;; its own gensyms (SB-XC:GENSYM)
(defun call-as-host-pcl (function)
  (let* ((names '(sb-xc:defmethod sb-xc:defgeneric sb-xc:define-method-combination))
         (saved (mapcar #'cl:macro-function names))) ; (not SB-XC's)
    (mapc #'host-pcl-clos-macro names)
    (unwind-protect
         (handler-bind ((warning #'muffle-warning))
           (cl:with-compilation-unit (:override t) ; (the host's)
             (let ((sb-xc:*features* (remove :sb-xc sb-xc:*features*))
                   ;; (for the debugger: PCL's objects are circular)
                   (*print-circle* t) (*print-length* 6) (*print-level* 3))
               (funcall function))))
      (loop for name in names for f in saved
            do (setf (cl:macro-function name) f)))))
;;; Inform the cross-compiler how to expand PCL's macros (and its
;;; WITH-SLOTS and WITH-ACCESSORS, of CLOS's names) using the host's until
;;; their files are themselves cross-compiled, as src/code/macros.lisp does
;;; for DEFMACRO's: the DEFMETHODs of the files before them expand into them
(defun install-pcl-macros ()
  (flet ((install (symbol)
           (let ((expander (cl:macro-function symbol)))
             (when (and expander (not (sb-xc:macro-function symbol)))
               (setf (sb-xc:macro-function symbol)
                     (lambda (form env) (funcall expander form env)))))))
    (do-symbols (symbol "SB-PCL")
      (when (eq (cl:symbol-package symbol) (find-package "SB-PCL"))
        (install symbol)))
    (dolist (string sb-cold::*pcl-shadows*)
      (install (find-symbol string "SB-XC")))))
;;; PCL proper's classes, generic functions and methods, as the cross-compiler
;;; is built (fixup.lisp, once PCL proper has defined them).  What the host
;;; compiles of them warns as host code: their methods' bodies are the
;;; cross-compiler's.
(defun host-pcl-build-proper ()
  (call-as-host-pcl #'host-pcl-build-proper-1)
  (proclaim-dispatch-gfs))
(defun host-pcl-build-proper-1
    (&aux ;; the cross-compiler's, as make-host-2 sets it, which PCL's
          ;; code consults (REAL-ADD-METHOD ...)
          (sb-c::*policy*
           (sb-c::make-policy (loop for i below sb-c::n-policy-primary-qualities
                                    sum (ash #b01 (* i 2)))))
          ;; what loading PCL proper's files recorded
          (records (reverse (shiftf sb-cold::*host-pcl-record* nil))))
  (build-dispatch (append (mapcan #'dispatch-accessor-forms
                                  (reverse *!early-class-definitions*)) ; (in defs.lisp's order)
                          (loop for (kind nil form) in records
                                append (dispatch-forms kind form))))
  (install-pcl-macros)
  (make-pcl-definitions records))

;;; The rest of PCL's bootstrap, as make-host-2 ends (make-host-2.lisp)
(defun host-pcl-build ()
  (call-as-host-pcl #'host-pcl-build-1))
(defun host-pcl-build-1 ()
  (run-pass-2)
  (format t "~&; host PCL: ~D classes~%" (length (host-pcl-classes))))
