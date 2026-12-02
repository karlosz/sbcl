;;;; Writing what host PCL built (src/cold/host-pcl.lisp) into the cold core.
;;;;
;;;; This knows how to write the host's proxies as target objects, and
;;;; nothing about PCL: PCL objects come out the way PCL's own code, run on
;;;; the host, made them.  What only the target can make (a hash table, a
;;;; weak pointer) is an error: the target makes such objects instead
;;;; (DEFINE-COLD-INIT-GLOBAL).
;;;;
;;;; As host PCL's build ends, HOST-PCL-DUMP-OBJECTS walks what it built
;;;; and writes it into the fasl of src/pcl/host-pcl-objects.lisp, as calls
;;;; of HOST-PCL-OP (genesis.lisp); genesis makes them as it loads the file,
;;;; once the object files are loaded, finding
;;;; what it has made of them already (layouts, classoids, method functions,
;;;; global functions) by name.

(in-package "SB-FASL")

;;;; The writer, as host PCL's build ends: HP-DUMP-OBJECT, by which the
;;;; cross-compiler's dumper writes host PCL's objects
;;;; (SB-C::*XC-DUMP-OBJECT*), as HOST-PCL-OP's operations or structures.  An
;;;; object is made where the dumper first meets it, and in the fasl's table
;;;; from then on, and filled in later (*HP-FILLS*), so its graph's cycles
;;;; are table references; the dumper writes the rest (conses, vectors,
;;;; constants, template closures, types) as it writes any.

(defvar *hp-fasl*)                      ; the fasl-output
;;; The empty vector: one, as hosts may make one or more of their #()s
(defvar *hp-empty-vector* (vector))
;;; How many of SB-XC:GENSYM's symbols are written so far, which are
;;; numbered again in that order: hosts make different numbers of them.
(defvar *hp-gensym-count*)
(defun hp-numbered-gensym-p (x)
  (and (symbolp x) (not (cl:symbol-package x))
       (let ((name (symbol-name x)))
         (and (plusp (length name)) (digit-char-p (char name (1- (length name))))))))
(defvar *hp-fills*)                     ; functions that dump the fills, last first

;;; Dump the operation OP (a keyword) on ARGS (a list, as there may be more
;;; than any host's call can take); its value is pushed, if PUSHP
(defun hp-op (pushp op args)
  (let ((file *hp-fasl*))
    (sb-c::sub-dump-object 'host-pcl-op file)
    (sb-c::sub-dump-object op file)
    (dolist (arg args) (sb-c::sub-dump-object arg file))
    (if pushp
        (sb-c::dump-fop 'fop-funcall file (1+ (length args)))
        (sb-c::dump-fop 'fop-funcall-for-effect file (1+ (length args))))))
;;; X, which was just made: in the fasl's table from now on, and filled in
;;; by FILL later; true, as HP-DUMP-OBJECT returns for what it dumps
(defun hp-save (x &optional fill)
  (sb-c::eq-save-object x *hp-fasl*)
  (when fill (push fill *hp-fills*))
  t)
;;; X, made by OP on ARGS
(defun hp-alloc (x fill op &rest args)
  (hp-op t op args)
  (hp-save x fill))

;;; X, a structure, with its tagged slots NIL, set later: true, as
;;; HP-DUMP-OBJECT returns
(defun hp-dump-structure (x)
  (let* ((length (sb-kernel:%instance-length x))
         (layout (sb-kernel:%instance-layout x))
         (bitmap (sb-kernel:layout-bitmap layout)))
    (loop for index from sb-vm:instance-data-start below length
          do (sb-c::sub-dump-object (if (logbitp index bitmap)
                                        nil
                                        (sb-kernel:%raw-instance-ref/word x index))
                                    *hp-fasl*))
    (sb-c::dump-non-immediate-object layout *hp-fasl*)
    (sb-c::dump-fop 'fop-struct *hp-fasl* length)
    (hp-save x (lambda () (hp-fill-structure x)))))
;;; Set those that are not NIL, X being in the table, to their values, or
;;; VALUE-OF's of their indices
(defun hp-fill-structure (x &optional value-of)
  (let ((bitmap (sb-kernel:layout-bitmap (sb-kernel:%instance-layout x))))
    (loop for index from sb-vm:instance-data-start below (sb-kernel:%instance-length x)
          for value = (and (logbitp index bitmap)
                           (if value-of
                               (funcall value-of index)
                               (sb-kernel:%instance-ref x index)))
          when value
            do (sb-c::sub-dump-object value *hp-fasl*)
               (sb-c::dump-fop 'fop-structset *hp-fasl*
                               (gethash x (sb-c::fasl-output-eq-table *hp-fasl*)) index))))

;;; Something genesis cannot write: an object only cold init could make
(defun host-pcl-unwritable (x)
  (let ((*print-level* 3) (*print-length* 5) (*print-circle* t))
    (error "host PCL: genesis cannot write ~S~@[ (class ~S)~]"
           (sb-pcl::dispatch-printable x)
           (and (sb-pcl::host-instance-p x)
                (ignore-errors (class-name x))))))

;;; X, if it is one of host PCL's objects (SB-C::*XC-DUMP-OBJECT*), made by
;;; its operation: true, or false for what the dumper writes as it writes
;;; any
(defun hp-dump-object (x file)
  (typecase x
    ;; a mutex the cross-compiler's MAKE-MUTEX made (cross-misc.lisp)
    ((cons (eql :mock-mutex)) (hp-alloc x nil :mutex (second x)))
    ((simple-vector 0)
     (unless (eq x *hp-empty-vector*)
       (sb-c::sub-dump-object *hp-empty-vector* file)
       t))
    ((satisfies hp-numbered-gensym-p)
     (let ((new (make-symbol (format nil "~A~D"
                                     (string-right-trim "0123456789" (symbol-name x))
                                     (incf *hp-gensym-count*)))))
       (sb-c::dump-symbol new file)
       (setf (gethash x (sb-c::fasl-output-eq-table file))
             (gethash new (sb-c::fasl-output-eq-table file)))
       t))
    (function
     ;; (Names, which genesis looks functions up by as it loads them, are
     ;; copies: not shared with what may be written yet, which the dumper
     ;; would patch in later.)
     (cond ((sb-pcl::host-funcallable-record x) (hp-funcallable x))
           ((sb-pcl::host-function-record x)
            (hp-function x (sb-pcl::host-function-record x) file))
           (t (error "host PCL: not a function of its own: ~S" x))))
    ;; a standard instance, written as a structure (its layout and slot
    ;; vector)
    (sb-pcl::host-instance (hp-dump-structure x))
    ;; a layout: one of PCL's classes (a wrapper, its slots as host PCL set
    ;; them), or one of the cross-compiler's, as the dumper writes any
    (sb-kernel:layout
     (let ((pcl (sb-pcl::host-wrapper-p x))
           (classoid (sb-kernel:layout-classoid x)))
       (if pcl
           (hp-op t :layout
                  (list* (classoid-name classoid)
                         (sb-kernel:layout-depthoid x) (sb-kernel:layout-flags x)
                         (sb-kernel:layout-length x) (sb-kernel:layout-bitmap x)
                         ;; A class's current layout is the one of its name
                         ;; that compiled code refers to (TYPEP)
                         (eq x (sb-kernel:classoid-layout classoid))
                         ;; (its ancestors', made first)
                         (coerce (sb-kernel:layout-inherits x) 'list)))
           (sb-c::dump-layout x file))
       (hp-save x (lambda ()
                    (hp-op nil :layout-fill
                           (list x classoid (sb-kernel::layout-slot-table x)
                                 ;; (not a DD)
                                 (and pcl (sb-kernel::layout-%info x))))))))
    (sb-kernel:classoid (hp-dump-classoid x))
    ;; a method combination's generic functions (!FINISH-GENESIS-BRAID)
    (sb-pcl::host-gf-hashset
     (sb-c::sub-dump-object nil file)
     t)
    ;; the dumper's
    (sb-kernel:ctype nil)
    ((or sb-pcl::host-weak-pointer hash-table) (host-pcl-unwritable x))
    ;; a host instance of a target defstruct (SB-PCL::SLOT-INFO ...)
    (structure-object
     (when (sb-kernel:find-defstruct-description (type-of x) nil)
       (hp-dump-structure x)))))
;;; one of host PCL's own functions, as its RECORD says: a closure of a
;;; TEMPLATE-LAMBDA over the values of its variables, a method's or a
;;; condition's report function, or a global function
(defun hp-function (x record file)
  (let ((name (sb-pcl::host-function-name record)))
    (typecase name
      ((cons (member sb-pcl::template sb-pcl::fast-method sb-kernel::condition-report))
       (hp-op t :closure
              (list* (copy-tree name)
                     (copy-tree (sb-pcl::host-function-fun-name record))
                     (loop for (var . value) in (sb-pcl::host-function-values record)
                           collect (string var) collect value))))
      (t
       (sb-c::sub-dump-object (copy-tree name) file)
       (sb-c::dump-fop 'fop-known-fun file))))
  (hp-save x))
;;; a funcallable structure (%METHOD-FUNCTION: its fast function is its one
;;; slot), or instance, whose hash is its last slot or in its instructions
(defun hp-funcallable (x)
  (let* ((record (sb-pcl::host-funcallable-record x))
         (fin (sb-pcl::host-fin-p record))
         (info (if fin
                   (list (sb-pcl::host-fin-slots record)
                         #-executable-funinstances (sb-pcl::host-fin-hash record))
                   (list (sb-pcl::host-method-function-fast-function record)))))
    (hp-alloc x (lambda ()
                  (hp-op nil :funcallable-fill
                         (list* x
                                ;; its discriminating function, as host PCL left it
                                (sb-pcl::host-funcallable-function record)
                                (if fin
                                    (sb-pcl::host-fin-wrapper record)
                                    (sb-kernel:find-layout 'sb-pcl::%method-function))
                                info)))
              :funcallable (length info)
              (if fin (ldb (byte 32 0) (sb-pcl::host-fin-hash record)) 0))))
;;; The name of the predicate of the built-in class whose classoid is X
(defun hp-predicate-name (x)
  (let ((name (classoid-name x)))
    (if (member name '(t sb-kernel::random-class))
        'error
        (or (getf (cdr (assoc name sb-kernel::*builtin-classoids*)) :predicate)
            (sb-c::backend-type-predicate (sb-kernel::built-in-classoid-translation x))
            (error "host PCL: no predicate of ~S" name)))))
(defun hp-dump-classoid (x)
  (let ((name (classoid-name x)))
    (hp-alloc x (lambda ()
                  ;; as CTYPE-TO-CORE writes it, with its class and layout
                  (let ((dd (sb-kernel:find-defstruct-description (type-of x))))
                    (flet ((index (slot)
                             (sb-kernel:dsd-index (find slot (sb-kernel:dd-slots dd)
                                                        :key #'sb-kernel:dsd-name))))
                      (hp-fill-structure
                       x
                       (lambda (index)
                         (cond ((= index (index 'sb-kernel::subclasses)) nil)
                               ((and (typep x 'sb-kernel:built-in-classoid)
                                     (= index (index 'sb-kernel::predicate)))
                                (sb-pcl::host-global-function (hp-predicate-name x)))
                               (t (sb-kernel:%instance-ref x index))))))))
              ;; (one of its name: no other is reached)
              :classoid name (type-of x))))

;;; The target's variables in SB-PCL (those the cross-compiler knows), as
;;; host PCL set them: CLOS works as cold init begins, before the toplevel
;;; forms that would set them.  Others are for the target to set.
(defun host-pcl-globals ()
  (let ((result nil))
    (do-symbols (s "SB-PCL" (sort result #'string<))
      (when (and (eq (cl:symbol-package s) (find-package "SB-PCL"))
                 (boundp s)
                 (member (sb-int:info :variable :kind s) '(:special :global))
                 (not (assoc s sb-pcl::*cold-init-globals*))
                 (not (eq s 'sb-pcl::*built-in-classes*))) ; its prototypes
        (pushnew s result)))))

;;; The generic functions PCL's definitions made on the host
(defun host-pcl-generic-functions ()
  (let ((result nil))
    (sb-pcl::map-host-funcallables
     (lambda (fin record)
       (when (and (sb-pcl::host-fin-p record)
                  (sb-pcl::standard-generic-function-p fin)
                  (sb-xc:slot-boundp fin 'sb-pcl::name)) ; not anonymous
         (push fin result))))
    (nreverse result)))

;;; TABLE's entries, as (key value ...), sorted by a string of each key: of
;;; its symbols and integers, of the names of its classes and layouts, and
;;; for any other instance or structure, of its class's.  No two keys may
;;; have one string, as their order would be the host's.
(defun hp-key-string (key)
  (cond ((symbolp key) (sb-pcl::host-symbol-sort-key key))
        ((integerp key) (format nil "~D" key))
        ((consp key)
         (concatenate 'string "(" (hp-key-string (car key)) " . " (hp-key-string (cdr key)) ")"))
        ((sb-pcl::host-pcl-instance-p key)
         (if (sb-pcl::classp key)
             (concatenate 'string "class " (hp-key-string (class-name key)))
             (concatenate 'string "a " (hp-key-string (sb-pcl::dispatch-class-name-of key)))))
        ((typep key 'sb-kernel:layout)
         (concatenate 'string "layout "
                      (hp-key-string (sb-kernel::layout-classoid-name key))))
        ((typep key 'structure-object)
         (concatenate 'string "a " (hp-key-string (type-of key))))
        (t (error "host PCL: can't sort a table by ~S" (sb-pcl::dispatch-printable key)))))
(defun hp-table-entries (table)
  (let ((entries nil))
    (maphash (lambda (key value) (push (list (hp-key-string key) key value) entries)) table)
    (setq entries (sort entries #'string< :key #'first))
    (loop for (entry next) on entries
          when (and next (string= (first entry) (first next)))
            do (error "host PCL: two keys of a table sort as ~S" (first entry)))
    (loop for (nil key value) in entries collect key collect value)))

(defun host-pcl-dump-objects (file)
  (let ((*hp-fasl* file)
        (*hp-gensym-count* 0)
        (sb-c::*xc-dump-object* #'hp-dump-object))
    (host-pcl-write-1))
  (sb-c::sub-dump-object nil file))
(defun host-pcl-write-1 ()
  (let ((*hp-fills* nil)
        (table (sb-c::fasl-output-eq-table *hp-fasl*)))
    ;; What the file's code refers to that is written again: its layouts, to
    ;; fill them in (genesis finds the same ones), and the host's lists and
    ;; vectors, which hosts may coalesce or not
    (maphash (lambda (x index)
               (declare (ignore index))
               (when (typep x '(or sb-kernel:layout cons vector)) (remhash x table)))
             table)
    (flet ((op (op &rest args) (hp-op nil op args)))
      ;; FIND-CLASS: the class in its name's classoid cell, as (SETF FIND-CLASS)
      ;; puts it
      (loop for (name . class) in (sb-pcl::host-pcl-classes)
            do (op :classoid-cell-class name class))
      ;; the cells of methods' functions (XC-METHOD-CELL)
      (loop for (name . cell) in (reverse sb-pcl::*xc-method-cells*)
            do (op :method-cell-fill name (car cell)))
      ;; global functions and variables
      (let ((gfs (host-pcl-generic-functions)))
        (dolist (gf gfs)
          (sb-c::sub-dump-object (copy-tree (sb-mop:generic-function-name gf))
                                 *hp-fasl*)
          (sb-c::sub-dump-object gf *hp-fasl*)
          (sb-c::dump-fop 'fop-fset *hp-fasl*))
        (dolist (symbol (host-pcl-globals))
          (op :cold-set symbol (symbol-value symbol)))
        (op :cold-set 'sb-pcl::*!genesis-table-entries*
            (loop for (name) in sb-pcl::*cold-init-globals*
                  when (hash-table-p (symbol-value name))
                  collect (cons name (hp-table-entries (symbol-value name)))))
        (op :cold-set 'sb-pcl::*!genesis-generic-functions*
            (loop for gf in gfs
                  collect (copy-tree (sb-mop:generic-function-name gf))))
        (loop while *hp-fills*
              do (mapc #'funcall (reverse (shiftf *hp-fills* nil))))
        (format t "~&; host PCL: ~D generic functions written~%" (length gfs))))))
