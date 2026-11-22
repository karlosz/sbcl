;;;; The writer: dumps bridge PCL's objects into bridge-objects.lisp's fasl
;;;; as calls of COLD-BRIDGE-OP, which genesis runs (genesis.lisp).  It knows
;;;; how to write proxies, not PCL.  Genesis loads that fasl last and finds
;;;; layouts, classoids and functions it has made already by name.  Objects
;;;; only the target can make (hash tables) are errors.

(in-package "SB-FASL")

;;;; The dumper calls BRIDGE-DUMP-OBJECT (SB-C::*XC-DUMP-OBJECT*).  An object is
;;;; made where first met and filled in later (*BRIDGE-FILLS*), so cycles become
;;;; references to the fasl's table.

(defvar *bridge-fasl*)                  ; the fasl-output
;;; Hosts may make one #() or several.
(defvar *bridge-empty-vector* (vector))
(defvar *bridge-fills*)                 ; functions that dump the fills, latest first

;;; (ARGS is a list: there may be more than a host's call can take.)
(defun bridge-op (pushp op args &optional (file *bridge-fasl*))
  (sb-c::sub-dump-object 'cold-bridge-op file)
  (sb-c::sub-dump-object op file)
  (dolist (arg args) (sb-c::sub-dump-object arg file))
  (if pushp
      (sb-c::dump-fop 'fop-funcall file (1+ (length args)))
      (sb-c::dump-fop 'fop-funcall-for-effect file (1+ (length args)))))
;;; Returns true, as BRIDGE-DUMP-OBJECT does for what it dumps.
(defun bridge-save (x &optional fill)
  (sb-c::eq-save-object x *bridge-fasl*)
  (when fill (push fill *bridge-fills*))
  t)
(defun bridge-alloc (x fill op &rest args)
  (bridge-op t op args)
  (bridge-save x fill))

;;; Its tagged slots are set later.
(defun bridge-dump-structure (x)
  (let* ((length (sb-kernel:%instance-length x))
         (layout (sb-kernel:%instance-layout x))
         (bitmap (sb-kernel:layout-bitmap layout)))
    (loop for index from sb-vm:instance-data-start below length
          do (sb-c::sub-dump-object (if (logbitp index bitmap)
                                        nil
                                        (sb-kernel:%raw-instance-ref/word x index))
                                    *bridge-fasl*))
    (sb-c::dump-non-immediate-object layout *bridge-fasl*)
    (sb-c::dump-fop 'fop-struct *bridge-fasl* length)
    (bridge-save x (lambda () (bridge-fill-structure x)))))
;;; VALUE-OF: of a slot's index, instead of its value
(defun bridge-fill-structure (x &optional value-of)
  (let ((bitmap (sb-kernel:layout-bitmap (sb-kernel:%instance-layout x))))
    (loop for index from sb-vm:instance-data-start below (sb-kernel:%instance-length x)
          for value = (and (logbitp index bitmap)
                           (if value-of
                               (funcall value-of index)
                               (sb-kernel:%instance-ref x index)))
          when value
            do (sb-c::sub-dump-object value *bridge-fasl*)
               (sb-c::dump-fop 'fop-structset *bridge-fasl*
                               (gethash x (sb-c::fasl-output-eq-table *bridge-fasl*)) index))))

;;; False for what the dumper writes as usual
(defun bridge-dump-object (x file)
  (typecase x
    ;; a mutex the cross-compiler's MAKE-MUTEX made (cross-misc.lisp)
    ((cons (eql :mock-mutex)) (bridge-alloc x nil :mutex (second x)))
    ((simple-vector 0)
     (unless (eq x *bridge-empty-vector*)
       (sb-c::sub-dump-object *bridge-empty-vector* file)
       t))
    (function
     ;; (Names are copies: genesis looks functions up by name as it loads
     ;; them, before the dumper would patch in shared structure.)
     (let ((record (sb-pcl::host-function-record x)))
       (typecase record
         (sb-pcl::host-funcallable (bridge-dump-funcallable x record))
         (sb-pcl::host-function (bridge-dump-function x record file))
         (t (error "bridge PCL: not a function of its own: ~S" x)))))
    ;; (as a structure)
    (sb-pcl::host-instance (bridge-dump-structure x))
    ;; a PCL class's wrapper, or one of the cross-compiler's layouts
    (sb-kernel:layout
     (let* ((classoid (sb-kernel:layout-classoid x))
            (pcl (sb-kernel::standard-classoid-p classoid)))
       (if pcl
           (bridge-op t :layout
                      (list* (classoid-name classoid)
                             (sb-kernel:layout-depthoid x) (sb-kernel:layout-flags x)
                             (sb-kernel:layout-length x) (sb-kernel:layout-bitmap x)
                             ;; (compiled code refers to the current one: TYPEP)
                             (eq x (sb-kernel:classoid-layout classoid))
                             ;; (made first)
                             (coerce (sb-kernel:layout-inherits x) 'list)))
           (sb-c::dump-layout x file))
       (bridge-save x (lambda ()
                        (bridge-op nil :layout-fill
                                   (list x classoid (sb-kernel::layout-slot-table x)
                                         ;; (not a DD)
                                         (and pcl (sb-kernel::layout-%info x))))))))
    (sb-kernel:classoid (bridge-dump-classoid x))
    ;; (cold init rebuilds it: !FINISH-GENESIS-BRAID)
    (sb-pcl::host-gf-hashset
     (sb-c::sub-dump-object nil file)
     t)
    (sb-kernel:ctype nil)
    ;; what only cold init can make
    (hash-table
     (error "bridge PCL: genesis cannot write a ~S" (type-of x)))
    ;; (SB-PCL::SLOT-INFO ...)
    (structure-object
     (when (sb-kernel:find-defstruct-description (type-of x) nil)
       (bridge-dump-structure x)))))
(defun bridge-dump-function (x record file)
  (let ((name (sb-pcl::host-function-name record)))
    (cond ((legal-fun-name-p name)
           (sb-c::sub-dump-object (copy-tree name) file)
           (sb-c::dump-fop 'fop-known-fun file))
          ;; one the dumper gave genesis by name (FASL-DUMP-COMPONENT)
          (t
           (bridge-op t :closure
                      (list* (copy-tree name)
                             (copy-tree (sb-pcl::host-function-fun-name record))
                             (coerce (sb-pcl::host-function-values record) 'list))))))
  (bridge-save x))
;;; A funcallable instance's hash is its last slot or in its instructions.
(defun bridge-dump-funcallable (x record)
  (let* ((fin (sb-pcl::host-fin-p record))
         (info (if fin
                   (list (sb-pcl::host-fin-slots record)
                         #-executable-funinstances (sb-pcl::host-fin-hash record))
                   (list (sb-pcl::host-method-function-fast-function record)))))
    (bridge-alloc x (lambda ()
                      (bridge-op nil :funcallable-fill
                                 (list* x
                                        ;; (its dfun, as bridge PCL left it)
                                        (sb-pcl::host-funcallable-function record)
                                        (if fin
                                            (sb-pcl::host-fin-wrapper record)
                                            (sb-kernel:find-layout 'sb-pcl::%method-function))
                                        info)))
                  :funcallable (length info)
                  (if fin (ldb (byte 32 0) (sb-pcl::host-fin-hash record)) 0))))
(defun bridge-predicate-name (x)
  (let ((name (classoid-name x)))
    (case name
      ((t) 'constantly-t)
      (sb-kernel::random-class 'constantly-nil)
      (t (or (getf (cdr (assoc name sb-kernel::*builtin-classoids*)) :predicate)
             (sb-c::backend-type-predicate (sb-kernel::built-in-classoid-translation x))
             (error "bridge PCL: no predicate of ~S" name))))))
(defun bridge-dump-classoid (x)
  (let ((name (classoid-name x)))
    (bridge-alloc x (lambda ()
                      ;; as CTYPE-TO-CORE, but with its class and layout
                      (let ((dd (sb-kernel:find-defstruct-description (type-of x))))
                        (flet ((index (slot)
                                 (sb-kernel:dsd-index (find slot (sb-kernel:dd-slots dd)
                                                            :key #'sb-kernel:dsd-name))))
                          (bridge-fill-structure
                           x
                           (lambda (index)
                             (cond ((= index (index 'sb-kernel::subclasses)) nil)
                                   ((and (typep x 'sb-kernel:built-in-classoid)
                                         (= index (index 'sb-kernel::predicate)))
                                    (sb-pcl::host-global-function (bridge-predicate-name x)))
                                   (t (sb-kernel:%instance-ref x index))))))))
                  ;; (only its name's classoid is ever reached)
                  :classoid name (type-of x))))

;;; SB-PCL's variables that the cross-compiler knows: CLOS must work before
;;; the top level forms that set them.
(defun bridge-globals ()
  (let ((result nil))
    (do-symbols (s "SB-PCL" (sort result #'string<))
      (when (and (eq (cl:symbol-package s) (find-package "SB-PCL"))
                 (boundp s)
                 (member (sb-int:info :variable :kind s) '(:special :global))
                 (not (assoc s sb-pcl::*cold-init-globals*))
                 (not (eq s 'sb-pcl::*built-in-classes*))) ; (prototypes)
        (pushnew s result)))))

;;; Sorted by BRIDGE-SORT-KEY, which must differ for each key.
(defun bridge-table-entries (table)
  (let ((entries nil))
    (maphash (lambda (key value) (push (list (sb-pcl::bridge-sort-key key) key value) entries)) table)
    (setq entries (sort entries #'string< :key #'first))
    (loop for (entry next) on entries
          when (and next (string= (first entry) (first next)))
            do (error "bridge PCL: two keys of a table sort as ~S" (first entry)))
    (loop for (nil key value) in entries collect key collect value)))

(defun bridge-dump-all (file)
  (let ((*bridge-fasl* file)
        (*bridge-fills* nil)
        (sb-c::*xc-dump-object* #'bridge-dump-object)
        (table (sb-c::fasl-output-eq-table file)))
    ;; Write these again: layouts, to fill them in, and lists and vectors,
    ;; which hosts may or may not have coalesced.
    (maphash (lambda (x index)
               (declare (ignore index))
               (when (typep x '(or sb-kernel:layout cons vector)) (remhash x table)))
             table)
    (flet ((op (op &rest args) (bridge-op nil op args)))
      ;; (FIND-CLASS)
      (sb-pcl::map-all-classes
       (lambda (class) (op :classoid-cell-class (class-name class) class)))
      ;; (XC-METHOD-CELL)
      (loop for (name . cell) in (reverse sb-pcl::*xc-method-cells*)
            do (op :method-cell-fill name (car cell)))
      ;; global functions and variables
      (let ((gfs (sb-pcl::bridge-generic-functions)))
        (dolist (gf gfs)
          (sb-c::sub-dump-object (copy-tree (sb-mop:generic-function-name gf))
                                 *bridge-fasl*)
          (sb-c::sub-dump-object gf *bridge-fasl*)
          (sb-c::dump-fop 'fop-fset *bridge-fasl*))
        (dolist (symbol (bridge-globals))
          (op :cold-set symbol (symbol-value symbol)))
        (op :cold-set 'sb-pcl::*!genesis-table-entries*
            (loop for (name) in sb-pcl::*cold-init-globals*
                  when (hash-table-p (symbol-value name))
                  collect (cons name (bridge-table-entries (symbol-value name)))))
        (op :cold-set 'sb-pcl::*!genesis-generic-functions*
            (loop for gf in gfs
                  collect (copy-tree (sb-mop:generic-function-name gf))))
        (loop while *bridge-fills*
              do (mapc #'funcall (reverse (shiftf *bridge-fills* nil)))))))
  (sb-c::sub-dump-object nil file))
