;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is in the public domain and is provided with absolutely no
;;;; warranty. See the COPYING and CREDITS files for more information.

(in-package "SB-PCL")

(defun bridge-generic-functions ()
  (remove-if-not (lambda (x)
                   (and (standard-generic-function-p x)
                        (slot-boundp x 'name))) ; not anonymous
                 (reverse *host-funcallable-closures*)))

(defun bridge-sort-key (x)
  (cond ((symbolp x)
         (let ((package (sb-xc:symbol-package x))) ; (the target's)
           (concatenate 'string (symbol-name x) " "
                        (if package (sb-xc:package-name package) ""))))
        ((integerp x) (format nil "~D" x))
        ((consp x)
         (concatenate 'string "(" (bridge-sort-key (car x))
                      " . " (bridge-sort-key (cdr x)) ")"))
        ((classp x) (concatenate 'string "class " (bridge-sort-key (class-name x))))
        ((typep x 'layout)
         (concatenate 'string "layout " (bridge-sort-key (classoid-name (layout-classoid x)))))
        ((or (pcl-instance-p x) (typep x 'structure-object))
         (concatenate 'string "a " (bridge-sort-key (dispatch-class-name-of x))))
        (t (error "bridge: can't sort by a ~S" (type-of x)))))

(in-package "SB-FASL")

(defvar *bridge-fasl*)
(defvar *bridge-empty-vector* (vector))
(defvar *bridge-fills*)

(defun bridge-op (pushp op args &optional (file *bridge-fasl*))
  (sb-c::sub-dump-object 'cold-bridge-op file)
  (sb-c::sub-dump-object op file)
  (dolist (arg args) (sb-c::sub-dump-object arg file))
  (if pushp
      (sb-c::dump-fop 'fop-funcall file (1+ (length args)))
      (sb-c::dump-fop 'fop-funcall-for-effect file (1+ (length args)))))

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

(defun bridge-dump-list (x file)
  (do ((l x (cdr l))
       (n 0 (1+ n)))
      ((atom l)
       (cond ((null l) (sb-c::terminate-undotted-list n file))
             (t (sb-c::sub-dump-object l file)
                (sb-c::terminate-dotted-list n file))))
    (sb-c::sub-dump-object (car l) file))
  (bridge-save x))

;;; Return NIL if we want the default behavior.
(defun bridge-dump-object (x file)
  (typecase x
    (cons (bridge-dump-list x file))
    ((simple-vector 0)
     (unless (eq x *bridge-empty-vector*)
       (sb-c::sub-dump-object *bridge-empty-vector* file)
       t))
    (function
     (let ((record (sb-pcl::host-function-record x)))
       (typecase record
         (sb-pcl::host-funcallable (bridge-dump-funcallable x record))
         (sb-pcl::host-function (bridge-dump-function x record file))
         (t (error "bridge: not a function of its own: ~S" x)))))
    (sb-pcl::host-instance (bridge-dump-structure x))
    (sb-kernel:layout
     (let* ((classoid (sb-kernel:layout-classoid x))
            (pcl (sb-kernel::standard-classoid-p classoid)))
       (sb-c::dump-layout x file)
       (bridge-save x (lambda ()
                        (bridge-op nil :layout-fill
                                   (list x classoid (sb-kernel::layout-slot-table x)
                                         ;; (not a DD)
                                         (and pcl (sb-kernel::layout-%info x))))))))
    (sb-kernel:classoid (bridge-dump-classoid x))
    (sb-impl::robinhood-hashset
     (sb-c::sub-dump-object nil file)
     t)
    (sb-kernel:ctype nil)
    (hash-table
     (error "bridge: genesis cannot write a ~S" (type-of x)))
    (structure-object
     (when (sb-kernel:find-defstruct-description (type-of x) nil)
       (bridge-dump-structure x)))))

(defun bridge-dump-function (x record file)
  (let ((key (sb-pcl::host-function-key record)))
    (cond ((legal-fun-name-p key)
           (sb-c::sub-dump-object key file)
           (sb-c::dump-fop 'fop-known-fun file))
          (t
           (bridge-op t :closure
                      (list* key
                             (sb-pcl::host-function-fun-name record)
                             (sb-pcl::host-function-values record))))))
  (bridge-save x))
(defun bridge-dump-funcallable (x record)
  (let ((info (coerce (sb-pcl::host-funcallable-info record) 'list)))
    (bridge-alloc x (lambda ()
                      (bridge-op nil :funcallable-fill
                                 (list* x
                                        (sb-pcl::host-funcallable-function record)
                                        (sb-pcl::host-funcallable-layout record)
                                        info)))
                  :funcallable (length info)
                  (or (sb-pcl::host-funcallable-hash record) 0))))
(defun bridge-predicate-name (x)
  (let ((name (classoid-name x)))
    (case name
      ((t) 'constantly-t)
      (sb-kernel::random-class 'constantly-nil)
      (t (or (getf (cdr (assoc name sb-kernel::*builtin-classoids*)) :predicate)
             (sb-c::backend-type-predicate (sb-kernel::built-in-classoid-translation x))
             (error "bridge: no predicate of ~S" name))))))
(defun bridge-dump-classoid (x)
  (let ((name (classoid-name x)))
    (bridge-alloc x (lambda ()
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
                  :classoid name (type-of x))))

(defun bridge-globals ()
  (let ((result nil))
    (do-symbols (s "SB-PCL" (sort result #'string<))
      (when (and (eq (cl:symbol-package s) (find-package "SB-PCL"))
                 (boundp s)
                 (member (sb-int:info :variable :kind s) '(:special :global))
                 (not (assoc s sb-pcl::*cold-init-globals*))
                 (not (eq s 'sb-pcl::*built-in-classes*))) ; (prototypes)
        (pushnew s result)))))

(defun bridge-table-entries (table)
  (loop for ((sort-key key value) next)
          on (sort (loop for key being each hash-key of table using (hash-value value)
                         collect (list (sb-pcl::bridge-sort-key key) key value))
                   #'string< :key #'first)
        when (equal sort-key (first next))
          do (error "bridge: two keys of a table sort as ~S" sort-key)
        collect key collect value))

(defun bridge-dump-all (file)
  (let ((*bridge-fasl* file)
        (*bridge-fills* nil)
        (sb-c::*xc-dump-object* #'bridge-dump-object)
        (table (sb-c::fasl-output-eq-table file)))
    (maphash (lambda (x index)
               (declare (ignore index))
               (when (typep x '(or sb-kernel:layout cons vector)) (remhash x table)))
             table)
    (flet ((op (op &rest args) (bridge-op nil op args)))
      (loop for (name . cell) in (reverse sb-pcl::*xc-method-cells*)
            do (op :method-cell-fill name (car cell)))
      (let ((gfs (sb-pcl::bridge-generic-functions)))
        (dolist (gf gfs)
          (sb-c::sub-dump-object (sb-mop:generic-function-name gf) *bridge-fasl*)
          (sb-c::sub-dump-object gf *bridge-fasl*)
          (sb-c::dump-fop 'fop-fset *bridge-fasl*))
        (dolist (symbol (bridge-globals))
          (op :cold-set symbol (symbol-value symbol)))
        (op :cold-set 'sb-pcl::*!genesis-table-entries*
            (loop for (name) in sb-pcl::*cold-init-globals*
                  when (hash-table-p (symbol-value name))
                  collect (cons name (bridge-table-entries (symbol-value name)))))
        (op :cold-set 'sb-pcl::*!genesis-generic-functions*
            (mapcar #'sb-mop:generic-function-name gfs))
        (loop while *bridge-fills*
              do (mapc #'funcall (reverse (shiftf *bridge-fills* nil)))))))
  (sb-c::sub-dump-object nil file))
