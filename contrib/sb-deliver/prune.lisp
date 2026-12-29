;;;; Making the shaken program: every reference from a marked object to an
;;;; unmarked one is taken out, and the garbage collection that is part of
;;;; saving a core does the rest.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-DELIVER")

;;; Pruning takes the ground away from under the functions that do it.
;;; So first everything is computed, then these functions are called.
(defvar *changes*)
(declaim (type list *changes*))

(defmacro later (&body body)
  `(push (lambda () ,@body) *changes*))

;;;; What is left of an object that only some things need

(defun known-name-p (name)
  (if (consp name)
      (and (known-name-p (car name)) (known-name-p (cdr name)))
      (marked-p name)))

(defun pruned-fdefns (fdefns)
  (let* ((kept (remove-if-not (lambda (x)
                                (and (fdefn-p x) (marked-p x) (known-name-p (fdefn-name x))))
                              (car fdefns)))
         (size (power-of-two-ceiling (max 8 (* 2 (length kept)))))
         (mask (1- size))
         (vector (make-array size :initial-element 0)))
    (dovector (fdefn kept)
      (let ((index (logand (sb-impl::globaldb-sxhashoid (fdefn-name fdefn)) mask))
            (step 0))
        (loop until (eql (svref vector index) 0)
              do (setq index (logand (+ index (incf step)) mask)))
        (setf (svref vector index) fdefn)))
    (cons vector (length kept))))

(defun pruned-info-environment (table)
  (declare (ignore table))
  (sb-impl::make-info-hashtable))

(defun pruned-external-formats (vector)
  (substitute-if-not nil #'wanted-external-format-p vector))

(defun empty-pv-tables (table)
  (declare (ignore table))
  (make-hash-table :test 'equal))

(defun empty-hashset (hashset)
  (sb-impl::make-hashset 64 (sb-impl::hashset-test-function hashset)
                         (sb-impl::hashset-hash-function hashset)))

(defun pruned-deprecated-exports (list)
  (loop for (package symbols) on list by #'cddr
        for kept = (loop for (symbol state) on symbols by #'cddr
                         when (marked-p symbol) collect symbol and collect state)
        when (and kept (marked-p package)) collect package and collect kept))

(defun pruned-stream-routines (list)
  (remove-if-not #'marked-p list))

;;; See SB-PCL::MAKE-SLOT-TABLE.
(defun pruned-slot-table (table)
  (let ((entries '()) (n-entries 0))
    (map-slot-table (lambda (name cell)
                      (when (marked-p cell)
                        (incf n-entries)
                        (push (cons name cell) entries)))
                    table)
    (if (null entries)
        #(1 nil)
        (let* ((n (+ (logior n-entries 1) 2))
               (buckets (make-array n :initial-element nil))
               (next (1+ n))
               (rest '()))
          (loop for entry in entries
                do (push entry (svref buckets (rem (symbol-hash (car entry)) n))))
          (let ((heads (map 'list
                            (lambda (bucket)
                              (cond ((cdr bucket)
                                     (prog1 (1+ next)
                                       (dolist (x (list* (length bucket)
                                                         (append (mapcar #'car bucket)
                                                                 (mapcar #'cdr bucket))))
                                         (push x rest)
                                         (incf next))))
                                    (t (car bucket))))
                            buckets)))
            (coerce (cons n (append heads (nreverse rest))) 'simple-vector))))))

;;; A copy of the cells, which can be a weak vector
(defun hashset-cells (hashset)
  (let ((cells (sb-impl::hss-cells (sb-impl::hashset-storage hashset))))
    (if (simple-vector-p cells)
        (copy-seq cells)
        (let ((copy (make-array (weak-vector-len cells))))
          (dotimes (i (length copy) copy)
            (setf (svref copy i) (weak-vector-ref cells i)))))))

(defun pruned-hashset-storage (hashset)
  (let ((keys '()))
    ;; The last three cells aren't keys.
    (loop for key across (subseq (hashset-cells hashset) 0 (- (length (hashset-cells hashset)) 3))
          do (when (and (heap-pointer-p key) key (marked-p key))
               (push key keys)))
    (let ((new (sb-impl::make-hashset (max 32 (length keys))
                                      (sb-impl::hashset-test-function hashset)
                                      (sb-impl::hashset-hash-function hashset)
                                      :weakness t)))
      (dolist (key keys) (sb-impl::hashset-insert new key))
      (sb-impl::hashset-storage new))))

(defun pruned-hash-cache (vector)
  (declare (ignore vector))
  0)

(defun pruned-value (rule value)
  (case rule
    (rule-slot-table (pruned-slot-table value))
    ((:members rule-methods rule-class-slots)
     (if (hash-table-p value)
         (loop for key being each hash-key of value using (hash-value element)
               when (marked-p key) collect (cons key element))
         (loop for element in value
               when (marked-p (if (consp element) (car element) element))
               collect element)))
    (:direct-methods
     (list (remove-if-not #'marked-p (car value))))
    (t nil)))

;;;; Symbols

(defun live-info-p (symbol key number value)
  (if (eql key 0)
      (let ((rule (info-number-rule number)))
        (and (or (full-p symbol)
                 (and (class-info-number-p number)
                      (awhen (find-classoid-cell symbol) (marked-p it))))
             (or (eq rule t) (and (eq rule :compiler) (not (without-p :compiler))))
             (marked-p value)))
      ;; Something may still call (SETF SYMBOL)
      (and (= number sb-impl::+fdefn-info-num+) (marked-p value))))

(defun pruned-info (symbol info)
  (let ((dead '()))
    (map-packed-info (lambda (key number value)
                       (unless (live-info-p symbol key number value)
                         (push (cons key number) dead)))
                     info)
    (loop for (key . number) in dead
          do (setq info (or (sb-impl::packed-info-remove info key (list number)) info)))
    (if (eq info sb-impl::+nil-packed-infos+) nil info)))

(defun prune-symbol (x)
  (let ((value (global-value x))
        (rule (and (full-p x) (variable-rule x))))
    (cond (rule
           (let ((new (funcall (third rule) value)))
             (later (%set-symbol-global-value x new))))
          ((not (or (marked-p value) (memq x *tables*)))
           (later (%set-symbol-global-value x (make-unbound-marker))))))
  (awhen (find-fdefn x)
    (unless (marked-p it)
      (later (sb-vm::cas-symbol-fdefn x it 0))))
  (let ((holder (symbol-%info x)))
    (when holder
      (let* ((old (symbol-dbinfo x))
             (info (and old (pruned-info x old)))
             (plist (and (consp holder) (full-p x) (car holder))))
        (unless (and (eq info old) (or (not (consp holder)) (eq plist (car holder))))
          (let ((new (if plist (cons plist info) info)))
            (later (sb-impl::cas-symbol-%info x holder new))))))))

(defun prune-symbol-table (table)
  (let* ((symbols (remove-if-not (lambda (x) (and (symbolp x) (marked-p x)))
                                 (sb-impl::symtbl-cells table)))
         (new (sb-impl::make-symbol-table (length symbols))))
    (dovector (symbol symbols) (sb-impl::add-symbol new symbol 'intern))
    (later (setf (sb-impl::symtbl-%cells table) (sb-impl::symtbl-%cells new)
                 (sb-impl::symtbl-size table) (sb-impl::symtbl-size new)
                 (sb-impl::symtbl-free table) (sb-impl::symtbl-free new)
                 (sb-impl::symtbl-deleted table) 0))))

;;;; Instances

(defun prune-standard-slots (slots rules)
  (dotimes (i (min (length slots) (length rules)))
    (let ((value (svref slots i)) (i i))
      (unless (marked-p value)
        (let ((new (pruned-value (svref rules i) value)))
          (later (setf (svref slots i) new)))))))

;;; The function of the generic function refers to the cache, not to its vector.
(defun prune-cache (x)
  (let ((lines '()))
    (sb-pcl::map-cache (lambda (layouts value)
                         (when (every #'marked-p layouts)
                           (push (cons layouts value) lines)))
                       x)
    (let ((new (sb-pcl::make-cache :key-count (sb-pcl::cache-key-count x)
                                   :value (sb-pcl::cache-value x)
                                   :size (max 2 (length lines)))))
      (loop for (layouts . value) in lines
            do (setq new (sb-pcl::fill-cache new layouts value)))
      (later (setf (sb-pcl::cache-vector x) (sb-pcl::cache-vector new)
                   (sb-pcl::cache-mask x) (sb-pcl::cache-mask new)
                   (sb-pcl::cache-depth x) (sb-pcl::cache-depth new)
                   (sb-pcl::cache-limit x) (sb-pcl::cache-limit new))))))

(defun prune-instance (x)
  (let* ((layout (%instance-layout x))
         (rules (and (not (eql 0 layout)) (not (hash-table-p x)) (layout-rules layout))))
    (cond ((sb-pcl::cache-p x) (prune-cache x))
          ((typep x 'sb-impl::robinhood-hashset)
           (when (sb-impl::hashset-weakp x)
             (let ((new (pruned-hashset-storage x)))
               (later (setf (sb-impl::hashset-storage x) new)))))
          ((null rules))
          ((typep x 'sb-impl::symbol-table) (prune-symbol-table x))
          ((layout-for-pcl-obj-p layout)
           (prune-standard-slots (sb-pcl::std-instance-slots x) rules))
          (t
           (do-instance-tagged-slot (i x)
             (let ((value (%instance-ref x i)) (i i))
               (unless (marked-p value)
                 (let ((new (if (typep x 'sb-c::compiled-debug-info)
                                nil
                                (pruned-value (svref rules i) value))))
                   (later (setf (%instance-ref x i) new))))))))))

(defun forget-fdefn-name (x)
  (with-pinned-objects (x)
    (setf (sap-ref-lispobj (int-sap (get-lisp-obj-address x))
                           (- (ash sb-vm:fdefn-name-slot sb-vm:word-shift)
                              sb-vm:other-pointer-lowtag))
          nil)))

(defun prune (x)
  (typecase x
    (symbol (prune-symbol x))
    (instance (prune-instance x))
    (cons
     (let ((a (uncut (car x))) (d (uncut (cdr x))))
       (unless (and (eq a (car x)) (eq d (cdr x)))
         (later (setf (car x) a (cdr x) d)))))
    (simple-vector
     (unless (weak-vector-p x)
       (dotimes (i (length x))
         (let* ((i i) (old (svref x i)) (new (uncut old)))
           (unless (eq old new) (later (setf (svref x i) new)))))))
    (code-component
     (let ((info (needed-debug-info x)))
       (unless (eq info (%code-debug-info x))
         (later (setf (%code-debug-info x) info)))))
    (fdefn
     (let ((new (fdefn-replacement x)))
       (when new (later (setf (fdefn-fun x) new))))
     (unless (known-name-p (fdefn-name x)) (later (forget-fdefn-name x))))
    (function
     (when (and (funcallable-instance-p x) (sb-pcl::fsc-instance-p x))
       (let ((rules (layout-rules (%fun-layout x))))
         (when rules
           (prune-standard-slots (sb-pcl::fsc-instance-slots x) rules)))))))

(defun prune-all ()
  (setq *changes* '())
  (loop for id from 1 below (length *objects*)
        do (prune (aref *objects* id)))
  (dolist (change (shiftf *changes* nil))
    (funcall (the function change))))
