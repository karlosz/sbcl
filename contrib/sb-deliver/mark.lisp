;;;; Finding out what a program needs: a marker over the Lisp heap in
;;;; which some references count only under conditions.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-DELIVER")

;;; An object is marked in one of two ways:
;;;  - fully: everything it refers to is needed, subject to the rules.
;;;  - as a name: only symbols, and the conses and vectors that hold them.
;;;    The symbol is needed as an object, not for its value, function
;;;    or type. Debug names, lambda lists and slot names are like that.
;;;
;;; Marked objects are numbered. Object 0 stands for the roots.
(defvar *ids*)                          ; object -> number
(defvar *objects*)                      ; number -> object
(defvar *parents*)                      ; number -> number of what marked it
(defvar *fully*)                        ; number -> 0 as a name, 1 fully, 2 see MARK
(defvar *waiting*)                      ; object -> thunks to call when it is marked
(defvar *waiting-slots*)                ; the same for when it can name a slot
(defvar *queue*)                        ; numbers of the objects to scan
(defvar *cuts*)                         ; name or function -> replacement
(defvar *without* '())                  ; parts that the program doesn't have
(defvar *iteration*)                    ; T if the program iterates over slots,
                                        ; else thunks to call if it does
(declaim (ftype function compute-cuts no-op value-count))

(defun without-p (part) (memq part *without*))

(declaim (type hash-table *ids* *waiting* *waiting-slots* *cuts*)
         (type (and vector (not simple-array)) *objects* *parents* *fully* *queue*))

;;; The variables above whose values are big, and aren't part of the program
(defparameter *tables*
  '(*ids* *objects* *parents* *fully* *waiting* *waiting-slots* *queue* *cuts*
    *rules-by-layout* *iteration*))
(declaim (type list *tables*))

(declaim (inline heap-pointer-p container id))
(defun heap-pointer-p (x)
  (sb-vm:is-lisp-pointer (get-lisp-obj-address x)))

;;; Functions of one code component live and die together.
(defun container (x)
  (if (simple-fun-p x) (fun-code-header x) x))

(defun id (x) (values (gethash x *ids*)))

(defun marked-p (x)
  (or (not (heap-pointer-p x)) (if (id (container x)) t nil)))

(defun full-p (x)
  (or (not (heap-pointer-p x))
      (let ((id (id (container x)))) (and id (plusp (aref *fully* id))))))

(defun run-waiting (x &optional (table *waiting*))
  (let ((thunks (gethash x table)))
    (when thunks
      (remhash x table)
      (dolist (thunk (reverse thunks))
        (funcall (the function thunk))))))

;;; Record a reference from the object numbered FROM to X. Return the number
;;; of X, whether it was marked in this way before, and whether that changed
;;; from 1 to 2.
(defun reach (x from fully)
  (declare (type (unsigned-byte 2) fully))
  (let ((id (id x)))
    (cond ((null id)
           ;; There can be references to dead objects on a stack.
           (when (sb-kernel::heap-allocated-p x)
             (let ((id (fill-pointer *objects*)))
               (setf (gethash x *ids*) id)
               (vector-push-extend x *objects*)
               (vector-push-extend from *parents*)
               (vector-push-extend fully *fully*)
               (values id nil))))
          (t
           (let ((old (aref *fully* id)))
             (when (> fully old)
               (setf (aref *fully* id) fully)
               (when (= old 0) (setf (aref *parents* id) from)))
             (values id (>= old (min fully 1)) (and (= old 1) (= fully 2))))))))

;;; Record that X is needed without looking at what it refers to, now or later.
(defun note (x from)
  (when (heap-pointer-p x)
    (multiple-value-bind (id before) (reach x from 2)
      (when (and id (not before))
        (run-waiting x)))))

;;; Most code of the system doesn't use a symbol that it can get at as the name of a
;;; slot. What other code can get at is marked with 2, but not through functions, for
;;; which SCAN decides, or descriptions of types, see NOTE-ITERATION.
(defun mark (x from)
  (when (heap-pointer-p x)
    (let* ((x (container x))
           (level (if (typep x '(or code-component layout classoid defstruct-description
                                 sb-mop:metaobject))
                      1
                      (max 1 (aref *fully* from)))))
      (multiple-value-bind (id before louder) (reach x from level)
        (when id
          (when (or (not before) louder) (vector-push-extend id *queue*))
          (unless before (run-waiting x))
          (when (and (= level 2) (symbolp x))
            (run-waiting x *waiting-slots*)))))))

(defun mark-name (x from)
  (when (heap-pointer-p x)
    (typecase x
      (symbol
       (multiple-value-bind (id before) (reach x from 0)
         (when (and id (not before))
           (mark (symbol-name x) id)
           (mark (symbol-package x) id)
           (run-waiting x))))
      (cons
       (loop
         (multiple-value-bind (id before) (reach x from 0)
           (when (or before (null id)) (return))
           (mark-name (car x) id)
           (setq from id x (cdr x))
           (unless (consp x) (return (mark-name x from))))))
      (simple-vector
       (multiple-value-bind (id before) (reach x from 0)
         (when (and id (not before)) (dovector (elt x) (mark-name elt id)))))
      (t (mark x from)))))

(defun when-marked (x thunk)
  (let ((x (container x)))
    (if (marked-p x)
        (funcall thunk)
        (push thunk (gethash x *waiting*)))))

(defun when-all-marked (list thunk)
  (if list
      (when-marked (car list) (lambda () (when-all-marked (cdr list) thunk)))
      (funcall thunk)))

;;;; Slots of structures and conditions

;;; What PCL knows about a slot of SBCL's structures and conditions is for
;;; SLOT-VALUE, for which the program needs the name of the slot, for MAKE-INSTANCE,
;;; for which it needs the name of the class, and for programs that iterate over the
;;; slots of a class.
(defparameter *slot-iterators*
  '(sb-mop:class-slots sb-mop:class-direct-slots sb-mop:compute-slots
    sb-mop:slot-definition-name describe inspect))

(defun when-slot-needed (slot-name class-name thunk)
  (if (eq *iteration* t)
      (funcall thunk)
      (let ((done nil))
        (flet ((once ()
                 (unless done
                   (setq done t)
                   (funcall thunk))))
          (push #'once *iteration*)
          (dolist (name (list slot-name class-name))
            (let ((id (id name)))
              (if (and id (= (aref *fully* id) 2))
                  (once)
                  (push #'once (gethash name *waiting-slots*)))))))))

(defun slots-by-need-p (classoid)
  (and (typep classoid '(or structure-classoid sb-kernel::condition-classoid))
       (let ((package (symbol-package (classoid-name classoid))))
         (and package (or (eq package *cl-package*)
                          (sb-impl::system-package-p package))))))

(defun code-name (code)
  (%simple-fun-name (%code-entry-point code 0)))

;;; Whether the code is the program's own. That SBCL or ASDF calls something says
;;; nothing about the program.
(defun program-code-p (code)
  (let ((info (%code-debug-info code)))
    (and (sb-c::compiled-debug-info-p info)
         (let ((package (sb-c::compiled-debug-info-package info)))
           (not (or (sb-impl::system-package-p package)
                    (eq package #.*package*)
                    (eql (mismatch "ASDF/" (package-name package)) 5)))))))

(defun code-refers-p (code names)
  (loop for i from sb-vm:code-constants-offset below (code-header-words code)
        for x = (code-header-ref code i)
        for name = (if (fdefn-p x) (fdefn-name x) x)
        thereis (and name (symbolp name) (car (memq name names)))))

(defun note-iteration (code)
  (when (and (neq *iteration* t) (program-code-p code)
             (code-refers-p code *slot-iterators*))
    (mapc #'funcall (shiftf *iteration* t))))

(defun quiet-code-p (code)
  (not (or (program-code-p code)
           (code-refers-p code '(slot-value sb-pcl::set-slot-value slot-boundp
                                 slot-makunbound slot-exists-p
                                 sb-pcl::slot-value-for-printing)))))

(defun rule-class-slots (slots id &aux (class (aref *objects* id)))
  (if (slots-by-need-p (find-classoid (class-name class) nil))
      (dolist (slotd slots)
        (let ((slotd slotd))
          (when-slot-needed (sb-pcl::slot-definition-name slotd) (class-name class)
                            (lambda () (mark slotd id)))))
      (mark slots id)))

;;; See SB-PCL::MAKE-SLOT-TABLE.
(defun map-slot-table (function table)
  (declare (function function))
  (loop for i from 1 to (svref table 0)
        for entry = (svref table i)
        do (cond ((consp entry) (funcall function (car entry) (cdr entry)))
                 (entry
                  (let ((count (svref table (1- entry))))
                    (loop for j from entry below (+ entry count)
                          do (funcall function (svref table j) (svref table (+ j count)))))))))

(defun rule-slot-table (table id
                        &aux (classoid (layout-classoid (aref *objects* id))))
  (if (slots-by-need-p classoid)
      (map-slot-table (lambda (name cell)
                        (when-slot-needed name (classoid-name classoid)
                                          (lambda ()
                                            (mark-name name id)
                                            (mark cell id))))
                      table)
      (mark-name table id)))

;;;; Rules for the information about names

;;; What to do with a piece of information about a symbol that is fully
;;; marked: T marks it, NIL doesn't, and :COMPILER marks it if that is there.
(defun info-rule (category kind)
  (case category
    (:function
     (case kind
       ((:definition :deprecated :specialized-xep :kind :macro-function :walker-template) t)
       (t :compiler)))
    (:variable
     (case kind
       (:documentation nil)
       ((:alien-info :wired-tls :kind :macro-expansion) t)
       (t :compiler)))
    (:type
     (case kind
       ((:documentation :source-location :lambda-list) nil)
       (:compiler-layout :compiler)
       (t t)))
    ((:typed-structure :declaration) :compiler)
    ((:random-documentation :source-location) nil)
    (t t)))

(defun map-packed-info (function info)
  "Call FUNCTION with the auxiliary key, info number and value of each item."
  (declare (function function))
  (let* ((v (sb-impl::unpackify-infos info))
         (i 0)
         (key 0)
         (end (length v)))
    (loop
      (let ((n (svref v i)))
        (loop for j from (1+ i) below (+ i n) by 2
              do (funcall function key (svref v j) (svref v (1+ j))))
        (incf i n)
        (when (>= i end) (return))
        (setq key (svref v i))
        (incf i)
        (when (>= i end) (return))))))

(defun info-number-rule (number)
  (if (or (= number 0) (= number sb-impl::+fdefn-info-num+)) ; 0 is a META-INFO
      t
      (let ((meta (svref sb-impl::*info-types* number)))
        (info-rule (sb-impl::meta-info-category meta)
                   (sb-impl::meta-info-kind meta)))))

;;; TYPE-OF and FIND-CLASS need to get from the name of a class to the class.
(defun class-info-number-p (number)
  (and (/= number 0) (/= number sb-impl::+fdefn-info-num+)
       (let ((meta (svref sb-impl::*info-types* number)))
         (and (eq (sb-impl::meta-info-category meta) :type)
              (memq (sb-impl::meta-info-kind meta) '(:classoid-cell :kind))))))

(defun rule-classoid-name (name id)
  (mark-name name id)
  (when (symbolp name)
    (note (symbol-%info name) id)
    (awhen (symbol-dbinfo name)
      (note it id)
      (map-packed-info (lambda (key number value)
                         (when (and (eql key 0) (class-info-number-p number))
                           (mark value id)))
                       it))))

;;; Lists and vectors, such as hooks and readtables, can hold a function that is
;;; replaced.
(defun uncut (x)
  (if (simple-fun-p x)
      (values (gethash x *cuts* x))
      x))

(defun apply-rule (rule value from)
  (case rule
    ;; A macro of a part that isn't there goes too.
    ((t) (when (eq (uncut value) value) (mark value from)))
    ;; NIL isn't kept, of the others the members that something else needs are
    ((nil :members :direct-methods))
    (:name (mark-name value from))
    (:compiler (unless (without-p :compiler) (mark value from)))))

;;; Global variables whose value isn't simply needed, and the functions that
;;; mark it and that return what is left of it
(defparameter *variable-rules*
  `((sb-impl::*fdefns* note pruned-fdefns)
    (sb-impl::*info-environment* note pruned-info-environment)
    (sb-impl::*external-formats* mark-external-formats pruned-external-formats)
    (sb-impl::*deprecated-exports* mark-deprecated-exports pruned-deprecated-exports)
    (sb-impl::*output-routines* mark-stream-routines pruned-stream-routines)
    (sb-impl::*input-routines* mark-stream-routines pruned-stream-routines)
    ;; These only save space.
    (sb-pcl::*pv-tables* note empty-pv-tables)
    (sb-pcl::*slot-name-lists* mark-hashset-functions empty-hashset)
    ;; see SB-IMPL::DROP-ALL-HASH-CACHES
    ,@(loop for symbol in sb-impl::*cache-vector-symbols*
            collect (list symbol 'note 'pruned-hash-cache))))
(declaim (type list *variable-rules*))

(defun variable-rule (symbol) (assq symbol *variable-rules*))

;;; The names of external formats that are there without :EXTERNAL-FORMATS
(defparameter *basic-formats* '(:utf-8 :latin-1 :us-ascii))

(defun wanted-format-names-p (names)
  (or (not (without-p :external-formats)) (intersection names *basic-formats*)))

;;; An entry is NIL, a format, or a list of it and variants.
(defun wanted-external-format-p (entry)
  (let ((format (if (consp entry) (car entry) entry)))
    (and format (wanted-format-names-p (sb-impl::ef-names format)))))

(defun mark-external-formats (vector id)
  (note vector id)
  (dovector (entry vector)
    (when (wanted-external-format-p entry) (mark entry id))))

;;; A property list of packages and property lists of symbols
(defun mark-deprecated-exports (list id)
  (loop for (nil symbols) on list by #'cddr
        do (loop for (symbol state) on symbols by #'cddr
                 do (let ((state state))
                      (when-marked symbol (lambda () (mark state id)))))))

;;; The names of the external format are last in an entry, or NIL.
(defun mark-stream-routines (list id)
  (note list id)
  (dolist (entry list)
    (let ((names (car (last entry))))
      (when (or (null names) (wanted-format-names-p names))
        (mark entry id)))))

(defun mark-hashset-functions (hashset id)
  (note hashset id)
  (mark (sb-impl::hashset-test-function hashset) id)
  (mark (sb-impl::hashset-hash-function hashset) id))

(defun global-value (symbol)
  (sb-sys:%primitive sb-c:fast-symbol-global-value symbol))

(defun scan-symbol (x id)
  (mark (symbol-name x) id)
  (mark (symbol-package x) id)
  (let ((value (global-value x)))
    (when (and (heap-pointer-p value) (not (memq x *tables*)))
      (funcall (or (second (variable-rule x)) 'mark) value id)))
  (awhen (find-fdefn x) (mark it id))
  (let ((holder (symbol-%info x)))
    (note holder id)
    (when (listp holder) (mark (car holder) id)))
  (awhen (symbol-dbinfo x)
    (note it id)
    (map-packed-info (lambda (key number value)
                       (cond ((eql key 0)
                              (apply-rule (info-number-rule number) value id))
                             ;; (SETF X) is needed if there is a list that names
                             ;; it. A macro can make such a list from parts.
                             ((= number sb-impl::+fdefn-info-num+)
                              (mark value id))))
                     it)))

;;;; Rules for the slots of instances

;;; A method is needed if arguments can exist that it applies to.
(defun rule-methods (methods gf)
  (dolist (method methods)
    (let ((method method))
      (when-all-marked (mapcar #'specializer-witness
                               (sb-pcl::method-specializers method))
                       (lambda () (mark method gf))))))

(defun specializer-witness (specializer)
  (typecase specializer
    (sb-pcl::eql-specializer (sb-pcl::specializer-object specializer))
    (sb-pcl::class-eq-specializer (sb-pcl::specializer-class specializer))
    (t specializer)))

;;; The function that finds a slot by name has the names in a list or vector.
(defun rule-slot-mapper (mapper id)
  (flet ((visit (value)
           (if (typep value '(or list simple-vector)) (mark-name value id) (mark value id))))
    (cond ((funcallable-instance-p mapper)
           (note mapper id)
           (mark (%fun-layout mapper) id)
           (rule-slot-mapper (%funcallable-instance-fun mapper) id)
           (loop for i from 0 to (- (get-closure-length mapper)
                                    sb-vm:funcallable-instance-info-offset)
                 do (visit (%funcallable-instance-info mapper i))))
          ((closurep mapper)
           (note mapper id)
           (mark (%closure-fun mapper) id)
           (do-closure-values (value mapper :include-extra-values t) (visit value)))
          (t (visit mapper)))))

(defparameter *slot-rules*
  '((classoid
     (subclasses :members)              ; the class hierarchy is needed upwards only
     (name rule-classoid-name)
     (source-location nil))
    (layout (slot-table rule-slot-table) (slot-mapper rule-slot-mapper))
    (defstruct-description
     (name :name) (doc nil)
     (conc-name :compiler) (constructors :compiler) (copier-name :compiler)
     (predicate-name :compiler) (inherited-accessor-alist :compiler))
    (defstruct-slot-description
     (name :name) (accessor-name :name) (default :name) (type :name))
    (sb-kernel::condition-slot
     (name :name) (initargs :name) (readers :name) (writers :name) (initform :name)
     (documentation nil))
    (class (name :name) (direct-subclasses :members) (direct-methods :direct-methods)
     (%documentation nil))
    (sb-pcl::pcl-class (can-precede-list :members) (incompatible-superclass-list :members))
    (sb-pcl::slot-class (direct-slots rule-class-slots) (slots rule-class-slots))
    (sb-pcl::definition-source-mixin (source nil))
    (sb-mop:specializer (%type :name))
    (sb-mop:eql-specializer (direct-methods :direct-methods))
    (generic-function
     (name :name) (%documentation nil) (initial-methods :members) (methods rule-methods))
    (standard-method (lambda-list :name) (%documentation nil))
    (sb-pcl::accessor-method (slot-name :name))
    (sb-mop:slot-definition
     (name :name) (initform :name) (initargs :name) (%type :name) (%documentation nil))
    (sb-pcl::structure-slot-definition (defstruct-accessor-symbol :name))
    (sb-mop:direct-slot-definition (readers :name) (writers :name))
    (sb-impl::symbol-table (%cells nil))
    (package (%shadowing-symbols :name) (doc-string nil) (source-location nil))
    (sb-c::debug-info (name :name))
    (sb-c::compiled-debug-info (fun-map :name) (contexts :name))
    (sb-c::compiled-debug-fun (name :name) (vars :name))
    ;; how to compile calls
    (sb-alien::alien-type-class
     (deport-pin-p :compiler) (arg-tn :compiler) (result-tn :compiler))
    ;; Registers lead to all VOPs.
    (sb-c:storage-class
     (move-funs :compiler) (move-vops :compiler) (move-arg-vops :compiler))))

(defvar *rules-by-layout*)
(declaim (type hash-table *rules-by-layout*))

;;; Return a vector that has the rule for each index of an instance, or of
;;; the slot vector of a standard instance; NIL if there are no special ones.
(defun layout-rules (layout)
  (multiple-value-bind (rules found) (gethash layout *rules-by-layout*)
    (if found
        rules
        (setf (gethash layout *rules-by-layout*) (compute-layout-rules layout)))))

(defun compute-layout-rules (layout)
  (let* ((names (cons (classoid-name (layout-classoid layout))
                      (map 'list (lambda (x) (classoid-name (layout-classoid x)))
                           (layout-inherits layout))))
         (rules (loop for (name . rules) in *slot-rules*
                      when (memq name names) append rules))
         (info (sb-kernel::layout-%info layout))
         (slots (cond ((typep info 'defstruct-description)
                       (mapcar (lambda (dsd) (cons (dsd-name dsd) (dsd-index dsd)))
                               (dd-slots info)))
                      (t
                       (loop for slotd in info
                             for location = (sb-pcl::slot-definition-location slotd)
                             when (integerp location)
                             collect (cons (sb-pcl::slot-definition-name slotd)
                                           location))))))
    (when (and rules slots)
      (let ((vector (make-array (1+ (reduce #'max slots :key #'cdr))
                                :initial-element t)))
        (loop for (slot rule) in rules
              do (loop for (name . index) in slots
                       when (string= name slot)
                       do (setf (svref vector index) rule)))
        vector))))

(defun apply-slot-rule (rule value from)
  (cond ((not (heap-pointer-p value)))
        ((and rule (symbolp rule) (not (keywordp rule)) (neq rule t))
         (funcall rule value from))
        (t (apply-rule rule value from))))

(defun scan-standard-slots (slots rules id)
  (note slots id)
  (dotimes (i (length slots))
    (apply-slot-rule (if (< i (length rules)) (svref rules i) t)
                     (svref slots i) id)))

(defun scan-instance (x id)
  (unless (eql 0 (%instance-layout x))
    (let* ((layout (%instance-layout x))
           (rules (and (not (hash-table-p x)) (layout-rules layout))))
      (mark layout id)
      (cond ((hash-table-p x) (scan-hash-table x id))
            ((sb-pcl::cache-p x) (scan-cache x id))
            ((null rules)
             (do-instance-tagged-slot (i x) (mark (%instance-ref x i) id)))
            ((layout-for-pcl-obj-p layout)
             (scan-standard-slots (sb-pcl::std-instance-slots x) rules id))
            ((typep x 'sb-c::compiled-debug-info)
             (do-instance-tagged-slot (i x)
               (apply-slot-rule (debug-info-rule i rules) (%instance-ref x i) id)))
            (t
             (do-instance-tagged-slot (i x)
               (apply-slot-rule (if (< i (length rules)) (svref rules i) t)
                                (%instance-ref x i) id)))))))

;;; A line in the cache of a generic function is needed if there can be
;;; arguments with these layouts.
(defun scan-cache (x id)
  (note (sb-pcl::cache-vector x) id)
  (sb-pcl::map-cache (lambda (layouts value)
                       (when-all-marked layouts (lambda () (mark value id))))
                     x))

(defun scan-hash-table (x id)
  (let ((pairs (sb-impl::hash-table-pairs x))
        (weakness (hash-table-weakness x)))
    (when weakness
      (note pairs id)
      (maphash (lambda (key value)
                 (flet ((mark-key () (mark key id))
                        (mark-value () (mark value id)))
                   (when (member weakness '(:key :key-or-value))
                     (when-marked key #'mark-value))
                   (when (member weakness '(:value :key-or-value))
                     (when-marked value #'mark-key))))
               x))
    (do-instance-tagged-slot (i x) (mark (%instance-ref x i) id))))

(defun scan-funcallable-instance (x id)
  (let* ((layout (%fun-layout x))
         (rules (layout-rules layout)))
    (mark layout id)
    (mark (%funcallable-instance-fun x) id)
    (if (and rules (sb-pcl::fsc-instance-p x))
        (scan-standard-slots (sb-pcl::fsc-instance-slots x) rules id)
        (loop for i from 0 to (- (sb-kernel:get-closure-length x)
                                 sb-vm:funcallable-instance-info-offset)
              do (mark (%funcallable-instance-info x i) id)))))

;;; The name, lambda list, source form or documentation, and type or xref
;;; of each function are at the end of the debug info.
(defconstant debug-info-rest (get-dsd-index sb-c::compiled-debug-info rest))

(defun debug-info-rule (index rules)
  (if (< index debug-info-rest)
      (svref rules index)
      (ecase (mod (- index debug-info-rest) sb-vm:code-slots-per-simple-fun)
        ((0 1) :name)
        (2 nil)
        (3 :compiler))))

;;; Without debug info, all code gets the same one, which says nothing.
(defvar *no-debug-info*)

(defun needed-debug-info (code)
  (let ((info (%code-debug-info code)))
    (if (and (without-p :debug-info) (sb-c::compiled-debug-info-p info))
        *no-debug-info*
        info)))

(defun make-empty-debug-info (n-functions)
  (let* ((old (%code-debug-info (fun-code-header #'no-op)))
         (new (%make-instance (+ debug-info-rest
                                 (* n-functions sb-vm:code-slots-per-simple-fun)))))
    (setf (%instance-layout new) (%instance-layout old))
    (loop for i from sb-vm:instance-data-start below (%instance-length new)
          do (setf (%instance-ref new i)
                   (if (< i debug-info-rest) (%instance-ref old i) nil)))
    new))

;;; A specialized entry point is as good as the function if that is replaced by
;;; one that ignores its arguments and doesn't return.
(defun fdefn-replacement (x)
  (let ((name (fdefn-name x)))
    (or (gethash name *cuts*)
        (and (typep name '(cons (eql specialized-xep)))
             (let ((new (gethash (cadr name) *cuts*)))
               (and new (null (value-count new)) new))))))

;;; The name of a function that is defined is only for looking at.
(defun nameless-fdefn-p (x)
  (and (without-p :debug-info) (fdefn-fun x)))

(defun scan (x id)
  (flet ((visit (y) (mark y id)))
    (typecase x
      (cons
       (visit (uncut (car x)))
       (visit (uncut (cdr x)))
       ;; The name of a function other than a symbol, as in #'(SETF FOO)
       (when (and (typep x '(cons (member setf cas) (cons symbol null)))
                  (cadr x))
         (awhen (find-fdefn x) (visit it))))
      (symbol (scan-symbol x id))
      (instance (scan-instance x id))
      (fdefn
       (unless (nameless-fdefn-p x) (mark-name (fdefn-name x) id))
       (visit (or (fdefn-replacement x) (fdefn-fun x))))
      (function
       (if (funcallable-instance-p x)
           (scan-funcallable-instance x id)
           (do-closure-values (value x :include-extra-values t)
             (visit value)))
       (when (closurep x) (visit (%closure-fun x))))
      (code-component
       (visit (needed-debug-info x))
       (unless (quiet-code-p x) (setf (aref *fully* id) 2))
       (loop for i from (1+ sb-vm:code-debug-info-slot) below (code-header-words x)
             do (visit (code-header-ref x i)))
       (note-iteration x))
      (weak-pointer)
      (simple-vector
       (unless (weak-vector-p x)
         (dovector (elt x) (visit (uncut elt)))))
      (t
       (sb-vm:do-referenced-object (x visit)
         (t :extend
            (case (widetag-of x)
              (#.sb-vm:value-cell-widetag (visit (value-cell-ref x))))))))))

(defun drain ()
  (let ((i 0))
    (loop while (< i (length *queue*))
          do (let ((id (aref *queue* i)))
               (scan (aref *objects* id) id))
             (incf i))
    (setf (fill-pointer *queue*) 0)))

(defun runtime-roots ()
  "What the C runtime refers to"
  (let ((roots (list sb-impl::*id->package* 'sb-kernel::+save-lisp-clobbered-globals+
                     'sb-fasl:*assembler-routines* 'sb-sys:*linkage-info*)))
    (sb-vm:map-allocated-objects
     (lambda (x type size)
       (declare (ignore type size))
       (push x roots))
     :static)
    roots))

(defun mark-program (roots without)
  (setq *without* without
        *iteration* nil
        *no-debug-info* (make-empty-debug-info
                         (let ((n 0))
                           (sb-vm:map-allocated-objects
                            (lambda (x type size)
                              (declare (ignore size))
                              (when (= type sb-vm:code-header-widetag)
                                (setq n (max n (code-n-entries x)))))
                            :all)
                           n)))
  (compute-cuts without)
  (flet ((numbers (type size)
           (make-array size :element-type type :adjustable t :fill-pointer 0)))
    (setq *ids* (make-hash-table :test 'eq :size 500000)
          *waiting* (make-hash-table :test 'eq :size 20000)
          *waiting-slots* (make-hash-table :test 'eq :size 20000)
          *rules-by-layout* (make-hash-table :test 'eq)
          *objects* (numbers t 500000)
          *parents* (numbers '(unsigned-byte 32) 500000)
          *fully* (numbers '(unsigned-byte 2) 500000)
          *queue* (numbers '(unsigned-byte 32) 500000)))
  (vector-push-extend :roots *objects*)
  (vector-push-extend 0 *parents*)
  (vector-push-extend 2 *fully*)
  (dolist (x roots) (mark x 0))
  (setf (aref *fully* 0) 1)
  (dolist (x (runtime-roots)) (mark x 0))
  (drain)
  (1- (length *objects*)))

(defun marked-size ()
  (loop for id from 1 below (length *objects*)
        sum (primitive-object-size (aref *objects* id))))

;;; For finding out why a program is big
(defun why (x)
  "Print the path of references by which X, or the function named X, was marked."
  (let ((id (id (container (if (and (symbolp x) (not (marked-p x)) (fboundp x))
                               (%symbol-function x)
                               x))))
        (*print-length* 4) (*print-level* 2) (*print-pretty* nil))
    (loop while id
          do (let ((x (aref *objects* id)))
               (format t "~&  ~S~%"
                       (if (code-component-p x)
                           (loop for i below (min 3 (code-n-entries x))
                                 collect (%code-entry-point x i))
                           x)))
             (setq id (and (/= id 0) (aref *parents* id))))))
