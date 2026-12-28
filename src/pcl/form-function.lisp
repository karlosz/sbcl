;;;; making functions from forms without the compiler

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; While most of SBCL is derived from the CMU CL system, the code in
;;;; this file was written from scratch after the fork from CMU CL.
;;;;
;;;; This software is in the public domain and is provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for
;;;; more information.

(in-package "SB-PCL")

;;; Every subform becomes a closure. Its argument, ENV, is a list of the values
;;; of all lexical bindings, the innermost one first, followed by the arguments
;;; of the function. NAMES says what the values belong to. An element is one of
;;;   <variable>
;;;   (FUNCTION <name>), (BLOCK <name>), (TAGBODY . <tags>)
;;;   (MACRO <name> . <expander>), (SYMBOL-MACRO <name> . <expansion>),
;;;   (SPECIAL <name>), NIL: the value is not used

(defmacro node (&body body)
  `(lambda (env)
     (declare (list env) (ignorable env))
     ,@body))

(defmacro run (node &optional (env 'env))
  `(funcall (truly-the function ,node) ,env))

(defun find-variable (symbol names)
  (position-if (lambda (name)
                 (if (consp name)
                     (and (memq (car name) '(symbol-macro special))
                          (eq (cadr name) symbol))
                     (eq name symbol)))
               names))

(defun find-operator (operator names)
  (position-if (lambda (name)
                 (and (typep name '(cons (member function macro)))
                      (equal (cadr name) operator)))
               names))

(defun names-lexenv (names lexenv)
  (let ((null-lexenv (sb-kernel:make-null-lexenv)) (vars '()) (funs '()))
    (dolist (name names)
      (cond ((atom name)
             (when name
               (push (cons name (sb-c::make-lambda-var name)) vars)))
            (t
             (let ((key (cadr name)))
               (case (car name)
                 (function
                  (push (cons key (sb-c::make-functional :lexenv null-lexenv))
                        funs))
                 (macro
                  (push (list* key 'sb-sys:macro (cddr name)) funs))
                 (symbol-macro
                  (push (list* key 'sb-sys:macro (cddr name)) vars))
                 (special
                  (push (cons key (sb-c::make-global-var :special key))
                        vars)))))))
    (sb-c::make-lexenv :default (or lexenv null-lexenv)
                       :vars (nreverse vars) :funs (nreverse funs))))

(defun check-value (value ctype type context)
  (loop until (sb-kernel::%%typep value ctype 'functionp)
        do (setq value
                 (restart-case (error 'type-error :datum value
                                                  :expected-type type
                                                  :context context)
                   (use-value (value)
                     :report "Use specified value."
                     :interactive sb-int:read-evaluated-form
                     value))))
  value)

;;; Return a function that takes a list of arguments and does what FORM does
;;; when VARIABLES are bound to the first ones. If CONVERTER returns a function
;;; for a subform, that is called with the arguments instead. LEXENV can have
;;; macros.
(defun form-function (form variables &key (converter (constantly nil)) lexenv)
  (declare (function converter))
  (labels
      ((expand (form names)
         (macroexpand-1 form (names-lexenv names lexenv)))
       (special-p (name)
         (and (symbolp name) (eq (info :variable :kind name) :special)))
       (convert (form names)
         (let ((function (funcall converter form)))
           (cond (function
                  (let ((depth (- (length names) (length variables))))
                    (if (= depth 0)
                        function
                        (node (run function (nthcdr depth env))))))
                 ((symbolp form)
                  (convert-symbol form names))
                 ((atom form)
                  (node form))
                 ((consp (car form))
                  (convert `(funcall #',(car form) ,@(cdr form)) names))
                 (t
                  (let ((index (find-operator (car form) names)))
                    (cond ((null index)
                           (convert-list form names))
                          ((eq (car (nth index names)) 'function)
                           (convert `(funcall #',(car form) ,@(cdr form))
                                    names))
                          (t
                           (convert (expand form names) names))))))))
       (convert-symbol (symbol names)
         (let* ((index (find-variable symbol names))
                (name (and index (nth index names))))
           (cond ((constantp symbol)
                  (let ((value (symbol-value symbol)))
                    (node value)))
                 ((and index (atom name))
                  (node (nth index env)))
                 ((eq (car name) 'special)
                  (node (symbol-value symbol)))
                 (t
                  (multiple-value-bind (expansion expandedp)
                      (expand symbol names)
                    (cond (expandedp
                           (convert expansion names))
                          ((eq (info :variable :kind symbol) :alien)
                           (convert `(sb-alien::%heap-alien
                                      ',(info :variable :alien-info symbol))
                                    names))
                          (t
                           (node (symbol-value symbol)))))))))
       (convert-each (forms names)
         (loop for form in forms collect (convert form names)))
       (convert-progn (forms names)
         (let* ((nodes (convert-each forms names))
                (last (car (last nodes)))
                (others (butlast nodes)))
           (cond ((null nodes) (node nil))
                 ((null others) last)
                 (t (node (dolist (node others)
                            (run node))
                          (run last))))))
       ;; Return the variables that are declared special in BODY, and the forms.
       (parse-specials (body)
         (loop while (typep (car body) '(cons (eql declare)))
               append (loop for declaration in (cdr (pop body))
                            when (typep declaration '(cons (eql special)))
                              append (cdr declaration))
                 into specials
               finally (return (values specials body))))
       (convert-body (body names)
         (multiple-value-bind (specials forms) (parse-specials body)
           (if specials
               (let ((node (convert-progn
                            forms
                            (append (loop for name in specials
                                          collect `(special ,name))
                                    names))))
                 (node (run node (append (make-list (length specials)) env))))
               (convert-progn forms names))))
       ;; Bind VARIABLES to the values of NODES around the forms in BODY.
       (bind (variables nodes body names)
         (let* ((declared (parse-specials body))
                (specials (remove-if-not (lambda (name)
                                           (or (special-p name)
                                               (memq name declared)))
                                         variables))
                (body (convert-body
                       body
                       (append (loop for name in variables
                                     collect (if (memq name specials) nil name))
                               names))))
           (if specials
               (node (let ((values (loop for node in nodes
                                         collect (run node))))
                       (progv specials
                           (loop for variable in variables
                                 for value in values
                                 when (memq variable specials) collect value)
                         (run body (append values env)))))
               (node (run body (nconc (loop for node in nodes
                                            collect (run node))
                                      env))))))
       (convert-lambda (lambda-list body names)
         (binding* (((forms declarations) (parse-body body t))
                    ((llks required optional rest key aux)
                     (parse-lambda-list lambda-list)))
           (let* ((body (append declarations forms))
                  (min (length required))
                  (max (+ min (length optional)))
                  (rest-p (or rest (ll-kwds-keyp llks)))
                  (variables (append required optional rest))
                  (simple-p
                    (and (not (ll-kwds-keyp llks))
                         (null key)
                         (null aux)
                         (every #'symbolp optional)
                         (notany #'special-p variables)
                         (null (intersection variables (parse-specials body)))))
                  (body (if simple-p
                            (convert-body body (append variables names))
                            (convert `(destructuring-bind ,lambda-list .args.
                                        ,@body)
                                     (cons '.args. names)))))
             (node (lambda (&rest args)
                     (let ((count (length args)))
                       (unless (if rest-p (<= min count) (<= min count max))
                         (%program-error "invalid number of arguments: ~S"
                                         count)))
                     (run body
                          (if simple-p
                              (nconc (loop repeat max collect (pop args))
                                     (when rest (list args))
                                     env)
                              (cons args env))))))))
       (convert-functions (definitions names)
         (loop for (name lambda-list . body) in definitions
               collect
               (multiple-value-bind (forms declarations) (parse-body body t)
                 (convert-lambda lambda-list
                                 `(,@declarations
                                   (block ,(fun-name-block-name name) ,@forms))
                                 names))))
       (function-names (definitions)
         (loop for (name) in definitions collect `(function ,name)))
       (convert-list (form names)
         (destructuring-bind (operator . args) form
           (case operator
             (quote
              (let ((value (first args)))
                (node value)))
             ((function sb-c::global-function)
              (let* ((name (first args))
                     (index (and (eq operator 'function)
                                 (find-operator name names))))
                (cond (index
                       (node (nth index env)))
                      ((typep name '(cons (eql lambda)))
                       (convert-lambda (second name) (cddr name) names))
                      ((typep name '(cons (eql named-lambda)))
                       (let ((name (second name))
                             (node (convert-lambda (third name) (cdddr name)
                                                   names)))
                         (node (set-fun-name (run node) name))))
                      (t
                       (node (sb-impl::%coerce-name-to-fun name))))))
             (progn
              (convert-progn args names))
             (locally
              (convert-body args names))
             (eval-when
              (if (intersection (first args) '(:execute eval))
                  (convert-progn (rest args) names)
                  (node nil)))
             ((let let*)
              (destructuring-bind (bindings . body) args
                (let ((variables (loop for binding in bindings
                                       collect (if (consp binding)
                                                   (first binding)
                                                   binding)))
                      (forms (loop for binding in bindings
                                   collect (if (consp binding)
                                               (second binding)))))
                  (if (and (eq operator 'let*) (rest bindings))
                      (convert `(let ((,(first variables) ,(first forms)))
                                  ,@(when (memq (first variables)
                                                (parse-specials body))
                                      `((declare (special ,(first variables)))))
                                  (let* ,(rest bindings) ,@body))
                               names)
                      (bind variables (convert-each forms names) body names)))))
             (flet
              (bind (function-names (first args))
                    (convert-functions (first args) names)
                    (rest args)
                    names))
             (labels
              (let* ((names (append (function-names (first args)) names))
                     (nodes (convert-functions (first args) names))
                     (body (convert-body (rest args) names))
                     (count (length nodes)))
                (node (let ((env (append (make-list count) env)))
                        (loop for cons on env
                              for node in nodes
                              do (setf (car cons) (run node)))
                        (run body)))))
             (macrolet
              (let ((lexenv (names-lexenv names lexenv)))
                (bind (loop for (name lambda-list . body) in (first args)
                            collect `(macro ,name
                                            . ,(make-macro-expander
                                                name lambda-list body lexenv)))
                      (loop repeat (length (first args)) collect (node nil))
                      (rest args)
                      names)))
             (symbol-macrolet
              (bind (loop for (name expansion) in (first args)
                          collect `(symbol-macro ,name . ,expansion))
                    (loop repeat (length (first args)) collect (node nil))
                    (rest args)
                    names))
             (setq
              (destructuring-bind (&optional name form &rest more) args
                (let* ((index (find-variable name names))
                       (specialp (and index (consp (nth index names))
                                      (eq (car (nth index names)) 'special))))
                  (cond (more
                         (convert `(progn (setq ,name ,form) (setq ,@more))
                                  names))
                        ((null args)
                         (node nil))
                        ((and index (atom (nth index names)))
                         (let ((node (convert form names)))
                           (node (setf (nth index env) (run node)))))
                        (t
                         (multiple-value-bind (expansion expandedp)
                             (if specialp name (expand name names))
                           (cond (expandedp
                                  (convert `(setf ,expansion ,form) names))
                                 ((eq (info :variable :kind name) :alien)
                                  (convert `(sb-alien::%set-heap-alien
                                             ',(info :variable :alien-info name)
                                             ,form)
                                           names))
                                 (t
                                  (let ((node (convert form names)))
                                    (node (set name (run node))))))))))))
             (if
              (let ((test (convert (first args) names))
                    (then (convert (second args) names))
                    (else (convert (third args) names)))
                (node (if (run test) (run then) (run else)))))
             (or
              (if (rest args)
                  (let ((first (convert (first args) names))
                        (rest (convert `(or ,@(rest args)) names)))
                    (node (or (run first) (run rest))))
                  (convert (first args) names)))
             ((the the*)
              (destructuring-bind (type form) args
                (let ((node (convert form names)) (context nil) (checkp t))
                  (when (eq operator 'the*)
                    (destructuring-bind (type2 &key ((:context context2))
                                                    derive-type-only
                                               &allow-other-keys)
                        type
                      (setq type type2
                            context context2
                            checkp (not derive-type-only))))
                  (if (or (not checkp) (typep type '(cons (eql values))))
                      node
                      (let* ((type (if (typep type '(cons (eql
                                                           function-designator)))
                                       '(or function symbol)
                                       type))
                             (ctype (specifier-type type)))
                        (node (let ((values (multiple-value-list (run node))))
                                (when values
                                  (setf (first values)
                                        (check-value (first values) ctype type
                                                     context)))
                                (values-list values))))))))
             (sb-sys:with-pinned-objects
              (if (first args)
                  (let ((object (convert (car (first args)) names))
                        (rest (convert `(sb-sys:with-pinned-objects
                                            ,(cdr (first args))
                                          ,@(rest args))
                                       names)))
                    (node (let ((object (run object)))
                            (sb-sys:with-pinned-objects (object)
                              (run rest)))))
                  (convert-progn (rest args) names)))
             ((truly-the sb-c::with-source-form)
              (convert (second args) names))
             (load-time-value
              (let ((value (run (convert (first args) '()) '())))
                (node value)))
             (multiple-value-call
              (let ((function (convert (first args) names))
                    (nodes (convert-each (rest args) names)))
                (node (apply (%coerce-callable-to-fun (run function))
                             (loop for node in nodes
                                   nconc (multiple-value-list (run node)))))))
             (multiple-value-prog1
              (let ((first (convert (first args) names))
                    (rest (convert-progn (rest args) names)))
                (node (multiple-value-prog1 (run first) (run rest)))))
             (progv
              (let ((symbols (convert (first args) names))
                    (values (convert (second args) names))
                    (body (convert-progn (cddr args) names)))
                (node (progv (run symbols) (run values) (run body)))))
             (unwind-protect
              (let ((protected (convert (first args) names))
                    (cleanup (convert-progn (rest args) names)))
                (node (unwind-protect (run protected) (run cleanup)))))
             (catch
              (let ((tag (convert (first args) names))
                    (body (convert-progn (rest args) names)))
                (node (catch (run tag) (run body)))))
             (throw
              (let ((tag (convert (first args) names))
                    (value (convert (second args) names)))
                (node (throw (run tag) (run value)))))
             (block
              (let ((body (convert-progn (rest args)
                                         (cons `(block ,(first args)) names))))
                (node (block nil
                        (run body
                             (cons (lambda (node env) (return (run node env)))
                                   env))))))
             (return-from
              (let ((index (position `(block ,(first args)) names
                                     :test #'equal))
                    (value (convert (second args) names)))
                (unless index
                  (error "return for unknown block: ~S" (first args)))
                (node (funcall (truly-the function (nth index env))
                               value env))))
             (tagbody
              (let* ((names (cons `(tagbody ,@(remove-if #'consp args)) names))
                     (statements (loop for statement in args
                                       collect (if (consp statement)
                                                   (convert statement names)
                                                   statement))))
                (node (let* ((catch-tag (list nil))
                             (env (cons catch-tag env))
                             (next statements))
                        (block tagbody
                          (loop
                            (let ((tag (catch catch-tag
                                         (dolist (statement next)
                                           (when (functionp statement)
                                             (run statement)))
                                         (return-from tagbody nil))))
                              (setq next (member tag statements)))))))))
             (go
              (let* ((tag (first args))
                     (index (position-if
                             (lambda (name)
                               (and (typep name '(cons (eql tagbody)))
                                    (member tag (cdr name))))
                             names)))
                (unless index
                  (error "attempt to GO to nonexistent tag: ~S" tag))
                (node (throw (nth index env) tag))))
             (t
              (cond ((and (memq operator '(typep sb-c::%instance-typep))
                          (constantp (second args))
                          (null (cddr args)))
                     (let ((node (convert (first args) names))
                           (ctype (specifier-type
                                   (constant-form-value (second args)))))
                       (node (sb-kernel::%%typep (run node) ctype))))
                    ((macro-function operator lexenv)
                     (convert (expand form names) names))
                    ((special-operator-p operator)
                     (error "~S can't be used without the compiler." operator))
                    (t
                     (let ((nodes (convert-each args names)))
                       (node (apply operator
                                    (loop for node in nodes
                                          collect (run node))))))))))))
    (convert form variables)))

;;; Return the value of FORM when VARIABLES are bound to VALUES.
(defun form-value (form &optional variables values lexenv)
  (funcall (the function (form-function form variables :lexenv lexenv))
           values))

(defun make-macro-expander (name lambda-list body lexenv)
  (form-value (sb-int:make-macro-lambda nil lambda-list body 'macrolet name)
              '() '() lexenv))
