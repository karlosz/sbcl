;;;; Tests of SB-DELIVER: a program has to do the same before and after the
;;;; parts of the system that it doesn't need are left out.

#-(and arm64 (not immobile-space)) (invoke-restart 'run-tests::skip-file)

;;; For edge.lisp. Once ASDF is loaded, it would look for their .asd files.
(require :sb-bsd-sockets)
(require :sb-posix)
(require :sb-deliver)

(defun call-with-fasl (function name)
  (with-scratch-file (fasl "fasl")
    (compile-file (format nil "../contrib/sb-deliver/tests/~A.lisp" name) :output-file fasl)
    (funcall function fasl)))

(defun call-with-program (function fasl options)
  (with-scratch-file (program "exe")
    (apply #'sb-deliver:deliver (list fasl) :file program :toplevel "program::main" options)
    (funcall function program)))

(defmacro with-program ((program name &rest options) &body body)
  `(call-with-fasl (lambda (fasl)
                     (call-with-program (lambda (,program) (declare (ignorable ,program)) ,@body)
                                        fasl (list ,@options)))
                   ,name))

;;; Deliver a program without each list of parts, at the same time.
(defun check-program (name tests &rest drops)
  (flet ((check (fasl drop)
           (let ((*standard-output* (make-broadcast-stream))
                 ;; for the names of scratch files
                 (*random-state* (make-random-state t)))
             (call-with-program #'identity fasl (list :test tests :drop drop)))))
    (call-with-fasl (lambda (fasl)
                      #+sb-thread
                      (mapc #'sb-thread:join-thread
                            (loop for drop in drops
                                  collect (sb-thread:make-thread #'check :arguments (list fasl drop))))
                      #-sb-thread
                      (loop for drop in drops do (check fasl drop)))
                    name)))

;;; Return the message of the error, which has to come from SB-DELIVER.
(defun failure (function)
  (handler-case (funcall function)
    (error (condition) (princ-to-string condition))
    (:no-error (&rest values) (error "no error, but ~S" values))))

(defun output (program &rest arguments)
  (with-output-to-string (stream)
    (run-program program arguments :output stream :error stream)))

(defparameter *all* '(:compiler :evaluator :names :class-definition
                      :debug-info :external-formats :character-names))

;;; Without :DEBUG-INFO some messages say less, and without :CHARACTER-NAMES
;;; characters print differently.
(defparameter *all-but-text*
  '(:compiler :evaluator :names :class-definition :external-formats))

(with-test (:name (:deliver :functions-on-the-lists-exist))
  (dolist (part sb-deliver::*parts*)
    (dolist (name (sb-deliver::part-entries (first part)))
      (assert (fboundp name)))))

;;; Without effect, a rule would only make programs larger.
(with-test (:name (:deliver :slots-with-rules-exist))
  (labels ((slots (class)
             (append (mapcar #'sb-mop:slot-definition-name (sb-mop:class-direct-slots class))
                     (mapcan #'slots (sb-mop:class-direct-subclasses class)))))
    (assert (null (loop for (name . rules) in sb-deliver::*slot-rules*
                        for class = (find-class name nil)
                        for slots = (and class (slots class))
                        append (loop for (slot) in rules
                                     unless (member slot slots :test #'string=)
                                     collect (list name slot)))))))

(with-test (:name (:deliver :clos))
  (check-program "clos" '(()) '() *all*))

(with-test (:name (:deliver :clos-at-run-time))
  ;; An alien of unknown type needs the evaluator.
  (check-program "late" '(()) '() (remove :evaluator *all*)))

(with-test (:name (:deliver :slots))
  (check-program "slots" '(()) *all*))

(with-test (:name (:deliver :slots :only-by-known-names))
  (check-program "quiet-slots" '(()) *all*))

(with-test (:name (:deliver :library-functions))
  (check-program "edge" '(()) '() *all-but-text*))

(with-test (:name (:deliver :errors))
  (check-program "fail"
                 '(("type") ("undef") ("args") ("kwargs") ("slot") ("div") ("bounds")
                   ("unbound") ("nogf") ("exit") ("thread") ("term") ("int") ("stack")
                   ("stack2") ("heap"))
                 '() *all*))

(with-test (:name (:deliver :needed-parts-are-found))
  (with-program (program "parts" :test '(("eval") ("name") ("tilde") ("format") ("char") ("error")))
    ;; An error shows where it happened.
    (assert (search "PROGRAM::MAIN" (output program "error"))))
  (check-program "compile" '(()) '())
  (check-program "define-structure" '(()) '())
  (check-program "evaluate" '(()) '() '(:compiler))
  (check-program "define" '(()) '() (remove :class-definition *all*)))

(with-test (:name (:deliver :parts-left-out))
  (with-program (program "parts" :drop *all*)
    (assert (search "EVAL was called, but this program was delivered without it. Use :KEEP '(:EVALUATOR)."
                    (output program "eval")))
    (assert (search "Something is wrong" (output program "error")))
    (assert (not (search "MAIN" (output program "error"))))
    (assert (search "UE9" (output program "char")))
    (assert (equal (string-trim '(#\Newline #\Space) (output program "inside")) "NIL")))
  (with-program (program "parts" :drop '(:compiler))
    (assert (search "(:FUN 6)" (output program "eval")))
    (assert (not (search "SB-C" (output program "inside")))))
  (with-program (program "parts" :drop '(:names) :keep (list (intern "BY-NAME" "PROGRAM")))
    (assert (search ":FOUND" (output program "name")))
    ;; ~/BY-TILDE/ in a constant string is a reference to the function.
    (assert (search "TILDE" (output program "tilde"))))
  (with-program (program "define" :drop '(:class-definition))
    (assert (search "Use :KEEP '(:CLASS-DEFINITION)." (output program)))))

(with-test (:name (:deliver :without-c-debugging-information))
  (flet ((debug-info-p (file)
           (with-open-file (stream file :external-format :latin-1)
             (let ((runtime (make-string (with-open-file (runtime *runtime-pathname*)
                                           (file-length runtime)))))
               (search ".debug_info" runtime :end2 (read-sequence runtime stream))))))
    (when (debug-info-p *runtime-pathname*)
      (with-program (program "parts")
        (assert (not (debug-info-p program)))
        (assert (search ":FOUND" (output program "name")))))))

(with-test (:name (:deliver :compression))
  #+sb-core-compression
  (flet ((size (file)
           (with-open-file (stream file :element-type '(unsigned-byte 8))
             (file-length stream))))
    (with-program (small "parts" :compression t :test '(("eval") ("name") ("error")))
      (with-program (program "parts")
        (assert (< (size small) (/ (size program) 2))))))
  #-sb-core-compression
  (assert (search "zstd" (failure (lambda () (with-program (program "parts" :compression t)))))))

(with-test (:name (:deliver :difference-is-an-error))
  (let ((message (failure (lambda ()
                            (with-program (program "parts" :drop '(:evaluator)
                                                   :test '(("eval"))))))))
    (assert (search "behaves differently with the arguments (\"eval\")" message))))

(with-test (:name (:deliver :wrong-arguments))
  (flet ((message (&rest arguments)
           (failure (lambda () (apply #'sb-deliver:deliver arguments)))))
    (assert (search ":PRINTER" (message '("x.fasl") :file "x" :toplevel 'car
                                        :drop '(:printer))))
    (assert (search "BOOLEAN" (message '("x.fasl") :file "x" :toplevel 'car
                                        :compression 100)))
    (assert (search "TOPLEVEL" (message '("x.fasl") :file "x")))
    (assert (search "FILE" (message '("x.fasl") :toplevel 'car)))))
