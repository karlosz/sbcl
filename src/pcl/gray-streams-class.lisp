;;;; class and generic function definitions for the SBCL Gray streams
;;;; implementation, based on the CMUCL Gray streams implementation,
;;;; based on the stream-definition-by-user proposal by David N. Gray

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is in the public domain and is provided with absolutely no
;;;; warranty. See the COPYING and CREDITS files for more information.

(in-package "SB-GRAY")

;;; See minor rant in call-next-method about this EVAL-WHEN.
(eval-when (:compile-toplevel :load-toplevel :execute)
(defclass stream-function (standard-generic-function) ()
  (:metaclass sb-mop:funcallable-standard-class)))
(defmacro !def-stream-generic (name ll &rest rest)
  `(progn (fmakunbound ',name)
          (defgeneric ,name ,ll (:generic-function-class stream-function) ,@rest)
          (sb-pcl::!install-cross-compiled-methods ',name)))

(!def-stream-generic stream-element-type (stream)
  (:documentation
   "Return a type specifier for the kind of object returned by the
  STREAM. The class SB-GRAY:FUNDAMENTAL-CHARACTER-STREAM provides a
  default method which returns CHARACTER."))

(!def-stream-generic open-stream-p (stream)
  (:documentation
   "Return true if STREAM is not closed. A default method is provided
  by class FUNDAMENTAL-STREAM which returns true if CLOSE has not been
  called on the stream."))

(!def-stream-generic close (stream &key abort)
  (:documentation
   "Close the given STREAM. No more I/O may be performed, but
  inquiries may still be made. If :ABORT is true, an attempt is made
  to clean up the side effects of having created the stream."))

(!def-stream-generic input-stream-p (stream)
  (:documentation "Can STREAM perform input operations?"))

(!def-stream-generic interactive-stream-p (stream)
  (:documentation "Is STREAM an interactive stream?"))

(!def-stream-generic output-stream-p (stream)
  (:documentation "Can STREAM perform output operations?"))

(!def-stream-generic binary-input-stream-p (stream)
  (:documentation "Does STREAM perform binary input operations?"))

(!def-stream-generic binary-output-stream-p (stream)
  (:documentation "Does STREAM perform binary output operations?"))

(!def-stream-generic character-input-stream-p (stream)
  (:documentation "Does STREAM perform character input operations?"))

(!def-stream-generic character-output-stream-p (stream)
  (:documentation "Does STREAM perform character output operations?"))

(defclass fundamental-stream (standard-object stream)
  ((open-p :initform t :accessor stream-open-p))
  (:documentation "Base class for all Gray streams."))

;;; Define the stream classes.
(defclass fundamental-input-stream (fundamental-stream) nil
  (:documentation "Superclass of all Gray input streams."))

(defclass fundamental-output-stream (fundamental-stream) nil
  (:documentation "Superclass of all Gray output streams."))

(defclass fundamental-character-stream (fundamental-stream) nil
  (:documentation
   "Superclass of all Gray streams whose element-type is a subtype of character."))

(defclass fundamental-binary-stream (fundamental-stream) nil
  (:documentation "Superclass of all Gray streams whose element-type
is a subtype of unsigned-byte or signed-byte."))

(defclass fundamental-character-input-stream
    (fundamental-input-stream fundamental-character-stream) nil
  (:documentation "Superclass of all Gray input streams whose element-type
is a subtype of character."))

(defclass fundamental-character-output-stream
    (fundamental-output-stream fundamental-character-stream) nil
  (:documentation "Superclass of all Gray output streams whose element-type
is a subtype of character."))

(defclass fundamental-binary-input-stream
    (fundamental-input-stream fundamental-binary-stream) nil
  (:documentation "Superclass of all Gray input streams whose element-type
is a subtype of unsigned-byte or signed-byte."))

(defclass fundamental-binary-output-stream
    (fundamental-output-stream fundamental-binary-stream) nil
  (:documentation "Superclass of all Gray output streams whose element-type
is a subtype of unsigned-byte or signed-byte."))

;;; Ensure that classes are finalized here so that our bootstrap does
;;; not populate PCL method caches with layouts that are later
;;; invalidated by lazy class finalization.
(sb-pcl::map-all-classes #'sb-mop:finalize-inheritance (find-class 'fundamental-stream))

;;; This is not in the Gray stream proposal, so it is left here
;;; as example code.
;;;
;;; example character input and output streams
#|
(defclass character-output-stream (fundamental-character-output-stream)
  ((lisp-stream :initarg :lisp-stream
                :accessor character-output-stream-lisp-stream)))

(defclass character-input-stream (fundamental-character-input-stream)
  ((lisp-stream :initarg :lisp-stream
                :accessor character-input-stream-lisp-stream)))
|#
