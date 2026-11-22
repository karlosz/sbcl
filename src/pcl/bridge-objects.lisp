;;;; The last file: compiling it finishes bridge PCL and writes its objects
;;;; into this fasl (bridge-dump.lisp).

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from software originally released by Xerox
;;;; Corporation. Copyright and release statements follow. Later modifications
;;;; to the software are in the public domain and are provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for more
;;;; information.

(in-package "SB-PCL")

;;; (not in a parallel build's parent, which compiles it for effect only)
(eval-when (:compile-toplevel)
  (unless sb-cold::*compile-for-effect-only*
    (bridge-build)))

(defun !ignore (x) (declare (ignore x)))

(macrolet ((dump-pcl-lambdas ()
             `(list ,@(loop for (name . form) in *bridge-cold-compiles*
                            collect `#'(named-lambda ,name ,@(cdr form)))))
           (dump-pcl-objects ()
             `',(sb-c::make-deferred-dump #'sb-fasl::bridge-dump-all)))
  (dump-pcl-lambdas)
  (!ignore (dump-pcl-objects)))
