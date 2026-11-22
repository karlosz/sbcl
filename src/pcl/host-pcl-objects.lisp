;;;; What host PCL built, for genesis to write into the cold core
;;;; (src/cold/host-pcl-dump.lisp).  The last of the cold files: host PCL's
;;;; build ends as the cross-compiler compiles it.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from software originally released by Xerox
;;;; Corporation. Copyright and release statements follow. Later modifications
;;;; to the software are in the public domain and are provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for more
;;;; information.

(in-package "SB-PCL")

;;; (Not as a parallel build's parent compiles it for its effect: its child
;;; compiles it.)
(eval-when (:compile-toplevel)
  (unless sb-cold::*compile-for-effect-only*
    (host-pcl-build)))

(defun !ignore (x) (declare (ignore x)))

(macrolet ((dump-pcl-lambdas ()
             `(list ,@(loop for (name . form) in *host-pcl-cold-compiles*
                            collect `#'(named-lambda ,name ,@(cdr form)))))
           (dump-pcl-objects ()
             `',(sb-c::make-deferred-dump #'sb-fasl::host-pcl-dump-objects)))
  (dump-pcl-lambdas)
  (!ignore (dump-pcl-objects)))
