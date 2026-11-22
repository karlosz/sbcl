;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from software originally released by Xerox
;;;; Corporation. Copyright and release statements follow. Later modifications
;;;; to the software are in the public domain and are provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for more
;;;; information.

(in-package "SB-PCL")

(eval-when (:compile-toplevel)
  (unless sb-cold::*compile-for-effect-only*
    (dolist (root '(sb-kernel::condition function structure-object))
      (let ((names nil))
        (sb-kernel::do-subclassoids ((classoid layout) (sb-kernel:find-classoid root))
          (declare (ignore layout))
          (push (sb-kernel:classoid-name classoid) names))
        (dolist (name (sort names #'string< :key #'bridge-sort-key))
          (find-class name))))
    (setf *the-system-si-method*
          (find-method #'shared-initialize () (list *the-class-slot-object* *the-class-t*))
          *the-system-ii-method*
          (find-method #'initialize-instance () (list *the-class-slot-object*)))
    ;; final dfuns for PCL's own generic functions, initial ones for the rest
    (mapc #'update-dfun (bridge-generic-functions))
    (destructuring-bind (early-gfs . early-classes) *early-definitions*
      (let ((classes nil))
        (map-all-classes (lambda (class)
                           (when (sb-mop:class-finalized-p class) (push class classes))))
        (dolist (name early-gfs)
          (make-cold-init-dfun name classes)))
      ;; Instances of the early classes: their effective methods check
      ;; keywords, which needs the compiler.
      (make-cold-init-dfun 'make-instance (mapcar #'find-class '(symbol standard-class)))
      (make-cold-init-dfun 'allocate-instance (list (find-class 'standard-class)))
      (make-cold-init-dfun 'initialize-instance early-classes)
      (make-cold-init-dfun 'shared-initialize early-classes))
    ;; The target computes its own effective methods.
    (dolist (gf (bridge-generic-functions))
      (dolist (method (generic-function-methods gf))
        (setf (method-em-cache method) nil)))))

(defun !ignore (x) (declare (ignore x)))

(macrolet ((dump-pcl-lambdas ()
             `(list ,@(loop for form in *bridge-cold-compiles* collect `#',form)))
           (dump-pcl-objects ()
             `',(sb-c::make-deferred-dump #'sb-fasl::bridge-dump-all)))
  (dump-pcl-lambdas)
  (!ignore (dump-pcl-objects)))
