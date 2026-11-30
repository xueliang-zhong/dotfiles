;;; tuned-conformance-kit.el --- responsive-module conformance tests -*- lexical-binding: t; -*-

;; WP6 of doc/quality-test-plan.md.  A module supplies a few lambdas; the
;; kit defines the same three tests for each: kill the owning buffer during
;; the work, make the external program unavailable, and run a large input
;; under the stall meter.

;;; Code:

(require 'ert)
(require 'tuned-async-test-kit)

(defmacro tuned-conformance-define (module &rest spec)
  "Define conformance tests for MODULE.
SPEC is a plist with :start, :done-p, :large and :stall.  A missing
lambda omits that test."
  (declare (indent 1))
  (let ((start (plist-get spec :start))
        (large (plist-get spec :large))
        (cleanup (plist-get spec :cleanup))
        (stall (or (plist-get spec :stall) 50)))
    `(progn
       (when ,start
         (ert-deftest ,(intern (format "tuned-conformance-%s-kill-buffer-mid-run"
                                        module)) ()
           :tags '(:fault)
           (let ((buffer (funcall ,start)))
             (unwind-protect
                 (progn
                   (when (buffer-live-p buffer) (kill-buffer buffer))
                   (tuned-async-test-settle 30)
                   (should-not (tuned-async-test-live-tasks)))
               (when (buffer-live-p buffer) (kill-buffer buffer))
               (when ,cleanup (funcall ,cleanup)))))
         (ert-deftest ,(intern (format "tuned-conformance-%s-child-fails-to-start"
                                        module)) ()
           :tags '(:fault)
           (let ((exec-path nil)
                 (process-environment '("PATH=")))
             (condition-case nil
                 (funcall ,start)
               (error nil)))
           (tuned-async-test-settle 30)
           (should-not (tuned-async-test-live-tasks))
           (when ,cleanup (funcall ,cleanup))))
       (when ,large
         (ert-deftest ,(intern (format "tuned-conformance-%s-large-input-within-stall-budget"
                                        module)) ()
           :tags '(:stress)
           (let ((meter (tuned-async-test-with-stall-meter meter
                          (funcall ,large))))
             (tuned-async-test-settle 60)
             (should (<= (car meter) ,stall))))))))

(provide 'tuned-conformance-kit)
;;; tuned-conformance-kit.el ends here
