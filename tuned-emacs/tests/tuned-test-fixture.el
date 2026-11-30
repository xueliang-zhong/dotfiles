;;; tuned-test-fixture.el --- leak fixture for every ERT suite -*- lexical-binding: t; -*-

;; Loaded by `tuned test' before a module suite.  Every test that passes must
;; leave no async task, queue entry, slot or layer timer behind.  Stress,
;; fault and deep tests do their own, larger checks and are skipped here.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-async-test-kit)

(defvar tuned-test-fixture--warmed nil
  "Non-nil after the one-time process-pipe warm-up.")

(defun tuned-test-fixture--warm ()
  "Start one task before the first baseline, to settle Emacs's own fds."
  (unless tuned-test-fixture--warmed
    (setq tuned-test-fixture--warmed t)
    (tuned-async-start '("true"))
    (tuned-async-test-settle 10)))

(defun tuned-test-fixture--tagged-p (test)
  "Return non-nil when TEST checks its own leaks."
  (seq-intersection (ert-test-tags test) '(:stress :fault :deep)))

(defun tuned-test-fixture--around-run (orig info)
  "Check for async leaks around one ERT test."
  (let ((test (ert--test-execution-info-test info)))
    (if (tuned-test-fixture--tagged-p test)
        (funcall orig info)
      (tuned-test-fixture--warm)
      (let ((before (tuned-async-test-snapshot)))
        (prog1 (funcall orig info)
          (tuned-async-test-settle 10)
          (let ((leaks (tuned-async-test-leaks before)))
            ;; A caller that still calls `make-process' itself can leave a
            ;; pipe descriptor; the async layer's own suites check fds.
            (setq leaks (cl-loop for (key value other) on leaks by #'cdddr
                                 unless (eq key :fds)
                                 append (list key value other)))
            (when leaks
              (error "async state leaked by %s: %S"
                     (ert-test-name test) leaks))))))))

(advice-add 'ert--run-test-internal :around #'tuned-test-fixture--around-run)

(provide 'tuned-test-fixture)
;;; tuned-test-fixture.el ends here
