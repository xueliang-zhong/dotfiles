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

(defun tuned-test-fixture--temp-names ()
  "Return the tuned-* names in `temporary-file-directory'."
  (seq-filter (lambda (name) (string-prefix-p "tuned-" name))
              (directory-files temporary-file-directory nil "\\`tuned-")))

(defun tuned-test-fixture--check-temp-dirs (before test)
  "Fail when TEST left a new tuned-* temporary file or folder behind."
  (let ((known (make-hash-table :test #'equal))
        new)
    (dolist (name before) (puthash name t known))
    (dolist (name (tuned-test-fixture--temp-names))
      (unless (gethash name known)
        (push name new)))
    (when new
      (error "temporary files leaked by %s: %S"
             (ert-test-name test) (nreverse new)))))

(defun tuned-test-fixture--around-run (orig info)
  "Check for async leaks around one ERT test."
  (let ((test (ert--test-execution-info-test info)))
    (if (tuned-test-fixture--tagged-p test)
        (funcall orig info)
      (tuned-test-fixture--warm)
      (let ((before (tuned-async-test-snapshot))
            (temp-before (tuned-test-fixture--temp-names)))
        (prog1 (funcall orig info)
          (tuned-async-test-settle 10)
          (tuned-test-fixture--check-temp-dirs temp-before test)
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
