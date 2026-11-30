;;; integration-windows-tests.el --- C2 display policy -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-windows)
(require 'tuned-git-status)
(require 'tuned-dired)
(require 'tuned-git-test-kit)

(defun tuned-integration-windows--source ()
  "Make a selected source window and return its buffer."
  (let ((buffer (get-buffer-create "*tuned-integration-source*")))
    (with-current-buffer buffer (erase-buffer) (insert "source\n"))
    (delete-other-windows)
    (switch-to-buffer buffer)
    buffer))

(defun tuned-integration-windows--source-ok-p (source)
  "Return non-nil when SOURCE still has its own window and buffer."
  (let ((window (get-buffer-window source)))
    (and window (eq (window-buffer window) source))))

(ert-deftest tuned-integration-c2.1-git-status-keeps-the-source ()
  "Opening the Git status view does not replace the source window."
  (let ((repo (tuned-git-test-repo))
        (source (tuned-integration-windows--source)))
    (unwind-protect
        (progn
          (let ((default-directory repo))
            (tuned-git-status))
          (should (tuned-integration-windows--source-ok-p source)))
      (when (get-buffer "*tuned-integration-source*")
        (kill-buffer "*tuned-integration-source*"))
      (dolist (buffer (buffer-list))
        (when (string-prefix-p "*git-status:" (buffer-name buffer))
          (kill-buffer buffer)))
      (delete-directory repo t))))

(ert-deftest tuned-integration-c2.1-dired-keeps-the-source ()
  "Opening a Dired listing does not replace the source window."
  (let* ((directory (make-temp-file "tuned-integration-dired-" t))
         (source (tuned-integration-windows--source)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" directory) (insert "a\n"))
          (tuned-dired-noselect directory)
          (should (tuned-integration-windows--source-ok-p source)))
      (when (get-buffer "*tuned-integration-source*")
        (kill-buffer "*tuned-integration-source*"))
      (dolist (buffer (buffer-list))
        (when (string-prefix-p "*tuned-dired" (buffer-name buffer))
          (kill-buffer buffer)))
      (delete-directory directory t))))

(provide 'integration-windows-tests)
;;; integration-windows-tests.el ends here
