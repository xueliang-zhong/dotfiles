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
    (with-current-buffer buffer
      (erase-buffer)
      (insert "source\n")
      ;; The policy only treats text and programming modes as source windows.
      (text-mode))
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

(ert-deftest tuned-integration-c2.2-respected-role-keeps-its-window ()
  "A Git status window survives another special view opening."
  (let* ((repo (tuned-git-test-repo))
         (hash (tuned-git-test-output repo "rev-parse" "HEAD"))
         (source (tuned-integration-windows--source))
         status)
    (unwind-protect
        (progn
          (let ((default-directory repo))
            (cl-letf (((symbol-function 'display-buffer)
                       (lambda (value &rest _) (setq status value) value)))
              (tuned-git-status)))
          (unless (get-buffer-window status) (display-buffer status))
          (should (get-buffer-window status))
          (let ((default-directory repo))
            (tuned-git-show-commit hash))
          (should (get-buffer-window status))
          (should (tuned-integration-windows--source-ok-p source)))
      (when (buffer-live-p source) (kill-buffer source))
      (when (buffer-live-p status) (kill-buffer status))
      (let ((show (get-buffer (format "*git-show: %s*" hash))))
        (when (buffer-live-p show) (kill-buffer show)))
      (delete-directory repo t))))

(ert-deftest tuned-integration-c2.3-quit-restores-the-source ()
  "Quitting the commit view leaves the source window and its buffer."
  (let* ((repo (tuned-git-test-repo))
         (hash (tuned-git-test-output repo "rev-parse" "HEAD"))
         (source (tuned-integration-windows--source))
         (show (let ((default-directory repo))
                 (tuned-git-show-commit hash)
                 (get-buffer (format "*git-show: %s*" hash)))))
    (unwind-protect
        (progn
          (should (get-buffer-window show))
          (with-current-buffer show (quit-window))
          (should (tuned-integration-windows--source-ok-p source))
          (should (or (not (buffer-live-p show))
                      (not (get-buffer-window show)))))
      (when (buffer-live-p source) (kill-buffer source))
      (when (buffer-live-p show) (kill-buffer show))
      (delete-directory repo t))))

(defun tuned-integration-windows--random-sequences (count)
  "Run COUNT seeded sequences of open and quit operations.
Return non-nil when the source window survived every step."
  (let* ((repo (tuned-git-test-repo))
         (hash (tuned-git-test-output repo "rev-parse" "HEAD"))
         (directory (make-temp-file "tuned-integration-random-" t))
         (source (tuned-integration-windows--source)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" directory) (insert "a\n"))
          (dotimes (sequence count)
            (random (format "tuned-window-%d" sequence))
            (dotimes (step 30)
              (let ((operation (random 4)))
                (pcase operation
                  (0 (let ((default-directory repo)) (tuned-git-status)))
                  (1 (let ((default-directory repo))
                       (tuned-git-show-commit hash)))
                  (2 (tuned-dired-noselect directory))
                  (3 (let ((window
                            (seq-find
                             (lambda (window)
                               (memq (tuned-windows-window-role window)
                                     '(git-status git-show dired)))
                             (window-list))))
                       (when window
                         (with-selected-window window (quit-window))))))
                (unless (buffer-live-p source)
                  (ert-fail
                   (format "sequence %d step %d op %d killed the source"
                           sequence step operation)))
                (should (tuned-integration-windows--source-ok-p source))))))
      (when (buffer-live-p source) (kill-buffer source))
      (dolist (buffer (buffer-list))
        (when (or (string-prefix-p "*git-status:" (buffer-name buffer))
                  (string-prefix-p "*git-show:" (buffer-name buffer))
                  (string-prefix-p "*tuned-dired" (buffer-name buffer)))
          (kill-buffer buffer)))
      (delete-directory directory t)
      (delete-directory repo t))
    t))

(ert-deftest tuned-integration-c2.4-random-window-sequence ()
  "Ten seeded sequences of open and quit operations keep the source window."
  (should (tuned-integration-windows--random-sequences 10)))

(ert-deftest tuned-integration-c2.4-stress-window-sequences ()
  "Two hundred seeded sequences keep the source window."
  :tags '(:stress)
  (should (tuned-integration-windows--random-sequences 200)))

(provide 'integration-windows-tests)
;;; integration-windows-tests.el ends here
