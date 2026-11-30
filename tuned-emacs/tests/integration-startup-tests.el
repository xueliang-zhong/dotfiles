;;; integration-startup-tests.el --- C5 startup and doctor -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-doctor)

(ert-deftest tuned-integration-c5.1-doctor-runs-without-load-failures ()
  "A loaded profile has no load failures and the doctor renders a report."
  (should (null (bound-and-true-p tuned-load-failures)))
  (let ((report (tuned-doctor-report)))
    (should (stringp report))
    (should (string-match-p "tuned-emacs" report))
    (should-not (string-match-p "FAIL.*load failures" report))))


(require 'tuned-core)
(require 'tuned-home)
(require 'seq)

(ert-deftest tuned-integration-c5.3-lock-drift-is-reported ()
  "A lock naming a different version is reported without stopping startup."
  (let* ((lock-file (tuned-packages-lock-file))
         (temporary (make-temp-file "tuned-lock-drift-" nil ".lock")))
    (unwind-protect
        (progn
          (with-temp-file temporary
            (insert-file-contents lock-file)
            (goto-char (point-max))
            (insert "tuned-test-drift 0.0.0\n"))
          (cl-letf (((symbol-function 'tuned-packages-lock-file)
                     (lambda () temporary)))
            (let ((drift (tuned-packages-drift temporary))
                  (result (tuned-doctor--check-packages-lock)))
              (should (seq-some
                       (lambda (item)
                         (eq (plist-get item :package) 'tuned-test-drift))
                       drift))
              ;; A locked package that is not installed is a warning: the
              ;; profile still works without it.
              (should (eq 'absent (plist-get (car (seq-filter
                                                  (lambda (item)
                                                    (eq (plist-get item :package)
                                                        'tuned-test-drift))
                                                  drift))
                                             :kind)))
              (should (eq 'warn (plist-get result :status)))
              (should (string-match-p "tuned-test-drift"
                                      (plist-get result :detail)))))
          ;; The doctor reports drift; the profile still started.
          (should (null tuned-load-failures)))
      (delete-file temporary))))

(ert-deftest tuned-integration-c5.4-home-lists-recent-files ()
  "The home screen lists a recent file and its digit opens it."
  (let* ((file (make-temp-file "tuned-home-recent-" nil ".txt"))
         (recentf-list (cons file recentf-list))
         (buffer (tuned-home)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (should (string-match-p
                     (regexp-quote (abbreviate-file-name file))
                     (buffer-string))))
          (switch-to-buffer buffer)
          (execute-kbd-macro (kbd "1"))
          (should (equal (buffer-file-name) file)))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (delete-file file))))

(provide 'integration-startup-tests)
;;; integration-startup-tests.el ends here
