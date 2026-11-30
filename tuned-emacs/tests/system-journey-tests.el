;;; system-journey-tests.el --- real daemon journeys -*- lexical-binding: t; -*-

;; P1 of doc/integration-test-plan.md.  Run with `tuned test --system'.

;;; Code:

(require 'ert)
(require 'tuned-system-kit)
(require 'tuned-git-test-kit)

(ert-deftest tuned-system-j1-first-start ()
  "A fresh daemon reaches the home screen with no load failures."
  :tags '(:system)
  (tuned-system-with-emacs (handle)
    (should (tuned-system-eval handle '(featurep 'tuned-home)))
    (should (null (tuned-system-eval handle 'tuned-load-failures)))
    (should (stringp (tuned-system-eval handle '(emacs-init-time))))
    (should (equal (tuned-system-eval
                    handle '(progn (tuned-home)
                                   (buffer-name (get-buffer "*Tuned Emacs*"))))
                   "*Tuned Emacs*"))
    (should (null (tuned-system-problems handle)))))

(ert-deftest tuned-system-j2-git-status-chain ()
  "A real daemon opens a repository status buffer and renders it."
  :tags '(:system)
  (let ((repo (tuned-git-test-repo))
        handle)
    (unwind-protect
        (progn
          (setq handle (tuned-system-start))
          (tuned-system-eval handle
                             `(progn (find-file ,(expand-file-name "file-0.txt" repo))
                                     nil))
          (tuned-system-eval handle `(let ((default-directory ,repo))
                                       (tuned-git-status)))
          (should (tuned-system-wait-until
                   handle
                   '(let ((buffer
                           (seq-find
                            (lambda (candidate)
                              (string-prefix-p "*git-status:" (buffer-name candidate)))
                            (buffer-list))))
                      (and buffer
                           (with-current-buffer buffer buffer-read-only)))
                   15))
          (should (null (tuned-system-problems handle))))
      (when handle (tuned-system-stop handle))
      (delete-directory repo t))))

(provide 'system-journey-tests)
;;; system-journey-tests.el ends here
