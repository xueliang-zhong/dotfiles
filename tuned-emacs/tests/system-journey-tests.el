;;; system-journey-tests.el --- real daemon journeys -*- lexical-binding: t; -*-

;; P1 of doc/integration-test-plan.md.  Run with `tuned test --system'.

;;; Code:

(require 'ert)
(require 'tuned-system-kit)
(require 'tuned-git-test-kit)
(require 'tuned-git-core)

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


(ert-deftest tuned-system-j3-cancel-a-slow-commit ()
  "A slow commit can be cancelled from the daemon without leaving a lock."
  :tags '(:system)
  (let* ((repo (tuned-git-test-repo))
         (hook (expand-file-name ".git/hooks/pre-commit" repo))
         (before (tuned-git-test-output repo "rev-parse" "HEAD"))
         (key (tuned-git-core-queue-key repo)))
    (unwind-protect
        (progn
          (tuned-git-test--run repo "add" "untracked.txt")
          (with-temp-file hook (insert "#!/bin/sh\nsleep 30\n"))
          (set-file-modes hook #o755)
          (tuned-system-with-emacs (handle)
            (tuned-system-eval
             handle
             `(progn (find-file ,(expand-file-name "untracked.txt" repo))
                     nil))
            (tuned-system-eval
             handle
             `(progn
                (tuned-git-core-enqueue
                 (list :root ,repo :action "commit"
                       :attempts '(("commit" "-m" "slow"))))
                nil))
            (should (tuned-system-wait-until
                     handle `(tuned-async-queue-busy-p (tuned-git-core-queue-key ,repo))
                     10))
            (tuned-system-eval handle `(tuned-git-core-cancel ,repo))
            (should (tuned-system-wait-until
                     handle `(not (tuned-async-queue-busy-p (tuned-git-core-queue-key ,repo)))
                     10))
            (should-not (file-exists-p (expand-file-name ".git/index.lock" repo)))
            (should (equal before (tuned-git-test-output repo "rev-parse" "HEAD")))))
      (delete-directory repo t))))

(ert-deftest tuned-system-j7-lookup-opens-a-page ()
  "Looking up a shell command in the daemon opens its lookup buffer."
  :tags '(:system)
  (skip-unless (executable-find "man"))
  (let ((file (make-temp-file "tuned-lookup-" nil ".sh")))
    (unwind-protect
        (progn
          (with-temp-file file (insert "#!/bin/sh\nls -l\n"))
          (tuned-system-with-emacs (handle)
            (tuned-system-eval handle `(progn (find-file ,file)
                                              (sh-mode)
                                              (goto-char (point-min))
                                              (search-forward "ls")
                                              (backward-char 2)
                                              nil))
            (tuned-system-eval
             handle
             '(progn
                (tuned-lookup--show "ls" "LS(1)\n\nlist directory")
                nil))
            (should (tuned-system-wait-until
                     handle '(seq-some (lambda (buffer)
                                        (string-prefix-p "*lookup:" (buffer-name buffer)))
                                      (buffer-list))
                     20))
            (should (tuned-system-eval handle `(and (get-file-buffer ,file) t)))))
      (delete-file file))))

(ert-deftest tuned-system-j5-dired-lists-and-previews ()
  "A daemon Dired lists a folder and renders a preview buffer."
  :tags '(:system)
  (let* ((directory (make-temp-file "tuned-j5-" t))
         (buffer nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" directory) (insert "hello\n"))
          (with-temp-file (expand-file-name "bin.dat" directory)
            (set-buffer-multibyte nil)
            (insert (make-string 64 0)))
          (make-directory (expand-file-name "sub" directory))
          (tuned-system-with-emacs (handle)
            (setq buffer (tuned-system-eval
                          handle `(buffer-name (tuned-dired-noselect ,directory))))
            (should (tuned-system-wait-until
                     handle `(with-current-buffer ,buffer buffer-read-only) 15))
            (should (tuned-system-eval
                     handle `(with-current-buffer ,buffer
                               (and (string-match-p "a.txt" (buffer-string))
                                    (string-match-p "bin.dat" (buffer-string))))))
            (tuned-system-eval handle '(progn (tuned-dired-preview--show "hello") nil))
            (should (tuned-system-eval
                     handle '(with-current-buffer tuned-dired-preview-buffer-name
                               (string-match-p "hello" (buffer-string)))))))
      (when (and buffer (get-buffer buffer)) (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest tuned-system-j4-conflict-is-shown ()
  "A conflicted merge is visible in the daemon status buffer."
  :tags '(:system)
  (let* ((fixture (tuned-git-test-remote-with-peer))
         (repo (plist-get fixture :repo))
         (peer (plist-get fixture :peer))
         (file (expand-file-name "file-0.txt" repo))
         (branch (tuned-git-test-output repo "rev-parse" "--abbrev-ref" "HEAD")))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "file-0.txt" peer)
            (insert "peer\n"))
          (tuned-git-test--run-ok peer "commit" "-am" "peer")
          (tuned-git-test--run-ok peer "push" "-q" "origin" branch)
          (with-temp-file file (insert "local\n"))
          (tuned-git-test--run-ok repo "commit" "-am" "local")
          (tuned-git-test--run-ok repo "fetch" "-q" "origin")
          (should-not (zerop (tuned-git-test--run
                              repo "merge" "--no-edit"
                              (format "origin/%s" branch))))
          (should (string-match-p
                   "UU"
                   (tuned-git-test-output repo "status" "--porcelain")))
          (tuned-system-with-emacs (handle)
            (tuned-system-eval handle `(progn (find-file ,file) nil))
            (tuned-system-eval handle `(let ((default-directory ,repo))
                                         (tuned-git-status) nil))
            (should (tuned-system-wait-until
                     handle
                     '(let ((buffer (seq-find
                                     (lambda (candidate)
                                       (string-prefix-p "*git-status:"
                                                        (buffer-name candidate)))
                                     (buffer-list))))
                        (and buffer (with-current-buffer buffer buffer-read-only)))
                     15))
            (should (tuned-system-eval
                     handle
                     '(let ((buffer (seq-find
                                     (lambda (candidate)
                                       (string-prefix-p "*git-status:"
                                                        (buffer-name candidate)))
                                     (buffer-list))))
                        (and buffer
                             (with-current-buffer buffer
                               (string-match-p "unmerged\\|conflict"
                                               (buffer-string)))))))))
      (dolist (directory (list repo peer (plist-get fixture :remote)))
        (ignore-errors (delete-directory directory t))))))

(ert-deftest tuned-system-j6-org-block-runs-and-cancels ()
  "An Org block runs in the daemon, is cancelled, and leaves no process."
  :tags '(:system)
  (let ((file (make-temp-file "tuned-j6-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* Test\n\n#+begin_src bash :async yes\nsleep 30\n#+end_src\n"))
          (tuned-system-with-emacs (handle)
            (tuned-system-eval
             handle
             `(progn
                (require 'org)
                (require 'ob-shell)
                (require 'tuned-org-babel-async)
                (require 'tuned-jobs)
                (find-file ,file)
                (org-mode)
                (setq org-confirm-babel-evaluate nil)
                (goto-char (point-min))
                (re-search-forward "^#\\+begin_src")
                (goto-char (match-beginning 0))
                (org-babel-execute-src-block)
                nil))
            (accept-process-output nil 0.5)
            (should (tuned-system-eval
                     handle
                     '(seq-some (lambda (task)
                                  (and (eq (tuned-jobs--task-kind task) 'operation)
                                       (tuned-jobs--running-p task)))
                                tuned-jobs--tasks)))
            (tuned-system-eval
             handle
             '(let ((task (seq-find
                           (lambda (task)
                             (and (eq (tuned-jobs--task-kind task) 'operation)
                                  (tuned-jobs--running-p task)))
                           tuned-jobs--tasks)))
                (when task (tuned-jobs-cancel task))
                nil))
            (should (tuned-system-wait-until
                     handle
                     '(not (seq-some (lambda (task)
                                       (and (eq (tuned-jobs--task-kind task) 'operation)
                                            (tuned-jobs--running-p task)))
                                     tuned-jobs--tasks))
                     10))
            (should (tuned-system-eval
                     handle
                     `(with-current-buffer (get-file-buffer ,file)
                        (string-match-p "cancelled" (buffer-string)))))))
      (delete-file file))))

(ert-deftest tuned-system-j8-spell-checker-is-available ()
  "The daemon can build the spell checker command when one is installed."
  :tags '(:system)
  (tuned-system-with-emacs (handle)
    (if (tuned-system-eval handle '(tuned-consult-spell--program))
        (should (tuned-system-eval
                 handle '(and (listp (tuned-consult-spell--command)) t)))
      (ert-skip "No spell checker is on the daemon's PATH"))))

(provide 'system-journey-tests)
;;; system-journey-tests.el ends here
