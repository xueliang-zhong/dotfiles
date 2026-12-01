;;; tuned-git-core-tests.el --- tests for the Git core -*- lexical-binding: t; -*-

;; WP3 of doc/quality-test-plan.md, part one: the parser, key and command
;; decisions that the status and command views share.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-git-core)
(require 'tuned-git-test-kit)
(require 'tuned-jobs)
(require 'tuned-async-test-kit)

(ert-deftest tuned-git-core-parses-porcelain-v1 ()
  "Staged, unstaged and untracked records keep their raw paths."
  (let* ((status (concat "## main...origin/main\0"
                         " M spaced file\0"
                         "M  staged.txt\0"
                         "R  new name\0old name\0"
                         "?? new\nfile\0"))
         (entries (tuned-git-core-entries status)))
    (should (equal (nth 0 entries)
                   '(("modified" . "staged.txt")
                     ("renamed" . "new name"))))
    (should (equal (nth 1 entries) '(("modified" . "spaced file"))))
    (should (equal (nth 2 entries) '(("untracked" . "new\nfile"))))))

(ert-deftest tuned-git-core-parses-branch-upstream-and-subject ()
  "Branch, upstream, detached HEAD and subject shapes."
  (should (equal (tuned-git-core-branch "## main...origin/main\0") "main"))
  (should (equal (tuned-git-core-upstream "## main...origin/main\0")
                 "origin/main"))
  (should (equal (tuned-git-core-branch "## HEAD (no branch)\0")
                 "detached HEAD"))
  (should (equal (tuned-git-core-branch "## No commits yet on main\0") "main"))
  (should (equal (tuned-git-core-subject
                  "abc123 (HEAD -> main, origin/main) a subject\n")
                 "a subject"))
  (should (equal (tuned-git-core-subject "not a log line") "")))

(ert-deftest tuned-git-core-queue-key-follows-links-and-subfolders ()
  "The same repository through a symlink or a subfolder shares one key."
  (let* ((repo (tuned-git-test-repo))
         (sub (expand-file-name "folder" repo))
         (link (expand-file-name "link" (make-temp-file "tuned-git-link-" t))))
    (unwind-protect
        (progn
          (make-directory sub)
          (make-symbolic-link repo link)
          (should (equal (tuned-git-core-queue-key repo)
                         (tuned-git-core-queue-key link)))
          (should (equal (tuned-git-core-queue-key repo)
                         (tuned-git-core-queue-key
                          (file-name-directory
                           (locate-dominating-file sub ".git"))))))
      (ignore-errors (delete-file link))
      (delete-directory repo t)
      (ignore-errors (delete-directory (file-name-directory link) t)))))

(ert-deftest tuned-git-core-command-adds-network-options-only-for-network ()
  "A push gets the low-speed guard; a status does not."
  (let ((push (tuned-git-core-git-command '("push")))
        (status (tuned-git-core-git-command '("status" "--porcelain"))))
    (should (member "--no-optional-locks" push))
    (should (member "http.lowSpeedLimit=1000" push))
    (should-not (member "http.lowSpeedLimit=1000" status))
    (should (equal (last push 1) '("push")))
    (should (equal (last status 1) '("--porcelain")))))

(ert-deftest tuned-git-core-git-string-trims-and-reports-failure ()
  "The synchronous helper returns config text, and nil on failure."
  (let ((repo (tuned-git-test-repo)))
    (unwind-protect
        (progn
          (should (equal (tuned-git-core-git-string
                          repo "rev-parse" "--is-inside-work-tree")
                         "true"))
          (should-not (tuned-git-core-git-string repo "no-such-command")))
      (delete-directory repo t))))

(ert-deftest tuned-git-core-git-string-runs-in-its-root ()
  "The helper runs git in ROOT even when the caller's directory is no repository."
  (let ((repo (tuned-git-test-repo))
        (outside (make-temp-file "tuned-git-outside-" t)))
    (unwind-protect
        (let ((default-directory outside))
          (should (equal (tuned-git-core-git-string
                          repo "rev-parse" "--is-inside-work-tree")
                         "true")))
      (delete-directory repo t)
      (delete-directory outside t))))

(ert-deftest tuned-git-core-cancel-refreshes-once-and-leaves-no-lock ()
  "Cancelling the running write drops the queue, refreshes once and removes no lock it did not make."
  (let* ((repo (tuned-git-test-repo))
         (key (tuned-git-core-queue-key repo))
         (refreshes 0)
         (old tuned-git-core--refresh-function))
    (unwind-protect
        (progn
          (setq tuned-git-core--refresh-function
                (lambda (_root) (cl-incf refreshes)))
          (tuned-git-core-enqueue
           (list :root repo :action "sleep" :attempts '(("sleep" "30"))))
          (should (tuned-async-queue-busy-p key))
          (should (tuned-git-core-cancel repo t))
          (should (tuned-async-test-wait-until
                   (lambda () (not (tuned-async-queue-busy-p key))) 10))
          (should (= refreshes 1))
          (should-not (file-exists-p (expand-file-name ".git/index.lock" repo))))
      (setq tuned-git-core--refresh-function old)
      (tuned-jobs-clear-history)
      (delete-directory repo t))))

(provide 'tuned-git-core-tests)
;;; tuned-git-core-tests.el ends here

(ert-deftest tuned-git-core-existing-lock-fails-and-keeps-the-queue ()
  "An existing index.lock makes the write fail without wedging the queue."
  :tags '(:fault)
  (let* ((repo (tuned-git-test-repo))
         (file (expand-file-name "untracked.txt" repo))
         (task nil)
         (original (symbol-function 'tuned-jobs-register)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".git/index.lock" repo)
            (insert "held\n"))
          (cl-letf (((symbol-function 'tuned-jobs-register)
                     (lambda (&rest args)
                       (setq task (apply original args)))))
            (tuned-git-core-enqueue
             (list :root repo :action "add"
                   :attempts (list (list "add" file)))))
          (should (tuned-async-test-wait-until
                   (lambda () (and task
                                   (memq (tuned-jobs--task-status task)
                                         '(failed done))))
                   20))
          (should (eq (tuned-jobs--task-status task) 'failed))
          (should (file-exists-p (expand-file-name ".git/index.lock" repo))))
      (tuned-jobs-clear-history)
      (delete-directory repo t))))

(ert-deftest tuned-git-core-failing-hook-reports-failure ()
  "A failing pre-commit hook fails the task and leaves HEAD unchanged."
  :tags '(:fault)
  (let* ((repo (tuned-git-test-repo))
         (hook (expand-file-name ".git/hooks/pre-commit" repo))
         (before (tuned-git-test-output repo "rev-parse" "HEAD"))
         (task nil)
         (original (symbol-function 'tuned-jobs-register)))
    (unwind-protect
        (progn
          (tuned-git-test--run repo "add" "untracked.txt")
          (with-temp-file hook (insert "#!/bin/sh\nexit 1\n"))
          (set-file-modes hook #o755)
          (cl-letf (((symbol-function 'tuned-jobs-register)
                     (lambda (&rest args)
                       (setq task (apply original args)))))
            (tuned-git-core-enqueue
             (list :root repo :action "commit"
                   :attempts (list (list "commit" "-m" "test")))))
          (should (tuned-async-test-wait-until
                   (lambda () (and task
                                   (memq (tuned-jobs--task-status task)
                                         '(failed done))))
                   20))
          (should (eq (tuned-jobs--task-status task) 'failed))
          (should (equal before
                         (tuned-git-test-output repo "rev-parse" "HEAD"))))
      (tuned-jobs-clear-history)
      (delete-directory repo t))))

(ert-deftest tuned-git-core-stages-unusual-paths-exactly ()
  "Spaces, a leading dash, non-ASCII, glob characters and a newline survive."
  (let* ((repo (tuned-git-test-repo))
         (key (tuned-git-core-queue-key repo))
         (names '("a b.txt" "-dash.txt" "é.txt" "glob*.txt" "line\nbreak.txt")))
    (unwind-protect
        (progn
          (dolist (name names)
            (with-temp-file (expand-file-name name repo) (insert "x\n")))
          (dolist (name names)
            (tuned-git-core-enqueue
             (list :root repo :action "add"
                   :attempts (list (list "add" "--"
                                         (expand-file-name name repo))))))
          (should (tuned-async-test-wait-until
                   (lambda () (not (tuned-async-queue-busy-p key))) 20))
          (let ((status (tuned-git-test-output repo "status" "--porcelain" "-z")))
            (dolist (name names)
              (should (string-match-p (regexp-quote name) status)))))
      (tuned-jobs-clear-history)
      (delete-directory repo t))))
