;;; system-monkey-tests.el --- seeded random daemon driver -*- lexical-binding: t; -*-

;; P4 of doc/integration-test-plan.md: the monkey (M1).  Each run is a seed,
;; a sandbox, one daemon and a fixed number of random steps.  Steps are
;; commands, not keys, but each binds `this-command' so the synchronous-call
;; recorder (M3) sees it as a command.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-system-kit)
(require 'tuned-git-test-kit)
(require 'tuned-git-core)

(defvar tuned-monkey--tests-directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defvar tuned-monkey-seeds 3)
(defvar tuned-monkey-steps 100)
(defvar tuned-monkey-deep-seeds 50)
(defvar tuned-monkey-deep-steps 500)
(defvar tuned-monkey-step-seconds 5)
(defvar tuned-monkey--last-timings nil
  "Alist of (ACTION . SECONDS) from the last `tuned-monkey--run'.")
(defvar tuned-monkey-slow 0.1)

(defvar tuned-monkey-report
  (expand-file-name "../reports/sync-calls.json" tuned-monkey--tests-directory)
  "Where a passing run writes the synchronous-call report.")

(defvar tuned-monkey-allowlist
  '((t call-process
     "Dired probes tar --version synchronously when it inserts a listing")
    (t process-file
     "third-party code runs a helper program in the command"))
  "Synchronous calls the monkey accepts, with a reason.
See `tuned-strict-allowlist' for the shape.")

(defun tuned-monkey--sandbox ()
  "Create the sandbox and return its plist.
The caller deletes every directory in it."
  (let* ((fixture (tuned-git-test-remote-with-peer))
         (repo (plist-get fixture :repo))
         (folder (make-temp-file "tuned-monkey-files-" t))
         (org (expand-file-name "blocks.org" repo))
         (elisp (expand-file-name "code.el" repo))
         (script (expand-file-name "run.sh" repo)))
    (with-temp-file org
      (insert "* Blocks\n\n"
              "#+begin_src bash :async yes\necho done\n#+end_src\n\n"
              "#+begin_src bash :async yes\nsleep 10\n#+end_src\n\n"
              "#+begin_src bash :async yes\nseq 1 100000\n#+end_src\n"))
    (with-temp-file elisp
      (insert "(defun tuned-monkey-sample ()\n"
              "  \"A sample function.\"\n"
              "  (message \"monkey\"))\n"))
    (with-temp-file script (insert "#!/bin/sh\nls -l\n"))
    (dotimes (index 200)
      (with-temp-file (expand-file-name (format "f-%03d.txt" index) folder)
        (insert (format "%d\n" index))))
    (with-temp-file (expand-file-name "binary.dat" folder)
      (set-buffer-multibyte nil)
      (insert (make-string 64 0)))
    (list :repo repo
          :peer (plist-get fixture :peer)
          :remote (plist-get fixture :remote)
          :folder folder
          :org org
          :elisp elisp
          :script script)))

(defun tuned-monkey--cleanup (sandbox)
  "Delete SANDBOX and its Git fixture."
  (dolist (key '(:repo :peer :remote :folder))
    (when-let ((directory (plist-get sandbox key)))
      (ignore-errors (delete-directory directory t)))))

(defun tuned-monkey--actions (sandbox)
  "Return the action list for SANDBOX, each (NAME . FORM)."
  (let* ((repo (plist-get sandbox :repo))
         (folder (plist-get sandbox :folder))
         (org (plist-get sandbox :org))
         (elisp (plist-get sandbox :elisp))
         (script (plist-get sandbox :script))
         (hash (tuned-git-test-output repo "rev-parse" "HEAD")))
    (list
     (cons "git-status"
           `(let ((default-directory ,repo)
                  (this-command 'tuned-git-status))
              (tuned-git-status)))
     (cons "git-show"
           `(let ((default-directory ,repo)
                  (this-command 'tuned-git-show-commit))
              (tuned-git-show-commit ,hash)))
     (cons "git-stage"
           `(progn
              (tuned-git-core-enqueue
               (list :root ,repo :action "stage"
                     :attempts '(("add" "file-0.txt"))))
              nil))
     (cons "dired"
           `(let ((this-command 'tuned-dired-noselect))
              (tuned-dired-noselect ,folder)))
     (cons "org-instant"
           `(with-current-buffer (find-file-noselect ,org)
              (goto-char (point-min))
              (re-search-forward "^#\\+begin_src")
              (goto-char (match-beginning 0))
              (let ((this-command 'org-babel-execute-src-block))
                (org-babel-execute-src-block))))
     (cons "org-cancel"
           `(with-current-buffer (find-file-noselect ,org)
              (goto-char (point-min))
              (re-search-forward "^#\\+begin_src")
              (forward-line 2)
              (re-search-forward "^#\\+begin_src")
              (goto-char (match-beginning 0))
              (let ((this-command 'org-babel-execute-src-block))
                (org-babel-execute-src-block))
              (let ((task (seq-find
                           (lambda (task)
                             (and (eq (tuned-jobs--task-kind task) 'operation)
                                  (tuned-jobs--running-p task)))
                           tuned-jobs--tasks)))
                (when task (tuned-jobs-cancel task)))
              nil))
     (cons "org-tail"
           `(with-current-buffer (find-file-noselect ,org)
              (goto-char (point-max))
              (re-search-backward "^#\\+begin_src")
              (goto-char (match-beginning 0))
              (let ((this-command 'org-babel-execute-src-block))
                (org-babel-execute-src-block))
              (let ((task (seq-find
                           (lambda (task)
                             (and (eq (tuned-jobs--task-kind task) 'operation)
                                  (tuned-jobs--running-p task)))
                           tuned-jobs--tasks)))
                (when task (tuned-jobs-cancel task)))
              nil))
     (cons "lookup"
           `(with-current-buffer (find-file-noselect ,elisp)
              (goto-char (point-min))
              (search-forward "tuned-monkey-sample")
              (backward-char 5)
              (let ((this-command 'tuned-lookup))
                (tuned-lookup))))
     (cons "lookup-man"
           `(with-current-buffer (find-file-noselect ,script)
              (goto-char (point-min))
              (search-forward "ls")
              (backward-char 2)
              (let ((this-command 'tuned-lookup))
                (tuned-lookup))))
     (cons "edit"
           `(with-current-buffer (find-file-noselect ,org)
              (goto-char (point-max))
              (insert ";; monkey\n")
              (let ((this-command 'save-buffer)) (save-buffer))))
     (cons "fill-queue"
           `(dotimes (_ 20)
              (tuned-git-core-enqueue
               (list :root ,repo :action "stage"
                     :attempts '(("add" "file-0.txt")))))))))

(defun tuned-monkey--keys (sandbox seed)
  "Return the seeded random steps (NAME . FORM) for SANDBOX.
The sequence for SEED is reproducible across runs."
  (let ((actions (tuned-monkey--actions sandbox))
        steps)
    (random (format "tuned-monkey-%d" seed))
    (dotimes (_ tuned-monkey-steps)
      (push (nth (random (length actions)) actions) steps))
    (nreverse steps)))

(defun tuned-monkey--eval (handle form)
  "Evaluate FORM in HANDLE, failing the run after `tuned-monkey-step-seconds'.
Return the wall time."
  (let ((start (float-time)))
    (with-timeout
        (tuned-monkey-step-seconds
         (ignore-errors
           (signal-process (plist-get handle :process) 'SIGUSR2))
         (ignore-errors (delete-process (plist-get handle :process)))
         (ert-fail (format "monkey step took over %ss:\n%S"
                           tuned-monkey-step-seconds form)))
      (tuned-system-eval handle `(progn ,form nil))
      (let ((elapsed (- (float-time) start)))
        (when (> elapsed tuned-monkey-slow)
          (message "monkey: slow step %.0f ms: %S"
                   (* 1000 elapsed) form))
        elapsed))))

(defun tuned-monkey--idle-form (repo)
  "Return a form that is non-nil when the daemon is idle for REPO."
  `(and (null (tuned-jobs-running))
        (null (seq-filter (lambda (process)
                            (eq (ignore-errors
                                  (tuned-async-status process))
                                'running))
                          (process-list)))
        (not (and (fboundp 'tuned-async-queue-busy-p)
                  (tuned-async-queue-busy-p
                   (tuned-git-core-queue-key ,repo))))))

(defun tuned-monkey--wait-idle (handle sandbox &optional seconds)
  "Wait for the daemon to be idle; on timeout report what is still busy."
  (let ((form (tuned-monkey--idle-form (plist-get sandbox :repo)))
        (deadline (+ (float-time) (or seconds 30))))
    (while (and (not (ignore-errors (tuned-system-eval handle form)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (ignore-errors (tuned-system-eval handle form))
      (message "monkey: still busy: daemon=%S jobs=%S live=%S running=%S queue=%S"
               (process-live-p (plist-get handle :process))
               (ignore-errors
                 (tuned-system-eval handle '(mapcar (lambda (task)
                                                      (list
                                                       (format "%s" (tuned-jobs--task-kind task))
                                                       (format "%s" (tuned-jobs--task-status task))
                                                       (format "%s" (tuned-jobs--task-label task))
                                                            (tuned-jobs--running-p task)))
                                                    tuned-jobs--tasks)))
               (ignore-errors
                 (length (tuned-system-eval
                          handle '(seq-filter (lambda (process)
                                                (eq (ignore-errors
                                                      (tuned-async-status process))
                                                    'running))
                                              (process-list)))))
               (ignore-errors (tuned-system-eval handle '(tuned-jobs-running)))
               (ignore-errors
                 (tuned-system-eval
                  handle
                  `(tuned-async-queue-busy-p
                    (tuned-git-core-queue-key ,(plist-get sandbox :repo))))))
      (ert-fail (format "monkey: daemon stayed busy for %ss" (or seconds 30))))))

(defun tuned-monkey--check (handle sandbox)
  "Fail when a check after a step in HANDLE over SANDBOX is not satisfied."
  (should (null (tuned-system-problems handle)))
  (dolist (key '(:org :elisp :script))
    (should (tuned-system-eval
             handle `(buffer-live-p (get-file-buffer ,(plist-get sandbox key))))))
  (should (tuned-system-eval
           handle
           '(seq-every-p
             (lambda (window)
               (let ((role (tuned-windows-window-role window)))
                 (or (null role) (not (eq role 'special)))))
             (window-list)))))

(defun tuned-monkey--run (seed steps sandbox &optional strict)
  "Run STEPS with SEED over SANDBOX in one daemon.
Return nil when the run passed, or the failing step's index."
  (let ((handle (tuned-system-start :strict strict))
        (failure nil)
        (timings nil))
    (unwind-protect
        (progn
          (when strict
            (tuned-system-eval
             handle `(setq tuned-strict-allowlist ',tuned-monkey-allowlist)))
          (dolist (key '(:org :elisp :script))
            (tuned-system-eval
             handle `(progn (find-file ,(plist-get sandbox key)) nil)))
          (let ((index 0))
            (while (and steps (not failure))
              (let* ((step (car steps))
                     (name (car step))
                     (form (cdr step)))
                (condition-case err
                    (progn
                      (message "monkey: seed %s step %d: %s" seed index name)
                      (push (cons name (tuned-monkey--eval handle form))
                            timings)
                      (tuned-monkey--check handle sandbox))
                  (error
                   (message "monkey: seed %s failed at step %d (%s): %s"
                            seed index name (error-message-string err))
                   (setq failure index))))
              (setq steps (cdr steps)
                    index (1+ index))
              (when (and (not failure) (zerop (% index 25)))
                (tuned-monkey--wait-idle handle sandbox 30))))
          (unless failure
            (tuned-monkey--wait-idle handle sandbox 30)
            (should (zerop (tuned-git-test--run
                            (plist-get sandbox :repo) "fsck" "--no-progress")))
            (when strict
              (let ((violations
                     (tuned-system-eval handle '(tuned-strict-violations))))
                (when violations
                  (message "monkey: synchronous calls: %S" violations)
                  (setq failure 'sync-calls)))))
          (setq tuned-monkey--last-timings (nreverse timings))
          failure)
      (when (and strict (tuned-system-eval handle '(featurep 'tuned-strict-kit)))
        (condition-case err
            (tuned-system-eval
             handle
             `(progn
                (tuned-strict-report ,tuned-monkey-report)
                (copy-file ,tuned-monkey-report
                           ,(expand-file-name "sync-calls.json"
                                              (plist-get handle :dir))
                           t)))
          (error (message "monkey: report failed: %s"
                          (error-message-string err)))))
      (tuned-system-stop handle))))

(defun tuned-monkey--shrink (seed steps sandbox)
  "Shrink STEPS for SEED by removing chunks while they still fail.
Return the shortest failing list found."
  (let ((current steps)
        (attempts 0)
        (chunk (max 1 (/ (length steps) 2))))
    (while (>= chunk 1)
      (let ((position 0)
            (changed nil))
        (while (< position (length current))
          (let ((candidate (append (seq-take current position)
                                   (seq-drop current (+ position chunk)))))
            (when (and candidate
                       (< attempts 12)
                       (progn (setq attempts (1+ attempts))
                              (tuned-monkey--run seed candidate sandbox)))
              (setq current candidate
                    changed t))
            (unless changed
              (setq position (+ position chunk)))))
        (unless changed
          (setq chunk (/ chunk 2)))))
    current))

(defun tuned-monkey--check-allowlist ()
  "Fail when an entry in `tuned-monkey-allowlist' has no reason."
  (dolist (entry tuned-monkey-allowlist)
    (should (nth 2 entry))))

(ert-deftest tuned-monkey-friendly-seeds ()
  "Three seeds of random steps pass with the recorder on."
  :tags '(:system)
  (tuned-monkey--check-allowlist)
  (let ((sandbox (tuned-monkey--sandbox)))
    (unwind-protect
        (dotimes (offset tuned-monkey-seeds)
          (let* ((seed (+ 1 offset))
                 (steps (tuned-monkey--keys sandbox seed))
                 (failure (tuned-monkey--run seed steps sandbox t)))
            (when failure
              (let ((shortest (tuned-monkey--shrink seed steps sandbox)))
                (ert-fail
                 (format "monkey seed %d failed at %s\nshortest:\n%S"
                         seed failure shortest))))))
      (tuned-monkey--cleanup sandbox))))

(ert-deftest tuned-monkey-deep-seeds ()
  "Many long seeds, only with --deep."
  :tags '(:system :deep)
  (unless (getenv "TUNED_MONKEY_DEEP")
    (ert-skip "Set TUNED_MONKEY_DEEP=1 (tuned test --system --deep) to run"))
  (let ((tuned-monkey-seeds tuned-monkey-deep-seeds)
        (tuned-monkey-steps tuned-monkey-deep-steps)
        (sandbox (tuned-monkey--sandbox)))
    (unwind-protect
        (dotimes (offset tuned-monkey-seeds)
          (let* ((seed (+ 1 offset))
                 (steps (tuned-monkey--keys sandbox seed))
                 (failure (tuned-monkey--run seed steps sandbox t)))
            (when failure
              (ert-fail (format "monkey seed %d failed at %s" seed failure)))))
      (tuned-monkey--cleanup sandbox))))

(provide 'system-monkey-tests)
;;; system-monkey-tests.el ends here
