;;; tuned-git-core.el --- Git processes and parsing for the status views -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (tuned-async "0.1.0"))
;; Keywords: tools, vc

;;; Commentary:
;; The part of the Git status feature that does not draw anything: parse
;; porcelain and diff output, build the command lines, run the write queue
;; of a repository, and look up small pieces of configuration.  Keeping it
;; free of buffers and faces makes it the easiest part to test and lets the
;; status and commit views depend on it without a cycle.

;;; Code:

(require 'subr-x)
(require 'seq)
(require 'tuned-async)

;; `tuned-jobs' loads on the first operation, not at startup.
(autoload 'tuned-jobs-register "tuned-jobs")
(autoload 'tuned-jobs-adopt "tuned-jobs")
(autoload 'tuned-jobs-finish "tuned-jobs")

(defun tuned-git-core--label (char)
  "Return a human-readable label for porcelain status CHAR."
  (pcase char
    (?M "modified")
    (?A "new file")
    (?D "deleted")
    (?R "renamed")
    (?C "copied")
    (?U "unmerged")
    (?? "untracked")
    (_ "changed")))

(defun tuned-git-core--head-line (status)
  "Return the `## branch' line of porcelain STATUS output.
The output is NUL-separated (`-z'); a newline also ends the line."
  (car (split-string status "[\0\n]")))

(defun tuned-git-core-branch (status)
  "Return the branch name from porcelain STATUS output."
  (let ((line (tuned-git-core--head-line status)))
    (cond
     ((string-match "\\`## No commits yet on \\(.+\\)\\'" line)
      (match-string 1 line))
     ((string-match "\\`## HEAD (no branch)" line) "detached HEAD")
     ((string-match "\\`## \\([^ \n]+\\)" line)
      (let ((branch (match-string 1 line)))
        (if (string-match "\\`\\(.*\\)\\.\\.\\." branch)
            (match-string 1 branch)
          branch)))
     (t ""))))

(defun tuned-git-core-upstream (status)
  "Return the upstream ref from porcelain STATUS output, or nil."
  (let ((line (tuned-git-core--head-line status)))
    (when (string-match "\\`## [^ \n]+\\.\\.\\.\\([^ \n]+\\)" line)
      (match-string 1 line))))

(defun tuned-git-core-subject (log)
  "Return the newest commit's subject from LOG output."
  (let ((line (car (split-string log "\n"))))
    (if (string-match "\\`[0-9a-f]+ \\(?:([^)]*) \\)?\\(.*\\)\\'" line)
        (match-string 1 line)
      "")))

(defun tuned-git-core-entries (status)
  "Return (STAGED UNSTAGED UNTRACKED) file entries from STATUS output.
STATUS is `git status --porcelain=v1 --branch -z': NUL-separated
records with raw paths.  Without `-z' git wraps a path with a space
in quotes, which `git add' then takes literally."
  (let ((records (cdr (split-string status "\0" t)))
        staged unstaged untracked)
    (while records
      (let ((line (pop records)))
        (when (>= (length line) 3)
          (let ((x (aref line 0))
                (y (aref line 1))
                (path (substring line 3)))
            ;; A rename or copy is followed by a record with the old path;
            ;; act on the new one.
            (when (or (memq x '(?R ?C)) (memq y '(?R ?C)))
              (pop records))
            (if (and (eq x ??) (eq y ??))
                (push (cons "untracked" path) untracked)
              (unless (memq x '(?\s ?! ??))
                (push (cons (tuned-git-core--label x) path) staged))
              (unless (memq y '(?\s ?! ??))
                (push (cons (tuned-git-core--label y) path) unstaged)))))))
    (list (nreverse staged) (nreverse unstaged) (nreverse untracked))))

(defun tuned-git-core-queue-key (&optional root)
  "Return the key of the write queue shared by ROOT's repository.
Every Git command that writes the index or the refs of one repository
takes this key, so they run one at a time: a pull and a Gwrite cannot
fight over `.git/index.lock', and a Gwrite followed by a Gcommit runs in
that order.  ROOT defaults to `default-directory'.  This is the only
place that builds the key."
  (cons (file-truename (file-name-as-directory (expand-file-name
                                               (or root default-directory))))
        'git-writes))

(defconst tuned-git-core--network-commands
  '("push" "pull" "fetch" "ls-remote" "clone" "submodule")
  "Git subcommands that talk to a remote.
They get the low-speed limits and ssh keepalives of
`tuned-git-core--network-options' and
`tuned-git-core--network-environment'.")

(defun tuned-git-core--network-p (args)
  "Non-nil when git ARGS talk to a remote."
  (member (car args) tuned-git-core--network-commands))

(defun tuned-git-core--network-options ()
  "Git options that make an unreachable remote fail by itself.
A transfer slower than 1 KB/s for 30 seconds stops with git's own
message instead of hanging until the user cancels."
  '("-c" "http.lowSpeedLimit=1000" "-c" "http.lowSpeedTime=30"))

(defun tuned-git-core--network-environment ()
  "Return a process environment with ssh timeouts, or nil.
The user's own `GIT_SSH_COMMAND' always wins."
  (when (and (not (getenv "GIT_SSH_COMMAND"))
             (executable-find "ssh"))
    (cons (concat "GIT_SSH_COMMAND=ssh -o ConnectTimeout=10"
                  " -o ServerAliveInterval=10 -o ServerAliveCountMax=3")
          process-environment)))

(defun tuned-git-core-git-command (args)
  "Return the full git command line for ARGS.
`--no-optional-locks' stops a read such as `status' from rewriting
.git/index.  That rewrite is a change the auto refresh watches for, so
without the flag each refresh would trigger the next one.  Commands that
must write still lock as usual.  A command that talks to a remote also
gets `tuned-git-core--network-options'."
  (append '("git" "--no-pager" "--no-optional-locks" "-c" "core.quotepath=false")
          (and (tuned-git-core--network-p args)
               (tuned-git-core--network-options))
          args))

(defun tuned-git-core-git-string (root &rest args)
  "Return the trimmed output of git ARGS run in ROOT, or nil.
A failing command, or one that prints nothing, returns nil.  This
runs synchronously and is only for the small config lookups the push
menu needs; the status, diff and log reads, and every write, stay
asynchronous."
  (with-temp-buffer
    ;; `let*': the call must see ROOT as its directory, not the caller's.
    (let* ((default-directory root)
           (code (apply #'call-process "git" nil t nil
                        "--no-pager" "-c" "core.quotepath=false" args)))
      (when (zerop code)
        (let ((text (string-trim (buffer-string))))
          (unless (string-empty-p text) text))))))

;; ============================================================
;; The write queue
;; ============================================================

(defvar tuned-git-core--refresh-function nil
  "Function that refreshes the status buffer of a repository root.
The status view sets it when it loads; without one, a queued write still
runs, it just has no status buffer to refresh.")

(defun tuned-git-core-set-refresh-function (function)
  "Make FUNCTION refresh a repository's status after its write queue drains.
The status view calls this when it loads; the core never writes the
status view's private state, and the view never writes the core's."
  (setq tuned-git-core--refresh-function function))

(defun tuned-git-core-refresh (root)
  "Refresh the status buffer of ROOT through the registered function."
  (when (functionp tuned-git-core--refresh-function)
    (funcall tuned-git-core--refresh-function root)))

(defun tuned-git-core-enqueue (job &optional on-drain)
  "Queue JOB on the write queue of its repository, given as :root.
JOB is a plist with :root, :attempts (git argument lists, tried in
order), :action (the label of the operation) and, for `git apply',
:patch (the text to apply, sent on standard input).  It may also give
:owner, :progress and :on-start.  ON-DRAIN defaults to refreshing the
repository's status through `tuned-git-core-refresh'.  See
`tuned-async-enqueue' for the queue.

A Git write is an `operation' task: its loader runs in the mode line,
success is silent, and a failure is messaged once and kept in
`tuned-jobs'.  Network commands get git's low-speed limits and ssh
keepalives, so a dead remote fails by itself instead of waiting for a
cancel."
  (let* ((root (plist-get job :root))
         (action (plist-get job :action))
         (key (tuned-git-core-queue-key root))
         (network (seq-some #'tuned-git-core--network-p
                            (plist-get job :attempts)))
         (cancelled nil)
         (task (tuned-jobs-register
                :kind 'operation
                :resource key
                :label (or (plist-get job :progress) action)
                :status 'queued
                :command (car (plist-get job :attempts))
                :cancel (lambda ()
                          (if (tuned-git-core-cancel root)
                              t
                            (setq cancelled t)
                            nil)))))
    (tuned-async-enqueue
     key
     (list :directory root
           :owner (plist-get job :owner)
           :environment (and network (tuned-git-core--network-environment))
           :attempts (mapcar #'tuned-git-core-git-command
                             (plist-get job :attempts))
           :stdin (plist-get job :patch)
           :on-start (plist-get job :on-start)
           :on-process (lambda (proc) (tuned-jobs-adopt task proc))
           :skip (lambda () cancelled)
           :on-done (lambda (output code)
                      (tuned-jobs-finish
                       task (if (zerop code) 'done 'failed) output code)))
     (or on-drain (lambda () (tuned-git-core-refresh root))))))

(defun tuned-git-core-cancel (root &optional all)
  "Stop the Git write running in ROOT's repository; return non-nil if one was.
The next queued write then starts.  With ALL non-nil, the waiting writes
are dropped too.  Stopping is polite: git and its helpers (ssh) get
SIGTERM, and are killed only if they ignore it.  The status is refreshed
once the process has gone, since a stopped pull may have changed files."
  (let* ((key (tuned-git-core-queue-key root))
         (running (tuned-async-queue-running key)))
    (when running
      (let ((waiting (tuned-async-queue-length key)))
        (if all
            ;; The polite clear drops the waiting jobs and stops the
            ;; running one; its ON-DRAIN refreshes the status once the
            ;; process has gone.
            (tuned-async-queue-clear key t)
          (tuned-async-interrupt running))
        (message "Git operation cancelled%s"
                 (cond ((zerop waiting) "")
                       (all (format "; dropped %d waiting" waiting))
                       (t (format "; %d waiting will run" waiting)))))
      t)))

(defun tuned-git-core-write (job)
  "Queue JOB and refresh the repository's status when the queue drains."
  (tuned-git-core-enqueue job))

(provide 'tuned-git-core)
;;; tuned-git-core.el ends here
