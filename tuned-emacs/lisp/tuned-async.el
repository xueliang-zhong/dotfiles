;;; tuned-async.el --- Owned, cancellable subprocesses and job queues -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, processes

;;; Commentary:
;; Every async feature of this config does the same few things: start a
;; command, collect its output, hand it to a callback in the right buffer,
;; and throw the answer away when a newer request or a killed buffer made it
;; irrelevant.  This file does them once, on top of `make-process':
;;
;;   (tuned-async-run
;;    :command '("git" "blame" "--line-porcelain" "--" "init.el")
;;    :directory root      ; default-directory of the process
;;    :owner buffer        ; default: the current buffer
;;    :slot 'blame         ; a newer run in the same slot cancels this one
;;    :stdin patch         ; optional text written to the process
;;    :on-done (lambda (output code) ...))
;;
;; ON-DONE runs with OWNER current, and never runs when OWNER was killed or
;; the run was cancelled, so callers need no request counters or "is this
;; still my process" checks.  Killing OWNER kills what it owns, and the
;; ownership survives a major-mode change in OWNER.
;;
;; `tuned-async-enqueue' runs jobs of one slot strictly in order (a fast
;; `s s s' stages in order instead of racing), retries a job's next command
;; when one fails, and calls ON-DRAIN once the slot's queue is empty.  A
;; cons SLOT is a key shared by every buffer that passes it, so jobs of one
;; repository run in order whichever buffer started them; a job may also
;; name its own owner, or nil to outlive every buffer.
;;
;; Output is plain text: stdout and stderr together, as git writes them.
;; Parsing stays with the caller, who knows the format.

;;; Code:

;; This file holds the process layers used by the Git views, the Package
;; Menu, the Babel async blocks and the perfetto recorder: the
;; core primitives, the behaviors composed from them, and the compatibility
;; functions the existing callers use.  The loader lives in tuned-spinner.el;
;; a caller that shows one requires both modules, so the process layer does
;; not depend on the UI layer.

;;; Requirements

(require 'seq)

(defconst tuned-async-reap-interval 0.25
  "Seconds between checks that a finished process's sentinel has run.")

(defconst tuned-async-timeout-code 124
  "The exit code ON-DONE gets when a run was stopped by its :timeout.
It is the code of coreutils `timeout', so callers can treat both alike.")

(defvar tuned-async--queue-table nil
  "Alist of (KEY JOBS ON-DRAIN RUNNING) for the composable queues.
RUNNING is nil when idle, a process when that process can be aborted,
or t while a job that did not return a process runs.")

(defvar tuned-async--queue-stopping nil
  "Alist of (KEY . PROCESS) for queues whose running job is stopping.
A polite clear removes the queue entry at once, but the queue stays
busy until the process has gone and ON-DRAIN has run.")

(defconst tuned-async--stdin-chunk-size 65536
  "Largest piece of :stdin written to a child in one event-loop turn.")

(defvar tuned-async--reaper-timer nil
  "The one timer that finishes tasks whose sentinel was lost.")

(defvar tuned-async--finish-active nil
  "Non-nil while an end flow runs; nested requests are queued.")

(defvar tuned-async--finish-pending nil
  "Tasks whose end flow was requested while another one was running.")

(defvar tuned-async--queue-active nil
  "Hash table of queue keys whose start loop is on the stack.")

(defvar tuned-async--queue-resume nil
  "Hash table of queue keys that asked the active loop for another pass.")

;;; ---- Layer 0: core primitives ----
;;
;; A task is a process.  `tuned-async-start' is the only place that calls
;; `make-process' and installs the filter and sentinel; every other
;; primitive only registers a handler on the process.  The end flow runs
;; once, guarded by the `tuned-async-finished' property.

(require 'cl-lib)

(defvar tuned-async-debug-on-error nil
  "When non-nil, signal handler errors instead of reporting them.
Tests bind this to see failures; the default keeps one bad handler from
hiding the others.")

(defun tuned-async-status (proc)
  "Return PROC's status: `running', `done', `timeout' or `cancelled'."
  (and (processp proc) (process-get proc 'tuned-async-status)))

(defun tuned-async-live-p (proc)
  "Return non-nil while PROC's task is still running."
  (eq (tuned-async-status proc) 'running))

(defun tuned-async-buffer (proc)
  "Return PROC's output buffer while it is alive, else nil."
  (let ((buffer (and (processp proc) (process-buffer proc))))
    (and (buffer-live-p buffer) buffer)))

(defun tuned-async-output (proc)
  "Return PROC's output so far, or all of it after the task ended."
  (if (tuned-async-live-p proc)
      (let ((buffer (tuned-async-buffer proc)))
        (if buffer (with-current-buffer buffer (buffer-string)) ""))
    (or (and (processp proc) (process-get proc 'tuned-async-output)) "")))

(defun tuned-async-exit-code (proc)
  "Return PROC's exit code, 124 after a timeout, or nil while running."
  (pcase (tuned-async-status proc)
    ('running nil)
    ('timeout tuned-async-timeout-code)
    ('done (process-exit-status proc))
    ('cancelled (process-exit-status proc))
    (_ nil)))

(defun tuned-async--stop-timeout-timer (proc)
  "Cancel PROC's timeout timer, if it has one."
  (let ((timer (process-get proc 'tuned-async-timeout-timer)))
    (when (timerp timer) (cancel-timer timer))
    (process-put proc 'tuned-async-timeout-timer nil)))

(defun tuned-async--call-handler (proc kind fn &rest args)
  "Call FN with PROC and ARGS in PROC's owner buffer, guarding errors.
KIND names the handler list in the error message."
  (condition-case err
      (let ((owner (process-get proc 'tuned-async-owner)))
        (if (buffer-live-p owner)
            (with-current-buffer owner (apply fn proc args))
          (apply fn proc args)))
    (error
     (if tuned-async-debug-on-error
         (signal (car err) (cdr err))
       (message "tuned-async: %s handler of %s failed: %s"
                kind (process-name proc) (error-message-string err))))))

(defun tuned-async--output-filter (proc chunk)
  "Append CHUNK to PROC's buffer, then run its output handlers."
  (let ((buffer (process-buffer proc)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-max))
          (insert chunk)))))
  (dolist (fn (process-get proc 'tuned-async-on-output))
    (tuned-async--call-handler proc 'on-output fn chunk)))

(defun tuned-async--finish-one (proc)
  "Run PROC's end flow once.  The caller has checked that it has not run."
  (process-put proc 'tuned-async-finished t)
  (tuned-async--stop-timeout-timer proc)
  ;; The process has exited, but data may still be in the pipe.  The
  ;; integer JUST-THIS-ONE means: do not run timers either, so another
  ;; task's reaper cannot start an end flow inside this one.
  (when (tuned-async-buffer proc)
    (while (accept-process-output proc 0 nil 1)))
  (let ((status (process-get proc 'tuned-async-status)))
    (unless (memq status '(cancelled timeout))
      (process-put proc 'tuned-async-status 'done)))
  (process-put proc 'tuned-async-output
               (let ((buffer (process-buffer proc)))
                 (if (buffer-live-p buffer)
                     (with-current-buffer buffer (buffer-string))
                   "")))
  ;; An owner that is gone means the task was abandoned.
  (let ((owner (process-get proc 'tuned-async-owner)))
    (when (and owner (not (buffer-live-p owner)))
      (process-put proc 'tuned-async-status 'cancelled)))
  (when (memq (tuned-async-status proc) '(done timeout))
    (dolist (fn (process-get proc 'tuned-async-on-exit))
      (tuned-async--call-handler proc 'on-exit fn)))
  (dolist (fn (process-get proc 'tuned-async-finally))
    (tuned-async--call-handler proc 'finally fn))
  (unless (process-get proc 'tuned-async-keep-buffer)
    (let ((buffer (process-buffer proc)))
      (when (buffer-live-p buffer) (kill-buffer buffer))))
  (tuned-async--maybe-stop-reaper))

(defun tuned-async--finish (proc)
  "Run PROC's end flow, exactly once.
A request made while another task's end flow is running is queued and
run by the outer one in a loop, so the Lisp stack stays constant."
  (cond
   ((process-get proc 'tuned-async-finished) nil)
   (tuned-async--finish-active
    (unless (memq proc tuned-async--finish-pending)
      (setq tuned-async--finish-pending
            (append tuned-async--finish-pending (list proc)))))
   (t
    (let ((tuned-async--finish-active t)
          (tuned-async--finish-pending nil))
      (tuned-async--finish-one proc)
      (while tuned-async--finish-pending
        (let ((next (pop tuned-async--finish-pending)))
          (unless (process-get next 'tuned-async-finished)
            (tuned-async--finish-one next))))))))

(defun tuned-async--exit-sentinel (proc _event)
  "Finish PROC after it has exited."
  (unless (process-live-p proc)
    (tuned-async--finish proc)))

(defun tuned-async--start-reaper ()
  "Start the one shared reaper timer, if it is not running."
  (unless (timerp tuned-async--reaper-timer)
    (setq tuned-async--reaper-timer
          (run-with-timer tuned-async-reap-interval
                          tuned-async-reap-interval
                          #'tuned-async--reap-all))))

(defun tuned-async--maybe-stop-reaper ()
  "Stop the shared reaper when no task is live."
  (unless (seq-some (lambda (proc)
                      (eq (process-get proc 'tuned-async-status) 'running))
                    (process-list))
    (when (timerp tuned-async--reaper-timer)
      (cancel-timer tuned-async--reaper-timer)
      (setq tuned-async--reaper-timer nil))))

(defun tuned-async--reap-all ()
  "Finish every task whose sentinel was lost."
  (condition-case err
      (progn
        (dolist (proc (process-list))
          (when (and (eq (process-get proc 'tuned-async-status) 'running)
                     (not (process-live-p proc)))
            (tuned-async--reap-task proc)))
        (tuned-async--maybe-stop-reaper))
    (error
     (message "tuned-async: reaper failed: %s" (error-message-string err))
     (tuned-async--start-reaper))))

(defun tuned-async--reap-task (proc)
  "Finish PROC if its sentinel never ran, reading the pipe first."
  (condition-case err
      (cond
       ((process-get proc 'tuned-async-finished) nil)
       ((process-live-p proc) nil)
       (t
        (while (and (not (process-get proc 'tuned-async-finished))
                    (accept-process-output proc 0 nil 1)))
        (tuned-async--finish proc)))
    (error
     (message "tuned-async: reaper of %s failed: %s"
              (process-name proc) (error-message-string err))
     (unless (process-get proc 'tuned-async-finished)
       (run-at-time tuned-async-reap-interval nil #'tuned-async--reap-task proc)))))

;; Every Windows branch of this layer asks this predicate instead of testing
;; `system-type' itself: a test that rebinds `system-type' would also switch
;; Emacs's file-name code to the Windows one, which needs the real Windows build.
(defun tuned-async-windows-p ()
  "Return non-nil when Emacs runs on Windows."
  (eq system-type 'windows-nt))

(defun tuned-async-windows-bash ()
  "Return the bash that runs shell commands on Windows, or nil.
Git for Windows' bash comes first.  A bash found on PATH may be the WSL
launcher in System32, which does not understand Windows paths."
  (let* ((git (executable-find "git"))
         (bindir (and git (file-name-directory git)))
         (root (and bindir (file-name-directory (directory-file-name bindir))))
         (candidates
          (delq nil (list (and root (expand-file-name "bin/bash.exe" root))
                          (and root (expand-file-name "usr/bin/bash.exe" root))
                          (executable-find "bash")))))
    (seq-find #'file-executable-p candidates)))

(defun tuned-async--unix-script-p (file)
  "Return non-nil when FILE is a regular file that starts with #!."
  (and (file-regular-p file)
       (with-temp-buffer
         (insert-file-contents-literally file nil 0 2)
         (equal (buffer-string) "#!"))))

(defun tuned-async--windows-command (command)
  "Return COMMAND, running a Unix script through bash on Windows.
Windows starts only Windows executables.  A bare name such as `npm' can
resolve to an extensionless shell script that sits beside its `.cmd' shim;
starting that file gives \"Exec format error\".  Such a script runs under
Git's bash instead.  Every other command, and every command off Windows,
is returned unchanged."
  (let* ((program (car command))
         (path (and (tuned-async-windows-p)
                    (stringp program)
                    (if (file-name-absolute-p program)
                        program
                      (executable-find program))))
         (script (and path (file-exists-p path)
                      (tuned-async--unix-script-p path))))
    (if (not script)
        command
      (let ((bash (or (tuned-async-windows-bash)
                      (user-error
                       "%s is a Unix script; install Git for Windows so bash can run it"
                       path))))
        (cons bash (cons path (cdr command)))))))

(defun tuned-async--spawn-failure (command err)
  "Return the error text for COMMAND, whose start failed with ERR."
  (let* ((program (car command))
         (found (and (tuned-async-windows-p) (stringp program)
                     (executable-find program)))
         (text (error-message-string err)))
    (format "Cannot start %s%s: %s%s"
            program
            (if found (format " (found at %s)" found) "")
            text
            (if (and (tuned-async-windows-p)
                     (string-match-p "Exec format error" text))
                "; on Windows this means the file is not a Windows program"
              ""))))

(defun tuned-async-start (command &rest args)
  "Start COMMAND as a new task and return its process.
ARGS is a plist:

  :directory    working directory, default `default-directory'
  :stdin        text written to standard input
  :keep-input   non-nil leaves standard input open after :stdin
  :name         process name, default \"tuned-async\"
  :buffer-name  output buffer name; %d becomes the pid, and the buffer
                is kept after the task ends.  Default is a hidden
                buffer that is deleted at the end
  :coding       process coding, default `utf-8-unix'
  :environment  the process environment, default the current one

If :keep-input is nil, standard input is closed after :stdin, so a
command that reads it such as `git apply' can finish."
  (let* ((name (or (plist-get args :name) "tuned-async"))
         (named (plist-get args :buffer-name))
         (default-directory (or (plist-get args :directory)
                                default-directory))
         ;; `make-process' has no :environment keyword: the environment is
         ;; the binding of `process-environment' while it runs.
         (process-environment (or (plist-get args :environment)
                                  process-environment))
         (command (tuned-async--windows-command command))
         proc)
    (setq proc
          (condition-case err
              (make-process
               :name name
               :buffer nil
               :command command
               :connection-type 'pipe
               ;; Emacs starts every subprocess as the leader of its own
               ;; process group (`make-process' has no keyword for it), so
               ;; the group `tuned-async-interrupt' signals never holds
               ;; Emacs itself.  `tuned-async-child-leads-its-own-group'
               ;; checks this.
               :noquery t
               :coding (or (plist-get args :coding) 'utf-8-unix)
               :filter #'tuned-async--output-filter
               :sentinel #'tuned-async--exit-sentinel)
            ;; Name the program in the message: a bare "Exec format error"
            ;; does not say which command failed.
            (error (error "%s" (tuned-async--spawn-failure command err)))))
    (set-process-buffer
     proc
     (generate-new-buffer
      (if named (format named (process-id proc)) " *tuned-async*")))
    (process-put proc 'tuned-async-status 'running)
    (process-put proc 'tuned-async-keep-buffer (and named t))
    (process-put proc 'tuned-async-on-output nil)
    (process-put proc 'tuned-async-on-exit nil)
    (process-put proc 'tuned-async-finally nil)
    (process-put proc 'tuned-async-stdin-keep (and (plist-get args :keep-input) t))
    (tuned-async--start-reaper)
    (let ((stdin (plist-get args :stdin)))
      (cond
       (stdin
        ;; Write from the event loop: `process-send-string' blocks until
        ;; the whole string is written, and a big patch must not freeze
        ;; the UI.  The call returns at once; the pump closes input after
        ;; the last chunk unless :keep-input is set.
        (process-put proc 'tuned-async-stdin-pending stdin)
        (run-at-time 0 nil #'tuned-async--pump-stdin proc))
       ((not (plist-get args :keep-input))
        (ignore-errors (process-send-eof proc)))))
    proc))

(defun tuned-async--pump-stdin (proc)
  "Write one chunk of PROC's pending :stdin, then schedule the next."
  (when (process-live-p proc)
    (let ((pending (process-get proc 'tuned-async-stdin-pending)))
      (if (and pending (> (length pending) 0))
          (let* ((end (min (length pending) tuned-async--stdin-chunk-size))
                 (chunk (substring pending 0 end)))
            (condition-case err
                (process-send-string proc chunk)
              (error
               ;; The child closed its input before reading everything.
               ;; That is not a start failure: the exit code tells the
               ;; caller what happened.
               (when tuned-async-debug-on-error
                 (message "tuned-async: stdin write failed: %s"
                          (error-message-string err)))
               (setq pending nil)
               (process-put proc 'tuned-async-stdin-pending nil)
               (unless (process-get proc 'tuned-async-stdin-keep)
                 (ignore-errors (process-send-eof proc)))))
            (when pending
              (process-put proc 'tuned-async-stdin-pending
                           (substring pending end))
              (run-at-time 0 nil #'tuned-async--pump-stdin proc)))
        (process-put proc 'tuned-async-stdin-pending nil)
        (unless (process-get proc 'tuned-async-stdin-keep)
          (ignore-errors (process-send-eof proc)))))))

(defun tuned-async--register (proc property fn)
  "Append FN to PROC's handler list PROPERTY and return PROC."
  (process-put proc property (append (process-get proc property) (list fn)))
  proc)

(defun tuned-async--late-on-exit (proc fn)
  "Run FN for PROC in the next event loop, as a late on-exit handler."
  (run-at-time 0 nil
               (lambda ()
                 (when (and (memq (tuned-async-status proc) '(done timeout))
                            (let ((owner (process-get proc 'tuned-async-owner)))
                              (or (null owner) (buffer-live-p owner))))
                   (tuned-async--call-handler proc 'on-exit fn)))))

(defun tuned-async--late-finally (proc fn)
  "Run FN for PROC in the next event loop, as a late finally handler."
  (run-at-time 0 nil
               (lambda () (tuned-async--call-handler proc 'finally fn))))

(defun tuned-async-on-output (proc fn)
  "Call (FN PROC CHUNK) for each chunk PROC writes.  Return PROC.
The chunk is already in PROC's buffer when FN runs."
  (if (process-get proc 'tuned-async-finished)
      proc
    (tuned-async--register proc 'tuned-async-on-output fn)))

(defun tuned-async-on-exit (proc fn)
  "Call (FN PROC) once when PROC ends normally.  Return PROC.
A cancelled task never calls FN.  Registering after PROC has finished
runs FN in the next event loop instead."
  (if (process-get proc 'tuned-async-finished)
      (progn (tuned-async--late-on-exit proc fn) proc)
    (tuned-async--register proc 'tuned-async-on-exit fn)))

(defun tuned-async-finally (proc fn)
  "Call (FN PROC) once however PROC ends.  Return PROC.
Registering after PROC has finished runs FN in the next event loop."
  (if (process-get proc 'tuned-async-finished)
      (progn (tuned-async--late-finally proc fn) proc)
    (tuned-async--register proc 'tuned-async-finally fn)))

(defun tuned-async-abort (proc)
  "Cancel PROC: set its status to `cancelled' and kill it.  Return PROC.
Its on-exit handlers do not run; its finally handlers do.  A finished
task is left alone."
  (when (tuned-async-live-p proc)
    (process-put proc 'tuned-async-status 'cancelled)
    (tuned-async--stop-timeout-timer proc)
    (delete-process proc))
  proc)

(defconst tuned-async-interrupt-grace 2
  "Seconds `tuned-async-interrupt' waits before killing a task outright.")

(defun tuned-async-interrupt (proc)
  "Cancel PROC politely: ask it and its children to stop.  Return PROC.
The status is `cancelled' at once, so no on-exit handler runs.  PROC's
process group gets SIGTERM, which lets a program clean up after itself
\(git removes its lock files); whatever is still alive after
`tuned-async-interrupt-grace' seconds is killed.  The finally handlers
run when the process has gone, so a queue starts its next job only then."
  (when (tuned-async-live-p proc)
    (process-put proc 'tuned-async-status 'cancelled)
    (tuned-async--stop-timeout-timer proc)
    ;; A negative pid names the process group, which holds the children
    ;; (ssh under git push).  Windows has no groups: kill at once.
    (if (and (not (eq system-type 'windows-nt))
             (process-id proc)
             (eql 0 (ignore-errors (signal-process (- (process-id proc)) 'TERM))))
        (run-with-timer tuned-async-interrupt-grace nil
                        (lambda ()
                          (when (process-live-p proc) (delete-process proc))))
      (delete-process proc)))
  proc)

(defun tuned-async-send (proc string)
  "Write STRING to PROC's standard input and return PROC."
  (when (process-live-p proc)
    (ignore-errors (process-send-string proc string)))
  proc)

(defun tuned-async-close-input (proc)
  "Close PROC's standard input and return PROC."
  (when (process-live-p proc)
    (ignore-errors (process-send-eof proc)))
  proc)

;;; ---- Layer 1: behaviors ----

(defvar-local tuned-async--owned nil
  "Tasks owned by this buffer, newest first.")
(put 'tuned-async--owned 'permanent-local t)

(defvar-local tuned-async--dying nil
  "Non-nil while this buffer's kill hook runs.
A drain that runs while the buffer's own task is aborted must not start
new work in it.")
(put 'tuned-async--dying 'permanent-local t)

(defun tuned-async-buffer-dying-p (&optional buffer)
  "Return non-nil while BUFFER is being killed.
BUFFER defaults to the current buffer."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-live-p buffer)
         (buffer-local-value 'tuned-async--dying buffer))))

(defun tuned-async--abort-owned ()
  "Abort every task this buffer owns; it is going away."
  (mapc #'tuned-async-abort (copy-sequence tuned-async--owned)))
(put 'tuned-async--abort-owned 'permanent-local-hook t)

(defvar tuned-async--slots nil
  "Alist of ((OWNER . SLOT) . PROCESS) for slotted tasks.")

(defun tuned-async-timeout (proc seconds)
  "Give PROC SECONDS to finish, then cancel it with status `timeout'.
The exit code is 124 and the on-exit handlers still run.  Return PROC."
  (when (and (tuned-async-live-p proc)
             (not (process-get proc 'tuned-async-timeout-timer)))
    (process-put
     proc 'tuned-async-timeout-timer
     (run-with-timer
      seconds nil
      (lambda ()
        ;; A process that exited just before the timer ran is done, not
        ;; late: leave it for the sentinel or the reaper.
        (when (and (tuned-async-live-p proc) (process-live-p proc))
          (process-put proc 'tuned-async-status 'timeout)
          (delete-process proc))))))
  (tuned-async-finally proc #'tuned-async--stop-timeout-timer)
  proc)

(defun tuned-async-own (proc buffer)
  "Make BUFFER the owner of PROC and return PROC.
Handlers run with BUFFER current, and killing BUFFER aborts PROC.  The
ownership survives a major-mode change in BUFFER."
  (process-put proc 'tuned-async-owner buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless (memq proc tuned-async--owned)
        (push proc tuned-async--owned))
      (add-hook 'kill-buffer-hook #'tuned-async--buffer-dying nil t)))
  (tuned-async-finally
   proc
   (lambda (p)
     (let ((owner (process-get p 'tuned-async-owner)))
       (when (buffer-live-p owner)
         (with-current-buffer owner
           (setq tuned-async--owned (delq p tuned-async--owned)))))))
  proc)

(defun tuned-async-slot (proc slot)
  "Put PROC in SLOT of its owner, aborting the older task there.
The key is (OWNER . SLOT); with no owner the slot is global.  Return
PROC."
  (let* ((owner (process-get proc 'tuned-async-owner))
         (key (cons owner slot))
         (old (cdr (assoc key tuned-async--slots))))
    (when (and old (not (eq old proc)))
      (tuned-async-abort old))
    (let ((entry (assoc key tuned-async--slots)))
      (if entry
          (setcdr entry proc)
        (push (cons key proc) tuned-async--slots)))
    (tuned-async-finally
     proc
     (lambda (p)
       (let ((entry (assoc key tuned-async--slots)))
         (when (eq (cdr entry) p)
           (setq tuned-async--slots (assoc-delete-all key tuned-async--slots)))))))
  proc)

(defun tuned-async-slot-process (slot &optional buffer)
  "Return the task in SLOT of BUFFER, defaulting to this buffer.
Falls back to a global slot when no task is found in BUFFER."
  (let ((buffer (or buffer (current-buffer))))
    (or (cdr (assoc (cons buffer slot) tuned-async--slots))
        (cdr (assoc (cons nil slot) tuned-async--slots)))))

(defun tuned-async--drop-buffer-queues ()
  "Drop this buffer's jobs from every queue, and clear its own queues.
It is going away.  Waiting jobs of a keyed queue name their owner, so
they are removed before the buffer's running tasks are aborted: the
abort may advance the queue synchronously, and a job of a dying buffer
must not start."
  (let ((buffer (current-buffer)))
    (dolist (entry (copy-sequence tuned-async--queue-table))
      (if (and (consp (car entry))
               (eq (car (car entry)) buffer))
          (tuned-async-queue-clear (car entry))
        (setf (nth 1 entry)
              (seq-remove (lambda (cell) (eq (cdr cell) buffer))
                          (nth 1 entry)))))))
(put 'tuned-async--drop-buffer-queues 'permanent-local-hook t)

(defun tuned-async--buffer-dying ()
  "This buffer is going away: drop its queued jobs, then abort its tasks.
The order matters: aborting a task advances its queue in the same call
stack, and the next job must not be one of the dying buffer's."
  (setq tuned-async--dying t)
  (unwind-protect
      (progn
        (tuned-async--drop-buffer-queues)
        (tuned-async--abort-owned))
    (setq tuned-async--dying nil)))
(put 'tuned-async--buffer-dying 'permanent-local-hook t)

(defun tuned-async-queue-push (key job &optional on-drain owner)
  "Append JOB to KEY's queue and return KEY.
JOB is called with one argument, DONE, and calls (funcall DONE) when it
finishes; jobs of one KEY run strictly in order.  When the queue empties
ON-DRAIN is called once; a new ON-DRAIN replaces the old one.  OWNER, a
buffer, ties JOB to that buffer: killing it drops the job before it
starts.  Jobs with no OWNER are never dropped this way."
  (let ((entry (assoc key tuned-async--queue-table))
        (buffer (and (consp key) (car key))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (add-hook 'kill-buffer-hook #'tuned-async--buffer-dying nil t)))
    (unless entry
      (setq entry (list key nil nil nil))
      (push entry tuned-async--queue-table))
    (setf (nth 1 entry) (append (nth 1 entry) (list (cons job owner))))
    (when on-drain (setf (nth 2 entry) on-drain))
    (tuned-async--queue-start key)
    key))

(defun tuned-async--queue-active-p (key)
  "Return non-nil while KEY's start loop is on the stack."
  (and (hash-table-p tuned-async--queue-active)
       (gethash key tuned-async--queue-active)))

(defun tuned-async--queue-request-start (key)
  "Run KEY's queue, or ask its active loop for another pass."
  (unless (hash-table-p tuned-async--queue-resume)
    (setq tuned-async--queue-resume (make-hash-table :test #'equal)))
  (if (tuned-async--queue-active-p key)
      (puthash key t tuned-async--queue-resume)
    (tuned-async--queue-start key)))

(defun tuned-async--run-drain (fn)
  "Call drain handler FN, containing its errors."
  (when fn
    (condition-case err
        (funcall fn)
      (error
       (message "tuned-async: drain handler failed: %s"
                (error-message-string err))))))

(defun tuned-async--queue-start (key)
  "Start KEY's next job, or drain the queue when it is empty.
This is a loop, not recursion: a job that calls DONE in the same call
stack only asks the loop for another pass, so stack depth does not grow
with the number of jobs."
  (if (tuned-async--queue-active-p key)
      (puthash key t tuned-async--queue-resume)
    (unless (hash-table-p tuned-async--queue-active)
      (setq tuned-async--queue-active (make-hash-table :test #'equal)))
    (unless (hash-table-p tuned-async--queue-resume)
      (setq tuned-async--queue-resume (make-hash-table :test #'equal)))
    (puthash key t tuned-async--queue-active)
    (unwind-protect
        (let ((again t))
          (while again
            (setq again nil)
            (remhash key tuned-async--queue-resume)
            (let ((entry (assoc key tuned-async--queue-table)))
              (cond
               ((null entry) nil)
               ((nth 3 entry) nil)
               (t
                (let ((cell (pop (nth 1 entry))))
                  (if (null cell)
                      (progn
                        (when (eq entry (assoc key tuned-async--queue-table))
                          (setq tuned-async--queue-table
                                (assoc-delete-all key tuned-async--queue-table)))
                        (tuned-async--run-drain (nth 2 entry)))
                    (setf (nth 3 entry) t)
                    (let ((done-called nil)
                          (job-failed nil))
                      (let ((proc
                             (condition-case err
                                 (funcall
                                  (car cell)
                                  (lambda ()
                                    (unless done-called
                                      (setq done-called t)
                                      (when (eq entry
                                                (assoc key
                                                       tuned-async--queue-table))
                                        (setf (nth 3 entry) nil))
                                      (tuned-async--queue-request-start key))))
                               (error
                                (message "tuned-async: queue job failed: %s"
                                         (error-message-string err))
                                (setq job-failed t)
                                nil))))
                        (cond
                         ((gethash key tuned-async--queue-resume)
                          (setq again t))
                         ((and (processp proc) (not done-called))
                          ;; The job returned a process; clearing the queue
                          ;; can abort it.
                          (setf (nth 3 entry) proc))
                         (job-failed
                          (when (eq entry (assoc key tuned-async--queue-table))
                            (setf (nth 3 entry) nil))
                          (setq again t)))))
                    )))
              )) ; cond, entry
            (when (gethash key tuned-async--queue-resume)
              (setq again t))) ; while
        ) ; let again
      (remhash key tuned-async--queue-active)
      (remhash key tuned-async--queue-resume))))

(defun tuned-async-job (thunk)
  "Return a job that runs THUNK and finishes when its process does.
THUNK returns a process; the job returns that process too."
  (lambda (done)
    (let ((proc (funcall thunk)))
      (if (processp proc)
          (progn
            (tuned-async-finally proc (lambda (_p) (funcall done)))
            proc)
        (funcall done)))))

(defun tuned-async-attempts (thunks on-done &optional on-attempt)
  "Return a job trying THUNKS in order until one exits zero.
Each thunk returns a process.  When the last attempt ends, call
(ON-DONE PROC), then finish the job.  A cancelled task calls neither
ON-DONE nor the next thunk.  A thunk that signals is treated as an
attempt that could not start, so the next command is still tried.
ON-ATTEMPT, when given, is called with each process as it starts."
  (lambda (done)
    (let ((settled nil))
      (cl-labels
          ((finish (proc)
             (unless settled
               (setq settled t)
               (unwind-protect
                   (when on-done (funcall on-done proc))
                 (funcall done))))
           (attempt (rest)
             (if (null rest)
                 ;; No command at all: there is nothing to run, but the
                 ;; queue must still advance.
                 (finish nil)
               (let* ((last (null (cdr rest)))
                      (proc (condition-case err
                                (funcall (car rest))
                              (error
                               (message "tuned-async: attempt failed to start: %s"
                                        (error-message-string err))
                               nil))))
                 (when (and on-attempt (processp proc))
                   (funcall on-attempt proc))
                 (if (not (processp proc))
                     (if (not last)
                         (attempt (cdr rest))
                       (finish proc))
                   (tuned-async-on-exit
                    proc
                    (lambda (p)
                      (if (and (not last)
                               (/= 0 (or (tuned-async-exit-code p) 1)))
                          (attempt (cdr rest))
                        (finish p))))
                   (tuned-async-finally
                    proc
                    (lambda (p)
                      ;; A normal end always reaches on-exit, so only a
                      ;; cancelled task needs the queue advanced here.
                      (when (and (not settled)
                                 (eq (tuned-async-status p) 'cancelled))
                        (setq settled t)
                        (funcall done))))
                   proc)))))
        (attempt thunks)))))

(defun tuned-async-queue-size (key)
  "Return the number of jobs waiting in KEY's queue."
  (length (nth 1 (assoc key tuned-async--queue-table))))

(defun tuned-async-queue-busy-p (key &optional buffer)
  "Return non-nil while KEY's queue runs or has jobs waiting.
KEY may be an explicit queue key, as `tuned-async-enqueue' accepts, or a
SLOT in BUFFER.  A polite clear keeps the queue busy until the stopped
process has gone and ON-DRAIN has run."
  (let ((buffer (or buffer (current-buffer))))
    (or (and (assoc key tuned-async--queue-table) t)
        (and (assoc (cons buffer key) tuned-async--queue-table) t)
        (and (assoc key tuned-async--queue-stopping) t)
        (and (assoc (cons buffer key) tuned-async--queue-stopping) t))))

(defun tuned-async-queue-running (key)
  "Return the process of KEY's running job, or nil.
KEY is an explicit queue key.  Nil also while the running job has no
process."
  (let ((running (nth 3 (assoc key tuned-async--queue-table))))
    (and (processp running) running)))

(defun tuned-async-queue-clear (key &optional polite)
  "Drop KEY's waiting jobs and stop the running one when known.
ON-DRAIN runs exactly once: now for an aborted or idle queue, and after
the process has gone when POLITE is non-nil.  A polite clear asks the
process group to stop with `tuned-async-interrupt' and kills it after
the grace period.  The queue stays busy until that process has gone."
  (let ((entry (assoc key tuned-async--queue-table)))
    (when entry
      (let ((drain (nth 2 entry))
            (running (nth 3 entry)))
        (setq tuned-async--queue-table
              (assoc-delete-all key tuned-async--queue-table))
        (cond
         ((processp running)
          (if polite
              (progn
                (push (cons key running) tuned-async--queue-stopping)
                (tuned-async-finally
                 running
                 (lambda (_proc)
                   (tuned-async--run-drain drain)
                   (setq tuned-async--queue-stopping
                         (seq-remove
                          (lambda (cell)
                            (and (equal (car cell) key)
                                 (eq (cdr cell) running)))
                          tuned-async--queue-stopping))))
                (tuned-async-interrupt running))
            (tuned-async-abort running)
            (tuned-async--run-drain drain)))
         (t
          ;; No process, or a synchronous job still on the stack.  Its
          ;; DONE finds no entry, so it cannot drain a second time.
          (tuned-async--run-drain drain)))))))

;;; ---- Compatibility layer ----
;;
;; The callers of this file keep their old interfaces; each function here
;; is a composition of layers 0 and 1.

(defun tuned-async-run (&rest args)
  "Start a process described by the plist ARGS and return it.

  :command    the program and its arguments (required)
  :directory  the process's working directory, default `default-directory'
  :owner      the buffer that owns it, default the current buffer;
              nil makes the run unowned: killing a buffer never stops
              it, ON-DONE always runs, and it cannot take a :slot
  :slot       a symbol; starting a run cancels OWNER's older run in it
  :stdin      text written to the process before its input is closed
  :name       the process name, default \"tuned-async\"
  :environment  the process environment, default the current one
  :on-done    called as (ON-DONE OUTPUT EXIT-CODE) with OWNER current
  :on-output  called as (ON-OUTPUT CHUNK) with OWNER current each time the
              process writes; OUTPUT in ON-DONE still has all of it
  :timeout    seconds; the process is then killed and ON-DONE gets the
              exit code `tuned-async-timeout-code'

ON-DONE is skipped when OWNER was killed or the run was cancelled."
  (let* ((unowned (and (plist-member args :owner)
                       (null (plist-get args :owner))))
         (owner (unless unowned (or (plist-get args :owner) (current-buffer))))
         (slot (unless unowned (plist-get args :slot)))
         (on-output (plist-get args :on-output))
         (on-done (plist-get args :on-done))
         proc)
    (setq proc (tuned-async-start
                (plist-get args :command)
                :directory (plist-get args :directory)
                :stdin (plist-get args :stdin)
                :name (plist-get args :name)
                :environment (plist-get args :environment)))
    (when owner (tuned-async-own proc owner))
    (when slot (tuned-async-slot proc slot))
    (when-let* ((seconds (plist-get args :timeout)))
      (tuned-async-timeout proc seconds))
    (when on-output
      (tuned-async-on-output proc (lambda (_p chunk) (funcall on-output chunk))))
    (when on-done
      (tuned-async-on-exit
       proc
       (lambda (p)
         (funcall on-done (tuned-async-output p) (tuned-async-exit-code p)))))
    proc))

(defun tuned-async-cancel (&optional slot buffer)
  "Kill BUFFER's run in SLOT without calling its ON-DONE.
With SLOT nil, kill every run BUFFER owns.  BUFFER defaults to the
current buffer.  Queued jobs are not touched; see `tuned-async-clear-queue'."
  (let ((buffer (or buffer (current-buffer))))
    (when (buffer-live-p buffer)
      (if slot
          (let ((entry (assoc (cons buffer slot) tuned-async--slots)))
            (when entry (tuned-async-abort (cdr entry))))
        (mapc #'tuned-async-abort
              (copy-sequence
               (buffer-local-value 'tuned-async--owned buffer)))))))

(defun tuned-async-busy-p (&optional slot buffer)
  "Return non-nil while BUFFER has a run in SLOT, or any run if SLOT is nil."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-live-p buffer)
         (if slot
             (let ((entry (assoc (cons buffer slot) tuned-async--slots)))
               (and entry (tuned-async-live-p (cdr entry))))
           (seq-some #'tuned-async-live-p
                     (buffer-local-value 'tuned-async--owned buffer))))))

(defun tuned-async--queue-key (slot buffer)
  "Return SLOT's queue key in BUFFER.
A cons SLOT is a key of its own, shared by every buffer that passes it;
a symbol names the queue of SLOT in BUFFER, as before."
  (if (consp slot) slot (cons buffer slot)))

(defun tuned-async-enqueue (slot job &optional on-drain)
  "Append JOB to SLOT's queue and start it if the queue is idle.
SLOT is a symbol naming this buffer's queue, or a cons KEY shared by
every caller that passes the same key.

JOB is a plist:

  :attempts   commands tried in order; the next runs when one fails
  :directory  working directory, default `default-directory'
  :owner      buffer owning every attempt, default the current one;
              nil makes them unowned, so no killed buffer stops them
  :stdin      text for every attempt's standard input
  :environment  the process environment, see `tuned-async-run'
  :on-output  streaming callback, see `tuned-async-run'
  :timeout    seconds for every attempt, see `tuned-async-run'
  :on-start   called with no arguments when the job begins
  :on-process called with each attempt's process as it starts
  :skip       a function called when the job reaches the front; when it
              returns non-nil the job starts nothing and the queue moves on
  :on-done    called as (ON-DONE OUTPUT EXIT-CODE) for the last attempt

ON-DRAIN, when given, replaces the queue's drain function, which is
called once the queue runs out of jobs.  A job whose owner buffer was
killed before it started is skipped: it calls no handler and no
command, and the queue moves on."
  (let* ((buffer (current-buffer))
         (explicit (consp slot))
         (slot-name (unless explicit slot))
         (key (tuned-async--queue-key slot buffer))
         (owner (if (plist-member job :owner)
                    (plist-get job :owner)
                  buffer))
         (directory (or (plist-get job :directory) default-directory))
         (attempt-args (list :directory directory
                             :stdin (plist-get job :stdin)
                             :environment (plist-get job :environment)
                             :on-output (plist-get job :on-output)
                             :timeout (plist-get job :timeout)))
         (thunks
          (mapcar
           (lambda (command)
             (lambda ()
               (apply #'tuned-async-run
                      :command command
                      :owner owner
                      :slot slot-name
                      attempt-args)))
           (plist-get job :attempts)))
         (on-start (plist-get job :on-start))
         (on-process (plist-get job :on-process))
         (skip (plist-get job :skip))
         (on-done (plist-get job :on-done))
         (attempts-job
          (tuned-async-attempts
           thunks
           (lambda (proc)
             (when on-done
               (funcall on-done (tuned-async-output proc)
                        (tuned-async-exit-code proc))))
           ;; A retry is a new process: the queue must know which one runs,
           ;; so that cancelling stops it.
           (lambda (proc)
             (let ((entry (assoc key tuned-async--queue-table)))
               (when entry (setf (nth 3 entry) proc)))
             (when on-process (funcall on-process proc))))))
    (tuned-async-queue-push
     key
     (lambda (done)
       ;; A keyed queue outlives its buffer, so a job may reach the
       ;; front after its owner died: it must not start at all.
       (if (and (or (null owner) (buffer-live-p owner))
                (not (and skip (funcall skip))))
           (progn
             (when on-start (funcall on-start))
             (funcall attempts-job done))
         (funcall done)))
     on-drain
     owner)))

(defun tuned-async-queue-length (slot &optional buffer)
  "Return the number of jobs waiting behind the running one in SLOT."
  (let* ((buffer (or buffer (current-buffer)))
         (entry (or (assoc (cons buffer slot) tuned-async--queue-table)
                    (assoc slot tuned-async--queue-table))))
    (length (nth 1 entry))))

(defun tuned-async-clear-queue (slot &optional buffer polite)
  "Drop SLOT's waiting jobs in BUFFER and stop the running one.
SLOT may also be a cons queue KEY, as `tuned-async-enqueue' accepts.
With POLITE, the running process is stopped politely and ON-DRAIN runs
once it has gone."
  (let* ((buffer (or buffer (current-buffer)))
         (key (tuned-async--queue-key slot buffer))
         (entry (assoc key tuned-async--queue-table))
         (running (nth 3 entry)))
    (tuned-async-queue-clear key polite)
    ;; A symbol slot may also have a run that the queue did not start.
    (unless (consp slot)
      (let ((task (cdr (assoc (cons buffer slot) tuned-async--slots))))
        (when (and task (not (eq task running)))
          (if polite
              (tuned-async-interrupt task)
            (tuned-async-abort task)))))))


(provide 'tuned-async)

;;; tuned-async.el ends here
