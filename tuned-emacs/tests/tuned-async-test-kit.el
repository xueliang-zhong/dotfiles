;;; tuned-async-test-kit.el --- helpers for testing tuned-async -*- lexical-binding: t; -*-

;; Loaded by every async suite.  The kit adds no production code: tasks are
;; found through `process-list' and the `tuned-async-status' property, and
;; the event log is an advice on `tuned-async--call-handler'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-async)

(defconst tuned-async-test-kit-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding this file and the fixtures.")

(defconst tuned-async-test--timer-functions
  '(tuned-async--reap-all tuned-async--reap-task tuned-async--pump-stdin)
  "Timer functions that belong to the async layer.")

;;; ============================================================
;;; The scripted child
;;; ============================================================

(defun tuned-async-test-child-command ()
  "Return the command line of the scripted child."
  (list (expand-file-name "fixtures/async-child.sh"
                          tuned-async-test-kit-directory)))

(defun tuned-async-test-start-child (&rest args)
  "Start the scripted child with ARGS and return its process.
Standard input stays open, so the test drives it line by line."
  (apply #'tuned-async-start
         (tuned-async-test-child-command)
         (append '(:keep-input t :name "async-child") args)))

(defun tuned-async-test-send (proc line)
  "Send LINE to PROC's scripted child."
  (tuned-async-send proc (concat line "\n"))
  proc)

(defun tuned-async-test-exit (proc &optional code)
  "Make PROC's scripted child exit with CODE (default 0)."
  (tuned-async-test-send proc (format "exit %d" (or code 0)))
  proc)

;;; ============================================================
;;; Waiting
;;; ============================================================

(defun tuned-async-test-live-tasks ()
  "Return the tasks whose status is still `running'."
  (seq-filter (lambda (proc)
                (eq (process-get proc 'tuned-async-status) 'running))
              (process-list)))

(defun tuned-async-test--timers ()
  "Return the pending timer list, on either Emacs 30 or 31."
  (if (fboundp 'timer-list) (timer-list) timer-list))

(defun tuned-async-test-pending-timers ()
  "Return the layer's timers still on the timer list."
  (seq-filter (lambda (timer)
                (memq (timer--function timer) tuned-async-test--timer-functions))
              (tuned-async-test--timers)))

(defun tuned-async-test-settle (&optional seconds)
  "Wait until no task is live, then let one event-loop turn run.
Fail the test after SECONDS (default 30) instead of hanging."
  (let ((deadline (+ (float-time) (or seconds 30))))
    (while (and (tuned-async-test-live-tasks)
                (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (when (tuned-async-test-live-tasks)
      (ert-fail (format "tasks still live after %s s: %S"
                        (or seconds 30)
                        (mapcar #'process-name
                                (tuned-async-test-live-tasks)))))
    ;; `run-at-time 0' handlers (late registrations) are due now.
    (accept-process-output nil 0.02)
    t))

(defun tuned-async-test-wait-until (predicate &optional seconds)
  "Wait until PREDICATE returns non-nil, at most SECONDS (default 30)."
  (let ((deadline (+ (float-time) (or seconds 30))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (funcall predicate)))

(defun tuned-async-test-permutations (items)
  "Return every ordering of ITEMS."
  (if (null items)
      '(nil)
    (cl-mapcan
     (lambda (item)
       (mapcar (lambda (rest) (cons item rest))
               (tuned-async-test-permutations (remove item items))))
     items)))

(defvar tuned-async-test--stall-state nil
  "The (WORST LAST) cons of the active stall meter.")

(defun tuned-async-test--stall-tick ()
  "Record one stall-meter sample."
  (when tuned-async-test--stall-state
    (let* ((state tuned-async-test--stall-state)
           (now (float-time))
           (lateness (* 1000 (- now (cadr state) 0.01))))
      (setcar state (max (car state) lateness))
      (setcar (cdr state) now))))

(defmacro tuned-async-test-with-stall-meter (var &rest body)
  "Run BODY while a 10 ms repeating timer measures the main thread.
Bind VAR to a cons whose car is updated to the worst lateness in ms.
Return VAR."
  (declare (indent 1) (debug t))
  `(let ((,var (list 0.0 (float-time)))
         (tuned-async-test--stall-state nil))
     (setq tuned-async-test--stall-state ,var)
     (let ((timer (run-with-timer 0.01 0.01
                                  #'tuned-async-test--stall-tick)))
       (unwind-protect
           (progn ,@body)
         (cancel-timer timer)))
     ,var))

(defmacro tuned-async-test-with-shallow-stack (&rest body)
  "Run BODY with a small Lisp stack, so nesting fails at a small N."
  (declare (indent 0) (debug t))
  `(let ((max-lisp-eval-depth 400))
     ,@body))

;;; ============================================================
;;; The event log
;;; ============================================================

(defvar tuned-async-test--log nil
  "Calls recorded by the event-log advice, newest first.")

(defvar tuned-async-test--finish-depth 0
  "How many end flows are on the stack right now.")

(defun tuned-async-test--around-call-handler (orig proc kind fn &rest args)
  "Record one handler call, then run it."
  (push (list proc kind (tuned-async-status proc)
              (buffer-name (current-buffer)) tuned-async-test--finish-depth)
        tuned-async-test--log)
  (apply orig proc kind fn args))

(defun tuned-async-test--around-finish (orig proc)
  "Count the end flow while it runs."
  (let ((tuned-async-test--finish-depth (1+ tuned-async-test--finish-depth)))
    (funcall orig proc)))

(defmacro tuned-async-test-with-log (&rest body)
  "Run BODY with the handler log installed; leave it installed during BODY only."
  (declare (indent 0) (debug t))
  `(let ((tuned-async-test--log nil)
         (tuned-async-test--finish-depth 0))
     (advice-add 'tuned-async--call-handler :around
                 #'tuned-async-test--around-call-handler)
     (advice-add 'tuned-async--finish :around #'tuned-async-test--around-finish)
     (unwind-protect
         (progn ,@body)
       (advice-remove 'tuned-async--call-handler
                      #'tuned-async-test--around-call-handler)
       (advice-remove 'tuned-async--finish #'tuned-async-test--around-finish))))

(defun tuned-async-test-log ()
  "Return the event log oldest first."
  (nreverse (copy-sequence tuned-async-test--log)))

(defun tuned-async-test-log-for (proc &optional kind)
  "Return PROC's log entries, optionally only those of KIND."
  (seq-filter (lambda (entry)
                (and (eq (nth 0 entry) proc)
                     (or (null kind) (eq (nth 1 entry) kind))))
              (tuned-async-test-log)))

(defun tuned-async-test-log-nested-p ()
  "Return non-nil when a handler ran inside another task's end flow."
  (seq-some (lambda (entry) (> (nth 4 entry) 1))
            tuned-async-test--log))

;;; ============================================================
;;; Timer control
;;; ============================================================

(defun tuned-async-test-fire (timer)
  "Run TIMER now, as the event loop would."
  (timer-event-handler timer)
  timer)

(defun tuned-async-test-find-timer (predicate)
  "Return the first pending timer satisfying PREDICATE."
  (seq-find predicate (tuned-async-test--timers)))

;;; ============================================================
;;; Leak snapshots
;;; ============================================================

(defun tuned-async-test--display-name (object)
  "Return a printable identity for OBJECT, safe to compare with `equal'."
  (cond
   ((bufferp object) (buffer-name object))
   ((processp object) (process-id object))
   ((consp object)
    (cons (tuned-async-test--display-name (car object))
          (tuned-async-test--display-name (cdr object))))
   (t object)))

(defun tuned-async-test--async-buffer-p (buffer)
  "Return non-nil for the hidden buffer a task creates.
A named `*async-buffer <pid>*' is deliberately kept after an evaluate or
worker ends, so it is not a leak."
  (string-prefix-p " *tuned-async" (buffer-name buffer)))

(defun tuned-async-test--fd-count ()
  "Return the number of open file descriptors, or nil if it cannot be read."
  (cond
   ((file-directory-p "/proc/self/fd")
    (length (directory-files "/proc/self/fd" nil "\\`[0-9]+\\'")))
   ((file-directory-p "/dev/fd")
    (length (directory-files "/dev/fd" nil "\\`[0-9]+\\'")))
   (t nil)))

(defun tuned-async-test-snapshot ()
  "Record the state that must return to its old value after a run."
  (list :buffers (mapcar #'buffer-name
                         (seq-filter #'tuned-async-test--async-buffer-p
                                     (buffer-list)))
        :slots (mapcar (lambda (entry)
                         (cons (tuned-async-test--display-name (car entry))
                               (process-id (cdr entry))))
                       tuned-async--slots)
        :queues (mapcar (lambda (entry)
                          (tuned-async-test--display-name (car entry)))
                        tuned-async--queue-table)
        :stopping (mapcar (lambda (entry)
                            (tuned-async-test--display-name (car entry)))
                          tuned-async--queue-stopping)
        :timers (length (tuned-async-test-pending-timers))
        :processes (mapcar #'process-id
                           (seq-filter
                            (lambda (proc)
                              (process-get proc 'tuned-async-status))
                            (process-list)))
        :fds (tuned-async-test--fd-count)))

(defun tuned-async-test-diff (before after)
  "Return the plist entries of AFTER that differ from BEFORE."
  (let (diff)
    (cl-loop for (key value) on before by #'cddr
             for other = (plist-get after key)
             unless (equal value other)
             do (setq diff (append diff (list key value other))))
    diff))

(defun tuned-async-test-leaks (before &optional after)
  "Return the leak differences between BEFORE and AFTER.
AFTER defaults to a fresh snapshot."
  (tuned-async-test-diff before (or after (tuned-async-test-snapshot))))

(provide 'tuned-async-test-kit)
;;; tuned-async-test-kit.el ends here
