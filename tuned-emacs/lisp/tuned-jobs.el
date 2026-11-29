;;; tuned-jobs.el --- One registry and policy for asynchronous tasks -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (tuned-async "0.1.0") (tuned-windows "0.1.0"))
;; Keywords: tools, processes, convenience

;;; Commentary:
;; `tuned-async' knows how to run and stop a process.  This module knows
;; what the process is for: whether the user waits to read its result, wants
;; only its effect, or never asked; where its failure is kept; and whether
;; it should get a window.
;;
;; A task is registered once:
;;
;;   (tuned-jobs-register
;;    :kind 'operation
;;    :resource (tuned-git-core-queue-key root)
;;    :label "Pushing master to origin"
;;    :cancel (lambda () (tuned-git-core-cancel root)))
;;
;; A queued task is adopted when its process starts:
;;
;;   (tuned-jobs-adopt task process)
;;
;; and finished when it ends:
;;
;;   (tuned-jobs-finish task 'failed output code)
;;
;; The policy in `tuned-jobs-policy' decides what a kind of task may do:
;; open a window, message on failure, keep a log, take a timeout, and show
;; a stall after so many seconds without output.  A successful operation or
;; maintenance task is silent; a failure is messaged once and stays in
;; `M-x tuned-jobs' until it has been seen.  The mode line shows a small
;; `⟳N' while tasks run and `!N' after unseen failures; clicking it opens
;; the list.
;;
;; The module loads when the first task registers, not at startup.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tuned-async)
(require 'tuned-windows)

(defgroup tuned-jobs nil
  "One registry and policy for asynchronous tasks."
  :group 'tools
  :prefix "tuned-jobs-")

(defcustom tuned-jobs-history-size 100
  "How many finished tasks `tuned-jobs' keeps, newest first.
Running and queued tasks are always kept."
  :type 'natnum
  :group 'tuned-jobs)

(defcustom tuned-jobs-stall-time 30
  "Seconds without output before a running task is called stalled.
A task policy may override this with `:stall'."
  :type 'number
  :group 'tuned-jobs)

(defcustom tuned-jobs-policy
  '((view        :window role :notify result  :timeout 30  :replace t)
    (operation   :window nil  :notify failure :timeout nil :stall 30
                 :queue resource)
    (maintenance :window nil  :notify failure :timeout nil :queue global
                 :idle t)
    (speculative :window nil  :notify nil     :timeout 5   :replace t))
  "How each kind of task is shown, reported, limited and queued.
A feature declares its kind and resource; this table decides the rest.
The keys are read with `tuned-jobs-policy-for'; unknown keys are ignored."
  :type '(alist :key-type symbol :value-type plist)
  :group 'tuned-jobs)

(defcustom tuned-jobs-indicator t
  "Non-nil puts the running and failed task counts in the mode line."
  :type 'boolean
  :group 'tuned-jobs)

(defcustom tuned-jobs-children 1
  "How many child Emacs processes may run at once.
This is the `child-emacs' resource of `tuned-jobs-run-child'."
  :type 'natnum
  :group 'tuned-jobs)

;;; ============================================================
;;; Tasks
;;; ============================================================

(cl-defstruct (tuned-jobs--task (:constructor tuned-jobs--make-task))
  id kind resource label process cancel log started ended result status
  seen last-output stalled output code command owner)

(defvar tuned-jobs--tasks nil
  "Registered tasks, newest first.
A task is a `tuned-jobs--task' structure.  Running and queued tasks stay
until they end; finished tasks are trimmed to `tuned-jobs-history-size'.")

(defvar tuned-jobs--next-id 0
  "Number of the last task; the next one uses the number after it.")

(defvar tuned-jobs--stall-timer nil
  "Timer that marks running tasks as stalled.")

(defun tuned-jobs-policy-for (kind)
  "Return the policy plist for KIND."
  (or (cdr (assq kind tuned-jobs-policy))
      (cdr (assq 'operation tuned-jobs-policy))))

(defun tuned-jobs--finished-p (task)
  "Non-nil when TASK has ended."
  (memq (tuned-jobs--task-status task)
        '(done failed cancelled timeout)))

(defun tuned-jobs--running-p (task)
  "Non-nil when TASK is queued or running."
  (memq (tuned-jobs--task-status task) '(queued running)))

(defun tuned-jobs--task-by-id (id)
  "Return the task whose id is ID, or nil."
  (seq-find (lambda (task) (eql (tuned-jobs--task-id task) id))
            tuned-jobs--tasks))

;;;###autoload
(defun tuned-jobs-register (&rest plist)
  "Register an asynchronous task described by PLIST.
The value may also be one plist, so both keyword arguments and a quoted
list work.  Recognised keys:

  :kind      `view', `operation', `maintenance' or `speculative';
             default `operation'
  :resource  what the task competes for, such as a queue key or buffer
  :label     the line the user reads
  :process   the running process, when it is already known
  :cancel    a function that stops the task; defaults to interrupting
             :process
  :command   the command line, used for the label when :label is absent
  :owner     the buffer the task belongs to
  :log       the buffer that keeps its output
  :status    `queued' or `running'; default `running' with :process,
             otherwise `queued'

Return the task, which `tuned-jobs-adopt' and `tuned-jobs-finish' take."
  (when (and (= (length plist) 1)
             (listp (car plist))
             (keywordp (caar plist)))
    (setq plist (car plist)))
  (let* ((kind (or (plist-get plist :kind) 'operation))
         (process (plist-get plist :process))
         (command (plist-get plist :command))
         (task (tuned-jobs--make-task
                :id (cl-incf tuned-jobs--next-id)
                :kind kind
                :resource (plist-get plist :resource)
                :label (or (plist-get plist :label)
                           (and command (mapconcat #'identity command " "))
                           (symbol-name kind))
                :process process
                :cancel (plist-get plist :cancel)
                :log (plist-get plist :log)
                :started (float-time)
                :status (or (plist-get plist :status)
                            (if process 'running 'queued))
                :command command
                :owner (plist-get plist :owner)
                :last-output (float-time))))
    (when process
      ;; A process that was auto-registered as `unknown' is now a real task.
      (setq tuned-jobs--tasks
            (seq-remove (lambda (other)
                          (and (eq process (tuned-jobs--task-process other))
                               (eq (tuned-jobs--task-kind other) 'speculative)))
                        tuned-jobs--tasks))
      (process-put process 'tuned-jobs-task task))
    (push task tuned-jobs--tasks)
    (when process
      (tuned-jobs-adopt task process))
    (tuned-jobs--install)
    (tuned-jobs--trim)
    (tuned-jobs--update-indicator)
    task))

;;;###autoload
(defun tuned-jobs-adopt (task process)
  "Make PROCESS the process of TASK and start watching it.
A retry may adopt a new process; handlers of the old process then ignore
it, so only the current one settles the task."
  (when (and (tuned-jobs--running-p task) (processp process))
    (setf (tuned-jobs--task-process task) process
          (tuned-jobs--task-status task) 'running
          (tuned-jobs--task-last-output task) (float-time))
    ;; Drop the speculative record the `tuned-async-start' advice made for
    ;; this process; this task is what it really is.
    (setq tuned-jobs--tasks
          (seq-remove (lambda (other)
                        (and (not (eq other task))
                             (eq process (tuned-jobs--task-process other))
                             (eq (tuned-jobs--task-kind other) 'speculative)))
                      tuned-jobs--tasks))
    (process-put process 'tuned-jobs-task task)
    (tuned-jobs--ensure-log task process)
    (tuned-async-on-output
     process
     (lambda (_process _chunk)
       (when (eq process (tuned-jobs--task-process task))
         (setf (tuned-jobs--task-last-output task) (float-time)
               (tuned-jobs--task-stalled task) nil))))
    (tuned-async-finally process
                         (lambda (p)
                           (when (eq p (tuned-jobs--task-process task))
                             (tuned-jobs--settle task p))))
    (tuned-jobs--update-indicator)
    (tuned-jobs--refresh-list))
  task)

(defun tuned-jobs--settle (task process)
  "Finish TASK according to how PROCESS ended."
  (let ((code (tuned-async-exit-code process)))
    (tuned-jobs-finish
     task
     (pcase (tuned-async-status process)
       ('cancelled 'cancelled)
       ('timeout 'timeout)
       ('done (if (zerop (or code 1)) 'done 'failed))
       (_ 'failed))
     (tuned-async-output process)
     code)))

;;;###autoload
(defun tuned-jobs-finish (task result &optional output code)
  "Finish TASK with RESULT, OUTPUT and exit CODE.
RESULT is `done', `failed', `cancelled' or `timeout'.  Finishing twice
is harmless: the first result wins."
  (unless (tuned-jobs--finished-p task)
    (setf (tuned-jobs--task-status task) result
          (tuned-jobs--task-result task) result
          (tuned-jobs--task-ended task) (float-time)
          (tuned-jobs--task-output task) output
          (tuned-jobs--task-code task) code
          (tuned-jobs--task-process task) nil
          (tuned-jobs--task-stalled task) nil)
    (tuned-jobs--store-output task output)
    (tuned-jobs--notify task)
    (tuned-jobs--trim)
    (tuned-jobs--update-indicator)
    (tuned-jobs--refresh-list))
  task)

(defun tuned-jobs--first-line (text)
  "Return the first non-empty line of TEXT, trimmed."
  (when text
    (seq-find (lambda (line) (not (string-empty-p (string-trim line))))
              (split-string text "\n"))))

(defun tuned-jobs--notify (task)
  "Report TASK when its policy asks for a report."
  (let* ((policy (tuned-jobs-policy-for (tuned-jobs--task-kind task)))
         (notify (plist-get policy :notify))
         (result (tuned-jobs--task-result task)))
    (when (memq result '(failed timeout))
      (setf (tuned-jobs--task-seen task) nil)
      (when (and (not (eq (tuned-jobs--task-kind task) 'view))
                 (memq notify '(failure result)))
        (let ((line (tuned-jobs--first-line (tuned-jobs--task-output task))))
          (message "%s failed%s"
                   (tuned-jobs--task-label task)
                   (if line (concat ": " line) "")))))))

;;; ============================================================
;;; Logs
;;; ============================================================

(define-derived-mode tuned-jobs-log-mode special-mode "Tuned-Jobs-Log"
  "Major mode for the output of one task shown by `tuned-jobs'."
  (setq-local truncate-lines t))

(defun tuned-jobs--log-name (task)
  "Return a fresh buffer name for TASK's log."
  (generate-new-buffer-name
   (format "*tuned-jobs: %s*" (tuned-jobs--task-label task))))

(defun tuned-jobs--new-log-buffer (task)
  "Create an empty log buffer for TASK."
  (let ((buffer (get-buffer-create (tuned-jobs--log-name task))))
    (with-current-buffer buffer
      (tuned-jobs-log-mode))
    buffer))

(defun tuned-jobs--ensure-log (task process)
  "Give TASK a log buffer for PROCESS, keeping the process's output.
The hidden output buffer of `tuned-async' is renamed and kept instead of
being deleted when the process ends."
  (unless (or (tuned-jobs--task-log task)
              (eq (tuned-jobs--task-kind task) 'speculative))
    (let ((buffer (tuned-async-buffer process)))
      (if (buffer-live-p buffer)
          (progn
            (with-current-buffer buffer
              (rename-buffer (tuned-jobs--log-name task) t))
            (process-put process 'tuned-async-keep-buffer t)
            (setf (tuned-jobs--task-log task) buffer))
        (setf (tuned-jobs--task-log task) (tuned-jobs--new-log-buffer task))))))

(defun tuned-jobs--store-output (task output)
  "Put OUTPUT into TASK's log when the log does not already hold it."
  (when (and output
             (not (string-empty-p output))
             (not (eq (tuned-jobs--task-kind task) 'speculative)))
    (let* ((buffer (or (tuned-jobs--task-log task)
                       (setf (tuned-jobs--task-log task)
                             (tuned-jobs--new-log-buffer task)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (zerop (buffer-size))
            (let ((inhibit-read-only t))
              (insert output)
              (goto-char (point-min)))))))))

;;; ============================================================
;;; Cancel and acknowledge
;;; ============================================================

;;;###autoload
(defun tuned-jobs-cancel (task)
  "Cancel TASK, by its `:cancel' function or by interrupting its process.
Return non-nil when something was stopped.  A queued task that had no
process is marked cancelled here."
  (interactive (list (tuned-jobs--task-at-point)))
  (let ((task (if (tuned-jobs--task-p task) task
                (and task (tuned-jobs--task-by-id task)))))
    (unless (tuned-jobs--task-p task)
      (user-error "No task to cancel"))
    (unless (tuned-jobs--running-p task)
      (user-error "That task has already ended"))
    (let ((acted
           (cond
            ((functionp (tuned-jobs--task-cancel task))
             (funcall (tuned-jobs--task-cancel task)))
            ((processp (tuned-jobs--task-process task))
             (tuned-async-interrupt (tuned-jobs--task-process task))
             t)
            (t nil))))
      (unless acted
        (tuned-jobs-finish task 'cancelled))
      acted)))

;;;###autoload
(defun tuned-jobs-acknowledge ()
  "Mark every finished failure as seen, so the mode line stops showing it."
  (interactive)
  (dolist (task tuned-jobs--tasks)
    (when (memq (tuned-jobs--task-result task) '(failed timeout))
      (setf (tuned-jobs--task-seen task) t)))
  (tuned-jobs--update-indicator)
  (tuned-jobs--refresh-list))

;;; ============================================================
;;; Looking at the registry
;;; ============================================================

(defun tuned-jobs-running ()
  "Return the queued and running tasks, newest first."
  (seq-filter #'tuned-jobs--running-p tuned-jobs--tasks))

(defun tuned-jobs-history ()
  "Return the finished tasks, newest first."
  (seq-filter #'tuned-jobs--finished-p tuned-jobs--tasks))

(defun tuned-jobs-all ()
  "Return every registered task, newest first."
  tuned-jobs--tasks)

(defun tuned-jobs--unseen-failures ()
  "Return the number of failed tasks that have not been seen."
  (seq-count (lambda (task)
               (and (memq (tuned-jobs--task-result task) '(failed timeout))
                    (not (tuned-jobs--task-seen task))))
             tuned-jobs--tasks))

(defun tuned-jobs--stalled-count ()
  "Return the number of running tasks marked stalled."
  (seq-count (lambda (task)
               (and (eq (tuned-jobs--task-status task) 'running)
                    (tuned-jobs--task-stalled task)))
             tuned-jobs--tasks))

(defun tuned-jobs--age-string (task)
  "Return a short age or duration for TASK."
  (let ((seconds (max 0 (- (or (tuned-jobs--task-ended task) (float-time))
                           (tuned-jobs--task-started task)))))
    (cond ((< seconds 60) (format "%ds" (round seconds)))
          ((< seconds 3600) (format "%dm" (round (/ seconds 60))))
          (t (format "%.1fh" (/ seconds 3600.0))))))

(defun tuned-jobs--state-string (task)
  "Return the state column for TASK."
  (let ((state (symbol-name (or (tuned-jobs--task-status task) 'queued))))
    (if (and (eq (tuned-jobs--task-status task) 'running)
             (tuned-jobs--task-stalled task))
        (concat state " (stalled)")
      state)))

(defconst tuned-jobs--indicator-keymap
  (let ((map (make-sparse-keymap)))
    (keymap-set map "<mouse-1>" #'tuned-jobs)
    (keymap-set map "<down-mouse-1>" #'ignore)
    map)
  "Keymap of the mode-line task indicator.")

(defun tuned-jobs-indicator ()
  "Return the mode-line indicator string for running and failed tasks."
  (if (not tuned-jobs-indicator)
      ""
    (let ((running (length (tuned-jobs-running)))
          (failed (tuned-jobs--unseen-failures))
          (stalled (tuned-jobs--stalled-count)))
      (cond
       ((and (zerop running) (zerop failed)) "")
       (t
        (concat
         " "
         (propertize
          (concat (and (> running 0) (format "⟳%d" running))
                  (and (> running 0) (> failed 0) " ")
                  (and (> failed 0) (format "!%d" failed)))
          'face (if (> failed 0) 'error 'mode-line-emphasis)
          'help-echo (format "%d running, %d unseen failure%s%s"
                             running failed
                             (if (= failed 1) "" "s")
                             (if (> stalled 0)
                                 (format ", %d stalled" stalled)
                               ""))
          'mouse-face 'mode-line-highlight
          'local-map tuned-jobs--indicator-keymap
          'keymap tuned-jobs--indicator-keymap)
         " "))))))

(defun tuned-jobs--update-indicator ()
  "Redraw the mode line indicator."
  (force-mode-line-update t))

(defun tuned-jobs--register-unknown (process)
  "Register PROCESS as a speculative task and return it.
A feature that registers the same process afterwards replaces this
record with its own kind and label."
  (condition-case err
      (when (and (processp process)
                 (not (process-get process 'tuned-jobs-task)))
        (let ((task (tuned-jobs-register
                     :kind 'speculative
                     :label (mapconcat #'identity (process-command process) " ")
                     :process process
                     :cancel (lambda () (tuned-async-interrupt process)))))
          (process-put process 'tuned-jobs-task task)))
    (error
     ;; The registry must never stop a process from starting.
     (message "tuned-jobs: could not register %s: %s"
              (process-name process) (error-message-string err))))
  process)

(defun tuned-jobs--install ()
  "Install the indicator, the stall timer and the process advice once."
  (when tuned-jobs-indicator
    (let ((current (if (listp global-mode-string)
                       global-mode-string
                     (list global-mode-string))))
      (unless (member '(:eval (tuned-jobs-indicator)) current)
        (setq global-mode-string
              (append current '((:eval (tuned-jobs-indicator))))))))
  (unless (advice-member-p #'tuned-jobs--register-unknown
                           'tuned-async-start)
    (advice-add 'tuned-async-start :filter-return
                #'tuned-jobs--register-unknown))
  (unless (timerp tuned-jobs--stall-timer)
    (setq tuned-jobs--stall-timer
          (run-with-timer 5 5 #'tuned-jobs--check-stalls))))

(defun tuned-jobs--check-stalls ()
  "Mark running tasks that have not written output for their stall limit."
  (let ((now (float-time))
        changed)
    (dolist (task tuned-jobs--tasks)
      (when (eq (tuned-jobs--task-status task) 'running)
        (let* ((policy (tuned-jobs-policy-for (tuned-jobs--task-kind task)))
               (limit (or (plist-get policy :stall) tuned-jobs-stall-time))
               (last (or (tuned-jobs--task-last-output task)
                         (tuned-jobs--task-started task))))
          (when (and limit (> (- now last) limit)
                     (not (tuned-jobs--task-stalled task)))
            (setf (tuned-jobs--task-stalled task) t)
            (setq changed t)))))
    (when changed
      (tuned-jobs--update-indicator)
      (tuned-jobs--refresh-list))))

(defun tuned-jobs--trim ()
  "Drop finished tasks beyond `tuned-jobs-history-size'."
  (let* ((finished (seq-filter #'tuned-jobs--finished-p tuned-jobs--tasks))
         (excess (nthcdr (max 0 tuned-jobs-history-size) finished)))
    (dolist (task excess)
      (setq tuned-jobs--tasks (delq task tuned-jobs--tasks))
      (let ((log (tuned-jobs--task-log task)))
        (when (and (buffer-live-p log)
                   (not (get-buffer-window log t)))
          (kill-buffer log))))))

;;; ============================================================
;;; The list buffer
;;; ============================================================

(defvar-keymap tuned-jobs-mode-map
  :doc "Keymap for `tuned-jobs-mode'."
  :parent special-mode-map
  "k" #'tuned-jobs-cancel-at-point
  "RET" #'tuned-jobs-show-log
  "<return>" #'tuned-jobs-show-log
  "g" #'tuned-jobs-refresh
  "q" #'quit-window)

(define-derived-mode tuned-jobs-mode special-mode "Tuned-Jobs"
  "Major mode for the list of asynchronous tasks."
  (setq-local truncate-lines t))

(defun tuned-jobs--task-at-point ()
  "Return the task on the current line, or nil."
  (when-let* ((id (get-text-property (line-beginning-position)
                                     'tuned-jobs-task)))
    (tuned-jobs--task-by-id id)))

(defun tuned-jobs--insert-task (task)
  "Insert one line for TASK into the current list buffer."
  (let* ((result (tuned-jobs--task-result task))
         (face (pcase result
                 ((or 'failed 'timeout) 'error)
                 ('cancelled 'warning)
                 (_ nil)))
         (line (format "%-11s %-38s %-18s %6s  %s\n"
                       (symbol-name (tuned-jobs--task-kind task))
                       (tuned-jobs--task-label task)
                       (let ((resource (tuned-jobs--task-resource task)))
                         (if resource (format "%s" resource) "-"))
                       (tuned-jobs--age-string task)
                       (tuned-jobs--state-string task))))
    (insert (propertize line
                        'tuned-jobs-task (tuned-jobs--task-id task)
                        'face face))))

(defun tuned-jobs--render ()
  "Fill the current buffer with the task table."
  (let ((inhibit-read-only t)
        (tasks tuned-jobs--tasks))
    (erase-buffer)
    (insert (propertize
             (format "%-11s %-38s %-18s %6s  %s\n"
                     "KIND" "LABEL" "RESOURCE" "AGE" "STATE")
             'face 'bold))
    (insert (make-string 88 ?-) "\n")
    (if (null tasks)
        (insert (propertize "No tasks yet\n" 'face 'font-lock-comment-face))
      (dolist (task tasks)
        (tuned-jobs--insert-task task)))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun tuned-jobs-refresh ()
  "Redraw the task list."
  (interactive)
  (when (derived-mode-p 'tuned-jobs-mode)
    (let ((line (line-number-at-pos)))
      (tuned-jobs--render)
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun tuned-jobs--refresh-list ()
  "Redraw the task list when it is on screen."
  (when-let* ((buffer (get-buffer "*Tuned Jobs*")))
    (when (and (buffer-live-p buffer)
               (get-buffer-window buffer t))
      (with-current-buffer buffer
        (when (derived-mode-p 'tuned-jobs-mode)
          (tuned-jobs-refresh))))))

;;;###autoload
(defun tuned-jobs ()
  "Show running, queued and recent asynchronous tasks.
A failure stays marked in the mode line until this list has shown it."
  (interactive)
  (let ((buffer (get-buffer-create "*Tuned Jobs*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'tuned-jobs-mode)
        (tuned-jobs-mode))
      (tuned-jobs--render))
    (tuned-windows-display-buffer buffer t '(jobs))
    (tuned-jobs-acknowledge)
    buffer))

(defun tuned-jobs-cancel-at-point ()
  "Cancel the task on the current line."
  (interactive)
  (let ((task (tuned-jobs--task-at-point)))
    (unless task
      (user-error "No task on this line"))
    (tuned-jobs-cancel task)
    (tuned-jobs-refresh)))

(defun tuned-jobs-show-log ()
  "Show the log of the task on the current line."
  (interactive)
  (let* ((task (tuned-jobs--task-at-point))
         (log (and task (tuned-jobs--task-log task))))
    (unless task
      (user-error "No task on this line"))
    (unless (buffer-live-p log)
      (user-error "No log for this task"))
    (tuned-windows-display-buffer log t '(jobs))))

;;; ============================================================
;;; Child Emacs pool
;;; ============================================================

(defvar tuned-jobs--children 0
  "Number of child Emacs processes currently running through the pool.")

(defvar tuned-jobs--child-queue nil
  "Thunks waiting for a child Emacs slot, oldest first.")

(defun tuned-jobs-child-slots ()
  "Return how many child Emacs processes may run at once."
  (or tuned-jobs-children 1))

(defun tuned-jobs--child-pump ()
  "Start queued child thunks while a slot is free."
  (while (and tuned-jobs--child-queue
              (< tuned-jobs--children (tuned-jobs-child-slots)))
    (let ((thunk (pop tuned-jobs--child-queue)))
      (cl-incf tuned-jobs--children)
      (condition-case err
          (funcall thunk)
        (error
         (cl-decf tuned-jobs--children)
         (message "tuned-jobs: child task failed to start: %s"
                  (error-message-string err))
         (tuned-jobs--child-pump))))))

(defun tuned-jobs-child-release ()
  "Release one child Emacs slot and start the next waiting task."
  (when (> tuned-jobs--children 0)
    (cl-decf tuned-jobs--children))
  (tuned-jobs--child-pump))

(defun tuned-jobs-run-child (thunk)
  "Run THUNK when a child Emacs slot is free.
THUNK must call `tuned-jobs-child-release' when its process ends."
  (push thunk tuned-jobs--child-queue)
  (setq tuned-jobs--child-queue (nreverse tuned-jobs--child-queue))
  (tuned-jobs--child-pump))

(provide 'tuned-jobs)
;;; tuned-jobs.el ends here
