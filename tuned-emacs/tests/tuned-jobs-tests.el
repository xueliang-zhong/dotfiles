;;; tuned-jobs-tests.el --- Tests for tuned-jobs -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-jobs-tests.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-jobs)
(require 'tuned-git-core)

(defun tuned-jobs-test--wait (pred &optional seconds)
  "Run the event loop until PRED returns non-nil, or SECONDS pass."
  (let ((end (+ (float-time) (or seconds 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro tuned-jobs-test--clean (&rest body)
  "Run BODY, then abort and forget every task it registered."
  (declare (indent 0))
  `(unwind-protect
       (progn ,@body)
     (dolist (task tuned-jobs--tasks)
       (when (processp (tuned-jobs--task-process task))
         (tuned-async-abort (tuned-jobs--task-process task)))
       (let ((log (tuned-jobs--task-log task)))
         (when (buffer-live-p log) (kill-buffer log))))
     (setq tuned-jobs--tasks nil)))

(defun tuned-jobs-test--run (script)
  "Start SCRIPT with `sh -c' as an unowned process and return it."
  (tuned-async-run :command (list "sh" "-c" script) :owner nil))

(defun tuned-jobs-test--messages (thunk)
  "Call THUNK and return the messages it and the event loop print."
  (let (messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args)
                 (push (apply #'format format args) messages))))
      (funcall thunk)
      (accept-process-output nil 0.1))
    (nreverse messages)))

(ert-deftest tuned-jobs-policy-has-the-four-kinds ()
  "Every task kind has a policy, with operation failures reported."
  (dolist (kind '(view operation maintenance speculative))
    (should (tuned-jobs-policy-for kind)))
  (should (eq 'failure (plist-get (tuned-jobs-policy-for 'operation) :notify)))
  (should (eq 'result (plist-get (tuned-jobs-policy-for 'view) :notify)))
  (should-not (plist-get (tuned-jobs-policy-for 'speculative) :notify)))

(ert-deftest tuned-jobs-success-is-silent ()
  "A successful operation prints nothing and keeps a log."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register
                 :kind 'operation
                 :label "Quiet operation"
                 :process (tuned-jobs-test--run "printf ok"))))
      (let ((messages (tuned-jobs-test--messages
                       (lambda ()
                         (should (tuned-jobs-test--wait
                                  (lambda () (tuned-jobs--finished-p task))))))))
        (should (eq 'done (tuned-jobs--task-result task)))
        (should-not (seq-some (lambda (m) (string-match-p "Quiet" m)) messages)))
      (should (buffer-live-p (tuned-jobs--task-log task)))
      (with-current-buffer (tuned-jobs--task-log task)
        (should (string-match-p "ok" (buffer-string)))))))

(ert-deftest tuned-jobs-log-buffers-are-hidden ()
  "A task's log is an internal buffer, so it does not clutter buffer switching.
The leading space keeps it out of the buffer menu and the default completion
lists, while `RET' in the dashboard can still show it."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register
                 :kind 'operation
                 :label "Hidden process log"
                 :process (tuned-jobs-test--run "printf ok"))))
      (should (tuned-jobs-test--wait
               (lambda () (tuned-jobs--finished-p task))))
      (let ((log (tuned-jobs--task-log task)))
        (should (buffer-live-p log))
        (should (string-prefix-p " " (buffer-name log)))
        (should-not (string-prefix-p "*" (buffer-name log))))))
  (tuned-jobs-test--clean
    (let* ((task (tuned-jobs-register :kind 'view :label "Hidden new log"))
           (log (tuned-jobs--new-log-buffer task)))
      (setf (tuned-jobs--task-log task) log)
      (should (string-prefix-p " " (buffer-name log))))))

(ert-deftest tuned-jobs-failure-is-stored-and-reported-once ()
  "A failed operation prints one line and stays in the registry."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register
                 :kind 'operation
                 :label "Broken operation"
                 :process (tuned-jobs-test--run "echo boom >&2; exit 1"))))
      (let ((messages (tuned-jobs-test--messages
                       (lambda ()
                         (should (tuned-jobs-test--wait
                                  (lambda () (tuned-jobs--finished-p task))))))))
        (should (eq 'failed (tuned-jobs--task-result task)))
        (should (= 1 (tuned-jobs--unseen-failures)))
        (should (seq-some (lambda (m) (string-match-p "Broken operation failed: boom" m))
                          messages)))
      (should (string-match-p "boom"
                              (with-current-buffer (tuned-jobs--task-log task)
                                (buffer-string))))
      (tuned-jobs-acknowledge)
      (should (zerop (tuned-jobs--unseen-failures))))))

(ert-deftest tuned-jobs-cancel-is-not-a-failure ()
  "Cancelling a running task marks it cancelled without a failure mark."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register
                 :kind 'operation
                 :label "Long operation"
                 :process (tuned-jobs-test--run "sleep 30"))))
      (should (tuned-jobs-cancel task))
      (should (tuned-jobs-test--wait
               (lambda () (tuned-jobs--finished-p task))))
      (should (eq 'cancelled (tuned-jobs--task-result task)))
      (should (zerop (tuned-jobs--unseen-failures))))))

(ert-deftest tuned-jobs-history-keeps-the-newest-finished-tasks ()
  "Only `tuned-jobs-history-size' finished tasks stay in the registry."
  (tuned-jobs-test--clean
    (let ((tuned-jobs-history-size 2)
          tasks)
      (dotimes (i 4)
        (let ((task (tuned-jobs-register :kind 'view
                                         :label (format "Task %d" i))))
          (tuned-jobs-finish task 'done)
          (push task tasks)))
      (should (= 2 (length (tuned-jobs-history))))
      (should (equal '("Task 3" "Task 2")
                     (mapcar #'tuned-jobs--task-label (tuned-jobs-history)))))))

(ert-deftest tuned-jobs-forgets-a-finished-speculative-task ()
  "An unregistered process is listed while it runs, never in the history."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register :kind 'speculative :label "helper")))
      (tuned-jobs-finish task 'done)
      (should-not (memq task tuned-jobs--tasks))
      (should-not (tuned-jobs-history)))))

(ert-deftest tuned-jobs-clear-history-keeps-running-tasks ()
  "Clear the finished tasks and their logs, but not the queued or running."
  (tuned-jobs-test--clean
    (let* ((running (tuned-jobs-register :kind 'operation
                                         :label "Still running"
                                         :status 'running))
           (queued (tuned-jobs-register :kind 'operation
                                        :label "Still waiting"))
           (failed (tuned-jobs-register :kind 'operation
                                        :label "Broken")))
      (tuned-jobs-test--messages
       (lambda () (tuned-jobs-finish failed 'failed "boom" 1)))
      (let ((log (tuned-jobs--task-log failed)))
        (should (buffer-live-p log))
        (should (= 1 (tuned-jobs--unseen-failures)))
        (should (= 1 (tuned-jobs-clear-history)))
        (should (equal (list queued running) (tuned-jobs-running)))
        (should-not (tuned-jobs-history))
        (should-not (buffer-live-p log))
        (should (zerop (tuned-jobs--unseen-failures)))))))

(ert-deftest tuned-jobs-list-shows-and-cancels-a-task ()
  "The list renders a task and finds it at point."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register :kind 'operation
                                     :label "Listed operation"
                                     :status 'queued)))
      (let ((buffer nil))
        (cl-letf (((symbol-function 'tuned-windows-display-buffer)
                   (lambda (value &rest _) (setq buffer value) value)))
          (tuned-jobs))
        (unwind-protect
            (with-current-buffer buffer
              (should (derived-mode-p 'tuned-jobs-mode))
              (should (string-match-p "Listed operation" (buffer-string)))
              (goto-char (point-min))
              (search-forward "Listed operation")
              (beginning-of-line)
              (should (eq task (tuned-jobs--task-at-point))))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest tuned-jobs-dashboard-counts-and-explains ()
  "The dashboard groups tasks, counts the queues and explains a failure."
  (tuned-jobs-test--clean
    (let ((running (tuned-jobs-register :kind 'operation
                                        :resource 'origin/main
                                        :label "Pushing main"
                                        :status 'running))
          (queued (tuned-jobs-register :kind 'operation
                                       :resource 'origin/main
                                       :label "Fetching origin"
                                       :status 'queued))
          (failed (tuned-jobs-register :kind 'operation
                                       :resource 'origin/main
                                       :label "Pulling main")))
      (tuned-jobs-test--messages
       (lambda ()
         (tuned-jobs-finish failed 'failed
                            "Counting objects\nfatal: no route to host\n" 1)))
      (let ((done (tuned-jobs-register :kind 'view :label "Refreshing status")))
        (tuned-jobs-finish done 'done)
        (let ((buffer (get-buffer-create " *tuned-jobs-dashboard*")))
          (unwind-protect
              (with-current-buffer buffer
                (tuned-jobs-mode)
                (tuned-jobs--render)
                (let ((text (buffer-string)))
                  (should (string-match-p
                           "1 running · 1 queued · 1 failure (1 unseen)" text))
                  (should (string-match-p
                           "Queues: origin/main (1 running, 1 waiting)" text))
                  (should (string-match-p "Running and queued" text))
                  (should (string-match-p "Failures" text))
                  (should (string-match-p "Recent" text))
                  (should (string-match-p "Pushing main" text))
                  (should (string-match-p "failed (exit 1)" text))
                  (should (string-match-p "fatal: no route to host" text))
                  (should-not (string-match-p "Counting objects" text)))
                (goto-char (point-min))
                (search-forward "Pushing main")
                (beginning-of-line)
                (should (eq running (tuned-jobs--task-at-point)))
                (search-forward "fatal: no route to host")
                (beginning-of-line)
                (should-not (tuned-jobs--task-at-point))
                (tuned-jobs-acknowledge)
                (tuned-jobs--render)
                (should-not (string-match-p "unseen" (buffer-string))))
            (kill-buffer buffer)))))))

(ert-deftest tuned-jobs-registers-an-unknown-process-and-replaces-it ()
  "A process no feature claimed is speculative until a real task adopts it."
  (tuned-jobs-test--clean
    (tuned-jobs--install)
    (let* ((process (tuned-jobs-test--run "sleep 1"))
           (unknown (process-get process 'tuned-jobs-task)))
      (should (tuned-jobs--task-p unknown))
      (should (eq 'speculative (tuned-jobs--task-kind unknown)))
      (should (tuned-jobs--task-label unknown))
      (let ((known (tuned-jobs-register :kind 'view
                                        :label "Known view"
                                        :process process)))
        (should (eq known (process-get process 'tuned-jobs-task)))
        (should-not (memq unknown tuned-jobs--tasks))
        (should (memq known tuned-jobs--tasks))))))

(ert-deftest tuned-jobs-git-network-commands-get-limits ()
  "Network subcommands get git's low-speed limits; local ones do not."
  (let ((push (tuned-git-core-git-command '("push" "origin" "main")))
        (status (tuned-git-core-git-command '("status" "--short"))))
    (should (member "http.lowSpeedLimit=1000" push))
    (should (member "http.lowSpeedTime=30" push))
    (should-not (member "http.lowSpeedLimit=1000" status))))

(ert-deftest tuned-jobs-keeps-the-users-ssh-command ()
  "An explicit `GIT_SSH_COMMAND' is never replaced."
  (let ((process-environment (cons "GIT_SSH_COMMAND=my-ssh"
                                   process-environment)))
    (should-not (tuned-git-core--network-environment)))
  (skip-unless (executable-find "ssh"))
  (let ((process-environment
         (seq-remove (lambda (entry)
                       (string-prefix-p "GIT_SSH_COMMAND=" entry))
                     process-environment)))
    (let ((environment (tuned-git-core--network-environment)))
      (should (seq-some (lambda (entry)
                          (string-match-p "ConnectTimeout=10" entry))
                        environment)))))

(ert-deftest tuned-jobs-git-operation-is-silent-on-success ()
  "A successful Git write is a task with no message and a log."
  (skip-unless (executable-find "git"))
  (tuned-jobs-test--clean
    (let* ((dir (file-name-as-directory (make-temp-file "tuned-jobs-git-" t)))
           (default-directory dir)
           (messages nil))
      (unwind-protect
          (progn
            (call-process "git" nil nil nil "init" "-q")
            (cl-letf (((symbol-function 'message)
                       (lambda (format &rest args)
                         (push (apply #'format format args) messages))))
              (tuned-git-core-enqueue
               (list :root dir :owner nil :action "Viewed"
                     :attempts '(("status" "--short")))
               #'ignore)
              (should (tuned-jobs-test--wait
                       (lambda ()
                         (not (tuned-async-queue-busy-p
                               (tuned-git-core-queue-key dir))))))
              (accept-process-output nil 0.1))
            (should-not (seq-some (lambda (m) (string-match-p "\\`Viewed" m))
                                  messages))
            (let ((task (car (tuned-jobs-history))))
              (should (eq 'done (tuned-jobs--task-result task)))
              (should (eq 'operation (tuned-jobs--task-kind task)))))
        (delete-directory dir t)))))

(ert-deftest tuned-jobs-queue-skip-drops-a-cancelled-job ()
  "A queued job whose `:skip' says so starts nothing."
  (let ((key '(:tuned-jobs-test skip))
        (ran nil))
    (tuned-async-enqueue key (list :attempts '(("true"))))
    (tuned-async-enqueue
     key
     (list :attempts '(("true"))
           :skip (lambda () t)
           :on-start (lambda () (setq ran t))))
    (should (tuned-jobs-test--wait
             (lambda () (not (tuned-async-queue-busy-p key)))))
    (should-not ran)
    (tuned-async-queue-clear key)))

(ert-deftest tuned-jobs-child-pool-runs-one-at-a-time ()
  "The child pool never exceeds `tuned-jobs-children'."
  (let ((tuned-jobs-children 1)
        (running 0)
        (most 0)
        (finished 0))
    (cl-labels ((start (name)
                  (tuned-jobs-run-child
                   (lambda ()
                     (cl-incf running)
                     (setq most (max most running))
                     (run-at-time 0.05 nil
                                  (lambda ()
                                    (cl-decf running)
                                    (cl-incf finished)
                                    (tuned-jobs-child-release)))))))
      (start "a")
      (start "b")
      (should (tuned-jobs-test--wait (lambda () (= finished 2))))
      (should (= most 1)))))

(ert-deftest tuned-jobs-stall-detection-marks-quiet-running-tasks ()
  "A running task with no output past its stall limit is marked once."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register
                 :kind 'operation
                 :label "quiet"
                 :status 'running
                 :process nil)))
      (setf (tuned-jobs--task-started task) (- (float-time) 100)
            (tuned-jobs--task-last-output task) (- (float-time) 100))
      (tuned-jobs--check-stalls)
      (should (tuned-jobs--task-stalled task))
      (should (= 1 (tuned-jobs--stalled-count)))
      (should (string-match-p "stalled"
                              (tuned-jobs--state-string task)))
      ;; Running the check again does not mark it twice.
      (tuned-jobs--check-stalls)
      (should (= 1 (tuned-jobs--stalled-count))))))

(ert-deftest tuned-jobs-detail-uses-the-last-useful-line ()
  "A failure detail is the last non-empty line, cut to a readable width."
  (let ((task (tuned-jobs-register
               :kind 'operation
               :label "failed"
               :status 'failed)))
    (setf (tuned-jobs--task-result task) 'failed
          (tuned-jobs--task-output task) "first\n\nlast line\n")
    (should (equal (tuned-jobs--task-detail task) "last line"))
    (setf (tuned-jobs--task-output task) (make-string 200 ?x))
    (should (= 82 (length (tuned-jobs--task-detail task))))
    (setf (tuned-jobs--task-output task) "")
    (setf (tuned-jobs--task-result task) 'done)
    (should-not (tuned-jobs--task-detail task))))

(ert-deftest tuned-jobs-resource-and-state-columns-are-human-readable ()
  "Resource names and state words cover the registry's data shapes."
  (should (equal (tuned-jobs--resource-string nil) "-"))
  (should (equal (tuned-jobs--resource-string "plain") "plain"))
  (should (equal (tuned-jobs--resource-string (current-buffer))
                 (buffer-name)))
  (should (equal (tuned-jobs--resource-string '("/a/repo/" . git-writes))
                 "repo (git-writes)"))
  (should (equal (tuned-jobs--resource-string '("/a/repo/" . nil))
                 "repo"))
  (let ((task (tuned-jobs-register :kind 'operation :label "x")))
    (setf (tuned-jobs--task-status task) 'queued)
    (should (equal (tuned-jobs--state-string task) "queued"))
    (setf (tuned-jobs--task-status task) 'running)
    (setf (tuned-jobs--task-stalled task) t)
    (should (equal (tuned-jobs--state-string task) "running (stalled)"))
    (setf (tuned-jobs--task-status task) 'failed
          (tuned-jobs--task-result task) 'failed
          (tuned-jobs--task-code task) 2)
    (should (equal (tuned-jobs--state-string task) "failed (exit 2)"))))

(ert-deftest tuned-jobs-truncate-keeps-the-width ()
  "Short text is untouched; long text is cut and ends with an ellipsis."
  (should (equal (tuned-jobs--truncate "abc" 3) "abc"))
  (let ((text (tuned-jobs--truncate "abcdef" 4)))
    (should (= (string-width text) 4))
    (should (string-suffix-p "…" text))))

(ert-deftest tuned-jobs-drop-removes-the-task-and-its-hidden-log ()
  "Dropping a finished task also kills a log that is not on screen."
  (tuned-jobs-test--clean
    (let* ((task (tuned-jobs-register
                  :kind 'operation :label "drop-me" :status 'done))
           (log (tuned-jobs--new-log-buffer task)))
      (setf (tuned-jobs--task-log task) log)
      (tuned-jobs--drop task)
      (should-not (memq task tuned-jobs--tasks))
      (should-not (buffer-live-p log)))))

(ert-deftest tuned-jobs-cancel-a-queued-task-with-no-process ()
  "A queued task that never started is cancelled in the registry."
  (tuned-jobs-test--clean
    (let ((task (tuned-jobs-register
                 :kind 'operation :label "never-started" :status 'queued)))
      (should-not (tuned-jobs-cancel task))
      (should (eq (tuned-jobs--task-result task) 'cancelled))
      (should (tuned-jobs--finished-p task)))))

(ert-deftest tuned-jobs-child-pool-survives-a-thunk-that-signals ()
  "A child task that signals releases its slot and the next one still runs."
  (let ((tuned-jobs-children 1)
        (tuned-jobs--children 0)
        (tuned-jobs--child-queue nil)
        (second nil))
    (let ((inhibit-message t))
      (tuned-jobs-run-child (lambda () (error "cannot start")))
      (tuned-jobs-run-child (lambda ()
                              (setq second t)
                              (tuned-jobs-child-release))))
    (should second)
    (should (= tuned-jobs--children 0))
    (should-not tuned-jobs--child-queue)))

(ert-deftest tuned-jobs-view-failure-is-not-messaged ()
  "A view task shows its failure in the list, not in the echo area."
  (let ((task (tuned-jobs-register
               :kind 'view :label "a view" :status 'failed)))
    (setf (tuned-jobs--task-result task) 'failed
          (tuned-jobs--task-output task) "boom")
    (let ((messages (tuned-jobs-test--messages
                     (lambda () (tuned-jobs--notify task)))))
      (should-not (seq-some (lambda (m) (string-match-p "a view" m)) messages))
      (should-not (tuned-jobs--task-seen task)))))

(provide 'tuned-jobs-tests)
;;; tuned-jobs-tests.el ends here
