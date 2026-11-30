;;; system-chaos-tests.el --- destructive actions in a daemon -*- lexical-binding: t; -*-

;; P4 of doc/integration-test-plan.md: M2.  Each action has one
;; deterministic test; the monkey adds the same actions with a low weight.

;;; Code:

(require 'ert)
(require 'seq)
(require 'tuned-system-kit)
(require 'tuned-git-test-kit)
(require 'tuned-git-core)
(require 'tuned-async)
(require 'tuned-async-evaluate)
(require 'tuned-jobs)

(defun tuned-chaos--wait-idle (handle &optional seconds)
  "Wait in HANDLE until no task or async process is running."
  (tuned-system-wait-until
   handle
   '(and (null (tuned-jobs-running))
         (null (seq-filter (lambda (process)
                             (eq (ignore-errors
                                   (tuned-async-status process))
                                 'running))
                           (process-list))))
   (or seconds 20)))

(defun tuned-chaos--start-sleeper (handle seconds)
  "Start a sleep of SECONDS in HANDLE and return its pid."
  (tuned-system-eval
   handle
   `(let ((process (tuned-async-start '("sleep" ,(number-to-string seconds)))))
      (process-put process 'tuned-chaos-test t)
      (process-id process))))

(ert-deftest tuned-chaos-kill-a-child ()
  "SIGKILL on a running child ends its task and the queue continues."
  :tags '(:system)
  (let ((repo (tuned-git-test-repo)))
    (unwind-protect
        (tuned-system-with-emacs (handle)
          (let ((pid (tuned-chaos--start-sleeper handle 30)))
            (should (integerp pid))
            (tuned-system-eval handle `(progn
                                        (tuned-jobs-register
                                         :kind 'operation :label "chaos child"
                                         :process (seq-find
                                                   (lambda (process)
                                                     (eql (process-id process) ,pid))
                                                   (process-list)))
                                        nil))
            (signal-process pid 'SIGKILL)
            (should (tuned-system-wait-until
                     handle
                     `(not (process-live-p (seq-find
                                            (lambda (process)
                                              (eql (process-id process) ,pid))
                                            (process-list))))
                     10))
            (tuned-chaos--wait-idle handle)
            (tuned-system-eval
             handle
             `(tuned-git-core-enqueue
               (list :root ,repo :action "stage"
                     :attempts '(("add" "file-0.txt")))))
            (should (tuned-system-wait-until
                     handle `(not (tuned-async-queue-busy-p
                                   (tuned-git-core-queue-key ,repo)))
                     20))))
      (delete-directory repo t))))

(ert-deftest tuned-chaos-kill-a-worker ()
  "Killing a worker delivers one error for each outstanding request."
  :tags '(:system)
  (tuned-system-with-emacs (handle)
    (let ((pid (tuned-system-eval
                handle
                '(progn
                   (require 'tuned-async-evaluate)
                   (setq tuned-chaos--worker-results nil)
                   (let ((worker (tuned-async-worker-start)))
                     (process-put worker 'tuned-chaos-test t)
                     (dotimes (_ 2)
                       (tuned-async-worker-eval
                        worker
                        '(progn (sleep-for 30) :late)
                        (lambda (process)
                          (push (tuned-async-evaluate-result process)
                                tuned-chaos--worker-results))))
                     (process-id worker))))))
      (should (integerp pid))
      (signal-process pid 'SIGKILL)
      (should (tuned-system-wait-until
               handle
               '(and (= 2 (length tuned-chaos--worker-results))
                     (seq-every-p
                      (lambda (result) (eq (car result) :error))
                      tuned-chaos--worker-results))
               20)))))

(ert-deftest tuned-chaos-kill-a-busy-buffer ()
  "Killing a buffer that owns live work aborts its tasks."
  :tags '(:system)
  (tuned-system-with-emacs (handle)
    (tuned-system-eval
     handle
     '(progn
        (setq tuned-chaos--owner-buffer (generate-new-buffer " *chaos-owner*"))
        (with-current-buffer tuned-chaos--owner-buffer
          (setq tuned-chaos--owned-process
                (tuned-async-run
                 :owner (current-buffer)
                 :name "chaos-owned"
                 :command '("sleep" "30"))))
        nil))
    (should (tuned-system-eval
             handle
             '(eq 'running (tuned-async-status tuned-chaos--owned-process))))
    (tuned-system-eval handle '(kill-buffer tuned-chaos--owner-buffer))
    (should (tuned-system-wait-until
             handle
             '(not (eq 'running (tuned-async-status tuned-chaos--owned-process)))
             10))
    (should-not (tuned-system-eval
                 handle
                 '(seq-some (lambda (task)
                              (eq 'running (tuned-jobs--task-status task)))
                            tuned-jobs--tasks)))
    (should (null (tuned-system-problems handle)))))

(ert-deftest tuned-chaos-lose-the-network ()
  "A push with a missing remote fails once, and works after it is restored."
  :tags '(:system)
  (let* ((fixture (tuned-git-test-remote-with-peer))
         (repo (plist-get fixture :repo))
         (remote (plist-get fixture :remote))
         (branch (tuned-git-test-output repo "rev-parse" "--abbrev-ref" "HEAD")))
    (unwind-protect
        (tuned-system-with-emacs (handle)
          (with-temp-file (expand-file-name "new.txt" repo) (insert "new\n"))
          (tuned-git-test--run-ok repo "add" "new.txt")
          (tuned-git-test--run-ok repo "commit" "-qm" "chaos network")
          (let ((missing (expand-file-name "gone" remote)))
            (tuned-git-test--run-ok repo "remote" "set-url" "origin" missing)
            (tuned-system-eval
             handle
             `(tuned-git-core-enqueue
               (list :root ,repo :action "push"
                     :attempts '(("push" "-q" "origin" ,branch)))))
            (should (tuned-system-wait-until
                     handle
                     '(seq-some
                       (lambda (task)
                         (and (eq 'operation (tuned-jobs--task-kind task))
                              (eq 'failed (tuned-jobs--task-status task))
                              (equal "push" (car (tuned-jobs--task-command task)))))
                       tuned-jobs--tasks)
                     20))
            (tuned-git-test--run-ok repo "remote" "set-url" "origin" remote)
            (tuned-system-eval
             handle
             `(tuned-git-core-enqueue
               (list :root ,repo :action "push"
                     :attempts '(("push" "-q" "origin" ,branch)))))
            (should (tuned-system-wait-until
                     handle `(not (tuned-async-queue-busy-p
                                   (tuned-git-core-queue-key ,repo)))
                     20))
            (should (zerop (tuned-git-test--run repo "ls-remote" "--exit-code"
                                                remote branch)))))
      (dolist (directory (list repo (plist-get fixture :peer) remote))
        (ignore-errors (delete-directory directory t))))))

(ert-deftest tuned-chaos-fill-the-queue ()
  "Fifty writes queued at once run in order and leave the view right."
  :tags '(:system)
  (let ((repo (tuned-git-test-repo :files 60 :modified 50)))
    (unwind-protect
        (tuned-system-with-emacs (handle)
          (tuned-system-eval
           handle
           `(dotimes (index 50)
              (tuned-git-core-enqueue
               (list :root ,repo
                     :action (format "stage %d" index)
                     :attempts (list (list "add"
                                           (format "file-%d.txt" index)))))))
          (should (tuned-system-wait-until
                   handle `(not (tuned-async-queue-busy-p
                                 (tuned-git-core-queue-key ,repo)))
                   60))
          (should (= 50
                     (tuned-system-eval
                      handle
                      '(length
                        (seq-filter
                         (lambda (task)
                           (and (eq 'operation (tuned-jobs--task-kind task))
                                (eq 'done (tuned-jobs--task-status task))))
                         tuned-jobs--tasks)))))
          (should-not
           (string-match-p
            "^ M"
            (tuned-git-test-output repo "status" "--porcelain"
                                  "--untracked-files=no"))))
      (delete-directory repo t))))

(provide 'system-chaos-tests)
;;; system-chaos-tests.el ends here
