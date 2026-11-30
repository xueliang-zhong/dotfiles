;;; tuned-async-interleaving-tests.el --- every order of one task's events -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -L tuned-emacs/lisp -L tuned-emacs/tests \
;;        -l tuned-emacs/tests/tuned-async-interleaving-tests.el \
;;        -f ert-run-tests-batch-and-exit

;; L2 of doc/tuned-async-testing.md.  A task that has exited but has not
;; been finished is made by hand: the sentinel is replaced with `ignore',
;; the shared reaper is stopped, and the child is told to exit.  The test
;; then delivers the racing events in every order and checks I1 to I5 and
;; I13 from the event log.

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-async)
(require 'tuned-async-test-kit)

(defun tuned-async-interleaving--make-exited-task ()
  "Return a task that has exited but has not run its end flow."
  (let* ((owner (generate-new-buffer " *tuned-async-interleaving*"))
         (proc (tuned-async-test-start-child))
         (counters (vector 0 0 0 0))) ; on-exit, finally, late exit, late finally
    (tuned-async-own proc owner)
    (tuned-async-on-exit proc (lambda (_p) (cl-incf (aref counters 0))))
    (tuned-async-finally proc (lambda (_p) (cl-incf (aref counters 1))))
    (tuned-async-timeout proc 100)
    ;; Keep the timer object: a finish stops it, but the test still wants
    ;; to deliver the "timer fired" event, which must be a no-op by then.
    (let ((timer (process-get proc 'tuned-async-timeout-timer)))
      ;; Make the exit invisible to the layer: no sentinel, no reaper.
      (set-process-sentinel proc #'ignore)
      (when (timerp tuned-async--reaper-timer)
        (cancel-timer tuned-async--reaper-timer)
        (setq tuned-async--reaper-timer nil))
      (tuned-async-test-send proc "exit 0")
      (while (process-live-p proc)
        (accept-process-output proc 0 nil 1))
      (list :proc proc :owner owner :counters counters :timer timer))))

(defun tuned-async-interleaving--deliver (event task)
  "Deliver EVENT to TASK."
  (let ((proc (plist-get task :proc))
        (owner (plist-get task :owner))
        (counters (plist-get task :counters)))
    (pcase event
      ('sentinel (tuned-async--exit-sentinel proc "finished\n"))
      ('reaper (tuned-async--reap-task proc))
      ('abort (tuned-async-abort proc))
      ('timeout (tuned-async-test-fire (plist-get task :timer)))
      ('kill-owner (when (buffer-live-p owner) (kill-buffer owner)))
      ('late
       (tuned-async-on-exit proc (lambda (_p) (cl-incf (aref counters 2))))
       (tuned-async-finally proc (lambda (_p) (cl-incf (aref counters 3)))))
      ('late-exit
       (tuned-async-on-exit proc (lambda (_p) (cl-incf (aref counters 2)))))
      ('late-finally
       (tuned-async-finally proc (lambda (_p) (cl-incf (aref counters 3))))))))

(defun tuned-async-interleaving--expected-status (order)
  "Return the status ORDER must produce for an already-exited task."
  (let ((first (seq-find (lambda (event)
                           (memq event '(sentinel reaper abort kill-owner)))
                         order)))
    (if (memq first '(sentinel reaper)) 'done 'cancelled)))

(defun tuned-async-interleaving--check (task order)
  "Check the invariants for TASK after delivering ORDER."
  (let ((proc (plist-get task :proc))
        (owner (plist-get task :owner))
        (counters (plist-get task :counters))
        (expected (tuned-async-interleaving--expected-status order)))
    (should (tuned-async-test-wait-until
             (lambda () (not (tuned-async-live-p proc))) 10))
    ;; Late handlers are timers; give them one turn.
    (accept-process-output nil 0.02)
    (should (eq (tuned-async-status proc) expected))
    (should (= (aref counters 1) 1))
    (should (= (aref counters 0) (if (eq expected 'done) 1 0)))
    (should (= (aref counters 2)
               (if (and (or (memq 'late order) (memq 'late-exit order))
                        (eq expected 'done))
                   1 0)))
    (should (= (aref counters 3)
               (if (or (memq 'late order) (memq 'late-finally order)) 1 0)))
    (should-not (tuned-async-test-log-nested-p))
    (when (buffer-live-p owner)
      (should-not (memq proc (buffer-local-value 'tuned-async--owned owner))))))

(ert-deftest tuned-async-interleaving-all-orders-of-five-events ()
  "Every order of sentinel, reaper, abort, timeout and owner kill agrees."
  (dolist (order (tuned-async-test-permutations
                  '(sentinel reaper abort timeout kill-owner)))
    (let ((task (tuned-async-interleaving--make-exited-task)))
      (unwind-protect
          (tuned-async-test-with-log
            (dolist (event order)
              (tuned-async-interleaving--deliver event task))
            (tuned-async-interleaving--check task order))
        (tuned-async-abort (plist-get task :proc))
        (let ((owner (plist-get task :owner)))
          (when (buffer-live-p owner) (kill-buffer owner)))))))

(ert-deftest tuned-async-interleaving-all-orders-of-seven-events ()
  "The nightly set: every order of seven events, late handlers included."
  :tags '(:deep)
  (dolist (order (tuned-async-test-permutations
                  '(sentinel reaper abort timeout kill-owner
                    late-exit late-finally)))
    (let ((task (tuned-async-interleaving--make-exited-task)))
      (unwind-protect
          (tuned-async-test-with-log
            (dolist (event order)
              (tuned-async-interleaving--deliver event task))
            (tuned-async-interleaving--check task order))
        (tuned-async-abort (plist-get task :proc))
        (let ((owner (plist-get task :owner)))
          (when (buffer-live-p owner) (kill-buffer owner)))))))

(ert-deftest tuned-async-interleaving-late-registration-in-every-position ()
  "Late on-exit and finally follow the task's status in every position."
  (dolist (position '(before between after))
    (let ((task (tuned-async-interleaving--make-exited-task)))
      (unwind-protect
          (tuned-async-test-with-log
            (pcase position
              ('before
               (tuned-async-interleaving--deliver 'late task)
               (tuned-async-interleaving--deliver 'sentinel task))
              ('between
               (tuned-async-interleaving--deliver 'sentinel task)
               (tuned-async-interleaving--deliver 'late task))
              ('after
               (tuned-async-interleaving--deliver 'sentinel task)))
            (when (eq position 'after)
              (tuned-async-interleaving--deliver 'late task))
            (tuned-async-interleaving--check task
                                             (if (eq position 'before)
                                                 '(late sentinel)
                                               '(sentinel late))))
        (tuned-async-abort (plist-get task :proc))
        (let ((owner (plist-get task :owner)))
          (when (buffer-live-p owner) (kill-buffer owner)))))))

(ert-deftest tuned-async-interleaving-timeout-decides-a-running-task ()
  "The timeout timer turns a running task into `timeout', code 124."
  (let* ((proc (tuned-async-test-start-child))
         (exits 0)
         (finals 0))
    (unwind-protect
        (progn
          (tuned-async-on-exit proc (lambda (_p) (cl-incf exits)))
          (tuned-async-finally proc (lambda (_p) (cl-incf finals)))
          (tuned-async-timeout proc 100)
          (tuned-async-test-fire
           (process-get proc 'tuned-async-timeout-timer))
          (should (tuned-async-test-wait-until
                   (lambda () (not (tuned-async-live-p proc))) 10))
          (should (eq (tuned-async-status proc) 'timeout))
          (should (= (tuned-async-exit-code proc) 124))
          (should (= exits 1))
          (should (= finals 1)))
      (tuned-async-abort proc))))

(provide 'tuned-async-interleaving-tests)
;;; tuned-async-interleaving-tests.el ends here
