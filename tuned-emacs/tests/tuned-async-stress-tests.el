;;; tuned-async-stress-tests.el --- L4 stress tests for tuned-async -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -L tuned-emacs/lisp -L tuned-emacs/tests \
;;        -l tuned-emacs/tests/tuned-async-stress-tests.el \
;;        -f ert-run-tests-batch-and-exit

;; L4 of doc/tuned-async-testing.md.  Every test runs under the depth
;; canary and ends with a leak snapshot comparison.  Tagged :stress; the
;; quick tier skips it.

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-async)
(require 'tuned-async-test-kit)

(defmacro tuned-async-stress-with-leak-check (&rest body)
  "Run BODY between two snapshots and fail on a leak."
  (declare (indent 0) (debug t))
  `(progn
     ;; Emacs allocates two process-pipe descriptors the first time a
     ;; process starts and keeps them; warm up before the baseline.
     (tuned-async-start '("true"))
     (tuned-async-test-settle 10)
     (let ((before (tuned-async-test-snapshot)))
     (unwind-protect
         (progn ,@body)
       (tuned-async-test-settle 60)
       (let ((leaks (tuned-async-test-leaks before)))
         (unless (null leaks)
           (ert-fail (format "leaked state: %S" leaks))))))))

(ert-deftest tuned-async-stress-many-synchronous-jobs ()
  "2000 jobs that call DONE at once drain with a constant stack."
  :tags '(:stress)
  (tuned-async-stress-with-leak-check
    (tuned-async-test-with-shallow-stack
      (let* ((key (cons (current-buffer) 'stress-jobs))
             (done 0)
             (drains 0))
        (tuned-async-queue-push
         key
         (tuned-async-job (lambda () (tuned-async-start '("sleep" "0.2")))))
        (dotimes (_ 2000)
          (tuned-async-queue-push
           key
           (lambda (finish) (cl-incf done) (funcall finish))))
        (should (tuned-async-test-wait-until
                 (lambda () (not (tuned-async-queue-busy-p key))) 60))
        (should (= done 2000))
        (tuned-async-queue-push key (lambda (finish) (funcall finish))
                                (lambda () (cl-incf drains)))
        (should (tuned-async-test-wait-until (lambda () (= drains 1)) 10))))))

(ert-deftest tuned-async-stress-many-tasks-and-jobs-lose-their-owner ()
  "Killing an owner of 200 tasks and 200 queued jobs leaves nothing behind."
  :tags '(:stress)
  (tuned-async-stress-with-leak-check
    (tuned-async-test-with-shallow-stack
      (let* ((owner (generate-new-buffer " *tuned-async-stress-owner*"))
             (key (cons owner 'stress-owner-queue))
             (tasks nil)
             (started 0)
             (drains 0))
        (with-current-buffer owner
          (dotimes (_ 200)
            (push (tuned-async-start '("sleep" "30")) tasks))
          (dolist (proc tasks)
            (tuned-async-own proc owner))
          (tuned-async-enqueue
           key
           (list :owner owner
                 :attempts '(("sleep" "30"))
                 :on-start (lambda () (cl-incf started)))
           (lambda () (cl-incf drains)))
          (dotimes (_ 199)
            (tuned-async-enqueue
             key
             (list :owner owner
                   :attempts '(("true"))
                   :on-start (lambda () (cl-incf started)))))
          (kill-buffer owner)
          (should (tuned-async-test-wait-until
                   (lambda () (not (tuned-async-queue-busy-p key))) 60))
          (should (= started 1))
          (should (= drains 1))
          (should (seq-every-p (lambda (proc)
                                 (eq (tuned-async-status proc) 'cancelled))
                               tasks))
          (should (tuned-async-test-wait-until
                   (lambda () (seq-every-p
                               (lambda (proc) (not (tuned-async-live-p proc)))
                               tasks))
                   60)))))))

(ert-deftest tuned-async-stress-a-task-started-from-every-on-exit ()
  "A chain of 500 tasks, each started by the previous one's on-exit."
  :tags '(:stress)
  (tuned-async-stress-with-leak-check
    (tuned-async-test-with-shallow-stack
      (let ((count 0)
            (target 500))
        (cl-labels ((next ()
                      (let ((proc (tuned-async-start '("true"))))
                        (cl-incf count)
                        (when (< count target)
                          (tuned-async-on-exit proc (lambda (_p) (next)))))))
          (next)
          (should (tuned-async-test-wait-until
                   (lambda () (= count target)) 60))
          (should (= count target)))))))

(provide 'tuned-async-stress-tests)
;;; tuned-async-stress-tests.el ends here
