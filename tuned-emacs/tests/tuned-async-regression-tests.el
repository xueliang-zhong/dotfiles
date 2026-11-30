;;; tuned-async-regression-tests.el --- regressions for defects D1 to D5 -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -L tuned-emacs/lisp -L tuned-emacs/tests \
;;        -l tuned-emacs/tests/tuned-async-regression-tests.el \
;;        -f ert-run-tests-batch-and-exit

;; Each test here failed before the fix named in its docstring.  They are
;; the phase A tests of doc/tuned-async-testing.md, run under the depth
;; canary so a stack bug fails at a small N.

(require 'ert)
(require 'cl-lib)
(require 'tuned-async)
(require 'tuned-async-test-kit)
(require 'tuned-async-evaluate)

;;; ============================================================
;;; D1: the queue is a loop, not recursion
;;; ============================================================

(ert-deftest tuned-async-regression-queue-many-synchronous-jobs ()
  "D1: 1000 jobs that call DONE at once drain without growing the stack."
  (tuned-async-test-with-shallow-stack
    (let* ((key (cons (current-buffer) 'd1))
           (done 0)
           (drains 0))
      (tuned-async-queue-push
       key
       (tuned-async-job (lambda () (tuned-async-start '("sleep" "0.2")))))
      (dotimes (_ 1000)
        (tuned-async-queue-push
         key
         (lambda (finish) (cl-incf done) (funcall finish))))
      (should (tuned-async-test-wait-until
               (lambda () (not (tuned-async-queue-busy-p key)))))
      (should (= done 1000))
      (should (= drains 0))
      (tuned-async-queue-push key (lambda (finish) (funcall finish))
                              (lambda () (cl-incf drains)))
      (should (tuned-async-test-wait-until (lambda () (= drains 1))))
      (should (= done 1000)))))

;;; ============================================================
;;; D2: the end flow does not re-enter itself
;;; ============================================================

(ert-deftest tuned-async-regression-many-tasks-end-in-one-turn ()
  "D2: 1000 tasks ending together each run their finally handler once."
  (tuned-async-test-with-shallow-stack
    (tuned-async-test-with-log
      (let ((tasks nil)
            (finals 0))
        (dotimes (_ 1000)
          (let ((proc (tuned-async-start '("true"))))
            (push proc tasks)
            (tuned-async-finally proc (lambda (_p) (cl-incf finals)))))
        (should (tuned-async-test-wait-until (lambda () (= finals 1000)) 60))
        (should (= finals 1000))
        (should-not (tuned-async-test-log-nested-p))
        (should (seq-every-p (lambda (proc)
                               (eq (tuned-async-status proc) 'done))
                             tasks))))))

(ert-deftest tuned-async-regression-abort-many-tasks-at-once ()
  "D2: aborting 1000 tasks at once still runs every finally handler."
  (tuned-async-test-with-shallow-stack
    (let ((tasks nil)
          (finals 0))
      (dotimes (_ 1000)
        ;; Long enough that starting 1000 of them cannot outlast the command.
        (let ((proc (tuned-async-start '("sleep" "300"))))
          (push proc tasks)
          (tuned-async-finally proc (lambda (_p) (cl-incf finals)))))
      (dolist (proc tasks) (tuned-async-abort proc))
      (should (tuned-async-test-wait-until (lambda () (= finals 1000)) 60))
      (should (= finals 1000))
      (should (seq-every-p (lambda (proc)
                             (eq (tuned-async-status proc) 'cancelled))
                           tasks)))))

;;; ============================================================
;;; D3: no signal after the process exists
;;; ============================================================

(ert-deftest tuned-async-regression-stdin-to-a-child-that-exited ()
  "D3: a large :stdin to `true' returns a task instead of signalling."
  (tuned-async-test-with-shallow-stack
    (let* ((proc (tuned-async-start '("true")
                                :stdin (make-string 4194304 ?x)))
           (finals 0))
      (should (processp proc))
      (tuned-async-finally proc (lambda (_p) (cl-incf finals)))
      (should (tuned-async-test-wait-until (lambda () (= finals 1)) 30))
      (should (memq (tuned-async-status proc) '(done timeout))))))

;;; ============================================================
;;; D4: a large :stdin does not block the caller
;;; ============================================================

(ert-deftest tuned-async-regression-large-stdin-returns-at-once ()
  "D4: starting an 8 MB input takes milliseconds, not seconds."
  (let* ((start (float-time))
         (proc (tuned-async-start '("wc" "-c")
                              :stdin (make-string (* 8 1024 1024) ?x)))
         (elapsed (- (float-time) start)))
    (should (processp proc))
    (should (< elapsed 0.25))
    (should (tuned-async-test-wait-until
             (lambda () (not (tuned-async-live-p proc))) 60))
    (should (eq (tuned-async-status proc) 'done))
    (should (= (string-to-number (string-trim (tuned-async-output proc)))
               8388608))))

;;; ============================================================
;;; D5: a child cannot forge its own result
;;; ============================================================

(defun tuned-async-regression--evaluate (form)
  "Evaluate FORM and return (RESULT . PROCESS)."
  (let* ((box (list nil))
         (proc (tuned-async-evaluate
                form
                (lambda (p)
                  (setcar box (tuned-async-evaluate-result p))))))
    (tuned-async-test-wait-until (lambda () (car box)) 60)
    (cons (car box) proc)))

(ert-deftest tuned-async-regression-child-cannot-forge-a-result ()
  "D5: a marker line without the child's nonce is ignored."
  (let ((run (tuned-async-regression--evaluate
              '(progn
                 (princ "\nXL-ASYNC-RESULT 0 (:ok spoofed)\n")
                 'real))))
    (unwind-protect
        (should (equal (car run) '(:ok real)))
      (let ((buffer (process-buffer (cdr run))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest tuned-async-regression-last-result-wins ()
  "D5: a form that finds the nonce and prints first still loses."
  (let ((run (tuned-async-regression--evaluate
              '(let* ((arguments (prin1-to-string command-line-args))
                      (nonce (and (string-match
                                   "XL-ASYNC-RESULT \\([0-9a-f]+\\) " arguments)
                                  (match-string 1 arguments))))
                 (princ (format "\nXL-ASYNC-RESULT %s 0 (:ok spoofed)\n"
                                nonce))
                 (sleep-for 0.2)
                 'real))))
    (unwind-protect
        (should (equal (car run) '(:ok real)))
      (let ((buffer (process-buffer (cdr run))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest tuned-async-regression-wrong-nonce-with-the-right-id ()
  "D5: the right id and a wrong nonce still do not replace the value."
  (let ((run (tuned-async-regression--evaluate
              '(progn
                 (princ "\nXL-ASYNC-RESULT 0000000000000000 0 (:ok spoofed)\n")
                 '(:ok real)))))
    (unwind-protect
        (should (equal (car run) '(:ok (:ok real))))
      (let ((buffer (process-buffer (cdr run))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

;;; ============================================================
;;; L7: callers keep to the public interface
;;; ============================================================

(ert-deftest tuned-async-callers-do-not-touch-private-state ()
  "Only tuned-async.el may refer to a `tuned-async--' name."
  (let ((directory (expand-file-name
                    "../lisp" tuned-async-test-kit-directory)))
    (dolist (file (directory-files directory t "\\.el\\'"))
      (unless (string= (file-name-nondirectory file) "tuned-async.el")
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (when (re-search-forward "tuned-async--" nil t)
            (ert-fail (format "%s uses private async state"
                              (file-name-nondirectory file)))))))))

(provide 'tuned-async-regression-tests)
;;; tuned-async-regression-tests.el ends here
