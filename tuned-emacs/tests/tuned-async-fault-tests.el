;;; tuned-async-fault-tests.el --- L5 fault injection for tuned-async -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -L tuned-emacs/lisp -L tuned-emacs/tests \
;;        -l tuned-emacs/tests/tuned-async-fault-tests.el \
;;        -f ert-run-tests-batch-and-exit

;; L5 of doc/tuned-async-testing.md.  Every test leaves the layer usable:
;; a fresh task started afterwards must complete normally.  Tagged :fault;
;; the quick tier skips it.

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-async)
(require 'tuned-async-evaluate)
(require 'tuned-async-test-kit)

(defun tuned-async-fault--still-usable ()
  "Start a fresh task and require it to end normally."
  (let ((proc (tuned-async-start '("true"))))
    (should (tuned-async-test-wait-until
             (lambda () (eq (tuned-async-status proc) 'done)) 10))))

(ert-deftest tuned-async-fault-command-not-found-starts-nothing ()
  "A command that cannot start signals and leaves no task behind."
  :tags '(:fault)
  (should-error (tuned-async-start '("tuned-no-such-command")))
  (should-not (seq-find (lambda (proc)
                          (eq (process-get proc 'tuned-async-status) 'running))
                        (process-list)))
  (tuned-async-fault--still-usable))

(ert-deftest tuned-async-fault-child-closes-stdout-and-keeps-running ()
  "A child that closes stdout stays live; the timeout still ends it."
  :tags '(:fault)
  (let ((proc (tuned-async-test-start-child)))
    (unwind-protect
        (progn
          (tuned-async-test-send proc "out before")
          (should (tuned-async-test-wait-until
                   (lambda ()
                     (string-match-p "before" (tuned-async-output proc)))
                   10))
          (tuned-async-test-send proc "closeout")
          (accept-process-output nil 0.2)
          (should (process-live-p proc))
          (tuned-async-timeout proc 0.1)
          (should (tuned-async-test-wait-until
                   (lambda () (not (tuned-async-live-p proc))) 10))
          (should (eq (tuned-async-status proc) 'timeout))
          (tuned-async-fault--still-usable))
      (tuned-async-abort proc))))

(ert-deftest tuned-async-fault-stopped-child-times-out ()
  "SIGSTOP does not prevent the timeout from ending the task."
  :tags '(:fault)
  (skip-unless (not (eq system-type 'windows-nt)))
  (let ((proc (tuned-async-start '("sleep" "30"))))
    (unwind-protect
        (progn
          (accept-process-output nil 0.1)
          (signal-process proc 'STOP)
          (tuned-async-timeout proc 0.1)
          (should (tuned-async-test-wait-until
                   (lambda () (not (tuned-async-live-p proc))) 10))
          (should (eq (tuned-async-status proc) 'timeout))
          (tuned-async-fault--still-usable))
      (tuned-async-abort proc))))

(ert-deftest tuned-async-fault-output-buffer-killed-by-the-user ()
  "Killing the hidden output buffer does not break the end flow."
  :tags '(:fault)
  (let ((proc (tuned-async-test-start-child))
        (finals 0))
    (tuned-async-finally proc (lambda (_p) (cl-incf finals)))
    (tuned-async-test-send proc "out hello")
    (should (tuned-async-test-wait-until
             (lambda ()
               (string-match-p "hello" (tuned-async-output proc)))
             10))
    (let ((buffer (tuned-async-buffer proc)))
      (should (buffer-live-p buffer))
      (kill-buffer buffer))
    (tuned-async-test-send proc "exit 0")
    (should (tuned-async-test-wait-until (lambda () (= finals 1)) 10))
    (should (eq (tuned-async-status proc) 'done))
    (should (equal (tuned-async-output proc) ""))
    (tuned-async-fault--still-usable)))

(ert-deftest tuned-async-fault-handler-errors-are-contained ()
  "Errors in on-output, on-exit and finally do not stop the next handler."
  :tags '(:fault)
  (let ((proc (tuned-async-start '("sh" "-c" "printf x")))
        (output-ok nil)
        (exit-ok nil)
        (finally-ok nil))
    (let ((inhibit-message t))
      (tuned-async-on-output
       proc (lambda (_p _chunk) (error "on-output failed")))
      (tuned-async-on-output
       proc (lambda (_p _chunk) (setq output-ok t)))
      (tuned-async-on-exit
       proc (lambda (_p) (error "on-exit failed")))
      (tuned-async-on-exit proc (lambda (_p) (setq exit-ok t)))
      (tuned-async-finally
       proc (lambda (_p) (error "finally failed")))
      (tuned-async-finally proc (lambda (_p) (setq finally-ok t)))
      (should (tuned-async-test-wait-until
               (lambda () (and output-ok exit-ok finally-ok)) 10)))
    (tuned-async-fault--still-usable)))

(ert-deftest tuned-async-fault-on-start-error-advances-the-queue ()
  "A job whose :on-start signals is reported and the next job still runs."
  :tags '(:fault)
  (let* ((key (cons (current-buffer) 'fault-on-start))
         (second nil)
         (drains 0))
    (let ((inhibit-message t))
      (tuned-async-enqueue
       key
       (list :attempts '(("true"))
             :on-start (lambda () (error "on-start failed"))))
      (tuned-async-enqueue
       key
       (list :attempts '(("true"))
             :on-start (lambda () (setq second t)))
       (lambda () (cl-incf drains))))
    (should (tuned-async-test-wait-until
             (lambda () (and second (= drains 1))) 10))
    (tuned-async-fault--still-usable)))

(ert-deftest tuned-async-fault-skip-error-advances-the-queue ()
  "A :skip function that signals is reported and the next job still runs."
  :tags '(:fault)
  (let* ((key (cons (current-buffer) 'fault-skip))
         (second nil)
         (drains 0))
    (let ((inhibit-message t))
      (tuned-async-enqueue
       key
       (list :attempts '(("true"))
             :skip (lambda () (error "skip failed"))))
      (tuned-async-enqueue
       key
       (list :attempts '(("true"))
             :on-start (lambda () (setq second t)))
       (lambda () (cl-incf drains))))
    (should (tuned-async-test-wait-until
             (lambda () (and second (= drains 1))) 10))
    (tuned-async-fault--still-usable)))

(ert-deftest tuned-async-fault-handler-clears-its-own-queue ()
  "ON-EXIT may clear the queue of its own running job; nothing runs twice."
  :tags '(:fault)
  (let* ((key (cons (current-buffer) 'fault-self-clear))
         (proc nil)
         (started nil)
         (drains 0))
    (tuned-async-queue-push
     key
     (lambda (done)
       (setq proc (tuned-async-test-start-child))
       (tuned-async-on-exit proc (lambda (_p) (tuned-async-queue-clear key)))
       (tuned-async-finally proc (lambda (_p) (funcall done)))
       proc)
     (lambda () (cl-incf drains)))
    (tuned-async-queue-push
     key (lambda (done) (setq started t) (funcall done)))
    (tuned-async-test-send proc "exit 0")
    (should (tuned-async-test-wait-until
             (lambda () (not (tuned-async-queue-busy-p key))) 10))
    (should-not started)
    (should (= drains 1))
    (tuned-async-fault--still-usable)))

;;; Evaluate parser faults

(defun tuned-async-fault--parser-proc (nonce)
  "Return a process that can act as an evaluate child with NONCE."
  (let ((proc (tuned-async-start '("cat"))))
    (process-put proc 'tuned-async-evaluate-nonce nonce)
    (process-put proc 'tuned-async-evaluate-line "")
    (process-put proc 'tuned-async-evaluate-requests nil)
    (process-put proc 'tuned-async-evaluate-results nil)
    (process-put proc 'tuned-async-evaluate-last-result nil)
    (process-put proc 'tuned-async-evaluate-pending-results nil)
    (process-put proc 'tuned-async-evaluate-delivery-timer nil)
    proc))

(ert-deftest tuned-async-fault-result-marker-split-across-reads ()
  "A marker split between two filter chunks is joined before parsing."
  :tags '(:fault)
  (let* ((proc (tuned-async-fault--parser-proc "deadbeef"))
         (box (list nil)))
    (unwind-protect
        (progn
          (process-put proc 'tuned-async-evaluate-requests
                       (list (cons 0 (lambda (p)
                                       (setcar box (tuned-async-evaluate-result p 0))))))
          (tuned-async-evaluate--output
           proc "XL-ASYNC-RESULT deadbeef 0 (:ok ")
          (tuned-async-evaluate--output proc "42)\n")
          (should (tuned-async-test-wait-until (lambda () (car box)) 10))
          (should (equal (car box) '(:ok 42))))
      (tuned-async-abort proc))))

(ert-deftest tuned-async-fault-result-with-crlf-line-ends ()
  "A result line ending in CRLF is accepted."
  :tags '(:fault)
  (let* ((proc (tuned-async-fault--parser-proc "deadbeef"))
         (box (list nil)))
    (unwind-protect
        (progn
          (process-put proc 'tuned-async-evaluate-requests
                       (list (cons 0 (lambda (p)
                                       (setcar box (tuned-async-evaluate-result p 0))))))
          (tuned-async-evaluate--output
           proc "XL-ASYNC-RESULT deadbeef 0 (:ok 42)\r\n")
          (should (tuned-async-test-wait-until (lambda () (car box)) 10))
          (should (equal (car box) '(:ok 42))))
      (tuned-async-abort proc))))

(provide 'tuned-async-fault-tests)
;;; tuned-async-fault-tests.el ends here
