;;; tuned-async-model-tests.el --- seeded model-based tests for tuned-async -*- lexical-binding: t; -*-

;; Run: emacs -Q --batch -L tuned-emacs/lisp -L tuned-emacs/tests \
;;        -l tuned-emacs/tests/tuned-async-model-tests.el \
;;        -f ert-run-tests-batch-and-exit

;; L3 of doc/tuned-async-testing.md.  A small pure model predicts the
;; counters a random sequence of operations must produce.  Every operation
;; is self-contained and ends with the layer quiescent, so a seed is
;; replayable; the orders of racing events are L2's job.

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-async)
(require 'tuned-async-test-kit)

(defconst tuned-async-model--counter-keys
  '(done cancelled exits finals runs drains timeouts late-exits late-finals)
  "Counters compared after every operation.")

(defun tuned-async-model--counters ()
  "Return a new counter table."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (key tuned-async-model--counter-keys)
      (puthash key 0 table))
    table))

(defun tuned-async-model--add (counters key &optional amount)
  "Add AMOUNT (default 1) to KEY in COUNTERS."
  (puthash key (+ (gethash key counters 0) (or amount 1)) counters))

(defun tuned-async-model--track (proc counters)
  "Register the model counters on PROC."
  (tuned-async-on-exit
   proc
   (lambda (p)
     (tuned-async-model--add counters 'exits)
     (cond
      ((eq (tuned-async-status p) 'done)
       (tuned-async-model--add counters 'done))
      ((eq (tuned-async-status p) 'timeout)
       (tuned-async-model--add counters 'timeouts)))))
  (tuned-async-finally
   proc
   (lambda (p)
     (tuned-async-model--add counters 'finals)
     (when (eq (tuned-async-status p) 'cancelled)
       (tuned-async-model--add counters 'cancelled))))
  proc)

(defun tuned-async-model--settle ()
  "Wait until the layer is quiet."
  (tuned-async-test-settle 30)
  (accept-process-output nil 0.02))

(defun tuned-async-model--cleanup ()
  "Remove everything a sequence may have left behind."
  (dolist (proc (process-list))
    (when (process-get proc 'tuned-async-status)
      (tuned-async-abort proc)))
  (dolist (entry (copy-sequence tuned-async--queue-table))
    (tuned-async-queue-clear (car entry)))
  (dolist (buffer (buffer-list))
    (when (string-prefix-p " *tuned-async-model" (buffer-name buffer))
      (kill-buffer buffer)))
  (setq tuned-async--slots nil)
  (setq tuned-async--queue-table nil)
  (setq tuned-async--queue-stopping nil)
  (when (timerp tuned-async--reaper-timer)
    (cancel-timer tuned-async--reaper-timer)
    (setq tuned-async--reaper-timer nil))
  (accept-process-output nil 0.02))

(defun tuned-async-model--owner ()
  "Return a fresh owner buffer."
  (generate-new-buffer " *tuned-async-model-owner*"))

(defun tuned-async-model--queue-key (tag)
  "Return a fresh explicit queue key named TAG."
  (cons (format "tuned-async-model-%s" tag) 'queue))

;;; ============================================================
;;; Operations: apply one to the real layer, return its increments
;;; ============================================================

(defun tuned-async-model--apply (op real)
  "Apply OP to the real layer, add its counters to REAL, and return a plist."
  (setq op (if (consp op) op (list op)))
  (pcase (car op)
    ('done
     (tuned-async-model--track
      (tuned-async-start '("true")) real)
     (tuned-async-model--settle)
     '(:done 1 :exits 1 :finals 1))

    ('abort
     (let ((proc (tuned-async-start '("sleep" "30"))))
       (tuned-async-model--track proc real)
       (tuned-async-abort proc)
       (tuned-async-model--settle))
     '(:cancelled 1 :finals 1))

    ('owner-kill
     (let ((owner (tuned-async-model--owner))
           (proc (tuned-async-start '("sleep" "30"))))
       (tuned-async-own proc owner)
       (tuned-async-model--track proc real)
       (kill-buffer owner)
       (tuned-async-model--settle))
     '(:cancelled 1 :finals 1))

    ('slot-replace
     (let* ((owner (tuned-async-model--owner))
            (old (tuned-async-start '("sleep" "30")))
            (new (tuned-async-start '("true"))))
       (tuned-async-own old owner)
       (tuned-async-slot old 'model-slot)
       (tuned-async-model--track old real)
       (tuned-async-own new owner)
       (tuned-async-slot new 'model-slot)
       (tuned-async-model--track new real)
       (tuned-async-model--settle)
       (should (eq (tuned-async-status old) 'cancelled))
       (should (eq (tuned-async-status new) 'done))
       (kill-buffer owner))
     '(:done 1 :cancelled 1 :exits 1 :finals 2))

    ('late
     (let* ((proc (tuned-async-start '("true")))
            (target (1+ (gethash 'late-finals real))))
       (tuned-async-model--track proc real)
       (tuned-async-model--settle)
       (tuned-async-on-exit
        proc (lambda (p)
               (when (eq (tuned-async-status p) 'done)
                 (tuned-async-model--add real 'late-exits))))
       (tuned-async-finally
        proc (lambda (_p) (tuned-async-model--add real 'late-finals)))
       (should (tuned-async-test-wait-until
                (lambda ()
                  (and (= (gethash 'late-finals real) target)
                       (= (gethash 'late-exits real) target)))
                10)))
     '(:done 1 :exits 1 :finals 1 :late-exits 1 :late-finals 1))

    ('timeout
     (let ((proc (tuned-async-start '("sleep" "30"))))
       (tuned-async-model--track proc real)
       (tuned-async-timeout proc 0.05)
       (tuned-async-model--settle)
       (should (eq (tuned-async-status proc) 'timeout))
       (should (= (tuned-async-exit-code proc) 124)))
     '(:timeouts 1 :exits 1 :finals 1))

    ('queue-sync
     (let* ((key (tuned-async-model--queue-key "sync"))
            (n (cadr op)))
       (dotimes (_ n)
         (tuned-async-queue-push
          key
          (lambda (done)
            (tuned-async-model--add real 'runs)
            (funcall done))))
       (tuned-async-queue-push key (lambda (done) (funcall done))
                               (lambda () (tuned-async-model--add real 'drains)))
       (tuned-async-model--settle))
     (list :runs (cadr op) :drains 1))

    ('queue-process
     (let* ((key (tuned-async-model--queue-key "process"))
            (n (cadr op)))
       (dotimes (_ n)
         (tuned-async-queue-push
          key
          (lambda (done)
            (tuned-async-model--add real 'runs)
            (funcall (tuned-async-job
                      (lambda () (tuned-async-start '("sh" "-c" "exit 0"))))
                     done))))
       (tuned-async-queue-push key (lambda (done) (funcall done))
                               (lambda () (tuned-async-model--add real 'drains)))
       (tuned-async-model--settle))
     (list :runs (cadr op) :drains 1))

    ('queue-signal
     (let* ((key (tuned-async-model--queue-key "signal"))
            (n (cadr op)))
       (let ((inhibit-message t))
         (dotimes (_ n)
           (tuned-async-queue-push
            key
            (lambda (_done)
              (tuned-async-model--add real 'runs)
              (error "model job failed")))))
       (tuned-async-queue-push key (lambda (done) (funcall done))
                               (lambda () (tuned-async-model--add real 'drains)))
       (tuned-async-model--settle))
     (list :runs (cadr op) :drains 1))

    ('queue-done-twice
     (let* ((key (tuned-async-model--queue-key "twice"))
            (n (cadr op)))
       (dotimes (_ n)
         (tuned-async-queue-push
          key
          (lambda (done)
            (tuned-async-model--add real 'runs)
            (funcall done)
            (funcall done))))
       (tuned-async-queue-push key (lambda (done) (funcall done))
                               (lambda () (tuned-async-model--add real 'drains)))
       (tuned-async-model--settle))
     (list :runs (cadr op) :drains 1))

    ('queue-skip
     (let ((key (tuned-async-model--queue-key "skip")))
       (tuned-async-enqueue
        key
        (list :attempts '(("true"))
              :skip (lambda () t)
              :on-start (lambda () (tuned-async-model--add real 'runs)))
        (lambda () (tuned-async-model--add real 'drains)))
       (tuned-async-model--settle))
     '(:drains 1))

    ('queue-clear
     (let* ((key (tuned-async-model--queue-key "clear"))
            (waiting (cadr op)))
       (tuned-async-queue-push
        key
        (lambda (_done) (tuned-async-model--add real 'runs))
        (lambda () (tuned-async-model--add real 'drains)))
       (dotimes (_ waiting)
         (tuned-async-queue-push
          key
          (lambda (done)
            (tuned-async-model--add real 'runs)
            (funcall done))))
       (tuned-async-queue-clear key)
       (tuned-async-model--settle))
     '(:runs 1 :drains 1))

    ('owner-queue
     (let* ((owner (tuned-async-model--owner))
            (key (tuned-async-model--queue-key "owner")))
       (with-current-buffer owner
         (tuned-async-enqueue
          key
          (list :owner owner
                :attempts '(("sleep" "30"))
                :on-start (lambda () (tuned-async-model--add real 'runs)))
          (lambda () (tuned-async-model--add real 'drains)))
         (tuned-async-enqueue
          key
          (list :owner owner
                :attempts '(("true"))
                :on-start (lambda () (tuned-async-model--add real 'runs)))))
       (kill-buffer owner)
       (tuned-async-model--settle))
     '(:runs 1 :drains 1))

    (_ (error "unknown model operation: %S" op))))

(defun tuned-async-model--increments (plist)
  "Return PLIST as a list of (KEY . AMOUNT), with symbol keys."
  (cl-loop for (key value) on plist by #'cddr
           collect (cons (if (keywordp key)
                             (intern (substring (symbol-name key) 1))
                           key)
                         value)))

(defun tuned-async-model--compare (real expected context)
  "Fail unless REAL equals EXPECTED, naming CONTEXT."
  (dolist (key tuned-async-model--counter-keys)
    (let ((actual (gethash key real 0))
          (wanted (gethash key expected 0)))
      (unless (= actual wanted)
        (ert-fail (format "%s: counter %s is %d, model says %d"
                          context key actual wanted))))))

(defun tuned-async-model--check-clean (context)
  "Fail unless no task, slot, queue or timer is left; CONTEXT explains."
  (unless (null (tuned-async-test-live-tasks))
    (ert-fail (format "%s: live tasks left" context)))
  (unless (null tuned-async--queue-table)
    (ert-fail (format "%s: queue table left: %S" context
                     tuned-async--queue-table)))
  (unless (null tuned-async--slots)
    (ert-fail (format "%s: slot table left: %S" context tuned-async--slots)))
  (unless (null tuned-async--queue-stopping)
    (ert-fail (format "%s: stopping table left" context))))

(defun tuned-async-model--run (ops)
  "Run OPS against the real layer, checking the model after every step."
  (let ((real (tuned-async-model--counters))
        (expected (tuned-async-model--counters)))
    (cl-loop for op in ops
             for index from 0
             do (let* ((increments (tuned-async-model--apply op real))
                       (context (format "op %d %S" index op)))
                  (dolist (cell (tuned-async-model--increments increments))
                    (tuned-async-model--add expected (car cell) (cdr cell)))
                  (tuned-async-model--compare real expected context)
                  (tuned-async-model--check-clean context)))
    t))

;;; ============================================================
;;; Random sequences and shrinking
;;; ============================================================

(defconst tuned-async-model--operations
  '(done done abort owner-kill slot-replace late timeout
    queue-sync queue-process queue-signal queue-done-twice
    queue-skip queue-clear owner-queue)
  "Operation kinds the generator may choose.")

(defun tuned-async-model--random-operation ()
  "Return one random operation."
  (let ((kind (nth (random (length tuned-async-model--operations))
                   tuned-async-model--operations)))
    (pcase kind
      ((or 'queue-sync 'queue-process 'queue-signal
           'queue-done-twice 'queue-clear)
       (list kind (1+ (random 3))))
      (_ kind))))

(defun tuned-async-model--random-sequence (seed length)
  "Return LENGTH operations chosen from SEED."
  (random seed)
  (cl-loop repeat length collect (tuned-async-model--random-operation)))

(defun tuned-async-model--fails-p (ops)
  "Return non-nil when OPS breaks the model."
  (unwind-protect
      (condition-case nil
          (progn (tuned-async-model--run ops) nil)
        (error t))
    (tuned-async-model--cleanup)))

(defun tuned-async-model--shrink (ops)
  "Delete operations from OPS while it still fails."
  (let ((current ops)
        (changed t))
    (while changed
      (setq changed nil)
      (catch 'shrunk
        (let ((index 0))
          (while (< index (length current))
            (let ((candidate (append (cl-subseq current 0 index)
                                     (cl-subseq current (1+ index)))))
              (when (and candidate (tuned-async-model--fails-p candidate))
                (setq current candidate)
                (setq changed t)
                (throw 'shrunk nil)))
            (setq index (1+ index))))))
    current))

(ert-deftest tuned-async-model-seeded-sequences ()
  "Random sequences of operations keep the counters and leave no state."
  (dotimes (index 20)
    (let* ((seed (format "tuned-async-model-%d" index))
           (ops (tuned-async-model--random-sequence seed 12)))
      (unwind-protect
          (condition-case err
              (tuned-async-model--run ops)
            (error
             (let ((shrunk (unwind-protect
                               (tuned-async-model--shrink ops)
                             (tuned-async-model--cleanup))))
               (ert-fail (format "seed %s failed: %s\nops: %S\nshrunk: %S"
                                 seed (error-message-string err)
                                 ops shrunk)))))
        (tuned-async-model--cleanup)))))

(ert-deftest tuned-async-model-deep-sequences ()
  "The nightly volume: 200 sequences of 30 operations, or more.
Set TUNED_MODEL_SEQUENCES to ask for the full 10 000."
  :tags '(:deep)
  (let ((count (string-to-number
                (or (getenv "TUNED_MODEL_SEQUENCES") "200"))))
    (dotimes (index count)
      (let* ((seed (format "tuned-async-model-deep-%d" index))
             (ops (tuned-async-model--random-sequence seed 30)))
        (unwind-protect
            (condition-case err
                (tuned-async-model--run ops)
              (error
               (let ((shrunk (unwind-protect
                                 (tuned-async-model--shrink ops)
                               (tuned-async-model--cleanup))))
                 (ert-fail
                  (format "seed %s failed: %s\nops: %S\nshrunk: %S"
                          seed (error-message-string err) ops shrunk)))))
          (tuned-async-model--cleanup))))))

(provide 'tuned-async-model-tests)
;;; tuned-async-model-tests.el ends here
