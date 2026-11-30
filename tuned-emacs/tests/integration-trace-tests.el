;;; integration-trace-tests.el --- C4 tracing across modules -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration'.

;;; Code:

(require 'ert)
(require 'json)
(require 'tuned-perf-trace)
(require 'tuned-async)
(require 'tuned-async-test-kit)

(ert-deftest tuned-integration-c4.1-a-trace-is-valid-json ()
  "A recording that covers an async task is a valid Chrome trace."
  (let* ((directory (make-temp-file "tuned-integration-trace-" t))
         (tuned-perf-trace-directory directory)
         (tuned-perf-marker-file (expand-file-name "recording.eld" directory))
         (tuned-perf-trace-max-seconds 30)
         (tuned-perf-trace-ring-size 100000)
         (tuned-perf-trace-record-names t)
         (tuned-perf--traced-functions nil))
    (unwind-protect
        (progn
          (tuned-perf-trace-start)
          (let ((proc (tuned-async-start '("true"))))
            (tuned-async-test-settle 10)
            (should (eq (tuned-async-status proc) 'done)))
          (let ((file (tuned-perf-trace-stop)))
            (should (file-exists-p file))
            (with-temp-buffer
              (insert-file-contents file)
              (let* ((trace (json-parse-string (buffer-string)
                                               :object-type 'hash-table))
                     (events (append (gethash "traceEvents" trace) nil))
                     (begin (seq-find (lambda (event)
                                        (and (equal "b" (gethash "ph" event))
                                             (equal "tuned-async" (gethash "cat" event))))
                                      events))
                     (end (seq-find (lambda (event)
                                      (and (equal "e" (gethash "ph" event))
                                           (equal "tuned-async" (gethash "cat" event))))
                                    events)))
                (should begin)
                (should end)
                (should (equal (gethash "id" begin) (gethash "id" end)))))))
      (when tuned-perf--recording (ignore-errors (tuned-perf--stop)))
      (tuned-perf--uninstall-all)
      (setq tuned-perf--recording nil)
      (tuned-perf--reset-state)
      (delete-directory directory t))))

(provide 'integration-trace-tests)
;;; integration-trace-tests.el ends here
