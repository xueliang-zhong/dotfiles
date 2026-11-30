;;; integration-jobs-tests.el --- C3 task registry -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-dired)
(require 'tuned-jobs)
(require 'tuned-async-test-kit)

(ert-deftest tuned-integration-c3.1-dired-registers-its-view ()
  "A Dired listing registers one view task owned by its buffer."
  (let* ((directory (make-temp-file "tuned-integration-jobs-" t))
         (task nil)
         (original (symbol-function 'tuned-jobs-register)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" directory) (insert "a\n"))
          (let (buffer)
            (cl-letf (((symbol-function 'tuned-jobs-register)
                       (lambda (&rest args)
                         (let ((result (apply original args)))
                           (when (eq (plist-get args :kind) 'view)
                             (setq task result))
                           result))))
              (setq buffer (tuned-dired-noselect directory))
              (should task)
              (should (eq (tuned-jobs--task-kind task) 'view))
              (should (eq (tuned-jobs--task-resource task) buffer))
              (should (tuned-async-test-wait-until
                       (lambda ()
                         (memq (tuned-jobs--task-status task) '(done failed)))
                       10))
              (should (eq (tuned-jobs--task-status task) 'done))
              (when (buffer-live-p buffer) (kill-buffer buffer)))))
      (tuned-jobs-clear-history)
      (delete-directory directory t))))

(provide 'integration-jobs-tests)
;;; integration-jobs-tests.el ends here
