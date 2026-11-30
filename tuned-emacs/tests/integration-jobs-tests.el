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

(ert-deftest tuned-integration-c3.3-history-keeps-the-newest ()
  "The registry trims finished tasks to its history size."
  (let ((tuned-jobs-history-size 100)
        tasks)
    (unwind-protect
        (progn
          (dotimes (index 120)
            (push (tuned-jobs-register
                   :kind 'operation :label (format "task %d" index))
                  tasks))
          (dolist (task tasks)
            (tuned-jobs-finish task 'done))
          (should (= 100 (length tuned-jobs--tasks))))
      (tuned-jobs-clear-history))))

(require 'org)
(require 'ob-shell)
(require 'tuned-org-babel-async)

(ert-deftest tuned-integration-c3.2-cancel-an-org-block ()
  "Cancelling an Org Babel task stops its real shell process."
  (let* ((directory (make-temp-file "tuned-integration-org-" t))
         (buffer (find-file-noselect (expand-file-name "t.org" directory)))
         (task nil)
         (original (symbol-function 'tuned-jobs-register)))
    (unwind-protect
        (with-current-buffer buffer
          (insert "* Test\n\n#+begin_src bash :async yes\nsleep 30\n#+end_src\n")
          (org-mode)
          (goto-char (point-min))
          (re-search-forward "^#\\+begin_src")
          (forward-line 1)
          (cl-letf (((symbol-function 'tuned-jobs-register)
                     (lambda (&rest args)
                       (let ((result (apply original args)))
                         (when (eq (plist-get args :owner) buffer)
                           (setq task result))
                         result))))
            (org-babel-execute-src-block))
          (should task)
          (should (tuned-async-test-wait-until
                   (lambda () (tuned-jobs--running-p task)) 10))
          (let ((process (tuned-jobs--task-process task)))
            (should (tuned-jobs-cancel task))
            (should (tuned-async-test-wait-until
                     (lambda () (not (tuned-jobs--running-p task))) 10))
            (should (memq (tuned-jobs--task-status task) '(cancelled failed)))
            (when (processp process)
              (should (tuned-async-test-wait-until
                       (lambda () (not (process-live-p process))) 10)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (tuned-jobs-clear-history)
      (delete-directory directory t))))
