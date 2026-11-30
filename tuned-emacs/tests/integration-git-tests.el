;;; integration-git-tests.el --- C1 Git cluster contract -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration';
;; the whole profile is loaded, not a -Q module suite.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-git-core)
(require 'tuned-git-test-kit)
(require 'tuned-jobs)
(require 'tuned-async-test-kit)

(ert-deftest tuned-integration-c1.1-write-registers-and-finishes ()
  "A core write registers one job with the repository and finishes once."
  (let* ((repo (tuned-git-test-repo))
         (key (tuned-git-core-queue-key repo))
         (task nil)
         (original (symbol-function 'tuned-jobs-register)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-jobs-register)
                     (lambda (&rest args)
                       (let* ((plist (if (and (= (length args) 1)
                                              (listp (car args))
                                              (keywordp (caar args)))
                                         (car args)
                                       args))
                              (result (apply original args)))
                         (when (equal (plist-get plist :resource) key)
                           (setq task result))
                         result))))
            (tuned-git-core-enqueue
             (list :root repo :action "add"
                   :attempts '(("add" "untracked.txt")))))
          (should (tuned-async-test-wait-until
                   (lambda ()
                     (and task
                          (memq (tuned-jobs--task-status task) '(done failed))))
                   20))
          (should (eq (tuned-jobs--task-status task) 'done))
          (should (equal (tuned-jobs--task-resource task) key))
          (should (equal (tuned-jobs--task-kind task) 'operation)))
      (tuned-jobs-clear-history)
      (delete-directory repo t))))

(provide 'integration-git-tests)
;;; integration-git-tests.el ends here

(ert-deftest tuned-integration-c1.3-jobs-cancel-stops-a-write ()
  "Cancelling the task from the job registry stops the repository write."
  (let* ((repo (tuned-git-test-repo))
         (key (tuned-git-core-queue-key repo))
         (task nil)
         (original (symbol-function 'tuned-jobs-register)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-jobs-register)
                     (lambda (&rest args)
                       (let* ((plist (if (and (= (length args) 1)
                                              (listp (car args))
                                              (keywordp (caar args)))
                                         (car args)
                                       args))
                              (result (apply original args)))
                         (when (equal (plist-get plist :resource) key)
                           (setq task result))
                         result))))
            (tuned-git-core-enqueue
             (list :root repo :action "sleep"
                   :attempts '(("sleep" "30")))))
          (should (tuned-async-test-wait-until
                   (lambda () (and task (tuned-jobs--running-p task))) 10))
          (should (tuned-jobs-cancel task))
          (should (tuned-async-test-wait-until
                   (lambda () (not (tuned-jobs--running-p task))) 10))
          (should (memq (tuned-jobs--task-status task) '(cancelled done))))
      (tuned-jobs-clear-history)
      (delete-directory repo t))))

(ert-deftest tuned-integration-c1.5-two-views-share-a-key ()
  "Two status buffers for one repository use the same write queue key."
  (let ((repo (tuned-git-test-repo)))
    (unwind-protect
        (progn
          (should (equal (tuned-git-core-queue-key repo)
                         (tuned-git-core-queue-key
                          (file-name-as-directory (expand-file-name "." repo))))))
      (delete-directory repo t))))
