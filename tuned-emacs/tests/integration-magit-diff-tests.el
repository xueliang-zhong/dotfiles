;;; integration-magit-diff-tests.el --- C7 file-list reference -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  The hunk-level Magit comparison is
;; still open; C7.1 here compares the tuned file lists with git porcelain v2.

;;; Code:

(require 'ert)
(require 'seq)
(require 'tuned-git-core)
(require 'tuned-git-test-kit)

(ert-deftest tuned-integration-c7.1-untracked-list-matches-porcelain ()
  "The untracked paths in the tuned parser match porcelain v2."
  (let ((repo (tuned-git-test-repo)))
    (unwind-protect
        (let* ((entries (tuned-git-core-entries
                         (tuned-git-test-output repo "status" "--porcelain=v1"
                                                "--branch" "-z")))
               (untracked (sort (mapcar #'cdr (nth 2 entries)) #'string<))
               (porcelain (tuned-git-test-porcelain repo))
               (expected (sort (mapcar #'car
                                       (seq-filter
                                        (lambda (entry)
                                          (string= (cadr entry) "??"))
                                        porcelain))
                               #'string<)))
          (should (equal untracked expected)))
      (delete-directory repo t))))

(provide 'integration-magit-diff-tests)
;;; integration-magit-diff-tests.el ends here
