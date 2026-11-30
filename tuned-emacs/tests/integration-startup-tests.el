;;; integration-startup-tests.el --- C5 startup and doctor -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration'.

;;; Code:

(require 'ert)
(require 'tuned-doctor)

(ert-deftest tuned-integration-c5.1-doctor-runs-without-load-failures ()
  "A loaded profile has no load failures and the doctor renders a report."
  (should (null (bound-and-true-p tuned-load-failures)))
  (let ((report (tuned-doctor-report)))
    (should (stringp report))
    (should (string-match-p "tuned-emacs" report))
    (should-not (string-match-p "FAIL.*load failures" report))))

(provide 'integration-startup-tests)
;;; integration-startup-tests.el ends here
