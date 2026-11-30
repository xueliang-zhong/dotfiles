;;; tuned-startup-bench.el --- measure a batch profile start -*- lexical-binding: t; -*-

;; WP5c of doc/quality-test-plan.md.  `tuned bench startup' starts the test
;; profile five times and takes the median of these three numbers.  The
;; budgets are 20% above the committed first measurement.

;;; Code:

(defconst tuned-startup-bench-budgets
  '((init . 0.05)
    (features . 400)
    (load-history . 450))
  "Median budgets for a batch start: seconds, features and loads.")

(defun tuned-startup-bench-metric ()
  "Return (INIT-SECONDS FEATURES LOADS) for this start."
  (list (float-time (time-subtract after-init-time before-init-time))
        (length features)
        (length load-history)))

(defun tuned-startup-bench-print ()
  "Print one metric line for `tuned bench startup'."
  (princ (format "TUNED-STARTUP %S %S %S\n"
                 (float-time (time-subtract after-init-time before-init-time))
                 (length features)
                 (length load-history))))

(defun tuned-startup-bench-print-budgets ()
  "Print the budget alist for the shell command."
  (princ (format "TUNED-STARTUP-BUDGETS %S\n" tuned-startup-bench-budgets)))

(provide 'tuned-startup-bench)
;;; tuned-startup-bench.el ends here
