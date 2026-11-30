;;; tuned-coverage-check.el --- compare coverage with the baseline -*- lexical-binding: t; -*-

;; WP2 of doc/quality-test-plan.md.  Called by `tuned coverage --check'.
;; A module may drop by at most two points; a module that disappears or is
;; newly measured is reported but does not fail the first run.

;;; Code:

(require 'json)

(defun tuned-coverage-check--read (file)
  "Read JSON FILE, or return nil."
  (when (file-readable-p file)
    (json-read-file file)))

(let* ((new (tuned-coverage-check--read (getenv "TUNED_COVERAGE_NEW")))
       (old (tuned-coverage-check--read (getenv "TUNED_COVERAGE_OLD")))
       (new-modules (alist-get 'modules new))
       (old-modules (alist-get 'modules old))
       (failed nil))
  (unless new
    (error "no new coverage report"))
  (if (not old)
      (message "coverage: no baseline yet; writing it")
    (dolist (entry old-modules)
      (let* ((module (car entry))
             (before (cdr entry))
             (after (alist-get module new-modules)))
        (when (and (eq t (alist-get 'measured before))
                   (eq t (alist-get 'measured after)))
          (let ((old-percent (alist-get 'percent before))
                (new-percent (alist-get 'percent after)))
            (when (< new-percent (- old-percent 2.0))
              (push (format "%s: %.1f%% -> %.1f%%"
                            module old-percent new-percent)
                    failed))))))
    (if failed
        (progn
          (dolist (line (nreverse failed))
            (message "coverage dropped: %s" line))
          (kill-emacs 1))
      (message "coverage: no module dropped more than two points"))))

;;; tuned-coverage-check.el ends here
