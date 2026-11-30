;;; tuned-coverage.el --- measure one module with testcover -*- lexical-binding: t; -*-

;; WP2 of doc/quality-test-plan.md.  This is a runner, not an ERT suite:
;; `tuned coverage' starts it once per module.  It instruments the module
;; before its suite loads it, runs the quick-tier selector, and writes one
;; JSON object for `tuned coverage' to merge.
;;
;; testcover stores a vector of form results on each definition's
;; `edebug-coverage' property.  `edebug-unknown' means the form never ran;
;; every other value means it did.  These are form marks, not line coverage,
;; and testcover does not instrument every macro.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'testcover)

(defconst tuned-coverage--root
  (file-name-as-directory
   (expand-file-name ".." (file-name-directory
                           (or load-file-name buffer-file-name))))
  "The tuned-emacs directory.")

(defun tuned-coverage--counts ()
  "Return (COVERED . TOTAL) from the current testcover data."
  (let ((covered 0)
        (total 0))
    (dolist (definition edebug-form-data)
      (let ((vector (get (car definition) 'edebug-coverage)))
        (when (vectorp vector)
          (dotimes (index (length vector))
            (cl-incf total)
            (unless (eq (aref vector index) 'edebug-unknown)
              (cl-incf covered))))))
    (cons covered total)))

(defun tuned-coverage--run (module output)
  "Measure MODULE and write its JSON object to OUTPUT.
Return non-nil when the suite passed."
  (let* ((source (expand-file-name (format "lisp/%s.el" module)
                                   tuned-coverage--root))
         (suite (expand-file-name (format "tests/%s-tests.el" module)
                                  tuned-coverage--root)))
    (if (not (file-readable-p suite))
        (progn
          (with-temp-file output
            (insert "{\"measured\":false}\n"))
          t)
      (testcover-start source)
      (load suite nil t)
      (let* ((stats (ert-run-tests-batch
                     '(not (or (tag :stress) (tag :fault) (tag :deep)))))
             (counts (tuned-coverage--counts))
             (covered (car counts))
             (total (cdr counts))
             (percent (if (zerop total) 0.0
                        (* 100.0 (/ (float covered) total))))
             (failed (or (plist-get stats :unexpected)
                         (plist-get stats :failed))))
        (with-temp-file output
          (insert (json-encode
                   (list (cons "covered" covered)
                         (cons "total" total)
                         (cons "percent" (round (* percent 10.0) 10.0))
                         (cons "measured" t)))
                  "\n"))
        (not failed)))))

(let* ((module (or (getenv "TUNED_COVERAGE_MODULE")
                   (error "TUNED_COVERAGE_MODULE is not set")))
       (output (or (getenv "TUNED_COVERAGE_OUTPUT")
                   (error "TUNED_COVERAGE_OUTPUT is not set")))
       (passed (tuned-coverage--run module output)))
  (kill-emacs (if passed 0 1)))

;;; tuned-coverage.el ends here
