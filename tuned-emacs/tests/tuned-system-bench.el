;;; tuned-system-bench.el --- real daemon start benchmark -*- lexical-binding: t; -*-

;; P5 of doc/integration-test-plan.md: `tuned bench system'.  Runs in a
;; batch Emacs through the system kit; TUNED_SYSTEM_PROFILE is the throwaway
;; profile copy made by `start_test_run'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'tuned-system-kit)

(defvar tuned-system-bench-runs 5
  "How many starts to measure.  The first is cold, the rest warm.")

(defvar tuned-system-bench-out
  (expand-file-name "../reports/system-bench.json"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defvar tuned-system-bench-budget
  (expand-file-name "../reports/system-bench-budget.json"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun tuned-system-bench--start ()
  "Start a daemon and return (SECONDS FEATURES LOAD-HISTORY)."
  (let ((start (float-time)))
    (tuned-system-with-emacs (handle)
      (list (- (float-time) start)
            (tuned-system-eval handle '(length features))
            (tuned-system-eval handle '(length load-history))))))

(defun tuned-system-bench--median (numbers)
  "Return the median of NUMBERS."
  (let* ((sorted (sort (copy-sequence numbers) #'<))
         (length (length sorted)))
    (if (zerop length)
        0
      (nth (/ length 2) sorted))))

(defun tuned-system-bench--json ()
  "Measure the starts and return the report as an alist."
  (let (samples)
    (dotimes (_ tuned-system-bench-runs)
      (push (tuned-system-bench--start) samples))
    (setq samples (nreverse samples))
    (let* ((cold (car samples))
           (warm (cdr samples))
           (times (mapcar #'car samples))
           (features (mapcar (lambda (sample) (nth 1 sample)) samples))
           (loads (mapcar (lambda (sample) (nth 2 sample)) samples)))
      (list (cons 'emacs (emacs-version))
            (cons 'when (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t))
            (cons 'cold_seconds (car cold))
            (cons 'warm_seconds (tuned-system-bench--median
                                 (mapcar #'car warm)))
            (cons 'median_seconds (tuned-system-bench--median times))
            (cons 'features (tuned-system-bench--median features))
            (cons 'load_history (tuned-system-bench--median loads))
            (cons 'samples
                  (vconcat (mapcar (lambda (sample)
                                     (list (cons 'seconds (nth 0 sample))
                                           (cons 'features (nth 1 sample))
                                           (cons 'load_history (nth 2 sample))))
                                   samples)))))))

(defun tuned-system-bench--write-json (data path)
  "Write DATA as JSON to PATH."
  (with-temp-file path
    (insert (json-encode data) "\n"))
  path)

(defun tuned-system-bench--read-budget ()
  "Return the committed budget alist, or nil."
  (when (file-readable-p tuned-system-bench-budget)
    (with-temp-buffer
      (insert-file-contents tuned-system-bench-budget)
      (json-read))))

(defun tuned-system-bench-check ()
  "Run the benchmark, write its report and fail on a broken budget."
  (let* ((data (tuned-system-bench--json))
         (budget (tuned-system-bench--read-budget))
         (failed 0))
    (tuned-system-bench--write-json data tuned-system-bench-out)
    (unless budget
      ;; First run: accept the measurement with a 20% headroom and commit it.
      (setq budget
            (list (cons 'cold_seconds
                        (* 1.2 (alist-get 'cold_seconds data)))
                  (cons 'warm_seconds
                        (* 1.2 (alist-get 'warm_seconds data)))
                  (cons 'features
                        (ceiling (* 1.2 (alist-get 'features data))))
                  (cons 'load_history
                        (ceiling (* 1.2 (alist-get 'load_history data))))))
      (tuned-system-bench--write-json budget tuned-system-bench-budget))
    (dolist (key '(cold_seconds warm_seconds features load_history))
      (let ((value (alist-get key data))
            (limit (alist-get key budget)))
        (when (and limit (> value limit))
          (princ (format "system bench: %s is %s, budget %s\n"
                         key value limit))
          (setq failed 1))))
    (princ (format "system bench: cold %.3fs, warm %.3fs, %d features, %d loads\n"
                   (alist-get 'cold_seconds data)
                   (alist-get 'warm_seconds data)
                   (alist-get 'features data)
                   (alist-get 'load_history data)))
    (kill-emacs failed)))

(provide 'tuned-system-bench)
;;; tuned-system-bench.el ends here
