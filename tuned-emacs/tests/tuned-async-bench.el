;;; tuned-async-bench.el --- L6 benchmarks for tuned-async -*- lexical-binding: t; -*-

;; Run: tuned bench async
;; Writes reports/async-bench.json and fails when a budget is broken.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'tuned-async)
(require 'tuned-async-evaluate)

(defconst tuned-async-bench--budgets
  '((start-call-ms . 5.0)
    (throughput-mb-s . 15.0)
    (stall-ms . 50.0))
  "Hard budgets.  A metric above its budget fails the run.")

(defconst tuned-async-bench--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The tests directory, captured while this file is loaded.")

(defun tuned-async-bench--output-file ()
  "Return the file to write, from the environment or the checkout."
  (or (getenv "TUNED_BENCH_OUTPUT")
      (expand-file-name "../reports/async-bench.json"
                        tuned-async-bench--directory)))

(defun tuned-async-bench--wait (proc &optional seconds)
  "Wait for PROC to reach a terminal status, at most SECONDS."
  (let ((deadline (+ (float-time) (or seconds 120))))
    (while (and (tuned-async-live-p proc) (< (float-time) deadline))
      (accept-process-output proc 0.005))
    (unless (eq (tuned-async-status proc) 'done)
      (error "benchmark process did not finish: %S"
             (tuned-async-status proc)))))

(defun tuned-async-bench--percentile (values fraction)
  "Return the FRACTION percentile of the sorted list VALUES."
  (let* ((sorted (sort (copy-sequence values) #'<))
         (index (min (1- (length sorted))
                     (floor (* fraction (length sorted))))))
    (nth index sorted)))

(defun tuned-async-bench-start-true ()
  "Measure 200 cold start-to-end runs of `true'."
  (let (times)
    (dotimes (_ 200)
      (let ((start (float-time))
            (proc (tuned-async-start '("true"))))
        (tuned-async-bench--wait proc)
        (push (* 1000 (- (float-time) start)) times)))
    (list (cons 'start-true-p50-ms
                (tuned-async-bench--percentile times 0.50))
          (cons 'start-true-p99-ms
                (tuned-async-bench--percentile times 0.99)))))

(defun tuned-async-bench-start-call ()
  "Measure the wall time of `tuned-async-start' with 8 MB of :stdin."
  (let ((input (make-string (* 8 1024 1024) ?x))
        times)
    (dotimes (_ 5)
      (let ((start (float-time))
            (proc (tuned-async-start '("true") :stdin input)))
        (push (* 1000 (- (float-time) start)) times)
        (tuned-async-abort proc)
        (accept-process-output nil 0.01)))
    (cons 'start-call-ms (tuned-async-bench--percentile times 0.50))))

(defun tuned-async-bench-throughput ()
  "Measure output throughput and the worst main-thread stall."
  (let* ((size (* 50 1024 1024))
         (stall 0)
         (last (float-time))
         (timer (run-with-timer
                 0.01 0.01
                 (lambda ()
                   (let ((now (float-time)))
                     (setq stall (max stall (* 1000 (- now last 0.01))))
                     (setq last now)))))
         (start (float-time))
         (proc (tuned-async-start
                (list "sh" "-c" (format "yes x | head -c %d" size)))))
    (unwind-protect
        (progn
          (tuned-async-bench--wait proc)
          (let ((seconds (- (float-time) start)))
            (list (cons 'throughput-mb-s (/ (/ size 1024.0 1024.0) seconds))
                  (cons 'stall-ms stall))))
      (cancel-timer timer))))

(defun tuned-async-bench-evaluate ()
  "Measure one evaluate round trip in a fresh child Emacs."
  (let* ((done nil)
         (start (float-time))
         (proc (tuned-async-evaluate
                '(+ 20 22)
                (lambda (p)
                  (setq done (tuned-async-evaluate-result p))))))
    (let ((deadline (+ (float-time) 60)))
      (while (and (not done) (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    (prog1 (cons 'evaluate-ms (* 1000 (- (float-time) start)))
      (kill-buffer (process-buffer proc)))))

(defun tuned-async-bench--failed-budgets (results)
  "Return the budget violations in RESULTS."
  (let (failed)
    (dolist (budget tuned-async-bench--budgets)
      (let ((value (cdr (assq (car budget) results)))
            (limit (cdr budget)))
        (when (and value
                   (if (eq (car budget) 'throughput-mb-s)
                       (< value limit)
                     (> value limit)))
          (push (format "%s is %.2f, budget %.2f"
                        (car budget) value limit)
                failed))))
    (nreverse failed)))

(defun tuned-async-bench-run ()
  "Run every async benchmark and return an alist of results."
  (append
   (list (cons 'emacs emacs-version)
         (cons 'system (symbol-name system-type))
         (cons 'when (format-time-string "%Y-%m-%dT%H:%M:%S%z")))
   (tuned-async-bench-start-true)
   (list (tuned-async-bench-start-call))
   (tuned-async-bench-throughput)
   (list (tuned-async-bench-evaluate))))

;;;###autoload
(defun tuned-async-bench-write (&optional file)
  "Run the benchmarks, write JSON to FILE and fail on a broken budget."
  (let* ((results (tuned-async-bench-run))
         (failed (tuned-async-bench--failed-budgets results))
         (file (or file (tuned-async-bench--output-file))))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert (json-encode
               (mapcar (lambda (cell)
                         (cons (symbol-name (car cell)) (cdr cell)))
                       results))
              "\n"))
    (message "async benchmark: %s" file)
    (if failed
        (progn
          (dolist (line failed) (message "budget broken: %s" line))
          (kill-emacs 1))
      (message "all async budgets hold"))
    results))

(provide 'tuned-async-bench)
;;; tuned-async-bench.el ends here
