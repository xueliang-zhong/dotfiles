;;; tuned-strict-kit.el --- synchronous-call recorder for test daemons -*- lexical-binding: t; -*-

;; M3 of doc/integration-test-plan.md.  Loaded into a test daemon only; it
;; advises the synchronous process functions and records calls made while a
;; command runs or inside a timer.  Nothing here touches `lisp/'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)

(defvar tuned-strict--records nil
  "Calls recorded since the last `tuned-strict-reset'.")

(defvar tuned-strict--advised nil
  "Alist of (FUNCTION . ADVICE) this kit installed.")

(defvar tuned-strict--timer-depth 0
  "Non-zero while a timer function runs.")

(defvar tuned-strict--timer-function nil
  "The function of the timer being run, if any.")

(defvar tuned-strict--installed nil)

(defvar tuned-strict-threshold 0.05
  "Calls at least this long are listed as async candidates.")

(defvar tuned-strict-allowlist nil
  "Entries (COMMAND-OR-TIMER FUNCTION REASON) that may call synchronously.
COMMAND-OR-TIMER is the command symbol, or `t' for any context.  A call
with no matching entry fails a journey or monkey run.")

(defconst tuned-strict-functions
  '(call-process call-process-region process-file process-lines
    shell-command shell-command-to-string url-retrieve-synchronously
    accept-process-output)
  "Functions the recorder advises.")

(defun tuned-strict--summary (args)
  "Return a short printable summary of ARGS."
  (let ((text (format "%S" args)))
    (if (> (length text) 120) (concat (substring text 0 117) "...") text)))

(defun tuned-strict--frames ()
  "Return the first 20 backtrace frames as strings."
  (ignore-errors
    (mapcar (lambda (frame)
              (let ((text (format "%S" frame)))
                (if (> (length text) 160) (substring text 0 160) text)))
            (seq-take (backtrace-frames) 20))))

(defun tuned-strict--record (function args duration)
  "Record a synchronous FUNCTION call with ARGS lasting DURATION."
  (push (list :function function
              :args (tuned-strict--summary args)
              :command this-command
              :timer (and (> tuned-strict--timer-depth 0)
                          tuned-strict--timer-function)
              :duration duration
              :backtrace (tuned-strict--frames))
        tuned-strict--records))

(defun tuned-strict--context-p ()
  "Return non-nil when a recorded call happens in a command or timer."
  (or this-command (> tuned-strict--timer-depth 0)))

(defun tuned-strict--accept-wait-p (args)
  "Return non-nil when ARGS ask `accept-process-output' to wait."
  (let ((seconds (nth 1 args)))
    (and (numberp seconds) (> seconds 0))))

(defun tuned-strict--advise (function)
  "Advise FUNCTION to record synchronous calls."
  (let ((advice
         (lambda (original &rest args)
           (if (and (tuned-strict--context-p)
                    (or (not (eq function 'accept-process-output))
                        (tuned-strict--accept-wait-p args)))
               (let ((start (float-time))
                     (result nil))
                 (unwind-protect
                     (setq result (apply original args))
                   (tuned-strict--record function args
                                         (- (float-time) start)))
                 result)
             (apply original args)))))
    (advice-add function :around advice)
    (push (cons function advice) tuned-strict--advised)))

(defun tuned-strict-install ()
  "Advise the synchronous functions and start recording.
Safe to call twice."
  (unless tuned-strict--installed
    (dolist (function tuned-strict-functions)
      (tuned-strict--advise function))
    (let ((advice
           (lambda (original &rest args)
             (let ((tuned-strict--timer-depth
                    (1+ tuned-strict--timer-depth))
                   (tuned-strict--timer-function (car args)))
               (apply original args)))))
      (advice-add 'timer-event-handler :around advice)
      (push (cons 'timer-event-handler advice) tuned-strict--advised))
    (setq tuned-strict--installed t))
  tuned-strict--installed)

(defun tuned-strict-uninstall ()
  "Remove the kit's advice and stop recording."
  (dolist (entry tuned-strict--advised)
    (ignore-errors (advice-remove (car entry) (cdr entry))))
  (setq tuned-strict--advised nil
        tuned-strict--installed nil))

(defun tuned-strict-reset ()
  "Forget the calls recorded so far."
  (setq tuned-strict--records nil))

(defun tuned-strict-records ()
  "Return the recorded calls, newest first."
  tuned-strict--records)

(defun tuned-strict-allowed-p (record)
  "Return non-nil when RECORD matches `tuned-strict-allowlist'."
  (seq-some (lambda (entry)
              (let ((context (nth 0 entry))
                    (function (nth 1 entry)))
                (and (eq function (plist-get record :function))
                     (or (eq context t)
                         (and (plist-get record :timer)
                              (eq context (plist-get record :timer)))
                         (and (not (plist-get record :timer))
                              (eq context (plist-get record :command)))))))
            tuned-strict-allowlist))

(defun tuned-strict-violations ()
  "Return the recorded calls with no allowlist entry."
  (seq-remove #'tuned-strict-allowed-p tuned-strict--records))

(defun tuned-strict-slow (&optional threshold)
  "Return records lasting at least THRESHOLD seconds, longest first."
  (let ((limit (or threshold tuned-strict-threshold)))
    (sort (seq-filter (lambda (record)
                        (>= (plist-get record :duration) limit))
                      tuned-strict--records)
          (lambda (a b) (> (plist-get a :duration)
                           (plist-get b :duration))))))

(defun tuned-strict-report (path)
  "Write the recorder report to PATH and return PATH."
  (let ((data
         (list (cons 'violations
                     (vconcat (mapcar #'tuned-strict--json
                                      (tuned-strict-violations))))
               (cons 'allowed
                     (vconcat
                      (mapcar #'tuned-strict--json
                              (seq-filter #'tuned-strict-allowed-p
                                          tuned-strict--records))))
               (cons 'slow
                     (vconcat (mapcar #'tuned-strict--json
                                      (tuned-strict-slow))))
               (cons 'allowlist
                     (vconcat
                      (mapcar (lambda (entry)
                                (list (cons 'context
                                            (format "%s" (nth 0 entry)))
                                      (cons 'function
                                            (format "%s" (nth 1 entry)))
                                      (cons 'reason (nth 2 entry))))
                              tuned-strict-allowlist))))))
    (with-temp-file path
      (insert (json-encode data) "\n"))
    path))

(defun tuned-strict--json (record)
  "Return RECORD as an alist for `json-encode'."
  (list (cons 'function (format "%s" (plist-get record :function)))
        (cons 'args (plist-get record :args))
        (cons 'command (format "%s" (or (plist-get record :command) "")))
        (cons 'timer (format "%s" (or (plist-get record :timer) "")))
        (cons 'duration (plist-get record :duration))
        (cons 'backtrace (plist-get record :backtrace))))

(provide 'tuned-strict-kit)
;;; tuned-strict-kit.el ends here
