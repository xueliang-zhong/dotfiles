;;; tuned-perf-trace-tests.el --- ERT tests for tuned-perf-trace -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-perf-trace-tests.el \
;;        -f ert-run-tests-batch-and-exit
;; Each test records into its own temporary folder.  Tests that use timers
;; and processes wait for them, as the real recorder does.

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'tuned-perf-trace)
(require 'tuned-async)
(require 'tuned-completion)

;; The recorder only needs pyim's four entry points.  Replace them with
;; stubs even when the real package is installed: the test must not enter the
;; interactive input loop, whether it runs alone or with the profile's
;; packages activated.
(require 'pyim nil t)
(defvar pyim-process--candidates nil)
(defun pyim-input-method (&rest _) t)
(defun pyim-process-run () nil)
(defun pyim-page--refresh (&rest _) nil)
(defun pyim-select-word (&rest _) nil)
(provide 'pyim)

(defun xlpt--wait (pred &optional seconds)
  "Run the event loop until PRED returns non-nil, or SECONDS pass."
  (let ((end (+ (float-time) (or seconds 5))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun xlpt--wait-idle (pred &optional seconds)
  "Wait for PRED while letting idle timers run, for at most SECONDS."
  (let ((end (+ (float-time) (or seconds 5))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall pred)))

(defmacro xlpt--with-recording (var &rest body)
  "Run BODY while a recording writes into VAR, a temporary folder.
The recording is stopped and all instrumentation is removed afterwards,
even when BODY fails."
  (declare (indent 1))
  `(let* ((,var (file-name-as-directory (make-temp-file "tuned-perf-test-" t)))
          (tuned-perf-trace-directory ,var)
          (tuned-perf-marker-file (expand-file-name "recording.eld" ,var))
          (tuned-perf-trace-max-seconds 30)
          (tuned-perf-trace-ring-size 100000)
          (tuned-perf-trace-record-names t)
          (tuned-perf--traced-functions nil)
          (xlpt--saved-mode-string
           (and (boundp 'global-mode-string)
                (default-value 'global-mode-string))))
     (unwind-protect
         (progn ,@body)
       (when tuned-perf--recording
         (ignore-errors (tuned-perf--stop)))
       (tuned-perf--uninstall-all)
       (setq tuned-perf--recording nil)
       (tuned-perf--reset-state)
       (when (boundp 'global-mode-string)
         (set-default 'global-mode-string xlpt--saved-mode-string))
       (ignore-errors (delete-directory ,var t)))))

(defun xlpt--read (file)
  "Parse the trace FILE into hash tables."
  (with-temp-buffer
    (insert-file-contents file)
    (json-parse-string (buffer-string) :object-type 'hash-table)))

(defun xlpt--events (trace)
  "Return the trace events of TRACE as a list."
  (append (gethash "traceEvents" trace) nil))

(defun xlpt--find (trace &rest fields)
  "Return the first event of TRACE whose FIELDS (key value ...) all match.
FIELD values are compared with `equal'."
  (seq-find (lambda (event)
              (cl-loop for (key value) on fields by #'cddr
                       always (equal value (gethash key event))))
            (xlpt--events trace)))

(defun xlpt--arg (event key)
  "Return KEY from EVENT's args object."
  (let ((args (gethash "args" event)))
    (and args (gethash key args))))

(defun xlpt--ring-event (ring-name &optional category)
  "Return the ring event named RING-NAME, in CATEGORY when given, or nil."
  (seq-find (lambda (event)
              (and (equal (aref event 1) ring-name)
                   (or (null category) (equal (aref event 2) category))))
            (tuned-perf--events)))

(defun xlpt--timer-ran ()
  "Marker a test timer sets when it runs."
  (setq xlpt--timer-ran t))

(defvar xlpt--timer-ran nil
  "Non-nil when the test timer has run.")

(defun xlpt--idle-timer-ran ()
  "Marker an idle test timer sets when it runs."
  (setq xlpt--idle-timer-ran t))

(defvar xlpt--idle-timer-ran nil
  "Non-nil when the idle test timer has run.")

(defun xlpt--boom ()
  "A function that raises an error, for tracing tests."
  (error "tuned-perf test boom"))

(defun xlpt--callee ()
  "A traced function called by another traced function.")

(defun xlpt--caller ()
  "A traced function that calls another traced function."
  (xlpt--callee))

(defun xlpt--span-error ()
  "Run a with-span body that raises, for the non-local exit test."
  (tuned-perf-with-span "span error"
    (error "span boom")))

;;; ============================================================
;;; Lifecycle
;;; ============================================================

(ert-deftest tuned-perf-trace-leaves-no-instrumentation ()
  "Starting and stopping restores hooks, advice, timers and process functions."
  (let ((pre (copy-sequence pre-command-hook))
        (post (copy-sequence post-command-hook))
        (gc (copy-sequence post-gc-hook))
        (redisplay (copy-sequence pre-redisplay-functions))
        (state (copy-sequence window-state-change-functions))
        (size (copy-sequence window-size-change-functions))
        (buffer-change (copy-sequence window-buffer-change-functions))
        (scroll (copy-sequence window-scroll-functions))
        (state-hook (copy-sequence window-state-change-hook))
        (buffer (generate-new-buffer " *tuned-perf-test-proc*"))
        process filter sentinel)
    (unwind-protect
        (progn
          (setq process (make-process
                         :name "tuned-perf-test-idle"
                         :command '("sleep" "5")
                         :buffer buffer
                         :filter (lambda (_process _chunk) nil)
                         :sentinel (lambda (_process _event) nil)))
          (setq filter (process-filter process)
                sentinel (process-sentinel process))
          (xlpt--with-recording _directory
            (tuned-perf-trace-start)
            (should tuned-perf--recording)
            ;; Starting again only reports; it does not restart.
            (let ((started tuned-perf--t0))
              (tuned-perf-trace-start)
              (should (= started tuned-perf--t0)))
            (should (tuned-perf-trace-stop))
            (should-not (tuned-perf-trace-stop)))
          (should (equal pre pre-command-hook))
          (should (equal post post-command-hook))
          (should (equal gc post-gc-hook))
          (should (equal redisplay pre-redisplay-functions))
          (should (equal state window-state-change-functions))
          (should (equal size window-size-change-functions))
          (should (equal buffer-change window-buffer-change-functions))
          (should (equal scroll window-scroll-functions))
          (should (equal state-hook window-state-change-hook))
          (should-not tuned-perf--frame)
          (should-not tuned-perf--frame-timer)
          (should-not tuned-perf--redisplay-phase)
          (should-not (advice-member-p #'tuned-perf--timer-advice
                                       'timer-event-handler))
          (should-not (advice-member-p #'tuned-perf--jit-lock-around
                                       'jit-lock-function))
          (should-not (advice-member-p #'tuned-perf--async-around
                                       'tuned-async-start))
          (should-not (advice-member-p #'tuned-perf--pyim-input-around
                                       'pyim-input-method))
          (should-not (advice-member-p #'tuned-perf--pyim-run-around
                                       'pyim-process-run))
          (should-not tuned-perf--process-scan-timer)
          (should-not tuned-perf--auto-stop-timer)
          (should (eq filter (process-filter process)))
          (should (eq sentinel (process-sentinel process))))
      (when (process-live-p process)
        (delete-process process))
      (kill-buffer buffer))))

(ert-deftest tuned-perf-trace-start-failure-rolls-back ()
  "A failure halfway through start removes what was already installed."
  (let ((pre (copy-sequence pre-command-hook))
        (post (copy-sequence post-command-hook)))
    (cl-letf (((symbol-function 'tuned-perf--install-auto-stop)
               (lambda (&rest _) (error "simulated start failure"))))
      (should-error (tuned-perf-trace-start) :type 'error))
    (should-not tuned-perf--recording)
    (should-not tuned-perf--installed)
    (should-not tuned-perf--ring)
    (should-not tuned-perf--process-scan-timer)
    (should-not tuned-perf--auto-stop-timer)
    (should (equal pre pre-command-hook))
    (should (equal post post-command-hook))
    (should-not (advice-member-p #'tuned-perf--timer-advice
                                 'timer-event-handler))))

(ert-deftest tuned-perf-trace-stops-itself-at-the-time-limit ()
  "The time limit stops the recording, writes the file and unwraps everything."
  (xlpt--with-recording directory
    (let ((tuned-perf-trace-max-seconds 0.2))
      (tuned-perf-trace-start)
      (should (xlpt--wait
               (lambda () (not tuned-perf--recording)) 3))
      (should tuned-perf--last-file)
      (should (file-exists-p tuned-perf--last-file))
      (should (string-prefix-p directory tuned-perf--last-file))
      (should-not (advice-member-p #'tuned-perf--timer-advice
                                   'timer-event-handler))
      (should-not tuned-perf--auto-stop-timer))))

(ert-deftest tuned-perf-trace-file-is-private ()
  "A trace holds names, so the written file is mode 0600."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((file (tuned-perf-trace-stop)))
      (should (file-exists-p file))
      (should (= (logand (file-modes file) #o777) #o600)))))

;;; ============================================================
;;; Commands, timers, GC and processes
;;; ============================================================

(ert-deftest tuned-perf-trace-records-a-command-without-keys ()
  "A command becomes an X event named after it, with no key sequence."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--command))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (let ((event (xlpt--ring-event "xlpt--command" "commands")))
      (should event)
      (should (equal "X" (aref event 0)))
      (should (>= (aref event 4) 0))
      (should (equal "fundamental-mode" (plist-get (aref event 6) :mode)))
      (should (plist-get (aref event 6) :buffer))
      (should-not (plist-member (aref event 6) :keys))
      (should-not (plist-member (aref event 6) :key)))
    (let* ((file (tuned-perf-trace-stop))
           (event (xlpt--find
                   (xlpt--read file)
                   "ph" "X" "name" "xlpt--command" "cat" "commands")))
      (should event)
      (should (equal "commands" (gethash "cat" event)))
      (should-not (gethash "keys" (gethash "args" event))))))

(ert-deftest tuned-perf-trace-names-every-key-safely ()
  "Every key gets a class, and a typed character is not written as itself."
  (should (equal '("char" :class "char") (tuned-perf--key-info (vector ?a))))
  (should (equal '("C-a" :class "named") (tuned-perf--key-info (vector ?\C-a))))
  (should (equal '("RET" :class "named") (tuned-perf--key-info (vector 'return))))
  (should (equal '("C-x C-s" :class "named" :sequence 2)
                 (tuned-perf--key-info (vector ?\C-x ?\C-s))))
  (should (equal '("text" :class "text" :text t)
                 (tuned-perf--key-info (vector ?\中))))
  (should-not (tuned-perf--key-info []))
  ;; Opting in records the characters themselves.
  (let ((tuned-perf-trace-key-detail 'name))
    (should (equal "a" (car (tuned-perf--key-info (vector ?a)))))
    (should (equal "\中" (car (tuned-perf--key-info (vector ?\中)))))))

(ert-deftest tuned-perf-trace-records-a-key-for-every-command ()
  "A printable key and a named one each write one instant on the keys track."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'self-insert-command)
          (last-command-event ?x))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (let ((this-command 'newline)
          (last-command-event 'return))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (let ((keys (seq-filter (lambda (event)
                              (and (equal "i" (aref event 0))
                                   (equal "keys" (aref event 2))))
                            (tuned-perf--events))))
      (should (= 2 (length keys)))
      (should (equal "key char" (aref (nth 0 keys) 1)))
      (should (equal 13 (aref (nth 0 keys) 5)))
      (should (equal "self-insert-command"
                     (plist-get (aref (nth 0 keys) 6) :command)))
      (should (equal "key RET" (aref (nth 1 keys) 1)))
      (should (equal "newline" (plist-get (aref (nth 1 keys) 6) :command))))
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (event (xlpt--find trace "ph" "i" "cat" "keys"))
           (track (xlpt--find trace "ph" "M" "tid" 13)))
      (should event)
      (should (equal "keys" (gethash "name" (gethash "args" track))))
      (should (string-prefix-p directory file)))))

(defun xlpt--slow-timer ()
  "A timer body that takes about 20 ms, like a slow refresh."
  (accept-process-output nil 0.02))

(ert-deftest tuned-perf-trace-says-what-a-key-waited-behind ()
  "A key taken right after a long slice names that slice.
Emacs does not read input while the slice runs, so the key was queued
behind it; the timestamp is when Emacs took the key, not when it was typed."
  (xlpt--with-recording _directory
    ;; `commands` installs the hooks; `gc` and `redisplay` stay off so only the
    ;; slow timer can be the busy slice before the key.
    (let ((tuned-perf-trace-categories '(main keys timers commands)))
      (tuned-perf-trace-start)
      (let ((timer (run-at-time 60 nil #'xlpt--slow-timer)))
        (unwind-protect (timer-event-handler timer)
          (cancel-timer timer)))
      (let ((this-command 'xlpt--after-slow)
            (last-command-event ?a))
        (run-hooks 'pre-command-hook)
        (run-hooks 'post-command-hook))
      (let* ((keys (seq-filter (lambda (event)
                                 (equal "keys" (aref event 2)))
                               (tuned-perf--events)))
             (key (car keys)))
        (should (= 1 (length keys)))
        (should (equal "xlpt--slow-timer"
                       (plist-get (aref key 6) :busiest)))
        (should (>= (plist-get (aref key 6) :busiest-ms) 15)))
      ;; A key that comes long after the work names nothing.
      (accept-process-output nil 0.05)
      (let ((this-command 'xlpt--later)
            (last-command-event ?b))
        (run-hooks 'pre-command-hook)
        (run-hooks 'post-command-hook))
      (let ((keys (seq-filter (lambda (event)
                                (equal "keys" (aref event 2)))
                              (tuned-perf--events))))
        (should (= 2 (length keys)))
        (should-not (plist-member (aref (nth 1 keys) 6) :busiest)))
      (tuned-perf-trace-stop))))

(ert-deftest tuned-perf-trace-records-timers-and-idle-timers ()
  "Named timers get X events, and idle timers say so."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (setq xlpt--timer-ran nil
          xlpt--idle-timer-ran nil)
    (run-at-time 0 nil #'xlpt--timer-ran)
    (should (xlpt--wait (lambda () xlpt--timer-ran) 3))
    ;; Batch Emacs never becomes idle, so an idle timer is fired directly;
    ;; its advice sees the idle delay just as it would in a real session.
    (let ((idle-timer (run-with-idle-timer 30 nil #'xlpt--idle-timer-ran)))
      (unwind-protect
          (progn
            (timer-event-handler idle-timer)
            (should xlpt--idle-timer-ran))
        (cancel-timer idle-timer)))
    (let ((event (xlpt--ring-event "xlpt--timer-ran" "timers"))
          (idle (xlpt--ring-event "xlpt--idle-timer-ran" "timers")))
      (should event)
      (should (equal "timers" (aref event 2)))
      (should-not (eq t (plist-get (aref event 6) :idle)))
      (should idle)
      (should (eq t (plist-get (aref idle 6) :idle))))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-records-garbage-collection ()
  "A garbage collection becomes an X event with a non-negative duration."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (garbage-collect)
    (let ((event (seq-find (lambda (event)
                             (equal "gc" (aref event 2)))
                           (tuned-perf--events))))
      (should event)
      (should (equal "gc" (aref event 1)))
      (should (>= (aref event 4) 0))
      (should (plist-get (aref event 6) :gcs-done)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-records-process-filters ()
  "A process existing at start has its filter measured and restored."
  (xlpt--with-recording _directory
    (let* ((buffer (generate-new-buffer " *tuned-perf-test-out*"))
           (process (make-process
                     :name "tuned-perf-test-proc"
                     :command '("sh" "-c" "sleep 0.2; printf hi")
                     :buffer buffer
                     :filter #'ignore
                     :sentinel #'ignore))
           (filter (process-filter process))
           (sentinel (process-sentinel process)))
      (unwind-protect
          (progn
            (tuned-perf-trace-start)
            (should (xlpt--wait
                     (lambda () (not (process-live-p process))) 3))
            (let ((event (xlpt--ring-event
                          "filter tuned-perf-test-proc" "processes")))
              (should event)
              (should (= 2 (plist-get (aref event 6) :bytes)))
              (should-not (plist-member (aref event 6) :output))
              (should-not (plist-member (aref event 6) :chunk)))
            (tuned-perf-trace-stop)
            (should (eq filter (process-filter process)))
            (should (eq sentinel (process-sentinel process))))
        (when (process-live-p process) (delete-process process))
        (kill-buffer buffer)))))

(ert-deftest tuned-perf-trace-finds-processes-created-while-recording ()
  "The scan wraps a process created after the recording started."
  (xlpt--with-recording _directory
    (let ((tuned-perf-trace-process-scan-interval 0.05)
          (buffer (generate-new-buffer " *tuned-perf-test-new-out*"))
          process)
      (unwind-protect
          (progn
            (tuned-perf-trace-start)
            (setq process (make-process
                           :name "tuned-perf-test-new-proc"
                           :command '("sh" "-c" "sleep 0.3; printf hi")
                           :buffer buffer
                           :filter #'ignore
                           :sentinel #'ignore))
            ;; One scan runs before the process writes its output.
            (accept-process-output nil 0.15)
            (should (xlpt--wait
                     (lambda () (not (process-live-p process))) 3))
            (should (xlpt--ring-event
                     "filter tuned-perf-test-new-proc" "processes"))
            (tuned-perf-trace-stop))
        (when (process-live-p process) (delete-process process))
        (kill-buffer buffer)))))

(ert-deftest tuned-perf-trace-records-no-memory-counters ()
  "GC and the scan timer no longer write memory counter events."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (garbage-collect)
    (tuned-perf--scan)
    (should-not (xlpt--ring-event "memory"))
    (should-not (seq-find (lambda (event)
                            (equal "counters" (aref event 2)))
                          (tuned-perf--events)))
    (tuned-perf-trace-stop)))

;;; ============================================================
;;; Redisplay frames
;;; ============================================================

(ert-deftest tuned-perf-trace-records-a-redisplay-frame ()
  "A redisplay becomes a frame span with its windows, jank and a counter."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (run-hook-with-args 'pre-redisplay-functions (selected-window))
    (should tuned-perf--frame)
    (should (xlpt--wait-idle (lambda () (null tuned-perf--frame)) 3))
    (let ((frame (xlpt--ring-event "redisplay frame"))
          (counter (seq-find
                    (lambda (event)
                      (and (equal "C" (aref event 0))
                           (equal "redisplay frame" (aref event 1))))
                    (tuned-perf--events))))
      (should frame)
      (should (equal "redisplay" (aref frame 2)))
      (should (>= (aref frame 4) 0))
      (should (= 1 (plist-get (aref frame 6) :windows)))
      (should (plist-member (aref frame 6) :jank))
      (should counter)
      (should (numberp (plist-get (aref counter 6) :ms)))
      (should-not (plist-member (aref counter 6) :jank)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-stop-closes-an-open-frame ()
  "Stopping while a frame is open records it once, marked cut."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (run-hook-with-args 'pre-redisplay-functions (selected-window))
    (should tuned-perf--frame)
    (let* ((file (tuned-perf-trace-stop))
           (event (xlpt--find (xlpt--read file)
                              "ph" "X" "name" "redisplay frame")))
      (should-not tuned-perf--frame)
      (should-not tuned-perf--frame-timer)
      (should event)
      (should (eq t (xlpt--arg event "cut")))
      (should (string-prefix-p directory file)))))

(ert-deftest tuned-perf-trace-coalesces-fast-frames ()
  "Frames closer than the minimum interval are merged into the next one."
  (xlpt--with-recording directory
    (let ((tuned-perf-trace-frame-min-interval 0.05)
          ;; This test drives frames by hand; a real session clears the echo
          ;; with the next command, timer or process callback.
          (tuned-perf-trace-frame-echo-suppression nil))
      (tuned-perf-trace-start)
      ;; The first frame is always recorded.
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (tuned-perf--redisplay-frame-end)
      ;; Three fast frames and their detail spans are coalesced away.
      (dotimes (_ 3)
        (run-hook-with-args 'pre-redisplay-functions (selected-window))
        (run-hook-with-args 'window-scroll-functions (selected-window) 1)
        (tuned-perf--redisplay-frame-end))
      (should (= 1 tuned-perf--recorded-frame-count))
      (should (= 3 tuned-perf--coalesced-pending))
      (should-not (xlpt--ring-event "window-scroll"))
      ;; Pretend the last recorded frame was 100 ms ago, then record another.
      (setq tuned-perf--last-recorded-frame-start
            (- (tuned-perf--elapsed) 100000))
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (run-hook-with-args 'window-scroll-functions (selected-window) 1)
      (tuned-perf--redisplay-frame-end)
      (let ((frames (seq-filter
                     (lambda (event)
                       (and (equal "X" (aref event 0))
                            (equal "redisplay frame" (aref event 1))))
                     (tuned-perf--events))))
        (should (= 2 (length frames)))
        (should (= 3 (plist-get (aref (nth 1 frames) 6) :coalesced)))
        (should (= 2 tuned-perf--recorded-frame-count))
        (should (= 3 tuned-perf--coalesced-count))
        (should (= 5 tuned-perf--frame-count))
        (should (xlpt--ring-event "window-scroll")))
      (let* ((file (tuned-perf-trace-stop))
             (metadata (gethash "metadata" (xlpt--read file))))
        (should (= 2 (gethash "redisplay-recorded-frames" metadata)))
        (should (= 3 (gethash "redisplay-coalesced-frames" metadata)))
        (should (string-prefix-p directory file))))))

(ert-deftest tuned-perf-trace-marks-each-redisplayed-window ()
  "Detail mode marks a window once per frame, and can be turned off."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (let ((window (selected-window)))
      (run-hook-with-args 'pre-redisplay-functions window)
      (run-hook-with-args 'pre-redisplay-functions window)
      (should (= 1 (tuned-perf--frame-windows tuned-perf--frame)))
      (tuned-perf--redisplay-frame-end)
      (let ((marks (seq-filter
                    (lambda (event)
                      (and (equal "i" (aref event 0))
                           (equal "redisplay" (aref event 2))))
                    (tuned-perf--events))))
        (should (= 1 (length marks)))
        (should (string-prefix-p "redisplay " (aref (car marks) 1)))
        (should (plist-get (aref (car marks) 6) :buffer))
        (should (eq t (plist-get (aref (car marks) 6) :selected)))
        (should (integerp (plist-get (aref (car marks) 6) :width)))))
    ;; With detail off, only the frame span remains.
    (let ((tuned-perf-trace-redisplay-detail nil)
          (tuned-perf-trace-frame-echo-suppression nil))
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (tuned-perf--redisplay-frame-end))
    (let ((marks (seq-filter
                  (lambda (event)
                    (and (equal "i" (aref event 0))
                         (equal "redisplay" (aref event 2))))
                  (tuned-perf--events))))
      (should (= 1 (length marks))))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-records-redisplay-phases ()
  "Window change and scroll hooks are spans inside the frame."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (run-hook-with-args 'window-size-change-functions (selected-frame))
    (run-hook-with-args 'window-scroll-functions (selected-window) 1)
    (tuned-perf--redisplay-frame-end)
    (let ((size (xlpt--ring-event "window-size-change"))
          (scroll (xlpt--ring-event "window-scroll"))
          (frame (xlpt--ring-event "redisplay frame")))
      (should size)
      (should (equal "redisplay" (aref size 2)))
      (should scroll)
      (should (plist-get (aref scroll 6) :buffer))
      (should (plist-get (aref frame 6) :resized))
      (should (plist-get (aref frame 6) :scrolled)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-marks-a-janky-frame ()
  "A frame over the budget gets a `^' event, and the summary counts it."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (run-hook-with-args 'pre-redisplay-functions (selected-window))
    (setf (tuned-perf--frame-start tuned-perf--frame)
          (- (tuned-perf--elapsed) 50000))
    (tuned-perf--redisplay-frame-end)
    (should (= 1 tuned-perf--jank-count))
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (event (xlpt--find trace "ph" "X" "name" "redisplay frame"))
           (caret (xlpt--find trace "ph" "i" "name" "^"))
           (counter (xlpt--find trace "ph" "C" "name" "redisplay frame"))
           (metadata (gethash "metadata" trace)))
      (should (eq t (xlpt--arg event "jank")))
      (should caret)
      (should (= 5 (gethash "tid" caret)))
      (should (> (xlpt--arg caret "frame-ms") 16))
      (should-not (xlpt--arg counter "jank"))
      (should (= 1 (gethash "redisplay-jank-frames" metadata)))
      (should (> (gethash "redisplay-max-frame-ms" metadata) 16)))))

(ert-deftest tuned-perf-trace-measures-frame-latency ()
  "A frame records how long the key, the command and post-command took."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (let ((last-command-event 'return)
          (this-command 'xlpt--latency-command))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (run-hook-with-args 'pre-redisplay-functions (selected-window))
    (tuned-perf--redisplay-frame-end)
    (let ((frame (xlpt--ring-event "redisplay frame")))
      (should (plist-member (aref frame 6) :key-latency-ms))
      (should (plist-member (aref frame 6) :command-latency-ms))
      (should (plist-member (aref frame 6) :after-command-ms))
      (should (>= (plist-get (aref frame 6) :key-latency-ms) 0)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-ignores-the-frame-echo ()
  "The redisplay a frame timer causes is not measured as another frame."
  (xlpt--with-recording _directory
    (let ((tuned-perf-trace-frame-min-interval 0))
      (tuned-perf-trace-start)
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (tuned-perf--redisplay-frame-end)
      (should (= 1 tuned-perf--recorded-frame-count))
      ;; Emacs redisplays right after any timer; that is the tracer's echo.
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (should-not tuned-perf--frame)
      (should (= 1 tuned-perf--echo-count))
      ;; Still the same echo, however many windows redisplay in that pass.
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (should-not tuned-perf--frame)
      ;; A command clears the flag; the frame it ends with is the user's.
      (let ((this-command 'xlpt--echo-command))
        (run-hooks 'pre-command-hook)
        (run-hooks 'post-command-hook))
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (should tuned-perf--frame)
      (tuned-perf--redisplay-frame-end)
      (should (= 2 tuned-perf--recorded-frame-count))
      (let* ((file (tuned-perf-trace-stop))
             (metadata (gethash "metadata" (xlpt--read file))))
        (should (= 2 (gethash "redisplay-echo-frames" metadata)))))))

;;; ------------------------------------------------------------
;;; The main band
;;; ------------------------------------------------------------

(defun xlpt--band ()
  "Return the main-band events in the ring, oldest first."
  (seq-filter (lambda (event) (equal "main" (aref event 2)))
              (tuned-perf--events)))

(defun xlpt--band-names ()
  "Return the names of the main-band events in the ring, oldest first."
  (mapcar (lambda (event) (aref event 1)) (xlpt--band)))

(defun xlpt--band-of (trace)
  "Return the main-band events of the parsed TRACE, in file order."
  (seq-filter (lambda (event) (equal "main" (gethash "cat" event)))
              (xlpt--events trace)))

(defun xlpt--band-names-of (trace)
  "Return the names of the main-band events of the parsed TRACE."
  (mapcar (lambda (event) (gethash "name" event)) (xlpt--band-of trace)))

(ert-deftest tuned-perf-trace-band-shows-one-activity-at-a-time ()
  "A command is the only slice; the time around it is left blank."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (accept-process-output nil 0.01)
    (let ((this-command 'xlpt--band-command))
      (run-hooks 'pre-command-hook)
      (accept-process-output nil 0.01)
      (run-hooks 'post-command-hook))
    ;; Idle writes no event at all, so it cannot be selected in Perfetto.
    (should (equal '("xlpt--band-command") (xlpt--band-names)))
    (should (> tuned-perf--main-idle 10000))
    (let ((command (car (last (xlpt--band)))))
      (should (equal "X" (aref command 0)))
      (should (equal "command" (plist-get (aref command 6) :kind)))
      (should (>= (aref command 4) 10000))
      (should (equal "fundamental-mode"
                     (plist-get (aref command 6) :mode))))
    (should-not (seq-find (lambda (event) (equal "idle" (aref event 1)))
                          (tuned-perf--events)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-band-slices-never-overlap ()
  "Slices do not overlap; the hole between them is the idle time."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--band-first))
      (run-hooks 'pre-command-hook)
      (accept-process-output nil 0.01)
      (run-hooks 'post-command-hook))
    (accept-process-output nil 0.01)
    (let ((this-command 'xlpt--band-second))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (accept-process-output nil 0.01)
    (let* ((file (tuned-perf-trace-stop))
           (bands (xlpt--band-of (xlpt--read file))))
      (should (equal '("xlpt--band-first" "xlpt--band-second")
                     (mapcar (lambda (event) (gethash "name" event)) bands)))
      (cl-loop for (first second) on bands
               while second
               do (progn
                    (should (<= (+ (gethash "ts" first) (gethash "dur" first))
                                (gethash "ts" second)))
                    ;; The 10 ms between the two commands is a gap, not a slice.
                    (should (> (- (gethash "ts" second)
                                  (+ (gethash "ts" first)
                                     (gethash "dur" first)))
                               5000)))))))

(ert-deftest tuned-perf-trace-band-suspends-the-caller ()
  "A timer that runs inside a command is its own slice, then the command resumes."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--band-outer))
      (run-hooks 'pre-command-hook)
      ;; A timer due in a minute, run by hand: what a timer read inside
      ;; `accept-process-output' does to a command.
      (let ((timer (run-at-time 60 nil #'xlpt--timer-ran)))
        (unwind-protect
            (timer-event-handler timer)
          (cancel-timer timer)))
      (run-hooks 'post-command-hook))
    (should (equal '("xlpt--band-outer" "xlpt--timer-ran" "xlpt--band-outer")
                   (xlpt--band-names)))
    (let ((slices (xlpt--band)))
      (should (> (aref (nth 1 slices) 4) -1))
      (should (equal "timer" (plist-get (aref (nth 1 slices) 6) :kind)))
      (should (equal "command" (plist-get (aref (nth 2 slices) 6) :kind))))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-band-splits-around-gc ()
  "A collection interrupts the command on the band, then the command resumes."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--band-before-gc))
      (run-hooks 'pre-command-hook)
      (garbage-collect)
      (run-hooks 'post-command-hook))
    (let ((names (xlpt--band-names)))
      (should (equal "xlpt--band-before-gc" (car names)))
      (should (equal "xlpt--band-before-gc" (car (last names))))
      (should (member "gc" names))
      (should (seq-find (lambda (event)
                          (equal "gc" (plist-get (aref event 6) :kind)))
                        (xlpt--band))))
    (tuned-perf-trace-stop)))

(defun xlpt--frame-inside-timer ()
  "Open a redisplay frame, as a timer that shows a posframe does."
  (run-hook-with-args 'pre-redisplay-functions (selected-window)))

(ert-deftest tuned-perf-trace-band-survives-a-frame-inside-a-timer ()
  "A redisplay inside a timer does not leave the timer's slice open.
The frame it opens is cut when the timer ends, and its own later close is
a no-op, so the timer cannot be resurrected over the idle time after it."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((timer (run-at-time 60 nil #'xlpt--frame-inside-timer)))
      (unwind-protect (timer-event-handler timer)
        (cancel-timer timer)))
    ;; The timer is split around the frame it opened; the frame covers the
    ;; rest of the timer, and neither is left open after it.
    (should (equal '("xlpt--frame-inside-timer" "redisplay")
                   (xlpt--band-names)))
    (tuned-perf--redisplay-frame-end)
    (accept-process-output nil 0.02)
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (metadata (gethash "metadata" trace)))
      (should (> (gethash "main-idle-ms" metadata)
                 (gethash "main-busy-ms" metadata)))
      (should (string-prefix-p directory file)))))

(ert-deftest tuned-perf-trace-band-survives-a-frame-outliving-its-command ()
  "A frame still open when its command ends does not stretch the command.
This is what a command that redisplays inside itself looks like, and what
used to make one anonymous command cover whole seconds of idle time."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--band-owner))
      (run-hooks 'pre-command-hook)
      (run-hook-with-args 'pre-redisplay-functions (selected-window))
      (should tuned-perf--frame)
      (run-hooks 'post-command-hook)
      ;; The frame's timer fires only after the command has returned.
      (tuned-perf--redisplay-frame-end))
    (accept-process-output nil 0.02)
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (metadata (gethash "metadata" trace)))
      ;; The command is split around the frame, and neither covers the idle
      ;; time that follows.
      (should (equal '("xlpt--band-owner" "redisplay")
                     (xlpt--band-names-of trace)))
      (should (> (gethash "main-idle-ms" metadata)
                 (gethash "main-busy-ms" metadata)))
      (should (string-prefix-p directory file)))))

(ert-deftest tuned-perf-trace-names-why-a-command-is-anonymous ()
  "A key bound to a lambda says so instead of leaving a bare label."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (let ((this-command (lambda () (interactive))))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (let ((event (xlpt--ring-event "(anonymous command)" "commands")))
      (should event)
      (should (equal "lambda" (plist-get (aref event 6) :command-type))))
    (let ((this-command nil))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (let ((event (xlpt--ring-event "(no command)" "commands")))
      (should event)
      (should (equal "none" (plist-get (aref event 6) :command-type))))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-band-counts-the-tail-when-stopping ()
  "Stopping closes the last slice and counts the idle tail in the summary."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--band-tail))
      (run-hooks 'pre-command-hook)
      (accept-process-output nil 0.02)
      (run-hooks 'post-command-hook))
    (accept-process-output nil 0.005)
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (metadata (gethash "metadata" trace))
           (bands (xlpt--band-of trace))
           (tail (car (last bands))))
      (should (equal '("xlpt--band-tail") (xlpt--band-names-of trace)))
      (should (equal 1 (length bands)))
      (should-not (gethash "cname" tail))
      (should (> (gethash "main-busy-ms" metadata) 10))
      (should (> (gethash "main-idle-ms" metadata) 0))
      (should (= 1 (gethash "main-blocks" metadata)))
      (should (equal "xlpt--band-tail"
                     (gethash "main-longest-block" metadata)))
      (should (string-prefix-p directory file)))))

(ert-deftest tuned-perf-trace-band-can-be-turned-off ()
  "Without the `main' category the band writes nothing."
  (xlpt--with-recording directory
    (let ((tuned-perf-trace-categories '(commands)))
      (tuned-perf-trace-start)
      (let ((this-command 'xlpt--band-off))
        (run-hooks 'pre-command-hook)
        (run-hooks 'post-command-hook))
      (accept-process-output nil 0.01)
      (let ((file (tuned-perf-trace-stop)))
        (should-not (xlpt--band-of (xlpt--read file)))))))

;;; ============================================================
;;; tuned-async and user-named functions
;;; ============================================================

(ert-deftest tuned-perf-trace-records-tuned-async-jobs ()
  "An tuned-async job has one b and one e event with the same id."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (with-temp-buffer
      (let (done)
        (tuned-async-run :command '("sh" "-c" "printf hi")
                      :name "tuned-perf-test-async"
                      :on-done (lambda (_output _code) (setq done t)))
        (should (xlpt--wait (lambda () done) 3))))
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (begin (xlpt--find trace "ph" "b" "cat" "tuned-async"))
           (end (xlpt--find trace "ph" "e" "cat" "tuned-async")))
      (should begin)
      (should end)
      (should (equal "tuned-perf-test-async" (gethash "name" begin)))
      (should (equal (gethash "id" begin) (gethash "id" end)))
      (should (equal 0 (xlpt--arg end "exit")))
      (should (= 2 (xlpt--arg end "bytes"))))))

(ert-deftest tuned-perf-trace-closes-a-cancelled-tuned-async-job ()
  "A cancelled job ends at once, with status cancelled."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (with-temp-buffer
      (tuned-async-run :command '("sleep" "5")
                    :name "tuned-perf-test-cancelled"
                    :on-done (lambda (&rest _) (error "on-done ran")))
      (tuned-async-cancel))
    (let* ((file (tuned-perf-trace-stop))
           (event (xlpt--find
                   (xlpt--read file)
                   "ph" "e" "name" "tuned-perf-test-cancelled")))
      (should event)
      (should (equal "cancelled" (xlpt--arg event "status"))))))

(ert-deftest tuned-perf-trace-user-function-end-and-errors-propagate ()
  "A traced function that raises still ends its span; the error propagates."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (tuned-perf-trace-function 'xlpt--boom)
    (should-error (xlpt--boom) :type 'error)
    (let ((event (xlpt--ring-event "xlpt--boom" "functions")))
      (should event)
      (should (>= (aref event 4) 0))
      (should (equal "functions" (aref event 2))))
    ;; A C primitive would need a synchronously compiled trampoline.
    (when (and (fboundp 'native-comp-available-p)
               (native-comp-available-p))
      (should-error (tuned-perf-trace-function 'make-process)
                    :type 'user-error))
    ;; The recorder never traces itself.
    (should-error (tuned-perf-trace-function 'tuned-perf-trace-start)
                  :type 'user-error)
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-nested-functions-do-not-recurse ()
  "Tracing a function that calls another traced function terminates."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (tuned-perf-trace-function 'xlpt--caller)
    (tuned-perf-trace-function 'xlpt--callee)
    (xlpt--caller)
    (let ((functions (seq-filter (lambda (event)
                                   (equal "functions" (aref event 2)))
                                 (tuned-perf--events))))
      (should (<= (length functions) 2))
      (should (xlpt--ring-event "xlpt--caller"))
      (should (xlpt--ring-event "xlpt--callee")))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-with-span-records-and-ends-on-error ()
  "`tuned-perf-with-span' records a span, and an error still ends it."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (tuned-perf-with-span "span ok" (ignore))
    (should-error (xlpt--span-error) :type 'error)
    (let ((ok (xlpt--ring-event "span ok" "functions"))
          (bad (xlpt--ring-event "span error" "functions")))
      (should ok)
      (should (equal "functions" (aref ok 2)))
      (should (>= (aref ok 4) 0))
      (should bad)
      (should (>= (aref bad 4) 0)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-advice-docstrings-name-their-targets ()
  "Every span advice the macro defines has a docstring naming its target."
  (require 'tuned-perf-probes)
  (dolist (pair '((tuned-perf--process-filter-around . "process-filter")
                  (tuned-perf--process-sentinel-around . "process-sentinel")
                  (tuned-perf--vertico-around . "vertico--update")
                  (tuned-perf--completion-scan-around . "tuned-completion--scan")
                  (tuned-perf--completion-show-around . "tuned-completion--show")
                  (tuned-perf--completion-input-around
                   . "tuned-completion--post-self-insert")
                  (tuned-perf--completion-refilter-around
                   . "tuned-completion--refilter")
                  (tuned-perf--completion-insert-around
                   . "tuned-completion--insert-current")
                  (tuned-perf--completion-auto-around
                   . "tuned-completion--auto-show")
                  (tuned-perf--pyim-input-around . "pyim-input-method")
                  (tuned-perf--pyim-run-around . "pyim-process-run")
                  (tuned-perf--pyim-refresh-around . "pyim-page--refresh")
                  (tuned-perf--pyim-select-around . "pyim-select-word")
                  (tuned-perf--function-advice . "a user-named function")
                  (tuned-perf--mx-around . "execute-extended-command")))
    (let ((doc (documentation (car pair))))
      (should (and (stringp doc) (not (string-empty-p doc))))
      (should (string-match-p (regexp-quote (cdr pair)) doc)))))

;;; ============================================================
;;; Ring, output, names
;;; ============================================================

(ert-deftest tuned-perf-trace-ring-keeps-the-newest-events ()
  "A ring of 10 keeps the last 10 of 25 events and counts 15 dropped."
  (xlpt--with-recording directory
    ;; Only the ring is under test: no instrumentation, so a collection or a
    ;; redisplay during the recording cannot add an event of its own.
    (let ((tuned-perf-trace-ring-size 10)
          (tuned-perf-trace-categories '(functions)))
      (tuned-perf-trace-start)
      (dotimes (index 25)
        (tuned-perf--record "X" (format "event-%d" index)
                             "functions" 0 1 6))
      (should (= 25 tuned-perf--count))
      (should (equal (mapcar (lambda (event) (aref event 1))
                             (tuned-perf--events))
                     (mapcar (lambda (index) (format "event-%d" index))
                             (number-sequence 15 24))))
      (let* ((file (tuned-perf-trace-stop))
             (trace (xlpt--read file)))
        (should (= 15 (gethash "dropped-events" (gethash "metadata" trace))))))))

(ert-deftest tuned-perf-trace-main-band-is-a-sorted-process-of-its-own ()
  "The main band is its own process, sorted above the Emacs process."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--output-command))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (events (xlpt--events trace))
           (process-pid (lambda (name)
                          (gethash "pid" (seq-find
                                          (lambda (event)
                                            (and (equal "process_name"
                                                        (gethash "name" event))
                                                 (equal name (gethash "name"
                                                                      (gethash "args" event)))))
                                          events))))
           (main-pid (funcall process-pid "Main thread"))
           (emacs-pid (funcall process-pid "Emacs"))
           (main-sort (seq-find (lambda (event)
                                  (and (equal "process_sort_index" (gethash "name" event))
                                       (equal main-pid (gethash "pid" event))))
                                events))
           (emacs-sort (seq-find (lambda (event)
                                   (and (equal "process_sort_index" (gethash "name" event))
                                        (equal emacs-pid (gethash "pid" event))))
                                 events)))
      (should main-pid)
      (should emacs-pid)
      (should-not (equal main-pid emacs-pid))
      (should (< (gethash "sort_index" (gethash "args" main-sort))
                 (gethash "sort_index" (gethash "args" emacs-sort))))
      ;; The main band's own slices sit in the main process; the rest do not.
      (dolist (event events)
        (when (equal "X" (gethash "ph" event))
          (should (equal (if (equal 12 (gethash "tid" event)) main-pid emacs-pid)
                         (gethash "pid" event))))))))

(ert-deftest tuned-perf-trace-jit-lock-is-main-thread-work ()
  "Fontification outside a frame is main-band work, not idle time."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (tuned-perf--jit-lock-around
     (lambda (_start)
       (let ((end (+ (float-time) 0.02)))
         (while (< (float-time) end))))
     (point-min))
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (main (xlpt--find trace "ph" "X" "tid" 12 "name" "jit-lock")))
      (should main)
      (should (>= (gethash "dur" main) 15000)))))

(ert-deftest tuned-perf-trace-minibuffer-wait-is-idle-not-a-command ()
  "Time spent waiting in a minibuffer is idle, not the command that opened it."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--outer))
      (run-hooks 'pre-command-hook)
      (run-hooks 'minibuffer-setup-hook)
      (accept-process-output nil 0.05)
      (let ((this-command 'exit-minibuffer))
        (run-hooks 'pre-command-hook)
        (run-hooks 'minibuffer-exit-hook))
      (run-hooks 'post-command-hook))
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (metadata (gethash "metadata" trace)))
      ;; The 50 ms wait is idle; no slice may cover it.
      (should (< (gethash "main-longest-block-ms" metadata) 30))
      (should (>= (gethash "main-idle-ms" metadata) 40))
      (let ((exit (xlpt--find trace "ph" "X" "tid" 12 "name" "exit-minibuffer")))
        (when exit (should (< (gethash "dur" exit) 30000))))
      (should (xlpt--find trace "ph" "X" "tid" 12 "name" "xlpt--outer")))))

(ert-deftest tuned-perf-trace-output-is-a-valid-trace ()
  "The file parses, has named tracks, and every event has ph, ts and pid."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (let ((this-command 'xlpt--output-command))
      (run-hooks 'pre-command-hook)
      (run-hooks 'post-command-hook))
    (garbage-collect)
    (let* ((file (tuned-perf-trace-stop))
           (trace (xlpt--read file))
           (events (xlpt--events trace)))
      (should (file-exists-p file))
      (should (equal "ms" (gethash "displayTimeUnit" trace)))
      (should (> (length events) 0))
      (dolist (event events)
        (should (gethash "ph" event))
        (should (gethash "ts" event))
        (should (gethash "pid" event))
        (when (equal "X" (gethash "ph" event))
          (should (>= (gethash "dur" event) 0))))
      (dolist (track '((1 . "commands") (2 . "timers") (3 . "processes")
                       (4 . "gc") (5 . "redisplay") (6 . "functions")
                       (8 . "modes") (9 . "completion")
                       (10 . "files") (11 . "input") (12 . "main")
                       (13 . "keys")))
        (let ((metadata (seq-find (lambda (event)
                                    (and (equal "M" (gethash "ph" event))
                                         (equal "thread_name"
                                                (gethash "name" event))
                                         (equal (car track)
                                                (gethash "tid" event))))
                                  events)))
          (should metadata)
          (should (equal (cdr track)
                         (gethash "name" (gethash "args" metadata))))))
      (let ((metadata (gethash "metadata" trace)))
        (should (gethash "emacs-version" metadata))
        (should (gethash "system-type" metadata))
        (should (gethash "started" metadata))
        (should (numberp (gethash "dropped-events" metadata)))))))

(ert-deftest tuned-perf-trace-records-completion-scan ()
  "The bounded completion scan appears on the completion track."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (should (advice-member-p #'tuned-perf--completion-scan-around
                             'tuned-completion--scan))
    (with-temp-buffer
      (insert "alpha alpine alphabet\n")
      (goto-char (point-max))
      (insert "alp")
      (should (equal (tuned-completion--scan "alp" 10 100000)
                     '("alphabet" "alpine" "alpha"))))
    (let ((event (xlpt--ring-event "completion scan")))
      (should event)
      (should (equal "completion" (aref event 2)))
      (should (= 9 (aref event 5)))
      (should (= 3 (plist-get (aref event 6) :candidates)))
      (should (= 3 (plist-get (aref event 6) :prefix-length)))
      (should (= 100000 (plist-get (aref event 6) :window)))
      (should (= 10 (plist-get (aref event 6) :limit))))
    (tuned-perf-trace-stop)
    (should-not (advice-member-p #'tuned-perf--completion-scan-around
                                 'tuned-completion--scan))))

(ert-deftest tuned-perf-trace-records-completion-menu ()
  "The completion menu span serializes its renderer as a JSON string."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (with-temp-buffer
      (insert "alpha alpine\n")
      (goto-char (point-max))
      (insert "al")
      (unwind-protect
          (progn
            (tuned-completion--start 'next t)
            (let ((event (xlpt--ring-event "completion menu")))
              (should event)
              (should (equal "completion" (aref event 2)))
              (should (equal "overlay"
                             (plist-get (aref event 6) :renderer)))))
        (tuned-completion--quit)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-records-completion-input ()
  "The per-keystroke completion hook is timed on the completion track."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (tuned-completion--post-self-insert)
    (let ((event (xlpt--ring-event "completion input")))
      (should event)
      (should (equal "completion" (aref event 2)))
      (should (= 9 (aref event 5)))
      (should-not (plist-get (aref event 6) :session)))
    (tuned-perf-trace-stop)))

(ert-deftest tuned-perf-trace-records-pyim-input ()
  "A pyim composition shows on the input track, with its candidate count."
  (xlpt--with-recording _directory
    (tuned-perf-trace-start)
    (should (advice-member-p #'tuned-perf--pyim-input-around
                             'pyim-input-method))
    (should (advice-member-p #'tuned-perf--pyim-run-around
                             'pyim-process-run))
    (setq pyim-process--candidates '("a" "b" "c"))
    (pyim-input-method ?n)
    (pyim-process-run)
    (pyim-page--refresh)
    (pyim-select-word)
    ;; Emacs 30 can also record a generic function span of the same name on
    ;; the main track, so ask for the pyim advice's own input-track event.
    (let ((event (xlpt--ring-event "pyim-process-run" "input")))
      (should event)
      (should (= 11 (aref event 5)))
      (should (= 3 (plist-get (aref event 6) :candidates))))
    (dolist (name '("pyim-input-method" "pyim-page--refresh" "pyim-select-word"))
      (should (xlpt--ring-event name "input")))
    (tuned-perf-trace-stop)
    (should-not (advice-member-p #'tuned-perf--pyim-input-around
                                 'pyim-input-method))
    (should-not (advice-member-p #'tuned-perf--pyim-run-around
                                 'pyim-process-run))))

(ert-deftest tuned-perf-trace-record-names-off-omits-buffer-names ()
  "With `tuned-perf-trace-record-names' nil, no buffer name is recorded."
  (xlpt--with-recording directory
    (let ((tuned-perf-trace-record-names nil))
      (tuned-perf-trace-start)
      (let ((this-command 'xlpt--private-command))
        (run-hooks 'pre-command-hook)
        (run-hooks 'post-command-hook))
      (let* ((file (tuned-perf-trace-stop))
             (event (xlpt--find
                     (xlpt--read file)
                     "ph" "X" "name" "xlpt--private-command")))
        (should event)
        (should (equal "fundamental-mode" (xlpt--arg event "mode")))
        (should-not (xlpt--arg event "buffer"))
        (should-not (xlpt--arg event "file"))))))

;; Following: the marker the main Emacs writes, and the worker's side of it.
(ert-deftest tuned-perf-marker-is-written-while-recording ()
  "A recording writes the marker, naming its folder, and deletes it on stop."
  (xlpt--with-recording directory
    (tuned-perf-trace-start)
    (should (file-exists-p tuned-perf-marker-file))
    (let ((info (tuned-perf--read-marker)))
      (should (equal (plist-get info :dir) (tuned-perf--trace-directory)))
      (should (numberp (plist-get info :max))))
    (tuned-perf-trace-stop)
    (should-not (file-exists-p tuned-perf-marker-file))))

(ert-deftest tuned-perf-follower-records-while-the-marker-is-fresh ()
  "A follower starts when the marker appears and writes its file, named with
its prefix, when the marker goes; it signals nothing on a bad marker."
  (let* ((dir (file-name-as-directory (make-temp-file "xlpt-follow-" t)))
         (tuned-perf-marker-file (expand-file-name "recording.eld" dir))
         (tuned-perf-trace-directory dir)
         (tuned-perf--follower nil)
         (tuned-perf--file-prefix "emacs-trace")
         (tuned-perf--recording nil))
    (unwind-protect
        (progn
          (tuned-perf-follow-marker "follow-trace")
          (should-not tuned-perf--recording)
          ;; The main Emacs announces a recording.
          (with-temp-file tuned-perf-marker-file
            (prin1 (list :dir dir :started (float-time) :max 600) (current-buffer)))
          (tuned-perf-follow-marker "follow-trace")
          (should tuned-perf--recording)
          (should tuned-perf--follower)
          (should (equal tuned-perf--file-prefix "follow-trace"))
          ;; The main Emacs stops: the marker goes, the follower writes its file.
          (delete-file tuned-perf-marker-file)
          (let ((file (tuned-perf-follow-marker "follow-trace")))
            (should-not tuned-perf--recording)
            (should (string-prefix-p "follow-trace-" (file-name-nondirectory file)))
            (should (file-exists-p file)))
          ;; A marker past its time limit is stale: nothing starts.
          (with-temp-file tuned-perf-marker-file
            (prin1 (list :dir dir :started (- (float-time) 1000) :max 60) (current-buffer)))
          (tuned-perf-follow-marker "follow-trace")
          (should-not tuned-perf--recording)
          ;; A damaged marker signals nothing.
          (with-temp-file tuned-perf-marker-file (insert "(garbage"))
          (should-not (condition-case nil
                          (progn (tuned-perf-follow-marker "follow-trace") nil)
                        (error t)))
          (should-not tuned-perf--recording))
      (when tuned-perf--recording (tuned-perf--stop))
      (delete-directory dir t))))

(ert-deftest tuned-perf-trace-open-directory-creates-and-shows-it ()
  "The command creates the trace folder and shows it in Dired."
  (let* ((parent (file-name-as-directory (make-temp-file "xlpt-open-" t)))
         (dir (expand-file-name "traces/" parent))
         (tuned-perf-trace-directory dir)
         shown)
    (unwind-protect
        (progn
          (should-not (file-exists-p dir))
          (cl-letf (((symbol-function 'dired) (lambda (d &rest _) (setq shown d))))
            (tuned-perf-trace-open-directory))
          (should (file-directory-p dir))
          (should (equal shown dir)))
      (delete-directory parent t))))

(provide 'tuned-perf-trace-tests)
;;; tuned-perf-trace-tests.el ends here
