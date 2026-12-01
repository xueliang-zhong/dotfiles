;;; tuned-perf-trace.el --- Chrome JSON timelines of Emacs Lisp work -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (tuned-async "0.1.0") (tuned-core "0.1.0"))
;; Keywords: tools, profiling

;;; Commentary:
;; Record what Emacs does at the Lisp level for a while, then look at it
;; on a timeline in ui.perfetto.dev:
;;
;;   M-x tuned-perf-trace-start
;;   ... use Emacs: type, switch buffers, run a command or two ...
;;   M-x tuned-perf-trace-stop
;;
;; The result is a Chrome JSON trace written to
;; `tuned-perf-trace-directory'.
;; Each category has its own track: commands, timers, process filters and
;; sentinels, GC, redisplay frames and font-lock, and functions you asked to
;; trace.  `tuned-async' jobs get their own async tracks, and
;; redisplay frames get a counter track.  A redisplay frame has its duration,
;; the windows it repainted, the Lisp phases inside it and whether it missed
;; its budget (jank, shown as a `^' event), in the style of a SurfaceFlinger
;; trace.  Frames closer than `tuned-perf-trace-frame-min-interval' are
;; coalesced, so a program that calls `redisplay' in a loop cannot flood the
;; ring buffer.
;;
;; Read the `main' track first.  Emacs Lisp runs one thing at a time, so that
;; track shows at most one slice at any instant: the command, timer, process
;; callback, redisplay frame or garbage collection that holds the main
;; thread.  Idle time is not drawn at all, so the empty stretches are the
;; moments Emacs was waiting for input and the slices are the work; the total
;; gap is `main-idle-ms' in the metadata.  It is the equivalent of the CPU
;; rows in a systrace: the other tracks tell you where the time went, this
;; one tells you whether the user was waiting for Emacs or for himself.
;;
;; Nothing is recorded outside a recording: hooks, advice, process function
;; wrappers and timers exist only between `tuned-perf-trace-start' and
;; `tuned-perf-trace-stop'.  No C primitive is advised, because native-comp
;; would compile a trampoline synchronously and freeze the UI; process
;; callbacks are wrapped with `add-function' instead, and processes created
;; during a recording are found by a periodic scan.
;;
;; Nothing about the content of your work is recorded: no buffer text, no
;; minibuffer input, no process output.  Every key sequence that starts a
;; command gets an instant of its own, but a typed character is written only
;; as `char' or `text'; a named key or a chord keeps its description
;; (`RET', `C-x C-s').  Set `tuned-perf-trace-key-detail' to `name' to record
;; the keys themselves.  Only names, durations and sizes, plus buffer and
;; file names unless `tuned-perf-trace-record-names' is nil.
;;
;; Trace your own code with:
;;
;;   (tuned-perf-with-span "scan" (scan-dir dir))

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'timer)
(require 'tuned-core)

(declare-function jit-lock-function "jit-lock" (start))
(declare-function tuned-async-start "tuned-async" (command &rest args))
(declare-function tuned-async-status "tuned-async" (proc))
(declare-function tuned-async-output "tuned-async" (proc))
(declare-function tuned-async-exit-code "tuned-async" (proc))
(declare-function tuned-async-finally "tuned-async" (proc fn))
(declare-function tuned-async-cancel "tuned-async" (&optional slot buffer))

;;; ============================================================
;;; Options
;;; ============================================================

(defgroup tuned-perf nil
  "Record Emacs Lisp activity as a Chrome JSON trace."
  :group 'tools
  :prefix "tuned-perf-")

(defcustom tuned-perf-trace-categories
  '(main commands keys timers processes tuned-async gc redisplay functions
    modes completion input files counters)
  "Categories of events a recording collects.
`main' is the band that shows what holds the main thread, one slice at a
time; it is the track to read first, and the gaps in it are the idle time."
  :type '(set (const main) (const commands) (const keys) (const timers)
              (const processes) (const tuned-async) (const gc)
              (const redisplay) (const functions) (const modes)
              (const completion) (const input) (const files)
              (const counters))
  :group 'tuned-perf)

(defcustom tuned-perf-marker-file
  (expand-file-name "traces/recording.eld" user-emacs-directory)
  "File that says a recording runs, for other Emacs processes to follow.
Written when a recording starts and deleted when it stops.  A follower
process reads it between units of work and records alongside (see
`tuned-perf-follow-marker')."
  :type 'file
  :group 'tuned-perf)

(defvar tuned-perf--file-prefix "emacs-trace"
  "Start of the trace file names this process writes.")

(defvar tuned-perf--follower nil
  "Non-nil in a process that records only because another Emacs records.")

(defcustom tuned-perf-trace-ring-size 100000
  "Number of events the ring buffer holds.
When it is full, the oldest event is overwritten and counted in the
trace metadata as a dropped event."
  :type 'natnum
  :group 'tuned-perf)

(defcustom tuned-perf-trace-max-seconds 120
  "Longest recording, in seconds.
When it is reached, the recording stops and its file is written as if
`tuned-perf-trace-stop' had been called."
  :type 'number
  :group 'tuned-perf)

(defcustom tuned-perf-trace-directory
  (expand-file-name "traces/" tuned-root)
  "Directory the trace files are written to.
It is created when a trace is written.  The default is `traces/' inside
the tuned-emacs checkout, so a trace can be opened from the repository
and attached to a bug report; set it to a path outside the checkout when
the traces should not appear in `git status'."
  :type 'directory
  :group 'tuned-perf)

(defcustom tuned-perf-trace-record-names t
  "Whether events may name buffers and files.
When nil, an event says only the major mode, never a buffer or file name,
so a trace can be shared without revealing what you were editing."
  :type 'boolean
  :group 'tuned-perf)

(defcustom tuned-perf-trace-process-scan-interval 0.5
  "Seconds between scans for new processes during a recording.
A process created while recording is wrapped at the next scan, so output
it writes before then is not recorded.  `tuned-async' jobs are recorded
exactly from the start; see the tuned-async probe in tuned-perf-probes.el."
  :type 'number
  :group 'tuned-perf)

(defcustom tuned-perf-trace-frame-budget 0.0167
  "Budget of one redisplay frame, in seconds.
A redisplay that takes longer is marked with `jank' in the trace and
counted as a janky frame, the way a missed vsync is marked in a
SurfaceFlinger trace.  The default is one frame at 60 Hz."
  :type 'number
  :group 'tuned-perf)

(defcustom tuned-perf-trace-redisplay-detail t
  "Whether a recording details each recorded redisplay frame.
When non-nil, every redisplayed window gets a marker and the Lisp phases
inside redisplay (window state, size and buffer changes, scrolling) get
their own spans.  When nil, a recording keeps only one span per redisplay
frame, which is much cheaper but hides which window and phase ran."
  :type 'boolean
  :group 'tuned-perf)

(defcustom tuned-perf-trace-frame-min-interval 0.008
  "Shortest gap between two recorded redisplay frames, in seconds.
Frames closer together than this are coalesced into the next recorded
frame, because a program that calls `redisplay' in a loop can make
thousands of frames per second and fill the ring buffer.  A janky frame
is always recorded.  Set this to 0 to record every redisplay.  The
default 0.008 is 125 frames per second, enough for a 120 Hz display."
  :type 'number
  :group 'tuned-perf)

(defcustom tuned-perf-trace-frame-echo-suppression t
  "Whether to discard the redisplay that a recorded frame itself causes.
Emacs redisplays after any timer runs.  The zero-delay timer that closes a
frame therefore causes one more redisplay, which would open another frame
and schedule another timer: a recording would spend its time in a
redisplay loop of its own making instead of watching yours.  With this on,
that one echo redisplay is ignored until a command, a timer or a process
callback runs again.  Set it to nil to measure every redisplay, including
the tracer's."
  :type 'boolean
  :group 'tuned-perf)

;;; ============================================================
;;; Recording state
;;; ============================================================

(defconst tuned-perf--tracks
  '((1 . "commands")
    (2 . "timers")
    (3 . "processes")
    (4 . "gc")
    (5 . "redisplay")
    (6 . "functions")
    (8 . "modes")
    (9 . "completion")
    (10 . "files")
    (11 . "input")
    (12 . "main")
    (13 . "keys"))
  "Track number and name, as written into the trace metadata.")

(defconst tuned-perf--main-tid 12
  "The track number of the main band, which is a process of its own.")

(defun tuned-perf--main-pid ()
  "The Chrome process id of the main band.
It is not `emacs-pid', so Perfetto shows the band as its own process group
and can sort that group above the Emacs one."
  (1+ (emacs-pid)))

(defun tuned-perf--pid-for-tid (tid)
  "Return the process id that holds track TID.
The main band gets a process of its own; every other track is a thread of
the Emacs process."
  (if (eql tid tuned-perf--main-tid)
      (tuned-perf--main-pid)
    (emacs-pid)))

(defvar tuned-perf--recording nil
  "Non-nil while a recording is running.")

(defvar tuned-perf--t0 0
  "Start of the recording, in integer microseconds.")

(defvar tuned-perf--started nil
  "Wall-clock time when the recording started, for the metadata.")

(defvar tuned-perf--ring nil
  "Vector of event vectors, or nil when nothing is recorded.")

(defvar tuned-perf--write-index 0
  "Slot in `tuned-perf--ring' where the next event goes.")

(defvar tuned-perf--capacity 0
  "Length of `tuned-perf--ring', kept here to avoid a call per event.")

(defvar tuned-perf--count 0
  "Total number of events written to the ring, including overwritten ones.")

(defvar tuned-perf--meta-events nil
  "The track-naming metadata events, kept out of the ring.")

(defvar tuned-perf--installed nil
  "Cleanup functions of the instrumentation, most recent first.")

(defvar tuned-perf--inside nil
  "Reentrancy guard: non-nil while the recorder itself is writing an event.")

(defvar tuned-perf--command-start nil
  "Start of the command being measured, in microseconds, or nil.")

(defvar tuned-perf--command-name nil
  "Name of the command being measured, or nil.")

(defvar tuned-perf--command-buffer nil
  "Buffer name of the command being measured, or nil.")

(defvar tuned-perf--command-file nil
  "File name of the command being measured, or nil.")

(defvar tuned-perf--command-mode nil
  "Major mode of the command being measured, or nil.")

(defvar tuned-perf--command-type nil
  "What kind of command object is being measured: `symbol', `lambda' or `none'.")

(defvar tuned-perf--gc-elapsed 0
  "Value of `gc-elapsed' when the recording started.")

(defvar tuned-perf--in-gc nil
  "Guards the GC hook against a collection caused by its own work.")

(defvar tuned-perf--wrapped-processes nil
  "Processes whose filter and sentinel this recording wrapped.")

(defvar tuned-perf--process-scan-timer nil
  "Timer that finds new processes and updates the mode line, or nil.")

(defvar tuned-perf--auto-stop-timer nil
  "Timer that stops the recording at its time limit, or nil.")

(defvar tuned-perf--async-open nil
  "Alist of open `tuned-async' jobs: id to a plist with :name.")

(defvar tuned-perf--async-counter 0
  "Number used to give each `tuned-async' job a trace id.")

(defvar tuned-perf--traced-functions nil
  "Functions the user asked to trace.
The list survives a recording, so a function traced once is traced by
every following recording until `tuned-perf-untrace-function'.")

(defvar tuned-perf--probes nil
  "Registered probes, in installation order.
Each entry is (FEATURE CATEGORY INSTALL).  CATEGORY nil means the probe
runs for every recording.  A probe whose FEATURE is not loaded yet installs
itself when the feature arrives during a recording.")

(defmacro tuned-perf-define-probe (feature category install)
  "Register INSTALL as a probe that needs FEATURE and CATEGORY.
CATEGORY nil means the probe is not tied to a trace category.  INSTALL is
called when a recording starts, and again if FEATURE is loaded while one
is running.  Probes live beside the recorder but only attach when their
feature is present, so an unloaded package costs nothing."
  `(progn
     (setq tuned-perf--probes
           (append tuned-perf--probes (list (list ',feature ,category ,install))))
     ;; A feature already loaded is installed by
     ;; `tuned-perf--install-probes' once.  This hook is only for one
     ;; that arrives during a recording.
     (unless (featurep ',feature)
       (with-eval-after-load ',feature
         (when (and tuned-perf--recording
                    (or (null ,category)
                        (memq ,category tuned-perf-trace-categories)))
           (funcall ,install))))))

(defmacro tuned-perf-define-span-advice
    (name function arglist call category track name-form
          &optional args-form skip-form doc)
  "Define NAME as an :around span advice for FUNCTION.
ARGLIST is the advice's arguments after the original; CALL invokes the
original.  NAME-FORM and ARGS-FORM are evaluated after it, and SKIP-FORM,
when given, runs the original without recording.  DOC is an optional
sentence added to the generated docstring."
  (declare (indent 6) (debug t))
  (let* ((target (if (symbolp function)
                     (format "`%s'" (symbol-name function))
                   function))
         (docstring (format "Record a span on the %s track around %s.%s"
                            category target
                            (if doc (concat "\n" doc) ""))))
    `(defun ,name (original ,@arglist)
       ,docstring
       (if (or (not tuned-perf--recording) tuned-perf--inside ,skip-form)
           ,call
         (let ((start (tuned-perf--elapsed)))
           ;; A timed span is real activity: it belongs on the band, and the
           ;; redisplay after it is the user's, not the tracer's echo.
           (setq tuned-perf--frame-echo nil)
           (let ((slice (tuned-perf--main-push ,name-form (list :kind "span"))))
             (unwind-protect
                 ,call
               (let ((band-name ,name-form)
                     (band-args ,args-form))
                 (tuned-perf--main-close slice band-name band-args)
                 (tuned-perf--record
                  "X" band-name ,category start
                  (- (tuned-perf--elapsed) start) ,track band-args)))))))))

(defvar tuned-perf--function-origins (make-hash-table :test #'eq)
  "Map from an advised function object to the symbol that owns it.")

(defvar tuned-perf--mode-line nil
  "The mode-line recording indicator, or nil.")

(defvar tuned-perf--old-global-mode-string nil
  "Value of `global-mode-string' before the indicator was added.")

(defvar tuned-perf--last-file nil
  "File written by the most recent recording, or nil.")

(defvar tuned-perf--last-count 0
  "Number of events in the most recent trace file.")

(defvar tuned-perf--last-dropped 0
  "Number of dropped events in the most recent trace file.")

(cl-defstruct (tuned-perf--frame (:constructor tuned-perf--make-frame)
                                  (:copier nil))
  "The redisplay frame currently being measured.
START, INTERVAL, KEY-LATENCY, COMMAND-LATENCY and AFTER-COMMAND are in
microseconds.  WINDOWS counts distinct windows; SEEN and PRE-SEEN are the
windows already counted and waiting for a marker.  SPANS holds the
deferred font-lock and phase spans, so a coalesced frame costs no trace
events.  The phase flags say which Lisp redisplay hooks ran in this frame."
  start interval key-latency command-latency after-command
  windows seen pre-seen spans fontified
  scroll resize state buffer-change
  selected-buffer selected-mode main)

(defvar tuned-perf--frame nil
  "The open redisplay frame, or nil when none is open.")

(defvar tuned-perf--frame-timer nil
  "Timer that closes the open redisplay frame, or nil.")

(defvar tuned-perf--last-frame-start nil
  "Start of the previous redisplay frame, in microseconds, or nil.")

(defvar tuned-perf--last-key-time nil
  "Time of the last recorded special key, in microseconds, or nil.")

(defvar tuned-perf--last-command-start nil
  "Start of the most recent command, in microseconds, or nil.")

(defvar tuned-perf--last-command-end nil
  "End of the most recent command, in microseconds, or nil.")

(defvar tuned-perf--redisplay-phase nil
  "The open Lisp redisplay phase as (NAME START WINDOW), or nil.")

(defvar tuned-perf--frame-count 0
  "Number of redisplay frames in the current recording.")

(defvar tuned-perf--jank-count 0
  "Number of redisplay frames over `tuned-perf-trace-frame-budget'.")

(defvar tuned-perf--frame-max 0
  "Duration of the longest redisplay frame, in microseconds.")

(defvar tuned-perf--last-recorded-frame-start nil
  "Start of the last redisplay frame written to the trace, or nil.")

(defvar tuned-perf--recorded-frame-count 0
  "Number of redisplay frames written to the current trace.")

(defvar tuned-perf--coalesced-pending 0
  "Fast frames skipped since the last recorded frame.")

(defvar tuned-perf--coalesced-count 0
  "Number of redisplay frames coalesced away in the current recording.")

;;; ------------------------------------------------------------
;;; Main band state
;;; ------------------------------------------------------------

(defvar tuned-perf--main-active nil
  "The slice running on the main band, or nil.
A slice is a mutable vector [NAME ARGS START]; the vector is also the
identity token that `tuned-perf--main-close' takes, so resuming a slice
keeps its token valid.")

(defvar tuned-perf--main-commands nil
  "The main-band slices of the commands that are open, innermost first.
A minibuffer runs its own command loop inside a command, so an outer command
can still be open when an inner one starts.  While a minibuffer holds the
thread, each open command is `(suspended NAME ARGS)' instead of a slice.")

(defvar tuned-perf--main-spine nil
  "Activities the main band is inside of, most recent first.
A timer or a process callback can run inside a command.  The command is
suspended and resumed, so the band still shows one slice at a time.")

(defvar tuned-perf--main-empty-at nil
  "Elapsed time at which the main band last fell idle, or nil.")

(defvar tuned-perf--main-busy 0
  "Microseconds the main band has spent running, in this recording.")

(defvar tuned-perf--main-idle 0
  "Microseconds the main band spent with nothing running, in this recording.
Idle is not written as an event: it is the empty space between two slices,
so it cannot be selected or clicked in the timeline.")

(defvar tuned-perf--main-blocks 0
  "Number of activity slices written to the main band.")

(defvar tuned-perf--main-longest 0
  "Longest activity slice on the main band, in microseconds.")

(defvar tuned-perf--main-longest-name nil
  "Name of the longest activity slice on the main band, or nil.")

(defvar tuned-perf--frame-echo nil
  "Non-nil when the next redisplay is the one a frame timer caused.
Emacs redisplays after every timer; closing a frame parks a zero-delay
timer, so without this a recording would chase its own tail.  The flag is
cleared by the next command, timer or process callback, which is what a
real frame follows.")

(defvar tuned-perf--echo-count 0
  "Number of redisplays discarded because a frame timer caused them.")

(defconst tuned-perf--main-key-window 10000
  "How recent, in microseconds, an activity must be to have held a key.
Emacs does not read input while a timer, a command or a collection runs, so
a key taken a few milliseconds after such an activity ended was almost
certainly queued behind it all along.")

(defconst tuned-perf--main-key-minimum 10000
  "Shortest activity, in microseconds, worth naming on a key event.")

(defvar tuned-perf--main-recent nil
  "The last few main-band slices, newest first, as (NAME START END DURATION).
They let a key event say which activity was holding the main thread when
the key arrived, which is the work the user was waiting behind.")

;;; ============================================================
;;; Time, events and the ring
;;; ============================================================

(defun tuned-perf--now ()
  "Return the current time in integer microseconds since the epoch."
  (car (time-convert nil 1000000)))

(defun tuned-perf--elapsed ()
  "Return microseconds since the recording started."
  (- (tuned-perf--now) tuned-perf--t0))

(defun tuned-perf--ms (microseconds)
  "MICROSECONDS as milliseconds, rounded to two decimals."
  (if microseconds
      (/ (round (* microseconds 100.0)) 100000.0)
    0))

(defun tuned-perf--record (ph name cat ts dur tid &optional args id)
  "Write one event into the ring.
PH is the trace-event phase, NAME and CAT its name and category, TS and
DUR its start and duration in microseconds, TID its track, ARGS a plist
of extra fields and ID the asynchronous id of a `b' or `e' event.
The recorder ignores events triggered by its own work, so recording one
event cannot recursively record another."
  (when (and tuned-perf--recording (not tuned-perf--inside))
    (let ((tuned-perf--inside t)
          (index tuned-perf--write-index))
      (aset tuned-perf--ring index
            (vector ph name cat ts dur tid args id))
      (setq tuned-perf--write-index
            (if (= (1+ index) tuned-perf--capacity) 0 (1+ index)))
      (setq tuned-perf--count (1+ tuned-perf--count)))))

(defun tuned-perf--events ()
  "Return the events in the ring, oldest first."
  (let* ((size (length tuned-perf--ring))
         (n (min tuned-perf--count size))
         (start (mod (- tuned-perf--write-index n) size))
         events)
    (dotimes (index n)
      (push (aref tuned-perf--ring (mod (+ start index) size)) events))
    (nreverse events)))

(defun tuned-perf--dropped ()
  "Return the number of events the ring has overwritten."
  (max 0 (- tuned-perf--count (length tuned-perf--ring))))

;;; ============================================================
;;; JSON output
;;; ============================================================

(defun tuned-perf--plist-without (key plist)
  "Return a copy of PLIST without KEY."
  (let (result)
    (while plist
      (unless (eq (car plist) key)
        (push (car plist) result)
        (push (cadr plist) result))
      (setq plist (cddr plist)))
    (nreverse result)))

(defun tuned-perf--event-json (event)
  "Return EVENT, a vector from the ring, as a JSON-ready plist."
  (let* ((ph (aref event 0))
         (name (aref event 1))
         (cat (aref event 2))
         (ts (aref event 3))
         (dur (aref event 4))
         (tid (aref event 5))
         (all-args (aref event 6))
         (id (aref event 7))
         ;; `cname' is an event field, not an argument; a slice may set it
         ;; through its args to get a colour in Perfetto.
         (cname (plist-get all-args :cname))
         (args (if cname
                   (tuned-perf--plist-without :cname all-args)
                 all-args)))
    (append
     (list :name name :ph ph :ts ts :pid (tuned-perf--pid-for-tid tid))
     (when cat (list :cat cat))
     (when (equal ph "X") (list :dur (or dur 0)))
     (when tid (list :tid tid))
     (when id (list :id id))
     (when cname (list :cname cname))
     ;; Instant events default to thread scope in Perfetto when `s' is
     ;; omitted; writing it keeps the event format explicit.
     (when (equal ph "i") (list :s "t"))
     (when args (list :args args)))))

(defun tuned-perf--json ()
  "Return the whole recording as a Chrome JSON trace string."
  (let ((events (append tuned-perf--meta-events (tuned-perf--events))))
    (json-serialize
     (list :displayTimeUnit "ms"
           :traceEvents (vconcat (mapcar #'tuned-perf--event-json events))
           :metadata (list :emacs-version emacs-version
                           :system-type (symbol-name system-type)
                           :started tuned-perf--started
                           :dropped-events (tuned-perf--dropped)
                           :redisplay-frames tuned-perf--frame-count
                           :redisplay-recorded-frames
                           tuned-perf--recorded-frame-count
                           :redisplay-coalesced-frames
                           tuned-perf--coalesced-count
                           :redisplay-jank-frames tuned-perf--jank-count
                           :redisplay-echo-frames tuned-perf--echo-count
                           :redisplay-max-frame-ms
                           (tuned-perf--ms tuned-perf--frame-max)
                           :main-busy-ms (tuned-perf--ms tuned-perf--main-busy)
                           :main-idle-ms (tuned-perf--ms tuned-perf--main-idle)
                           :main-blocks tuned-perf--main-blocks
                           :main-longest-block-ms
                           (tuned-perf--ms tuned-perf--main-longest)
                           :main-longest-block tuned-perf--main-longest-name)))))

(defun tuned-perf--trace-directory ()
  "Return the trace directory, as a directory name."
  (file-name-as-directory (expand-file-name tuned-perf-trace-directory)))

(defun tuned-perf--unique-file (directory base)
  "Return an unused file name in DIRECTORY made from BASE."
  (let ((file (expand-file-name (concat base ".json") directory))
        (number 0))
    (while (file-exists-p file)
      (setq number (1+ number)
            file (expand-file-name (format "%s-%d.json" base number) directory)))
    file))

(defun tuned-perf--write-file ()
  "Write the recording to a trace file and return its path.
The file is written under a temporary name and renamed into place, so a
recording never leaves a half-written trace behind."
  (let* ((directory (tuned-perf--trace-directory))
         (_ (make-directory directory t))
         (base (format "%s-%s" tuned-perf--file-prefix
                       (format-time-string "%Y%m%d-%H%M%S")))
         (file (tuned-perf--unique-file directory base))
         (temp (make-temp-file (expand-file-name "tuned-perf-" directory)
                               nil ".json"))
         (coding-system-for-write 'utf-8-unix)
         (text (tuned-perf--json)))
    (unwind-protect
        (progn
          ;; A trace can hold command, buffer and file names; keep it private.
          (with-file-modes #o600
            (with-temp-file temp (insert text)))
          (rename-file temp file t)
          (setq tuned-perf--last-file file
                tuned-perf--last-count (+ (length tuned-perf--meta-events)
                                           (min tuned-perf--count
                                                tuned-perf--capacity))
                tuned-perf--last-dropped (tuned-perf--dropped))
          file)
      (when (file-exists-p temp)
        (ignore-errors (delete-file temp))))))

;;; ============================================================
;;; Mode-line indicator
;;; ============================================================

(defun tuned-perf--mode-line-on ()
  "Show the recording indicator in `global-mode-string'."
  (setq tuned-perf--old-global-mode-string
        (default-value 'global-mode-string))
  (setq tuned-perf--mode-line " ● REC 0s")
  (set-default 'global-mode-string
               (cons '(:eval tuned-perf--mode-line)
                     (if (listp tuned-perf--old-global-mode-string)
                         tuned-perf--old-global-mode-string
                       (list tuned-perf--old-global-mode-string))))
  (force-mode-line-update t))

(defun tuned-perf--mode-line-off ()
  "Remove the recording indicator."
  (when (boundp 'global-mode-string)
    (set-default 'global-mode-string tuned-perf--old-global-mode-string))
  (setq tuned-perf--mode-line nil
        tuned-perf--old-global-mode-string nil)
  (force-mode-line-update t))

(defun tuned-perf--update-mode-line ()
  "Refresh the elapsed seconds of the recording indicator."
  (when tuned-perf--recording
    (let ((text (format " ● REC %ds" (/ (tuned-perf--elapsed) 1000000))))
      (unless (equal text tuned-perf--mode-line)
        (setq tuned-perf--mode-line text)
        (force-mode-line-update t)))))

;;; ============================================================
;;; Commands
;;; ============================================================

(defcustom tuned-perf-trace-key-detail 'class
  "How much of each key the `keys' track records.
Every key sequence that starts a command writes one instant, whatever this
is set to.  `class' writes what kind of key it was without keeping typed
text: a named key or a chord keeps its description (`RET', `up', `C-x
C-s'), a printable character is written as `char' and a non-ASCII one as
`text'.  `name' writes the full `key-description' for every key, so the
trace then holds the characters you typed."
  :type '(choice (const :tag "Kind of key only, no typed text" class)
                 (const :tag "Full key names, records typed text" name))
  :group 'tuned-perf)

(defconst tuned-perf--key-names
  '((return . "RET") (tab . "TAB") (escape . "ESC") (backspace . "BS")
    (delete . "DEL") (rubout . "DEL") (kp-enter . "RET"))
  "Short names for the keys the keys track writes, instead of `<return>'.")

(defun tuned-perf--key-class (event)
  "Return what kind of key EVENT is: `named', `chord', `char', `text' or `other'."
  (cond
   ((null event) nil)
   ((symbolp event) 'named)
   ((integerp event)
    (cond ((or (< event 32) (= event 127)) 'named) ; C-a, RET, TAB, ESC, DEL
          ((<= event 126) 'char)
          (t 'text)))
   ((and (consp event) (integerp (cdr event))) 'chord)
   (t 'other)))

(defun tuned-perf--key-info (&optional events)
  "Return (LABEL . ARGS) for the key sequence that started this command.
EVENTS defaults to the keys of the command being run.  LABEL never carries
typed text unless `tuned-perf-trace-key-detail' is `name'; the class of the
keys goes to ARGS either way.  Returns nil when there was no key, as for a
command called from Lisp."
  (let ((events (or events
                    (let ((keys (ignore-errors (this-command-keys-vector))))
                      (if (and keys (> (length keys) 0))
                          keys
                        ;; A command run with no sequence behind it, but with
                        ;; an event in hand: a test, or Lisp calling itself.
                        (if last-command-event
                            (vector last-command-event)
                          []))))))
    (when (> (length events) 0)
      (let* ((classes (delq nil (mapcar #'tuned-perf--key-class
                                        (append events nil))))
             (class (cond ((memq 'text classes) "text")
                          ((memq 'char classes) "char")
                          ((memq 'chord classes) "chord")
                          ((memq 'named classes) "named")
                          (t "other")))
             (text (member class '("char" "text")))
             (label (cond ((and text (eq tuned-perf-trace-key-detail 'class))
                           class)
                          ((and (= (length events) 1)
                                (assq (aref events 0) tuned-perf--key-names))
                           (cdr (assq (aref events 0) tuned-perf--key-names)))
                          (t (ignore-errors (key-description events))))))
        (when (and label (not (string-empty-p label)))
          (cons label
                (append (list :class class)
                        (when (memq 'text classes) (list :text t))
                        (when (and this-command (symbolp this-command))
                          (list :command (symbol-name this-command)))
                        (when (> (length events) 1)
                          (list :sequence (length events))))))))))

(defun tuned-perf--pre-command ()
  "Remember when the current command started, and which key started it."
  (when (and tuned-perf--recording (not tuned-perf--inside))
    (when (memq 'keys tuned-perf-trace-categories)
      (when-let* ((info (tuned-perf--key-info)))
        (let ((now (tuned-perf--elapsed)))
          (setq tuned-perf--last-key-time now)
          (tuned-perf--record "i" (format "key %s" (car info)) "keys"
                              now nil 13
                              (append (cdr info)
                                      (tuned-perf--main-key-args now))))))
    ;; A second pre without a post means a recursive edit or an earlier
    ;; span that never ended; the old start is dropped rather than used.
    (setq tuned-perf--command-start (tuned-perf--elapsed)
          tuned-perf--last-command-start tuned-perf--command-start
          ;; A key can be bound to a lambda instead of a command symbol, and
          ;; `this-command' is then that closure, not a name.  Say so, so a
          ;; trace that shows `(anonymous command)' can be read as "something
          ;; in my keymaps is a lambda" rather than as a tracer failure.
          ;; `nil' is a symbol, so test it first: a nil `this-command' means
          ;; the command loop ran something the keymaps did not name.
          tuned-perf--command-type
          (cond ((null this-command) "none")
                ((symbolp this-command) "symbol")
                (t "lambda"))
          tuned-perf--command-name
          (pcase tuned-perf--command-type
            ("symbol" (symbol-name this-command))
            ("none" "(no command)")
            (_ "(anonymous command)"))
          tuned-perf--command-buffer
          (and tuned-perf-trace-record-names (buffer-name))
          tuned-perf--command-file
          (and tuned-perf-trace-record-names (buffer-file-name))
          tuned-perf--command-mode (symbol-name major-mode)
          ;; The redisplay this command ends with is the user's, not an echo.
          tuned-perf--frame-echo nil)
    (push (tuned-perf--main-push
           tuned-perf--command-name
           (append (list :kind "command"
                         :mode tuned-perf--command-mode
                         :command-type tuned-perf--command-type)
                   (when tuned-perf--command-buffer
                     (list :buffer tuned-perf--command-buffer))))
          tuned-perf--main-commands)))

(defun tuned-perf--post-command ()
  "Record the duration of the command that just ran."
  (when (and tuned-perf--recording
             (not tuned-perf--inside)
             tuned-perf--command-start)
    (let ((start tuned-perf--command-start)
          (name tuned-perf--command-name)
          (buffer tuned-perf--command-buffer)
          (file tuned-perf--command-file)
          (mode tuned-perf--command-mode)
          (type tuned-perf--command-type))
      (setq tuned-perf--last-command-end (tuned-perf--elapsed)
            tuned-perf--command-start nil)
      (tuned-perf--main-close (pop tuned-perf--main-commands))
      (tuned-perf--record
       "X" name "commands" start (- (tuned-perf--elapsed) start) 1
       (append (list :mode mode)
               (when type (list :command-type type))
               (when buffer (list :buffer buffer))
               (when file (list :file file)))))))

;;; ============================================================
;;; Timers
;;; ============================================================

(defun tuned-perf--own-function-p (function)
  "Return non-nil when FUNCTION belongs to this recorder."
  (and (symbolp function)
       (string-prefix-p "tuned-perf-" (symbol-name function))))

(defun tuned-perf--timer-advice (original timer &rest args)
  "Time ORIGINAL, called with TIMER and ARGS."
  (let ((function (timer--function timer)))
    (if (or (not tuned-perf--recording)
            tuned-perf--inside
            (tuned-perf--own-function-p function))
        (apply original timer args)
      (let ((start (tuned-perf--elapsed))
            (name (if (symbolp function)
                      (symbol-name function)
                    "(anonymous timer)"))
            (idle (if (timer--idle-delay timer) t :false)))
        (setq tuned-perf--frame-echo nil)
        (let ((slice (tuned-perf--main-push name
                                            (list :kind "timer" :idle idle))))
          (unwind-protect
              (apply original timer args)
            (tuned-perf--main-close slice)
            (tuned-perf--record
             "X" name "timers" start (- (tuned-perf--elapsed) start) 2
             (list :idle idle))))))))

;;; ============================================================
;;; Processes
;;; ============================================================

(defun tuned-perf--process-filter-around (original process chunk)
  "Record the span of `process-filter' around ORIGINAL for PROCESS and CHUNK.
It records the bytes the filter received."
  (if (or (not tuned-perf--recording) tuned-perf--inside)
      (funcall original process chunk)
    (let ((start (tuned-perf--elapsed))
          (name (format "filter %s" (process-name process))))
      (setq tuned-perf--frame-echo nil)
      (let ((slice (tuned-perf--main-push name (list :kind "process"))))
        (unwind-protect
            (funcall original process chunk)
          (tuned-perf--main-close slice)
          (tuned-perf--record "X" name "processes" start
                              (- (tuned-perf--elapsed) start) 3
                              (list :bytes (string-bytes chunk))))))))

(defun tuned-perf--process-sentinel-around (original process event)
  "Record the span of `process-sentinel' around ORIGINAL for PROCESS and EVENT.
It records the event the sentinel received."
  (if (or (not tuned-perf--recording) tuned-perf--inside)
      (funcall original process event)
    (let ((start (tuned-perf--elapsed))
          (name (format "sentinel %s" (process-name process))))
      (setq tuned-perf--frame-echo nil)
      (let ((slice (tuned-perf--main-push name (list :kind "process"))))
        (unwind-protect
            (funcall original process event)
          (tuned-perf--main-close slice)
          (tuned-perf--record "X" name "processes" start
                              (- (tuned-perf--elapsed) start) 3
                              (list :event event)))))))

(defun tuned-perf--wrap-process (process)
  "Wrap PROCESS's filter and sentinel, once per recording."
  (unless (memq process tuned-perf--wrapped-processes)
    (push process tuned-perf--wrapped-processes)
    (add-function :around (process-filter process)
                  #'tuned-perf--process-filter-around)
    (add-function :around (process-sentinel process)
                  #'tuned-perf--process-sentinel-around)))

(defun tuned-perf--wrap-new-processes ()
  "Wrap every live process that this recording has not wrapped yet."
  (dolist (process (process-list))
    (tuned-perf--wrap-process process)))

(defun tuned-perf--unwrap-processes ()
  "Remove this recording's wrappers from every process it touched."
  (dolist (process tuned-perf--wrapped-processes)
    (ignore-errors
      (remove-function (process-filter process)
                       #'tuned-perf--process-filter-around))
    (ignore-errors
      (remove-function (process-sentinel process)
                       #'tuned-perf--process-sentinel-around)))
  (setq tuned-perf--wrapped-processes nil))

;;; ============================================================
;;; tuned-async jobs
;;; ============================================================

;; The probe that opens these events lives in tuned-perf-probes.el.
;; Stopping must still close whatever it left open when that file was not
;; loaded.
(defun tuned-perf--close-async-events ()
  "Close every `tuned-async' job still open when the recording stops."
  (dolist (entry tuned-perf--async-open)
    (tuned-perf--record
     "e" (plist-get (cdr entry) :name) "tuned-async"
     (tuned-perf--elapsed) nil 3
     (list :cancelled-or-running t) (car entry)))
  (setq tuned-perf--async-open nil))

;;; ============================================================
;;; Major modes
;;; ============================================================

;; The hooks run for every major-mode change, whether a file was opened, the
;; mode was called directly (`org-mode'), or a mode was switched in a buffer.
;; Advising `set-auto-mode' or `normal-mode' would miss the direct calls.

(defvar tuned-perf--mode-change nil
  "(START BUFFER OLD-MODE) of the major-mode change in progress, or nil.")

(defun tuned-perf--mode-change-start ()
  "Remember when a major-mode change begins, in microseconds."
  (when (and tuned-perf--recording (not tuned-perf--inside))
    (setq tuned-perf--mode-change
          (list (tuned-perf--elapsed)
                (and tuned-perf-trace-record-names (buffer-name))
                (symbol-name major-mode)))))

(defun tuned-perf--minibuffer-mode-p ()
  "Non-nil in a minibuffer, whose mode switches are not worth a span."
  (or (minibufferp)
      (memq major-mode '(minibuffer-mode minibuffer-inactive-mode))))

(defun tuned-perf--mode-change-end ()
  "Record the major-mode change that has just finished, as a span.
Changes into or out of the minibuffer are skipped: every minibuffer use
switches modes, and that would bury the mode changes that matter."
  (when (and tuned-perf--recording
             (not tuned-perf--inside)
             tuned-perf--mode-change
             (not (tuned-perf--minibuffer-mode-p)))
    (let ((change tuned-perf--mode-change))
      (setq tuned-perf--mode-change nil)
      (tuned-perf--record
       "X" (format "mode %s" major-mode) "modes"
       (car change) (- (tuned-perf--elapsed) (car change)) 8
       (append (list :from (nth 2 change) :to (symbol-name major-mode))
               (when (nth 1 change) (list :buffer (nth 1 change))))))))

(defun tuned-perf--install-modes ()
  "Install the hooks that time major-mode changes."
  (add-hook 'change-major-mode-hook #'tuned-perf--mode-change-start)
  (add-hook 'after-change-major-mode-hook #'tuned-perf--mode-change-end)
  (push (lambda ()
          (remove-hook 'change-major-mode-hook #'tuned-perf--mode-change-start)
          (remove-hook 'after-change-major-mode-hook #'tuned-perf--mode-change-end)
          (setq tuned-perf--mode-change nil))
        tuned-perf--installed))

;;; ============================================================
;;; Completion
;;; ============================================================

;; `completion-at-point' runs every function in `completion-at-point-functions':
;; cape, ispell and the rest.  Timing that one call covers all of them.
;; Only the duration and the number of candidates are recorded, never the text.

(defun tuned-perf--completion-around (original &rest args)
  "Record the duration of `completion-at-point' around ORIGINAL, called with ARGS."
  (if (or (not tuned-perf--recording) tuned-perf--inside)
      (apply original args)
    (let* ((start (tuned-perf--elapsed))
           (buffer (and tuned-perf-trace-record-names (buffer-name)))
           (mode (symbol-name major-mode))
           (result nil))
      (let ((slice (tuned-perf--main-push "completion-at-point"
                                          (list :kind "completion"))))
        (unwind-protect
            (setq result (apply original args))
          (tuned-perf--main-close slice "completion-at-point")
          (tuned-perf--record
           "X" "completion-at-point" "completion" start
           (- (tuned-perf--elapsed) start) 9
           (append (list :mode mode
                         :candidates (if (and (consp result)
                                              (integerp (nth 2 result)))
                                         (- (nth 2 result) (nth 1 result))
                                       0))
                   (when buffer (list :buffer buffer)))))))))

(defun tuned-perf--install-completion ()
  "Advise `completion-at-point' with the timing."
  (advice-add 'completion-at-point :around #'tuned-perf--completion-around)
  (push (lambda ()
          (advice-remove 'completion-at-point #'tuned-perf--completion-around))
        tuned-perf--installed))

;;; ============================================================
;;; Files: opening and saving
;;; ============================================================

;; `find-file-noselect' and `save-buffer' are Lisp functions, so they are advised.
;; The save hooks are timed separately, because format-on-save and similar
;; hooks are often the slow part of a save.  File names are recorded only when
;; `tuned-perf-trace-record-names' allows it.

(defvar tuned-perf--save-hook-start nil
  "Microsecond time when the current save hook started, or nil.")

(defun tuned-perf--timed-around (name original &rest args)
  "Record a span named NAME around ORIGINAL, called with ARGS, on the files track."
  (if (or (not tuned-perf--recording) tuned-perf--inside)
      (apply original args)
    (let* ((start (tuned-perf--elapsed))
           (buffer (and tuned-perf-trace-record-names (buffer-name)))
           (mode (symbol-name major-mode))
           (file (and tuned-perf-trace-record-names
                      (or (and (stringp (car args)) (car args))
                          (buffer-file-name)))))
      (let ((slice (tuned-perf--main-push name (list :kind "file"))))
        (unwind-protect
            (apply original args)
          (tuned-perf--main-close slice name)
          (tuned-perf--record
           "X" name "files" start (- (tuned-perf--elapsed) start) 10
           (append (list :mode mode)
                   (when buffer (list :buffer buffer))
                   (when file (list :file file)))))))))

(defun tuned-perf--find-file-around (original &rest args)
  "Record `find-file-noselect' around ORIGINAL, called with ARGS."
  (apply #'tuned-perf--timed-around "find-file" original args))

(defun tuned-perf--save-buffer-around (original &rest args)
  "Record `save-buffer' around ORIGINAL, called with ARGS."
  (apply #'tuned-perf--timed-around "save-buffer" original args))

(defun tuned-perf--save-hook-begin ()
  "Start the timing of a save hook."
  (when (and tuned-perf--recording (not tuned-perf--inside))
    (setq tuned-perf--save-hook-start (tuned-perf--elapsed))))

(defun tuned-perf--save-hook-end (name)
  "End the timing of the save hook NAME, started by
`tuned-perf--save-hook-begin'."
  (when (and tuned-perf--recording
             (not tuned-perf--inside)
             tuned-perf--save-hook-start)
    (let ((start tuned-perf--save-hook-start))
      (setq tuned-perf--save-hook-start nil)
      (tuned-perf--record
       "X" name "files" start (- (tuned-perf--elapsed) start) 10
       (list :buffer (and tuned-perf-trace-record-names (buffer-name)))))))

(defun tuned-perf--before-save-end ()
  "End the timing of `before-save-hook'."
  (tuned-perf--save-hook-end "before-save-hook"))

(defun tuned-perf--after-save-end ()
  "End the timing of `after-save-hook'."
  (tuned-perf--save-hook-end "after-save-hook"))

(defun tuned-perf--install-files ()
  "Advise the file functions and time the save hooks."
  (advice-add 'find-file-noselect :around #'tuned-perf--find-file-around)
  (advice-add 'save-buffer :around #'tuned-perf--save-buffer-around)
  ;; Start at the front of each hook (depth -100), end at the back (depth 100).
  (add-hook 'before-save-hook #'tuned-perf--save-hook-begin -100)
  (add-hook 'before-save-hook #'tuned-perf--before-save-end 100)
  (add-hook 'after-save-hook #'tuned-perf--save-hook-begin -100)
  (add-hook 'after-save-hook #'tuned-perf--after-save-end 100)
  (push (lambda ()
          (advice-remove 'find-file-noselect #'tuned-perf--find-file-around)
          (advice-remove 'save-buffer #'tuned-perf--save-buffer-around)
          (remove-hook 'before-save-hook #'tuned-perf--save-hook-begin)
          (remove-hook 'before-save-hook #'tuned-perf--before-save-end)
          (remove-hook 'after-save-hook #'tuned-perf--save-hook-begin)
          (remove-hook 'after-save-hook #'tuned-perf--after-save-end)
          (setq tuned-perf--save-hook-start nil))
        tuned-perf--installed))

;;; ============================================================
;;; GC, redisplay, counters
;;; ============================================================

(defun tuned-perf--post-gc ()
  "Record the garbage collection that just finished."
  (when (and tuned-perf--recording
             (not tuned-perf--inside)
             (not tuned-perf--in-gc))
    (let ((tuned-perf--in-gc t))
      (let* ((now (tuned-perf--elapsed))
             (elapsed gc-elapsed)
             (duration (max 0 (round (* 1000000 (- elapsed
                                                    tuned-perf--gc-elapsed))))))
        (setq tuned-perf--gc-elapsed elapsed)
        (let ((start (max 0 (- now duration))))
          (tuned-perf--record "X" "gc" "gc" start duration 4
                              (list :gcs-done gcs-done))
          ;; A collection interrupts whatever was running; the band shows it
          ;; as its own slice and resumes the command afterwards.
          (tuned-perf--main-splice "gc"
                                   (list :kind "gc" :cname "olive"
                                         :gcs-done gcs-done)
                                   start now))))))

;;; ------------------------------------------------------------
;;; Redisplay frames
;;; ------------------------------------------------------------

;; Emacs has no hook that says when redisplay ends.  A zero-delay timer
;; scheduled from its first Lisp hook runs as soon as redisplay returns to
;; the command loop, which gives a frame span: the Lisp hooks plus the C
;; drawing in between.  Long frames are marked as jank against
;; `tuned-perf-trace-frame-budget', the way a SurfaceFlinger trace marks a
;; missed vsync.
;;
;; Running a timer makes Emacs redisplay, so that same timer would start the
;; next frame, whose timer would start the next, and so on: a recording would
;; spend its whole time in a redisplay loop of its own making.  The first
;; redisplay after the timer is therefore discarded as an echo
;; (`tuned-perf-trace-frame-echo-suppression'), and the next command, timer
;; or process callback clears the flag for the frame the user actually sees.

(defun tuned-perf--frame-open ()
  "Open a redisplay frame when none is open, and return it.
The frame is closed by `tuned-perf--redisplay-frame-end'.  Returns nil
when the redisplay is the echo of the tracer's own frame timer."
  (when (and tuned-perf--recording
             (not tuned-perf--inside)
             (memq 'redisplay tuned-perf-trace-categories))
    (cond
     (tuned-perf--frame tuned-perf--frame)
     ((and tuned-perf-trace-frame-echo-suppression tuned-perf--frame-echo)
      (setq tuned-perf--echo-count (1+ tuned-perf--echo-count))
      nil)
     (t
      (let* ((now (tuned-perf--elapsed))
             (selected (selected-window))
             (buffer (and (window-live-p selected)
                          (window-buffer selected))))
        (setq tuned-perf--frame
              (tuned-perf--make-frame
               :start now
               :interval (and tuned-perf--last-frame-start
                              (- now tuned-perf--last-frame-start))
               :key-latency (and tuned-perf--last-key-time
                                 (- now tuned-perf--last-key-time))
               :command-latency (and tuned-perf--last-command-start
                                     (- now tuned-perf--last-command-start))
               :after-command (and tuned-perf--last-command-end
                                   (- now tuned-perf--last-command-end))
               :windows 0
               :spans nil
               :fontified 0
               :selected-buffer (and buffer
                                     tuned-perf-trace-record-names
                                     (buffer-name buffer))
               :selected-mode (and buffer
                                   (with-current-buffer buffer
                                     (symbol-name major-mode)))))
        ;; Latencies belong to the first frame after the input or command;
        ;; a later idle-timer redisplay must not report them again.
        (setq tuned-perf--last-frame-start now
              tuned-perf--last-key-time nil
              tuned-perf--last-command-start nil
              tuned-perf--last-command-end nil)
        (setf (tuned-perf--frame-main tuned-perf--frame)
              (tuned-perf--main-push "redisplay" (list :kind "frame")))
        (setq tuned-perf--frame-timer
              (run-at-time 0 nil #'tuned-perf--redisplay-frame-end))
        tuned-perf--frame)))))

(defun tuned-perf--frame-note-window (window)
  "Count WINDOW in the open frame and mark its redisplay once per frame."
  (when (and tuned-perf--frame (window-live-p window))
    (let ((frame tuned-perf--frame))
      (unless (memq window (tuned-perf--frame-seen frame))
        (push window (tuned-perf--frame-seen frame))
        (cl-incf (tuned-perf--frame-windows frame)))
      (when (and tuned-perf-trace-redisplay-detail
                 (not (memq window (tuned-perf--frame-pre-seen frame))))
        ;; The marker is written only if the frame itself is recorded.
        (push window (tuned-perf--frame-pre-seen frame))))))

(defun tuned-perf--mark-window-redisplay (window &optional timestamp)
  "Record an instant saying that WINDOW is being redisplayed.
TIMESTAMP defaults to now."
  (when (window-live-p window)
    (let* ((buffer (window-buffer window))
           (name (if (and tuned-perf-trace-record-names
                          (buffer-name buffer))
                     (format "redisplay %s" (buffer-name buffer))
                   "redisplay window"))
           (args (append (list :mode (with-current-buffer buffer
                                       (symbol-name major-mode))
                               :selected (if (eq window (selected-window))
                                             t :false)
                               :width (window-body-width window)
                               :height (window-body-height window))
                         (when tuned-perf-trace-record-names
                           (list :buffer (buffer-name buffer))))))
      (tuned-perf--record "i" name "redisplay"
                           (or timestamp (tuned-perf--elapsed))
                           nil 5 args))))

(defun tuned-perf--frame-note-phase (phase)
  "Remember that PHASE ran in the open redisplay frame."
  (when tuned-perf--frame
    (let ((frame tuned-perf--frame))
      (pcase phase
        ('window-scroll
         (setf (tuned-perf--frame-scroll frame) t))
        ('window-size-change
         (setf (tuned-perf--frame-resize frame) t))
        ('window-state-change
         (setf (tuned-perf--frame-state frame) t))
        ('window-buffer-change
         (setf (tuned-perf--frame-buffer-change frame) t))))))

(defun tuned-perf--defer-span (name start duration args)
  "Keep a redisplay span for the open frame, or record it when none is open.
Deferring lets a coalesced frame cost no trace events."
  (if tuned-perf--frame
      (push (list name start duration args)
            (tuned-perf--frame-spans tuned-perf--frame))
    (tuned-perf--record "X" name "redisplay" start duration 5 args)))

(defun tuned-perf--redisplay-phase-begin (phase &optional window)
  "Start the Lisp redisplay phase PHASE, for WINDOW when one is known."
  (when (and tuned-perf--recording (not tuned-perf--inside))
    ;; `tuned-perf--frame-open' returns nil for the redisplay the tracer's own
    ;; frame timer caused; that redisplay is not a frame, so it gets no phase.
    (when (tuned-perf--frame-open)
      (when (windowp window)
        (tuned-perf--frame-note-window window))
      (tuned-perf--frame-note-phase phase)
      (when tuned-perf-trace-redisplay-detail
        (when tuned-perf--redisplay-phase
          (tuned-perf--redisplay-phase-end t))
        (setq tuned-perf--redisplay-phase
              (list phase (tuned-perf--elapsed)
                    (and (windowp window) window)))))))

(defun tuned-perf--redisplay-phase-end (&optional interrupted)
  "End the open Lisp redisplay phase, marking it INTERRUPTED if asked."
  (when (and tuned-perf--recording
             (not tuned-perf--inside)
             tuned-perf--redisplay-phase)
    (let* ((phase tuned-perf--redisplay-phase)
           (name (symbol-name (car phase)))
           (start (nth 1 phase))
           (window (nth 2 phase))
           (args (list :phase name)))
      (setq tuned-perf--redisplay-phase nil)
      (when interrupted
        (setq args (append args (list :interrupted t))))
      (when (window-live-p window)
        (let ((buffer (window-buffer window)))
          (setq args (append args
                             (list :mode
                                   (with-current-buffer buffer
                                     (symbol-name major-mode))))
                args (if tuned-perf-trace-record-names
                         (append args (list :buffer (buffer-name buffer)))
                       args))))
      (tuned-perf--defer-span name start
                               (- (tuned-perf--elapsed) start) args))))

(defun tuned-perf--pre-redisplay (&optional window)
  "Note the redisplay of WINDOW, opening a frame when needed."
  (when (and tuned-perf--recording (not tuned-perf--inside))
    (when (tuned-perf--frame-open)
      (when (windowp window)
        (tuned-perf--frame-note-window window)))))

(defun tuned-perf--window-state-change-begin (&optional thing)
  "Start the span of `window-state-change-functions' for THING."
  (tuned-perf--redisplay-phase-begin 'window-state-change
                                      (and (windowp thing) thing)))

(defun tuned-perf--window-state-change-end (&optional _thing)
  "End the span of `window-state-change-functions'."
  (tuned-perf--redisplay-phase-end))

(defun tuned-perf--window-size-change-begin (&optional thing)
  "Start the span of `window-size-change-functions' for THING."
  (tuned-perf--redisplay-phase-begin 'window-size-change
                                      (and (windowp thing) thing)))

(defun tuned-perf--window-size-change-end (&optional _thing)
  "End the span of `window-size-change-functions'."
  (tuned-perf--redisplay-phase-end))

(defun tuned-perf--window-buffer-change-begin (&optional thing)
  "Start the span of `window-buffer-change-functions' for THING."
  (tuned-perf--redisplay-phase-begin 'window-buffer-change
                                      (and (windowp thing) thing)))

(defun tuned-perf--window-buffer-change-end (&optional _thing)
  "End the span of `window-buffer-change-functions'."
  (tuned-perf--redisplay-phase-end))

(defun tuned-perf--window-scroll-begin (window _start)
  "Start the span of `window-scroll-functions' for WINDOW."
  (tuned-perf--redisplay-phase-begin 'window-scroll window))

(defun tuned-perf--window-scroll-end (_window _start)
  "End the span of `window-scroll-functions'."
  (tuned-perf--redisplay-phase-end))

(defun tuned-perf--state-change-hook-begin ()
  "Start the span of `window-state-change-hook'."
  (tuned-perf--redisplay-phase-begin 'window-state-change-hook))

(defun tuned-perf--state-change-hook-end ()
  "End the span of `window-state-change-hook'."
  (tuned-perf--redisplay-phase-end))

(defun tuned-perf--redisplay-frame-end (&optional cut)
  "Close the open redisplay frame.  CUT says the recording is stopping.
A frame faster than `tuned-perf-trace-frame-min-interval' is coalesced into
the next recorded frame; a janky frame is always recorded."
  (when (and tuned-perf--recording (not tuned-perf--inside))
    (tuned-perf--redisplay-phase-end)
    (let ((frame tuned-perf--frame)
          (timer tuned-perf--frame-timer))
      (when frame
        (setq tuned-perf--frame nil
              tuned-perf--frame-timer nil)
        (when (timerp timer)
          (ignore-errors (cancel-timer timer)))
        ;; Emacs redisplays as soon as this timer returns.  That redisplay is
        ;; the tracer's echo, not a frame the user caused.
        (unless cut
          (setq tuned-perf--frame-echo t))
        (let* ((now (tuned-perf--elapsed))
               (start (tuned-perf--frame-start frame))
               (duration (max 0 (- now start)))
               (budget (* 1000000.0 (or tuned-perf-trace-frame-budget 0)))
               (jank (and (> duration budget) t))
               (min-interval
                (* 1000000.0 (or tuned-perf-trace-frame-min-interval 0)))
               (since-recorded
                (and tuned-perf--last-recorded-frame-start
                     (- start tuned-perf--last-recorded-frame-start)))
               (record (or jank
                           (null since-recorded)
                           (>= since-recorded min-interval)))
               (interval (or since-recorded
                             (tuned-perf--frame-interval frame))))
          (setq tuned-perf--frame-count (1+ tuned-perf--frame-count))
          (when jank
            (setq tuned-perf--jank-count (1+ tuned-perf--jank-count)))
          (when (> duration tuned-perf--frame-max)
            (setq tuned-perf--frame-max duration))
          (if (not record)
              (progn
                (setq tuned-perf--coalesced-pending
                      (1+ tuned-perf--coalesced-pending)
                      tuned-perf--coalesced-count
                      (1+ tuned-perf--coalesced-count))
                ;; Too fast to be a frame the user saw: leave it out of the
                ;; band, which covers the gap with idle time.
                (tuned-perf--main-abandon (tuned-perf--frame-main frame)))
            (let ((pending tuned-perf--coalesced-pending))
              (setq tuned-perf--last-recorded-frame-start start
                    tuned-perf--coalesced-pending 0
                    tuned-perf--recorded-frame-count
                    (1+ tuned-perf--recorded-frame-count))
              ;; Details first, so the frame span stays the newest event.
              (dolist (window (reverse (tuned-perf--frame-pre-seen frame)))
                (tuned-perf--mark-window-redisplay window start))
              (dolist (span (reverse (tuned-perf--frame-spans frame)))
                (tuned-perf--record "X" (nth 0 span) "redisplay"
                                     (nth 1 span) (nth 2 span) 5
                                     (nth 3 span)))
              (let ((args (append
                           (list :windows (tuned-perf--frame-windows frame)
                                 :fontified (tuned-perf--frame-fontified frame)
                                 :jank (if jank t :false))
                           (when interval
                             (list :interval-ms (tuned-perf--ms interval)))
                           (when (> pending 0)
                             (list :coalesced pending))
                           (when (tuned-perf--frame-key-latency frame)
                             (list :key-latency-ms
                                   (tuned-perf--ms
                                    (tuned-perf--frame-key-latency frame))))
                           (when (tuned-perf--frame-command-latency frame)
                             (list :command-latency-ms
                                   (tuned-perf--ms
                                    (tuned-perf--frame-command-latency frame))))
                           (when (tuned-perf--frame-after-command frame)
                             (list :after-command-ms
                                   (tuned-perf--ms
                                    (tuned-perf--frame-after-command frame))))
                           (when (tuned-perf--frame-scroll frame)
                             (list :scrolled t))
                           (when (tuned-perf--frame-resize frame)
                             (list :resized t))
                           (when (tuned-perf--frame-state frame)
                             (list :state-changed t))
                           (when (tuned-perf--frame-buffer-change frame)
                             (list :buffer-changed t))
                           (when (tuned-perf--frame-selected-buffer frame)
                             (list :buffer
                                   (tuned-perf--frame-selected-buffer frame)))
                           (when (tuned-perf--frame-selected-mode frame)
                             (list :mode
                                   (tuned-perf--frame-selected-mode frame)))
                           (when cut (list :cut t)))))
                ;; The band says what the user was waiting for: the time from
                ;; the key or the command to the end of this frame.
                (tuned-perf--main-close
                 (tuned-perf--frame-main frame) "redisplay"
                 (append (list :kind "frame"
                               :windows (tuned-perf--frame-windows frame)
                               :jank (if jank t :false))
                         (when jank (list :cname "bad"))
                         (when (> pending 0)
                           (list :coalesced pending))
                         (let ((latency (or (tuned-perf--frame-key-latency
                                             frame)
                                            (tuned-perf--frame-command-latency
                                             frame))))
                           (when latency
                             (list :visible-ms
                                   (tuned-perf--ms (+ latency duration)))))))
                (tuned-perf--record "X" "redisplay frame" "redisplay"
                                     start duration 5 args)
                ;; Jank is a discrete event (a caret at the start of the bad
                ;; frame), not a 0/1 counter curve.
                (when jank
                  (tuned-perf--record
                   "i" "^" "redisplay" start nil 5
                   (append (list :frame-ms (tuned-perf--ms duration)
                                 :budget-ms (tuned-perf--ms budget)
                                 :windows (tuned-perf--frame-windows frame))
                           (when (> pending 0)
                             (list :coalesced pending))
                           (when (tuned-perf--frame-selected-buffer frame)
                             (list :buffer
                                   (tuned-perf--frame-selected-buffer frame)))
                           (when (tuned-perf--frame-selected-mode frame)
                             (list :mode
                                   (tuned-perf--frame-selected-mode
                                    frame))))))
                (when (memq 'counters tuned-perf-trace-categories)
                  (tuned-perf--record
                   "C" "redisplay frame" "counters" now nil nil
                   (append (list :ms (tuned-perf--ms duration)
                                 :interval-ms
                                 (tuned-perf--ms (or interval 0))
                                 :windows
                                 (tuned-perf--frame-windows frame))
                           (when (> pending 0)
                             (list :coalesced pending)))))))))))))

(defun tuned-perf--jit-lock-around (original start)
  "Time ORIGINAL, a `jit-lock-function' call starting at START."
  (if (or (not tuned-perf--recording) tuned-perf--inside)
      (funcall original start)
    (let ((begin (tuned-perf--elapsed))
          (buffer (and tuned-perf-trace-record-names (buffer-name)))
          (file (and tuned-perf-trace-record-names (buffer-file-name)))
          (mode (symbol-name major-mode))
          (chars (if (numberp start)
                     (max 0 (- (point-max) start))
                   0)))
      (when tuned-perf--frame
        (cl-incf (tuned-perf--frame-fontified tuned-perf--frame) chars))
      (unwind-protect
          (funcall original start)
        ;; The main band counts fontification too.  Outside a frame, nothing
        ;; else would show that Lisp ran here, and the gap would read as idle.
        (tuned-perf--main-splice "jit-lock" (list :kind "span" :mode mode)
                                 begin (tuned-perf--elapsed))
        (tuned-perf--defer-span
         "jit-lock" begin (- (tuned-perf--elapsed) begin)
         (append (list :mode mode :chars chars)
                 (when buffer (list :buffer buffer))
                 (when file (list :file file))))))))

;;; ============================================================
;;; The main band: what the user perceives
;;; ============================================================

;; Emacs Lisp is single-threaded.  At any instant the main thread runs one
;; command, one timer, one process callback, one redisplay or one collection,
;; or it waits for input.  The band shows exactly that, like one CPU row in a
;; systrace: one slice at a time, with nothing drawn while Emacs waits, so a
;; reader sees "Emacs was busy for 300 ms here" without adding up overlapping
;; spans first.  Everything else in the trace explains that band; nothing else
;; has to be read to know whether the user was waiting.

(defun tuned-perf--main-on-p ()
  "Non-nil when the main band is recording."
  (and tuned-perf--recording
       (not tuned-perf--inside)
       (memq 'main tuned-perf-trace-categories)))

(defun tuned-perf--main-record (name args start end)
  "Write one main-band slice NAME with ARGS, from START to END, and count it."
  (when (> end start)
    (let ((duration (- end start)))
      (tuned-perf--record "X" name "main" start duration 12 args)
      (setq tuned-perf--main-blocks (1+ tuned-perf--main-blocks)
            tuned-perf--main-busy (+ tuned-perf--main-busy duration)
            tuned-perf--main-recent
            (seq-take (cons (list name start end duration)
                            tuned-perf--main-recent)
                      4))
      (when (> duration tuned-perf--main-longest)
        (setq tuned-perf--main-longest duration
              tuned-perf--main-longest-name name)))))

(defun tuned-perf--main-key-args (now)
  "Return arguments naming what the key taken at NOW may have waited behind.
Emacs takes a key only between two activities, so the interesting case is a
key taken a few milliseconds after an activity of some length ended: the key
was in the input queue the whole time.  Return nil when nothing recent was
worth naming."
  (let* ((recent (seq-take-while
                  (lambda (entry)
                    (<= (- now (nth 2 entry)) tuned-perf--main-key-window))
                  tuned-perf--main-recent))
         (busiest (car (sort (copy-sequence recent)
                             (lambda (a b) (> (nth 3 a) (nth 3 b)))))))
    (when (and busiest (>= (nth 3 busiest) tuned-perf--main-key-minimum))
      (list :busiest (nth 0 busiest)
            :busiest-ms (tuned-perf--ms (nth 3 busiest))))))

(defun tuned-perf--main-add-idle (start end)
  "Count the gap from START to END as idle time on the main band.
Nothing is written: idle is the empty space between two slices, so a reader
sees the work and not a wall of slices saying that nothing happened."
  (when (and start (> end start))
    (setq tuned-perf--main-idle (+ tuned-perf--main-idle (- end start)))))

(defun tuned-perf--main-emit (slice end &optional name args)
  "Write SLICE up to END, then move its start to END.
NAME and ARGS, when given, replace the ones the slice was opened with."
  (let ((start (aref slice 2)))
    (when (> end start)
      (tuned-perf--main-record (or name (aref slice 0))
                               (or args (aref slice 1))
                               start end))
    (aset slice 2 end)))

(defun tuned-perf--main-resume (now &optional from)
  "Resume the activity under the one that just ended.
FROM is where the resumed activity, or the idle time, starts; it defaults
to NOW.  A dropped slice passes its own start, so its time goes to what
encloses it instead of disappearing."
  (if tuned-perf--main-spine
      (let ((parent (pop tuned-perf--main-spine)))
        (aset parent 2 (or from now))
        (setq tuned-perf--main-active parent))
    (setq tuned-perf--main-active nil
          tuned-perf--main-empty-at (or from now))))

(defun tuned-perf--main-push (name &optional args)
  "Start NAME with ARGS on the main band and return its slice.
The slice is a mutable vector used as an identity token: pass it back to
`tuned-perf--main-close' when the activity ends.  Returns nil, and records
nothing, when the band is off."
  (when (tuned-perf--main-on-p)
    (let ((now (tuned-perf--elapsed))
          (active tuned-perf--main-active))
      (cond
       (active
        (tuned-perf--main-emit active now)
        (push active tuned-perf--main-spine))
       (tuned-perf--main-empty-at
        (tuned-perf--main-add-idle tuned-perf--main-empty-at now)))
      (setq tuned-perf--main-empty-at nil
            tuned-perf--main-active
            (vector name (or args (list :kind "span")) now)))))

(defun tuned-perf--main-end (slice now write &optional name args)
  "End SLICE at NOW.
WRITE says whether SLICE itself is written.  NAME and ARGS replace the ones
it was opened with.

When activities that started inside SLICE are still open, they cover the
time SLICE has left: it cannot have run after them.  The innermost one is
written up to NOW, and the rest are dropped, because writing them too would
count the same microseconds twice and make slices overlap their parents.
This is what an out-of-order close looks like: a redisplay frame ends only
when its timer runs, which is after the command that caused the redisplay
has already returned."
  (cond
   ((eq slice tuned-perf--main-active)
    (if write
        (progn
          (tuned-perf--main-emit slice now name args)
          (tuned-perf--main-resume now))
      (tuned-perf--main-resume now (aref slice 2))))
   ((memq slice tuned-perf--main-spine)
    (when (and write tuned-perf--main-active)
      (tuned-perf--main-emit tuned-perf--main-active now))
    (setq tuned-perf--main-active nil)
    (while (and tuned-perf--main-spine
                (not (eq (pop tuned-perf--main-spine) slice))))
    (tuned-perf--main-resume now))))

(defun tuned-perf--main-close (slice &optional name args)
  "Close SLICE on the main band and resume what it interrupted.
NAME and ARGS, when given, replace the ones the slice was opened with: a
frame knows its duration and jank only once it has ended.

A close can arrive after the slice it belongs to has already been cut, and
can arrive while activities it started are still open: a redisplay frame,
for one, ends only when its timer runs, which is after the command that
caused the redisplay has returned.  Matching by identity rather than by
name keeps such an out-of-order close from resurrecting a finished slice
and stretching it over the idle time that follows."
  (when (and tuned-perf--recording slice)
    (tuned-perf--main-end slice (tuned-perf--elapsed) t name args)))

(defun tuned-perf--main-abandon (slice)
  "Close SLICE without writing it, so its time becomes idle or its parent's.
A redisplay too fast to be a frame the user saw is dropped this way, so it
does not become a sliver of its own."
  (when (and tuned-perf--recording slice)
    (tuned-perf--main-end slice (tuned-perf--elapsed) nil)))

(defun tuned-perf--main-splice (name args start end)
  "Write NAME with ARGS on the main band from START to END.
When the band is inside an activity, that activity is split around the new
slice and resumes after it, with the same identity.  A garbage collection
knows its duration only after it has finished, which is why it needs this
rather than push and close."
  (when (tuned-perf--main-on-p)
    (let ((active tuned-perf--main-active)
          (now (max end (tuned-perf--elapsed))))
      (cond
       (active
        (when (< (aref active 2) start)
          (tuned-perf--main-emit active start))
        (tuned-perf--main-record name args start end)
        (aset active 2 now))
       (tuned-perf--main-empty-at
        (tuned-perf--main-add-idle tuned-perf--main-empty-at start)
        (tuned-perf--main-record name args start end)
        (setq tuned-perf--main-empty-at now))
       (t
        (tuned-perf--main-record name args start end)
        (setq tuned-perf--main-empty-at now))))))

(defun tuned-perf--main-flush ()
  "Close the main band: end the running slice and count the tail as idle."
  (when (and tuned-perf--recording
             (memq 'main tuned-perf-trace-categories))
    ;; Close from the innermost activity outwards: a frame still open at stop
    ;; sits inside the command or timer that started it.
    (while tuned-perf--main-active
      (tuned-perf--main-close tuned-perf--main-active))
    (when tuned-perf--main-empty-at
      (tuned-perf--main-add-idle tuned-perf--main-empty-at
                                 (tuned-perf--elapsed)))
    (setq tuned-perf--main-active nil
          tuned-perf--main-spine nil
          tuned-perf--main-empty-at nil
          tuned-perf--main-commands nil)))

(defun tuned-perf--scan ()
  "Periodic work of a recording: new processes and the mode line."
  (when tuned-perf--recording
    (when (memq 'processes tuned-perf-trace-categories)
      (tuned-perf--wrap-new-processes))
    (tuned-perf--update-mode-line)))

;;; ============================================================
;;; User-named functions
;;; ============================================================

(defun tuned-perf--primitive-safe-p (function)
  "Return non-nil when FUNCTION may be advised without a trampoline.
A C primitive on a native-comp Emacs would have its trampoline compiled
synchronously by `advice-add', freezing the UI for about a second, so it
is refused unless native compilation is unavailable."
  (let ((definition (and (fboundp function) (indirect-function function))))
    (or (not (subr-primitive-p definition))
        (not (and (fboundp 'native-comp-available-p)
                  (native-comp-available-p))))))

(defun tuned-perf--check-traceable (function)
  "Signal a `user-error' when FUNCTION cannot be traced."
  (cond
   ((not (symbolp function))
    (user-error "Trace a function symbol, not %S" function))
   ((not (fboundp function))
    (user-error "No such function: %s" function))
   ((tuned-perf--own-function-p function)
    (user-error "tuned-perf does not trace itself: %s" function))
   ((not (tuned-perf--primitive-safe-p function))
    (user-error "Refusing to advise the C primitive %s: native-comp would compile a trampoline synchronously"
                function))))

(defun tuned-perf--install-function-advice (function)
  "Install the tracing advice on FUNCTION."
  (unless (advice-member-p #'tuned-perf--function-advice function)
    (puthash (symbol-function function) (symbol-name function)
             tuned-perf--function-origins)
    (advice-add function :around #'tuned-perf--function-advice)))

(defun tuned-perf--remove-function-advice (function)
  "Remove the tracing advice from FUNCTION."
  (when (advice-member-p #'tuned-perf--function-advice function)
    (advice-remove function #'tuned-perf--function-advice)))

(tuned-perf-define-span-advice tuned-perf--function-advice
  "a user-named function" (&rest args) (apply original args)
  "functions" 6
  (or (gethash original tuned-perf--function-origins) "function")
  (append (list :mode (symbol-name major-mode))
          (when tuned-perf-trace-record-names
            (list :buffer (buffer-name)))
          (when tuned-perf-trace-record-names
            (list :file (buffer-file-name))))
  nil "It names the function from the advice table.")

;;;###autoload
(defmacro tuned-perf-with-span (name &rest body)
  "Run BODY and, while recording, put it on the timeline as NAME.
Outside a recording this is just BODY plus one variable check.  A
non-local exit still ends the span."
  (declare (indent 1) (debug (form body)))
  `(if (not (and tuned-perf--recording
                 (memq 'functions tuned-perf-trace-categories)))
       (progn ,@body)
     (let ((span-name (format "%s" ,name))
           (span-start (tuned-perf--elapsed))
           (span-buffer (and tuned-perf-trace-record-names (buffer-name)))
           (span-file (and tuned-perf-trace-record-names (buffer-file-name)))
           (span-mode (symbol-name major-mode)))
       (let ((slice (tuned-perf--main-push span-name (list :kind "span"))))
         (unwind-protect
             (progn ,@body)
           (tuned-perf--main-close slice span-name)
           (tuned-perf--record
            "X" span-name "functions" span-start
            (- (tuned-perf--elapsed) span-start) 6
            (append (list :mode span-mode)
                    (when span-buffer (list :buffer span-buffer))
                    (when span-file (list :file span-file)))))))))

;;; ============================================================
;;; Installation and teardown
;;; ============================================================

(tuned-perf-define-span-advice tuned-perf--mx-around
  execute-extended-command (&rest args) (apply original args)
  "commands" 1
  (format "M-x %s" (or this-command "?"))
  (when tuned-perf-trace-record-names
    (list :buffer (buffer-name)))
  nil "It names the command that M-x ran.")

(defun tuned-perf--minibuffer-setup ()
  "A minibuffer takes the thread, so the commands open around it wait.
Their slices end here, and they are kept as suspended entries until the
minibuffer exits.  The time in the minibuffer is then idle or the minibuffer's
own commands, never the command that opened it."
  (setq tuned-perf--main-commands
        (mapcar (lambda (entry)
                  (if (vectorp entry)
                      (let ((name (aref entry 0))
                            (args (aref entry 1)))
                        (tuned-perf--main-close entry)
                        (list 'suspended name args))
                    entry))
                tuned-perf--main-commands)))

(defun tuned-perf--minibuffer-exit ()
  "The minibuffer gives the thread back, so the commands around it resume.
`exit-minibuffer' leaves through a throw, so the post-command hook never runs
for the command that exits; its slice ends here instead.  The suspended
commands reopen, outermost first, so the innermost one is the running slice."
  (while (vectorp (car tuned-perf--main-commands))
    (tuned-perf--main-close (pop tuned-perf--main-commands)))
  ;; Reopen outermost first: each push ends the one before it, so the
  ;; innermost is the running slice and the list keeps innermost first.
  (setq tuned-perf--main-commands
        (nreverse
         (mapcar (lambda (entry)
                   (if (eq (car-safe entry) 'suspended)
                       (tuned-perf--main-push (nth 1 entry) (nth 2 entry))
                     entry))
                 (reverse tuned-perf--main-commands)))))

(defun tuned-perf--install-commands ()
  "Install the command hooks, first and last, and the M-x span."
  (add-hook 'pre-command-hook #'tuned-perf--pre-command -100)
  (add-hook 'post-command-hook #'tuned-perf--post-command 100)
  (add-hook 'minibuffer-setup-hook #'tuned-perf--minibuffer-setup)
  (add-hook 'minibuffer-exit-hook #'tuned-perf--minibuffer-exit)
  (advice-add 'execute-extended-command :around #'tuned-perf--mx-around)
  (push (lambda ()
          (remove-hook 'pre-command-hook #'tuned-perf--pre-command)
          (remove-hook 'post-command-hook #'tuned-perf--post-command)
          (remove-hook 'minibuffer-setup-hook #'tuned-perf--minibuffer-setup)
          (remove-hook 'minibuffer-exit-hook #'tuned-perf--minibuffer-exit)
          (advice-remove 'execute-extended-command #'tuned-perf--mx-around))
        tuned-perf--installed))

(defun tuned-perf--install-timers ()
  "Install the advice on `timer-event-handler'."
  (advice-add 'timer-event-handler :around #'tuned-perf--timer-advice)
  (push (lambda ()
          (advice-remove 'timer-event-handler #'tuned-perf--timer-advice))
        tuned-perf--installed))

(defun tuned-perf--install-processes ()
  "Wrap every live process and remember to unwrap them."
  (tuned-perf--wrap-new-processes)
  (push #'tuned-perf--unwrap-processes tuned-perf--installed))

(defun tuned-perf--install-gc ()
  "Install the hook that records garbage collections."
  (setq tuned-perf--gc-elapsed gc-elapsed)
  (add-hook 'post-gc-hook #'tuned-perf--post-gc)
  (push (lambda () (remove-hook 'post-gc-hook #'tuned-perf--post-gc))
        tuned-perf--installed))

(defconst tuned-perf--redisplay-hooks
  '((window-state-change-functions
     tuned-perf--window-state-change-begin
     tuned-perf--window-state-change-end)
    (window-size-change-functions
     tuned-perf--window-size-change-begin
     tuned-perf--window-size-change-end)
    (window-buffer-change-functions
     tuned-perf--window-buffer-change-begin
     tuned-perf--window-buffer-change-end)
    (window-scroll-functions
     tuned-perf--window-scroll-begin
     tuned-perf--window-scroll-end)
    (window-state-change-hook
     tuned-perf--state-change-hook-begin
     tuned-perf--state-change-hook-end))
  "Hooks that bracket the Lisp phases of a redisplay.
Each entry is (HOOK BEGIN END); BEGIN goes at the front of the hook and
END at the back, so the span covers every other function in it.")

(defun tuned-perf--install-redisplay-hooks ()
  "Add the phase sentinels to every redisplay hook that exists."
  (dolist (entry tuned-perf--redisplay-hooks)
    (when (boundp (nth 0 entry))
      (add-hook (nth 0 entry) (nth 1 entry) -100)
      (add-hook (nth 0 entry) (nth 2 entry) 100))))

(defun tuned-perf--remove-redisplay-hooks ()
  "Remove the phase sentinels from every redisplay hook."
  (dolist (entry tuned-perf--redisplay-hooks)
    (remove-hook (nth 0 entry) (nth 1 entry))
    (remove-hook (nth 0 entry) (nth 2 entry))))

(defun tuned-perf--install-redisplay ()
  "Install the redisplay frame, its phase hooks and the font-lock advice."
  (add-hook 'pre-redisplay-functions #'tuned-perf--pre-redisplay)
  (tuned-perf--install-redisplay-hooks)
  (push (lambda ()
          (remove-hook 'pre-redisplay-functions
                       #'tuned-perf--pre-redisplay)
          (tuned-perf--remove-redisplay-hooks)
          (when (timerp tuned-perf--frame-timer)
            (cancel-timer tuned-perf--frame-timer))
          (setq tuned-perf--frame-timer nil
                tuned-perf--frame nil
                tuned-perf--redisplay-phase nil))
        tuned-perf--installed)
  (require 'jit-lock)
  (when (fboundp 'jit-lock-function)
    (advice-add 'jit-lock-function :around #'tuned-perf--jit-lock-around)
    (push (lambda ()
            (advice-remove 'jit-lock-function #'tuned-perf--jit-lock-around))
          tuned-perf--installed)))

(defun tuned-perf--install-functions ()
  "Install tracing advice on every registered function."
  (dolist (function tuned-perf--traced-functions)
    (when (and (fboundp function)
               (tuned-perf--primitive-safe-p function))
      (tuned-perf--install-function-advice function)
      (push (lambda ()
              (tuned-perf--remove-function-advice function))
            tuned-perf--installed))))

(defun tuned-perf--install-scan ()
  "Start the timer that finds new processes and refreshes the mode line."
  (let ((interval (max 0.01 (or tuned-perf-trace-process-scan-interval 0.5))))
    (setq tuned-perf--process-scan-timer
          (run-with-timer interval interval #'tuned-perf--scan))
    (push (lambda ()
            (when (timerp tuned-perf--process-scan-timer)
              (cancel-timer tuned-perf--process-scan-timer))
            (setq tuned-perf--process-scan-timer nil))
          tuned-perf--installed)))

(defun tuned-perf--install-auto-stop (seconds)
  "Stop the recording automatically after SECONDS."
  (when (and (numberp seconds) (> seconds 0))
    (setq tuned-perf--auto-stop-timer
          (run-at-time seconds nil #'tuned-perf--auto-stop))
    (push (lambda ()
            (when (timerp tuned-perf--auto-stop-timer)
              (cancel-timer tuned-perf--auto-stop-timer))
            (setq tuned-perf--auto-stop-timer nil))
          tuned-perf--installed)))

;; Each probe names the feature it needs and the category that selects it.
;; Built-in probes use the always-present `emacs' feature; optional packages
;; attach only when they are loaded, and attach themselves if they load
;; during a recording.
(tuned-perf-define-probe emacs 'commands #'tuned-perf--install-commands)
(tuned-perf-define-probe timer 'timers #'tuned-perf--install-timers)
(tuned-perf-define-probe emacs 'processes #'tuned-perf--install-processes)
(tuned-perf-define-probe emacs 'gc #'tuned-perf--install-gc)
(tuned-perf-define-probe emacs 'redisplay #'tuned-perf--install-redisplay)
(tuned-perf-define-probe emacs 'functions #'tuned-perf--install-functions)
(tuned-perf-define-probe emacs 'modes #'tuned-perf--install-modes)
(tuned-perf-define-probe emacs 'completion #'tuned-perf--install-completion)
(tuned-perf-define-probe emacs 'files #'tuned-perf--install-files)
;; The scan timer also refreshes the mode-line indicator, so it runs
;; whatever categories are selected.
(tuned-perf-define-probe emacs nil #'tuned-perf--install-scan)

(defun tuned-perf--install-probes ()
  "Install every registered probe whose feature and category apply."
  (dolist (probe tuned-perf--probes)
    (pcase-let ((`(,feature ,category ,install) probe))
      (when (and (or (null category)
                     (memq category tuned-perf-trace-categories))
                 (featurep feature))
        (funcall install)))))

(defun tuned-perf--install ()
  "Install the instrumentation the selected categories ask for.
The package probes live in tuned-perf-probes.el, which is loaded here so
the core works even when that file is absent.  A package that loads later
installs its own probe."
  (require 'tuned-perf-probes nil t)
  (tuned-perf--install-probes))

(defun tuned-perf--uninstall-all ()
  "Run every cleanup function, most recently installed first."
  (let ((installed tuned-perf--installed))
    (setq tuned-perf--installed nil)
    (dolist (cleanup installed)
      (ignore-errors (funcall cleanup)))))

(defun tuned-perf--meta-events ()
  "Return the metadata events that name each process and track.
The main band is a process group of its own, sorted above the Emacs one.
The tid given to each process event only selects its pid, see
`tuned-perf--pid-for-tid'."
  (append
   (list (vector "M" "process_sort_index" nil 0 nil tuned-perf--main-tid
                 (list :sort_index -1) nil)
         (vector "M" "process_name" nil 0 nil tuned-perf--main-tid
                 (list :name "Main thread") nil)
         (vector "M" "process_sort_index" nil 0 nil 0
                 (list :sort_index 0) nil)
         (vector "M" "process_name" nil 0 nil 0
                 (list :name "Emacs") nil))
   (mapcar (lambda (track)
             (vector "M" "thread_name" nil 0 nil (car track)
                     (list :name (cdr track)) nil))
           tuned-perf--tracks)))

(defun tuned-perf--reset-state ()
  "Forget a finished or failed recording, keeping the user settings."
  (setq tuned-perf--ring nil
        tuned-perf--capacity 0
        tuned-perf--write-index 0
        tuned-perf--count 0
        tuned-perf--meta-events nil
        tuned-perf--inside nil
        tuned-perf--command-start nil
        tuned-perf--command-name nil
        tuned-perf--command-buffer nil
        tuned-perf--command-file nil
        tuned-perf--command-mode nil
        tuned-perf--command-type nil
        tuned-perf--gc-elapsed 0
        tuned-perf--frame nil
        tuned-perf--frame-timer nil
        tuned-perf--last-frame-start nil
        tuned-perf--last-key-time nil
        tuned-perf--last-command-start nil
        tuned-perf--last-command-end nil
        tuned-perf--redisplay-phase nil
        tuned-perf--frame-count 0
        tuned-perf--jank-count 0
        tuned-perf--frame-max 0
        tuned-perf--last-recorded-frame-start nil
        tuned-perf--recorded-frame-count 0
        tuned-perf--coalesced-pending 0
        tuned-perf--coalesced-count 0
        tuned-perf--main-active nil
        tuned-perf--main-spine nil
        tuned-perf--main-commands nil
        tuned-perf--main-recent nil
        tuned-perf--main-empty-at nil
        tuned-perf--main-busy 0
        tuned-perf--main-idle 0
        tuned-perf--main-blocks 0
        tuned-perf--main-longest 0
        tuned-perf--main-longest-name nil
        tuned-perf--frame-echo nil
        tuned-perf--echo-count 0
        tuned-perf--process-scan-timer nil
        tuned-perf--auto-stop-timer nil))

(defun tuned-perf--write-marker (seconds)
  "Tell other Emacs processes that a recording of SECONDS runs.  Never fails."
  (unless tuned-perf--follower
    (ignore-errors
      (let* ((marker tuned-perf-marker-file)
             (temp (concat marker ".tmp")))
        (make-directory (file-name-directory marker) t)
        (with-temp-file temp
          (prin1 (list :dir (tuned-perf--trace-directory)
                       :started (float-time)
                       :max seconds)
                 (current-buffer)))
        (rename-file temp marker t)))))

(defun tuned-perf--remove-marker ()
  "Delete the recording marker.  Never fails."
  (unless tuned-perf--follower
    (ignore-errors (delete-file tuned-perf-marker-file))))

(defun tuned-perf--start (&optional max-seconds)
  "Start a recording, automatically stopping after MAX-SECONDS.
Any failure rolls back the instrumentation already installed and then
signals the error."
  (let ((size (max 1 (or tuned-perf-trace-ring-size 100000)))
        (seconds (or max-seconds tuned-perf-trace-max-seconds)))
    (setq tuned-perf--ring (make-vector size nil)
          tuned-perf--capacity size
          tuned-perf--write-index 0
          tuned-perf--count 0
          tuned-perf--t0 (tuned-perf--now)
          tuned-perf--started (format-time-string "%Y-%m-%dT%H:%M:%S")
          tuned-perf--installed nil
          tuned-perf--inside nil
          tuned-perf--wrapped-processes nil
          tuned-perf--async-open nil
          tuned-perf--command-start nil
          tuned-perf--frame nil
          tuned-perf--frame-timer nil
          tuned-perf--last-frame-start nil
          tuned-perf--last-key-time nil
          tuned-perf--last-command-start nil
          tuned-perf--last-command-end nil
          tuned-perf--redisplay-phase nil
          tuned-perf--frame-count 0
          tuned-perf--jank-count 0
          tuned-perf--frame-max 0
          tuned-perf--last-recorded-frame-start nil
          tuned-perf--recorded-frame-count 0
          tuned-perf--coalesced-pending 0
          tuned-perf--coalesced-count 0
          tuned-perf--main-active nil
          tuned-perf--main-spine nil
          tuned-perf--main-commands nil
          tuned-perf--main-recent nil
          tuned-perf--main-empty-at nil
          tuned-perf--main-busy 0
          tuned-perf--main-idle 0
          tuned-perf--main-blocks 0
          tuned-perf--main-longest 0
          tuned-perf--main-longest-name nil
          tuned-perf--frame-echo nil
          tuned-perf--echo-count 0
          tuned-perf--meta-events (tuned-perf--meta-events)
          tuned-perf--recording t)
    (condition-case error
        (progn
          (tuned-perf--install)
          (tuned-perf--install-auto-stop seconds)
          (tuned-perf--write-marker seconds)
          (tuned-perf--mode-line-on)
          ;; The band starts once the tracer itself is out of the way, so its
          ;; own installation is not counted as idle time.
          (setq tuned-perf--main-empty-at (tuned-perf--elapsed))
          t)
      ((error quit)
       (tuned-perf--uninstall-all)
       (tuned-perf--mode-line-off)
       (setq tuned-perf--recording nil
             tuned-perf--async-open nil)
       (tuned-perf--reset-state)
       (signal (car error) (cdr error))))))

(defun tuned-perf--stop ()
  "Stop the recording, write it out and return the file, or nil.
The instrumentation is removed even when writing fails."
  (when tuned-perf--recording
    (let ((file nil))
      (unwind-protect
          (progn
            (tuned-perf--redisplay-frame-end t)
            (tuned-perf--main-flush)
            (tuned-perf--uninstall-all)
            (tuned-perf--close-async-events)
            (tuned-perf--mode-line-off)
            (setq file (tuned-perf--write-file))
            file)
        (tuned-perf--remove-marker)
        (setq tuned-perf--recording nil)
        (tuned-perf--reset-state)))))

(defun tuned-perf--auto-stop ()
  "Stop the recording because its time limit was reached."
  (when tuned-perf--recording
    (let ((file (tuned-perf--stop)))
      (when file
        (message "tuned-perf: recording time is up, wrote %s (%d events)"
                 file tuned-perf--last-count)))))

;;; ============================================================
;;; Commands
;;; ============================================================

;;; ============================================================
;;; Following: other batch processes record while this one does
;;; ============================================================

(defun tuned-perf--read-marker ()
  "The recording marker as a plist, or nil when there is none or it is bad."
  (let ((file tuned-perf-marker-file))
    (when (and (stringp file) (file-regular-p file))
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (let ((info (read (current-buffer))))
            (and (stringp (plist-get info :dir))
                 (numberp (plist-get info :started))
                 (numberp (plist-get info :max))
                 info)))))))

(defun tuned-perf-follow-marker (prefix)
  "Record in this batch process while the main Emacs records.
Call it between units of work.  When the marker appears and is not past its
time limit, start a recording into the marker's folder, with file names that
start with PREFIX.  When the marker is gone or stale, stop and write the file.
Returns the file written on a stop, or nil.  Never signals: tracing must not
break the work it watches."
  (ignore-errors
    (setq tuned-perf--follower t
          tuned-perf--file-prefix prefix)
    (let* ((info (tuned-perf--read-marker))
           (left (and info (- (+ (plist-get info :started) (plist-get info :max))
                              (float-time)))))
      (cond
       ((and info (> left 0) (not tuned-perf--recording))
        (setq tuned-perf-trace-directory (plist-get info :dir))
        (tuned-perf--start (max 1 (ceiling left)))
        nil)
       ((and tuned-perf--recording (or (null info) (<= left 0)))
        (tuned-perf--stop))))))

(defun tuned-perf-follow-finish ()
  "Stop this process's following recording, write it and return the file."
  (when (and tuned-perf--follower tuned-perf--recording)
    (ignore-errors (tuned-perf--stop))))

;;;###autoload
(defun tuned-perf-trace-start (&optional max-seconds)
  "Start recording Emacs Lisp activity.
With a prefix argument, ask for the longest recording time in seconds
instead of using `tuned-perf-trace-max-seconds'.  Starting while a
recording runs only says so; it does not restart."
  (interactive
   (list (when current-prefix-arg
           (read-number "Longest recording (seconds): "
                        tuned-perf-trace-max-seconds))))
  (if tuned-perf--recording
      (message "tuned-perf: already recording")
    (let ((seconds (or max-seconds tuned-perf-trace-max-seconds)))
      (tuned-perf--start seconds)
      (message "tuned-perf: recording, stop with %s"
               (substitute-command-keys
                "\\[tuned-perf-trace-stop]")))))

;;;###autoload
(defun tuned-perf-trace-stop ()
  "Stop recording, remove all instrumentation and write the trace file.
Return the file name.  Does nothing but report when no recording runs."
  (interactive)
  (if (not tuned-perf--recording)
      (progn
        (message "tuned-perf: not recording")
        nil)
    (let ((file (tuned-perf--stop)))
      (when file
        (message "tuned-perf: wrote %s (%d events, %d dropped)"
                 file tuned-perf--last-count tuned-perf--last-dropped))
      file)))

;;;###autoload
(defun tuned-perf-trace-function (function)
  "Trace FUNCTION during this and every later recording.
A Lisp API, not a command: call it from your own code or config.  The
function gets an `:around' advice while recording.  C primitives are refused
unless native compilation is unavailable."
  (tuned-perf--check-traceable function)
  (add-to-list 'tuned-perf--traced-functions function)
  (if (not tuned-perf--recording)
      (message "tuned-perf: will trace %s in the next recording" function)
    (if (not (memq 'functions tuned-perf-trace-categories))
        (message "tuned-perf: %s registered, but the functions category is off"
                 function)
      (tuned-perf--install-function-advice function)
      (push (lambda () (tuned-perf--remove-function-advice function))
            tuned-perf--installed)
      (message "tuned-perf: tracing %s" function))))

;;;###autoload
(defun tuned-perf-untrace-function (function)
  "Stop tracing FUNCTION, now and in later recordings.  A Lisp API."
  (setq tuned-perf--traced-functions
        (delq function tuned-perf--traced-functions))
  (tuned-perf--remove-function-advice function)
  (message "tuned-perf: no longer tracing %s" function))

(defun tuned-perf--reveal-file (file)
  "Show FILE in a Dired buffer, in Emacs, without an external program."
  (let ((directory (file-name-directory file)))
    (dired directory)
    (when (fboundp 'dired-goto-file)
      (ignore-errors (dired-goto-file file)))))

(defun tuned-perf--latest-file ()
  "Return the most recent trace file, or nil."
  (or (and tuned-perf--last-file (file-exists-p tuned-perf--last-file)
           tuned-perf--last-file)
      (let ((files (file-expand-wildcards
                    (expand-file-name "emacs-trace-*.json"
                                      (tuned-perf--trace-directory)))))
        (car (sort files (lambda (first second)
                           (file-newer-than-file-p first second)))))))

;;;###autoload
(defun tuned-perf-trace-open-directory ()
  "Open the trace output folder in Dired, creating it if it is missing."
  (interactive)
  (let ((directory (tuned-perf--trace-directory)))
    (make-directory directory t)
    (dired directory)))

;;;###autoload
(defun tuned-perf-trace-browse ()
  "Open ui.perfetto.dev and show the trace files in a Dired buffer.
Drag the newest file from Dired into the page.  This command does not
read a trace inside Emacs: Perfetto draws it in the browser, and the file
never leaves the machine."
  (interactive)
  (browse-url "https://ui.perfetto.dev")
  (if-let* ((file (tuned-perf--latest-file)))
      (progn
        (tuned-perf--reveal-file file)
        (message "tuned-perf: drag %s into ui.perfetto.dev" file))
    (message "tuned-perf: no trace file yet; record one first")))

(provide 'tuned-perf-trace)
;;; tuned-perf-trace.el ends here
