# Optimising Emacs Garbage Collection Pause

## Perfetto Trace Analysis

Emacs collects garbage in a stop-the-world mark-and-sweep pass: while it
runs, no Lisp executes and no frame is drawn.  `tuned-perf-trace` records
every collection from `post-gc-hook`, with the duration taken from
`gc-elapsed`, so the `gc` track shows exactly how long the editor was
frozen and what was on screen at that moment.

The recordings made between 2026-11-27 and 2026-11-29 hold 46 collections
over 14 traces.  The pauses are not short:

| Statistic | All 46 collections |
| --- | ---: |
| Median | 74.7 ms |
| Mean | 81.9 ms |
| 90th percentile | 127.4 ms |
| Longest | 153.6 ms |

A single busy recording (120 s, 13 collections) shows the pattern clearly:

| Measurement | Value |
| --- | ---: |
| Collections in 120 s | 13 |
| Median pause | 74.5 ms |
| Longest pause | 153.6 ms |
| Total time in GC | 1211 ms (about 1% of the recording) |
| Median gap between collections | 10.4 s |
| Collections inside a recorded redisplay frame | 13 of 13 |
| Those frames marked `jank` | 12 of 13 |

Two things follow from the trace.  First, the pause is long enough to
matter: 75 ms is four to five frames at 60 Hz, so a collection that starts
while a command is running is a visible stutter, and the 153 ms outlier
drops about nine frames.  Second, the collection is not tied to a
particular command.  It is triggered by allocation, so it lands wherever
the allocation budget happens to run out, which in a busy session is
inside redisplay: every collection in the 120 s trace overlaps a redisplay
frame, and almost every one of those frames is marked `jank`.

Collections do sometimes happen when nothing is on screen; three of the
shorter traces contain a single collection with no command or frame around
it.  The problem is that under load this is the exception, not the rule.

The recorder itself allocates one event vector per recorded event, so the
observed collection rate is an upper bound for an untraced session.  The
pause lengths are not affected by that: they are read from
`gc-elapsed`, the time Emacs really spent collecting.

## GC Threshold and Policy Tuning From User Configuration

The profile used to do two separate things:

```elisp
;; tuned-early.el: no collection during init, 128 MiB afterwards
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 128 1024 1024))))

;; xueliang-config.el: a full collection every 30 minutes of idle time
(run-with-idle-timer 1800 t 'garbage-collect)
```

The first part is right: suppressing GC while packages load removes the
startup pauses and costs only memory that is about to be freed anyway.
The second part did less than it looked like it did.

**`gc-cons-threshold` is an allocation budget, not a pause limit.**  It
says how many bytes may be allocated before the next collection.  A larger
budget means fewer collections, but each one sweeps more garbage, so the
individual pause gets longer.  The `gc-cons-percentage` default (0.1) is
combined with the threshold, not used instead of it: with a 128 MiB
threshold it only matters once the live heap passes 1.28 GiB.

A batch experiment on this profile, holding the loaded configuration and
allocating 384 MiB of short-lived lists, shows the trade-off:

| `gc-cons-threshold` | Collections | Median pause | Longest pause | Total GC time |
|--------------------:|------------:|-------------:|--------------:|--------------:|
|              32 MiB |           9 |      24.0 ms |       30.3 ms |        226 ms |
|              64 MiB |           5 |      30.5 ms |       35.2 ms |        158 ms |
|             128 MiB |           2 |      45.5 ms |       45.5 ms |         91 ms |
|             256 MiB |           1 |      73.7 ms |       73.7 ms |         74 ms |

The batch profile's live Lisp heap is only about 4.6 MiB, which is why
these pauses are shorter than the 75 ms seen in the real session; a larger
live set costs more to mark.  The direction is what matters: at 128 MiB
each collection is a 45–75 ms freeze, while at 32–64 MiB the same total
work is split into more, shorter freezes.

**The 30-minute idle timer almost never runs.**  A repeating idle timer
fires only after Emacs has been idle for the full period, so it needs half
an hour without a keystroke.  Natural collections already happen every ten
seconds under load (see the trace above), long before the timer can help.
It cannot move a collection out of the middle of a command; it only asks
for one more collection after a long pause in work.

The useful policy is the other way around: keep the threshold high enough
that allocation does not trigger a collection while the user is active, and
collect deliberately when Emacs is idle, where a 75 ms pause is invisible.
The 30-minute timer is replaced by that policy.

The obvious implementation does not work.  A repeating idle timer does not
run every `repeat` seconds while Emacs stays idle: it fires once per idle
stretch.  With `(run-with-idle-timer 1 t ...)` and the five-second guard,
the single check runs a second after the last command, finds the previous
collection too recent, and the timer never fires again until input
arrives.  A GUI test of exactly that version allocated 128 MiB in two
bursts and then sat idle for ten seconds; `gcs-done` never moved.

The working version uses an ordinary one-second timer and checks
`current-idle-time` itself.  It is what `configs/xueliang-config.el` now
does:

```elisp
(defvar xueliang-gc-last-collection (float-time)
  "Wall-clock time of the last garbage collection.")

(defvar xueliang-gc-timer nil
  "The repeating timer that collects garbage when Emacs is idle, or nil.")

(defconst xueliang-gc-cons-threshold (* 256 1024 1024)
  "Allocation budget while working, in bytes.")

(defun xueliang-gc-note-collection ()
  "Remember when the last collection finished."
  (setq xueliang-gc-last-collection (float-time)))

(defun xueliang-gc-raise-threshold ()
  "Raise the allocation budget after startup."
  (setq gc-cons-threshold xueliang-gc-cons-threshold))

(defun xueliang-gc-collect-when-idle ()
  "Collect garbage after a second of idle time, at most every five seconds.
The timer that calls this runs every second; it does nothing while the user
is typing, so a collection never interrupts a redisplay.  The minibuffer is
left alone because a collection there would stall completion."
  (let ((idle (current-idle-time)))
    (when (and idle
               (> (float-time idle) 1)
               (not (active-minibuffer-window))
               (> (- (float-time) xueliang-gc-last-collection) 5))
      (garbage-collect))))

(add-hook 'post-gc-hook #'xueliang-gc-note-collection)
;; Append: tuned-early.el also sets the threshold from `emacs-startup-hook',
;; and `add-hook' puts a new function at the front, so ours must come after.
(add-hook 'emacs-startup-hook #'xueliang-gc-raise-threshold t)
(setq xueliang-gc-timer
      (run-with-timer 1 1 #'xueliang-gc-collect-when-idle))
```

Appending to `emacs-startup-hook` matters: `tuned-early.el` sets 128 MiB
from the same hook, and `add-hook` puts a new function at the front.  With
a plain `add-hook` the 128 MiB setter would run last and win.

A GUI test of the final version (Emacs 31.1, the real profile in a
throwaway home, two 64 MiB allocation bursts at 2 s and 4 s) confirms the
policy:

| Measurement | Result |
| --- | ---: |
| Threshold after startup | 256 MiB |
| Collections during the two bursts | 0 (`gcs-done` stayed 1) |
| Collections during the following idle time | 3, at 4.8 s, 10.8 s and 16.8 s |
| Idle time at each collection | at least 4.8 s |
| Work in progress at each collection | none |
| Pause of each collection | 101 ms, 52 ms, 56 ms |

The collections land in the gaps, not in the work.  The pause lengths are
the first collection's larger heap and then the steady-state cost; with the
live set of the real session they match the 45–75 ms measured on the
traces.

The timer is not free: while Emacs stays idle it collects about every six
seconds, each collection 50–100 ms, under 1% of one core.  In exchange, a
collection is very unlikely to interrupt typing.  The remaining risk is the
user pressing a key during an idle collection; that waits for the pause to
end, but the window is one short collection every six seconds of idle, not
one every ten seconds of work.

If a shorter worst case is preferred to fewer pauses, do not run
`xueliang-gc-timer` and set the threshold to 64 MiB instead.  The
experiment above puts each pause at about 30 ms, at the cost of collecting
roughly twice as often during typing.  What does not help is keeping
128 MiB and calling `garbage-collect` every half hour: by then the budget
has triggered a dozen collections in the middle of commands.

To check the result in a working session, record one with
`M-x tuned-perf-trace-start` and stop it with `M-x tuned-perf-trace-stop`.
Before the change the `gc` events sit inside redisplay frames and the frames
are marked `jank`; after it they should cluster in the gaps between
commands, where no frame is waiting.  The frame budget and the `jank` marks
are described in [../doc/tuned-perf-trace.md](../doc/tuned-perf-trace.md).
