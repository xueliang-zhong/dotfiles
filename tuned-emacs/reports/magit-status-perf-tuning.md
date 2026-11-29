# Optimising the Git Status Window

## Perfetto Trace Analysis

Two traces were recorded on 2026-11-29 on the dotfiles repository (14
changed files), with `tuned-perf-trace` in a batch Emacs so the two ways of
opening a status can be compared under the same conditions.  A batch run
has no real redraw, so the numbers below are lower bounds for a graphical
session; what they isolate is the single-thread block that a user feels as
a frozen interface.

- **`magit-status`.** The command is one span of **618 ms**.  Inside it:
  loading Magit and its dependencies, the mode switch (4.4 ms), two
  garbage collections (16.4 ms and 18.1 ms) and one **271.8 ms redisplay
  frame**, marked `jank` against the 16.7 ms budget.  Everything happens on
  the UI thread; nothing appears until the whole status is ready.
- **`tuned-git-status`.** Entering `tuned-git-status-mode` takes 10.9 ms
  on a first open because it loads `diff-mode`; the call then starts the
  git jobs and returns, about 12 ms after the key.  Five `tuned-async` jobs
  run in parallel: `git-status-log` (15.7 ms), `git-status-status`
  (15.5 ms), `git-status-unstaged` (27.2 ms, the 50 KB work-tree diff),
  `git-status-staged` (11.4 ms) and `tuned-git-watch-scan` (16.0 ms, the
  watcher setup).  Rendering takes **5.7 ms**, and the buffer is complete
  by about 42 ms after the key.  Only the mode setup and the render touch
  the UI thread; the git wait does not.

| Phase                                |                  Magit |                                  Async status |
|--------------------------------------|-----------------------:|----------------------------------------------:|
| UI block before control returns      |                 618 ms |                ~12 ms first open (~2 ms warm) |
| Time until the content is complete   |        the same 618 ms |                                         42 ms |
| Slowest git process                  |      in the same block |                      27 ms, in the background |
| Render the status text               |      in the same block |                                        5.7 ms |
| Longest redisplay frame in the trace |      271.8 ms (`jank`) |           not reached; the call returns first |
| GC during the open                   | 2 collections, 34.5 ms | 1 collection, 16.3 ms, before the mode starts |

The trace also shows where Magit's time goes: it is not one slow git
command.  Magit loads its own Lisp and renders the buffer synchronously,
so the reported 618 ms is time the command loop cannot use for typing or
redrawing.  The async version splits the same work into four git processes
and a 5.7 ms render, so only the render and the mode setup are on the UI
thread.

These are single runs, so treat the figures as approximate.  The same
measurement in `emacs -Q --batch` (cold Magit against a cold async status,
three repositories) agrees on the shape:

| Repository | Changed files | Magit, cold | Magit, warm | Async, module load | Async, UI block | Async, first render | Async, refresh |
|------------|--------------:|------------:|------------:|-------------------:|----------------:|--------------------:|---------------:|
| dotfiles   |            14 |     0.815 s |     0.282 s |            0.089 s |         0.002 s |             0.026 s |        0.026 s |
| oxcaml     |             1 |     0.940 s |     0.413 s |            0.085 s |         0.002 s |             0.476 s |        0.095 s |

The first async open also loads `diff-mode`; a refresh skips that, which is
why `oxcaml` renders faster the second time.  The larger repository costs
more in the render, not in the wait: the diff is bigger, but it is parsed
and inserted after the git processes have already answered.

To record it again: `M-x tuned-perf-trace-start`, open the status with
`SPC g s` for Magit or `SPC g g` for the async status,
`M-x tuned-perf-trace-stop`, then open the JSON at `ui.perfetto.dev`.  Read
the `commands` track for the command span, the `tuned-async` tracks for the
git processes, and the `redisplay` track for the frames that were missed
while the status was built.

## magit-status

Magit is the reference implementation of a Git status buffer and remains
the default `SPC g s` binding.  Its cost is structural rather than a bug:

- The first `magit-status` of a session loads Magit, `magit-mode`,
  `magit-status`, `magit-section`, `magit-git` and the rest of the
  dependency graph.  On this machine that is most of the 0.8 s cold open;
  a warm status still blocks for 0.28 to 0.41 s.
- The status is rendered in the command that opens it.  The trace's
  271.8 ms frame is the visible part of that: a frame that misses many
  vsyncs, so keystrokes typed during the open wait for it.
- Everything runs in one process on the UI thread.  Even a fast local
  repository with 79 changed files produces one long command; a slow
  filesystem or a large diff makes it longer.

Magit's feature set is much larger than a status view (rebasing, log
navigation, blame, conflict resolution, forge integration), and none of
that is replaced here.  The async status is the answer to one question
only: how to see the state of the work tree without stopping Emacs.

## Async git-status

`tuned-git-status` draws the same information — `Head:`, untracked,
unstaged and staged files with hunks, and the ten most recent commits —
without loading Magit.  The design that removes the block:

- **Four git commands in parallel.** `git log`, `git status --porcelain`,
  `git diff` and `git diff --cached` start together, one per
  `tuned-async` slot.  A status with 50 changed files starts four
  processes, not one per file; the whole-repo diffs are split into
  per-file sections locally.
- **Nothing is shown until it is ready, but nothing waits for it.**
  The call returns after starting the jobs.  A status that arrives within
  0.1 s shows no spinner at all; a slower one keeps the previous content
  and says `Refreshing` in the mode line.  A first open that takes longer
  than the spinner's 0.1 s delay shows a centered spinner that does not
  change the buffer text.
- **A stale answer cannot overwrite a newer one.** A refresh starts the
  same slots, which cancels the older runs, and the buffer renders once all
  four answers are in.  This is why `g`, auto-refresh and a queued write
  can overlap without flashing older content.
- **The render is the only synchronous part.** 5.7 ms on the trace, 26 to
  200 ms across the repositories in the table.  That is the floor for
  inserting and fontifying the diff in Emacs Lisp; it is bounded by the
  diff size and does not include the git wait.
- **The rest of the workflow uses the same machinery.** `s`/`u`/`X` stage,
  unstage and discard through the per-repository write queue; `p` opens the
  push menu; `C-c C-k` stops a push, pull or fetch that cannot reach its
  remote; `RET` opens the file at the hunk line or the commit view, which
  is asynchronous too.  `Gwrite`, `Gcommit` and the status share one queue,
  so a write and a refresh never race on `.git/index.lock`.
- **Auto-refresh** watches the root, `.git` and each directory of a
  tracked or untracked file with `file-notify`, merges events and refreshes
  0.5 s after the last one, but only while the window is visible and the
  queue is idle.

The trade-off is deliberate: the async status implements the status,
staging, commit view and push/pull/fetch path, not Magit's whole transient
ecosystem.  When a task needs the rest, `M-x magit-status` is still there;
the point of `SPC g s` is that the common case no longer pays for loading
it.

See [../doc/lisp-modules.md](../doc/lisp-modules.md) for the module split
(`tuned-git-core`, `tuned-git-show`, `tuned-git-status`) and
[../doc/tuned-windows.md](../doc/tuned-windows.md) for how the status
window is placed.
