# Optimising package-install

## Perfetto Trace Analysis

`package-install` does the whole installation in the command that calls it:
refresh or check the archive, download the file, unpack it, byte-compile it
and activate it.  The editor is frozen for the sum of those phases.

Two traces were recorded on 2026-11-29 with a throwaway copy of the profile
and a small package from MELPA (`s` and `f`), so the repository and the
user's package set were not touched.  The archive contents were already
cached, so no `package-refresh-contents` was needed.

The blocking trace was recorded in batch Emacs, where no redisplay
competes with the install, so its span is exactly the time the command
holds the command loop in a graphical session too.  The blocking trace has
one long span and almost nothing beside it:

| Phase                                 | Duration |
|---------------------------------------|---------:|
| `package-install` (the whole command) |  1431 ms |
| `package-download-transaction`        |  1431 ms |
| waiting for the archive response      | ~1150 ms |
| `package-unpack`                      |   121 ms |
| `package--compile` (inside unpack)    |    33 ms |
| autoload generation and activation    |  ~160 ms |

The download wait is about 80% of the command.  Unpacking takes 121 ms,
33 ms of it compiling; the parts that need Emacs and cannot be moved to a
separate machine are only that.  The rest of the time Emacs is waiting for
`stable.melpa.org`, holding the command loop.

The size of the wait is not a property of this package: it is the network
round trip, and it changes with the archive, the connection and the package
size.  A dependency-heavy package makes it worse because `package-install`
downloads one file at a time and compiles each one before starting the next.

To record it again: `M-x tuned-perf-trace-start`, `M-x package-install`,
choose a package that is not installed, `M-x tuned-perf-trace-stop`, then
read the `functions` track at `ui.perfetto.dev`.  The same recording works
for `package-refresh-contents`, which adds the archive downloads to the
same blocking span.

## Async Package Install

`tuned-package-install` keeps the same install path but moves it into a
child Emacs with the same profile.  The command only prepares the monitor
buffer, starts the child and registers it with `tuned-jobs`; the child runs
`tuned-fetch-packages` and then `tuned-install-packages` exactly as
`tuned-bootstrap` does at startup.

In the trace of an install of `f` in a graphical Emacs:

| Measurement                                 |     Result |
|---------------------------------------------|-----------:|
| UI block of the command                     |     7.4 ms |
| Same command, second package in the session |     2.1 ms |
| Background job, child start to exit         |    2257 ms |
| Child Emacs startup with this profile       | 390–530 ms |
| Process filter callbacks in the parent      |      16 ms |
| Process sentinel in the parent              |     107 ms |

The command returns before the download starts.  The mode line of the
monitor buffer shows a spinner, the child's output is appended to
`*tuned-package-install*` as it arrives, and the rest of Emacs keeps
redrawing and accepting keys.  When the child exits, the monitor says
either `installed NAME` or `install of NAME failed (exit N)`; the second
case also leaves the job in `M-x tuned-jobs` with its log.

The editor therefore stops paying for the network.  It still pays for the
child's startup and for the install itself in wall-clock time, which is why
the background job takes longer than the blocking command: the child loads
the profile before it can install anything.  That is a deliberate trade:
the child sees the same `package-user-dir`, archives, `package-selected-packages`
and `load-path` as the parent, so the package is installed into the same
place with the same configuration.

The first call in a session can be more expensive while the module and the
first monitor window are created.  Called during init for this measurement
it took 221 ms; called half a second after startup it took 9 ms, and the
second package in the same session 2 ms.  The steady-state cost is in the
low milliseconds.

| Measurement                  |         Blocking |                      Async |
|------------------------------|-----------------:|---------------------------:|
| UI block                     |          1431 ms | 7 ms first call, 2 ms warm |
| Network wait                 | on the UI thread |              child process |
| Unpack and compile           | on the UI thread |              child process |
| Editor usable during install |               no |                        yes |
| Total wall time              |          1431 ms |                    2257 ms |

## Remaining Work

The trace and the first async runs show three things worth doing:

1. **The child should initialize the archives before fetching.**  The
   child form calls `tuned-fetch-packages` directly.  Its
   `tuned-fetch--wanted` reads `package-archive-contents`, which is still
   empty in a fresh child, so it finds nothing to fetch and
   `tuned-install-packages` falls back to `package-install`, downloading
   one file at a time.  The child output of the trace confirms it:
   `Contacting host: stable.melpa.org` and `Parsing tar file`, not the
   parallel curl path.  Adding `(package--archives-initialize)` before
   `(tuned-fetch-packages ...)` in
   `tuned-package-install--child-command` makes the parallel fetch do the
   work: the child then prints `fetched 1 package(s) in parallel` instead
   of `Contacting host`, and installed the package in 1.81 s including its
   own startup.  The gain grows with the number of dependencies.
2. **The parent's package list stays stale after the child exits.**  The
   child installs into the same `package-user-dir`, but the parent's
   `package-alist` was built when it started.
   `tuned-package-install--finish` calls `package-activate-all`, which does
   not re-read the package directories, so `package-installed-p` still
   returns nil and `require` cannot find the new package until Emacs
   restarts.  Calling `(package-load-all-descriptors)` before
   `package-activate-all` refreshes the list and makes the package usable
   in the running session.
3. **The child pays 390–530 ms to load the full profile.**  Installation
   needs `package.el`, the archive cache and `tuned-package-fetch` /
   `tuned-bootstrap`; it does not need Evil, Org, pyim or the rest.  A
   `-Q --batch` child that sets `package-user-dir`, `package-archives` and
   the archive contents would cut most of that.  The current child keeps
   the profile on purpose, so it installs with exactly the parent's package
   set; a lighter child would have to reproduce that setup, and is only
   worth it once the other two fixes are in.

What does not need work is the compile step.  It is 33 ms in the trace and
moves to the child with the rest of the install; optimising byte
compilation would not change what the user notices.  The network wait is
the part that matters, and it is no longer on the UI thread.
