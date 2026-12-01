# tuned-eln-opt: background native compilation of what you use

Status: implemented and enabled, and tested. `init.el` loads the module and arms the idle run; the commands below also work on their own. Code: `lisp/tuned-eln-opt.el`; tests: `tests/tuned-eln-opt-tests.el`.

Emacs can native-compile your Lisp in two ways, and both are poor fits for a personal setup. Compiling everything that loads spends time and disk on code you rarely run. Letting the JIT compile on first use blocks the main thread while it works. `tuned-eln-opt` takes a third path: a child Emacs compiles, while you are idle, only the files behind the commands, modes and minor modes you actually use.

## When it runs

- `init.el` loads the module and calls `tuned-eln-opt-arm`, which starts one idle timer of `tuned-eln-opt-idle` seconds (default 5.0). It does nothing in batch, or when `tuned-eln-opt-mode` is 0.
- The timer fires once per session. If no child from an earlier run is alive, it starts a child with `tuned-eln-opt-start`. The main Emacs reads no file for this: the child works out what there is to compile, and exits at once when there is nothing. This costs one background batch Emacs per session.
- The timer checks `tuned-eln-opt-mode` again when it fires, so setting it to 0 in `config.el` after arming still stops the run.
- There is no polling and no hook on your commands. The main Emacs compiles nothing itself.
- Normal starts prefer the compiled `.elc`/`.eln`: `init.el` sets `load-prefer-newer` to nil after Crafted's modules, which set it to t. With `TUNED_DEV=1` an edited `.el` is loaded as source again, for developing the distribution; a change without it becomes active after `bin/tuned sync` or after the idle child has compiled the file.

## Where the sources come from

| Source | Read from | Becomes |
| --- | --- | --- |
| Commands you ran | `extended-command-history` in the savehist file | The `symbol-file` of each command |
| Minor modes that were enabled | `tuned-eln-opt-minor-modes` in the savehist file | The `symbol-file` of each mode |
| Major modes of recent files | `auto-mode-alist`, applied to the names in `recentf-list` | The `symbol-file` of each mode |
| Recent Emacs Lisp files | `recentf-list` | The file itself (`.el` or `.el.gz`) |

- The savehist and recentf files are read as data, with `read-eval` bound to nil. Nothing in them is evaluated. A file larger than `tuned-eln-opt-state-max-bytes` (8 MB) is ignored with one message, so a runaway state file cannot make startup spend unbounded time and memory.
- Minor modes are recorded by `savehist-save-hook`, which lists the modes enabled globally or in some buffer at each save. The list keeps at most 200 names. A mode that is enabled during a session is therefore known to tuned-eln-opt only after the next save.
- A function's source is the `.el` (or `.el.gz`) next to the file that defines it. A C primitive has no Lisp source and is skipped.

## Which files are compiled

Each source gets one verdict. The first rule that applies decides:

1. Outside the trusted roots: skipped, "outside the trusted roots".
2. Opted out: skipped, "opts out with `no-native-compile`" (or `no-byte-compile`).
3. A test file of the distribution (`tuned-emacs/tests/`): skipped, "test file of the distribution". Its kit is only on the test `load-path`, which the compile child does not have, so native-compiling one can only fail. A forced compile still tries.
4. Larger than `tuned-eln-opt-max-source-bytes` (1 MB, uncompressed): skipped, with the size and the limit.
5. An `.eln` exists and is not older than the source, and for a `.el` the `.elc` is not older than the source and the `.eln` is newer than the `.elc`: "eln already". An `.eln` without its `.elc` is not current: Emacs does not load it. The `.eln` is looked for in the user's eln folder first, then in the folders of `native-comp-eln-load-path`, where Emacs keeps its own preloaded elns (`<version>/preloaded/`). A library that Emacs ships precompiled is therefore not compiled again.
6. Failed before, and the source has not changed since: "failed at <time>: <reason>".
7. Otherwise: "to compile".

Trusted roots are Emacs's `lisp-directory`, the package folder, the profile folder (`user-emacs-directory`), and `tuned-emacs/` when `tuned-dotfiles` is set. A file counts only when it is a regular file, not a symbolic link, and its true name lies under a root.

A file opts out by setting `no-native-compile` or `no-byte-compile` to `t`. The cookie counts on the `-*-` first line, or on a line of the local variables (a line that starts with the name, after optional spaces or `;`).

## The child process

`tuned-eln-opt-start` runs a batch Emacs with the profile's `early-init.el` and `init.el`, then calls `tuned-eln-opt-run`. The command line comes from `tuned-async-child-command`, and `tuned-eln-opt` requires `tuned-async-evaluate` only when it is about to start a child, so a normal startup does not load the evaluator:

- The child never writes the user's state. Before `init.el` loads, `savehist-file`, `recentf-save-file`, `save-place-file`, `persistent-scratch-save-file` and `project-list-file` point at a path that does not exist and whose folder is never created (not the null device: Emacs 30.1 on Linux cannot read `/dev/null`, so every child failed at startup), and after it loads the modes that save at exit are turned off. (`init.el` writes recentf while it loads, so the redirect must come first.) The report child does the same.
- Planning caches, per source, the opt-out cookie and the uncompressed size, in `tuned-eln-opt/facts.eld`, keyed by path, modification time and size. A source that has not changed is not opened again. Only the sources asked for in the run are kept in the file.
- A pid file, `tuned-eln-opt/pid` in the profile, allows one run at a time. A zombie process (exited but not yet reaped) does not count as alive.
- For each file, in history order: follow the trace marker (see Tracing), make the `.elc` beside an `.el` if it is missing or older (Emacs uses an `.eln` only beside a `.elc` older than it, so a bare `.el` never picks the `.eln` up; `.elc` files are git-ignored), then `native-compile` to the `.eln` path given by `comp-el-to-eln-filename`. The file succeeds when the `.eln` exists afterwards. The `.eln` files of earlier contents of the same file are then deleted: the name is a hash of the path plus a hash of the content, so an edit would otherwise leave the old `.eln` behind.
- A failure (an error, or no `.eln` written) is recorded with the source, its modification time, the reason and the time, and its record is kept in `tuned-eln-opt/failed.eld` until the source changes. Only the newest record of a source is kept: the pid lock's race can let two children work at once, and an edited source drops its old record.
- A run that recorded a failure exits non-zero, so `tuned-jobs` lists that run as failed and keeps its log instead of reporting a silent success. A file already on the failed list is not retried until it changes, so later runs are not marked failed for it; the report still names it as `failed`.
- Because the child loads the profile, advice added at load time makes Emacs build the trampolines of advised C primitives in the child, so the main Emacs does not build them on its first use.
- The child remembers the primitives that were advised in any session in `tuned-eln-opt/advised.eld`. For each remembered primitive that is not advised in the child and has no cached trampoline, it calls `comp-trampoline-compile`, so a feature that advises a primitive after startup does not make the next start compile it on the main thread. A trampoline is named after the primitive alone, so a cached one survives edits to the files that advise it.

The state folder, `tuned-eln-opt/` in the profile, holds the pid, the failed list, the planning facts and the advised-primitive list.

## Forcing a compile

- `tuned-eln-opt-compile-file FILE`: compiles FILE now, even if it is native already or failed before.
- `tuned-eln-opt-compile FUNCTION`: compiles the source of FUNCTION. An autoload is loaded first, so a command that is not loaded yet still works.

A forced compile ignores the failed list and the size limit. It does not ignore the trusted-root rule or an opt-out cookie.

## The report

`tuned-eln-opt-report` starts a child that prints the report, and the buffer `*tuned-eln-opt report*` shows a loader until the report arrives. Nothing is compiled. The home screen's `Native` row opens the same buffer.

Where Emacs cannot native-compile (`native-comp-available-p` is nil, as on the official Windows build, which has no libgccjit), tuned-eln-opt is off: the report says that the platform does not support native compilation, and no child is started. The idle timer, `tuned-eln-opt-start` and the force commands do nothing there either.

- Status line: how many sources come from the history, how many entries have no source, and how many files the next run compiles.
- A table with one row per source: its name without `.el` or `.el.gz`, its size in KB, its status (what this Emacs runs for it: `eln` native, `eln ready` when a current `.eln` exists but this session still runs an older `.elc` or `.el`, `elc` bytecode, `lisp` interpreted; or `failed`, `skipped`), the history entries that use it, and the force command with its full path.
- A file reaches `eln` only if it is loaded without an explicit suffix. `(load ".../init.el")` always reads that source, so its `.elc` and `.eln` are never used; the profile stubs load `init` and `early-init` without the suffix for this reason (see [startup.md](startup.md)).
- The report child loads the profile afresh, so on its own it would call every current `.eln` `eln`. `tuned-eln-opt-report` passes it a snapshot of the main Emacs's `load-history`, one kind per loaded source, and the child uses that snapshot for the status. A source that this session has not loaded yet reports the form the next load will use.
- A row whose status is `eln ready` says `reboot to switch to eln` in the last column instead of a compile command: the `.eln` is already built, and only a restart can replace the code this session runs.
- "Not compiled, and why": the skipped and failed sources, with their reasons.
- "Not yet compiled": history entries with no source, with the reason. An autoloaded command gets a hint, `(tuned-eln-opt-compile 'name)`.

## Cleaning

`tuned-eln-opt-clean` deletes every `.eln` in the user's eln folder except the subr trampolines, which are costly to rebuild, and it deletes the failed list. It refuses while a child is running. Interactively it asks for a yes-or-no answer first.

## Tracing

While `tuned-perf-trace-start` records in the main Emacs, a child run follows the recording with `tuned-perf-follow-marker` (prefix `tuned-eln-opt-trace`). The child writes its own `tuned-eln-opt-trace-*.json` into the same folder. The run is the span `tuned-eln-opt run`, and each file is a span named `native <file>`. The follow happens between files, so a file that is being compiled is not checked for the marker until it finishes. See [tuned-perf-trace.md](tuned-perf-trace.md).

## Customization

| Variable | Default | Meaning |
| --- | --- | --- |
| `tuned-eln-opt-mode` | 1 | 0: only when you run a command; 1: also once per session, after the idle delay |
| `tuned-eln-opt-idle` | 5.0 | Seconds of idle time before the once-per-session check |
| `tuned-eln-opt-max-source-bytes` | 1048576 | Largest source, uncompressed, that is compiled without force |
| `tuned-eln-opt-scope` | `(savehist minor-modes recentf packages distro)` | Which sources to compile by itself (see Scope) |

## Scope

`tuned-eln-opt-scope` is a set of two kinds of choice.

- Where a source comes from: `savehist` (the commands you ran), `minor-modes` (the minor modes that were enabled), `recentf` (the major modes of recent files, and the recent Emacs Lisp files).
- Where the file lies: `packages` (Emacs's own libraries, installed packages, and the profile folder), or `distro` (`tuned-emacs/`). With `distro`, every Emacs Lisp file of the distro is a candidate, whether or not the history mentions it: `tuned-emacs/*.el` and `tuned-emacs/lisp/*.el`. Files under `configs/`, `tests/`, `bin/` and `install/` are not distro candidates; the user folder (or `configs/` with `TUNED_AUTHOR_CONFIG=1`) is a separate trusted root. A `tests/` file that still reaches the scope through recentf or a command is skipped by the verdict above: its kit is not on the compile child's `load-path`.

The default is all five, which is what tuned-eln-opt did before the option existed. A source from a kind that is out of scope is not read at all. A source that lies in a location out of scope has no source in the report, and the row says "outside tuned-eln-opt-scope (packages)" or "(distro)". The report prints the scope it used. The explicit commands `tuned-eln-opt-compile` and `tuned-eln-opt-compile-file` ignore the scope.

## Known limits

- Verified in batch and in a real startup (a daemon, which follows the same startup path as the GUI): a fresh load of a distro file runs the native function once its `.elc` and `.eln` are in place. A file whose load names an explicit `.el` suffix stays interpreted, because `load` then reads exactly that file; the profile stubs avoid the suffix for this reason (see [startup.md](startup.md)).
- The first advice on a primitive whose trampoline is not cached still compiles it on the main thread, about a second. The child cannot prevent that first one; it makes every later start use the cache. `startup-slow.log` lists the trampolines built during a slow start.
- The minor-mode list changes only when savehist saves.
- The idle check runs once per session. A long session is not re-checked until the next start.
