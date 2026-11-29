# tuned-emacs

A preformance and responsiveness focused distribution baesd on the excellent [Crafted Emacs](https://github.com/SystemCrafters/crafted-emacs).

**Measured on MacBook Air M1**
| distro installation time                  | 30 sec  |
| cold start up                             | 1.5 sec |
| blocking operations (after aysnc rewrite) | < 100ms |

**Main features & Philosophies :**

- All optimisations implemented only in emacs-lisp layer and should work on vallina emacs.
- Blocking operations are found by perfetto trace analysis and optimisd by async rewrites and configs (see example reports/org-performance-tuning.md)
- **Background native compilation (tuned-eln-opt).** Uses a child Emacs that does native-compilation the files behind your commands, major modes, minor modes and recent files. See [Background compilation](#background-compilation) and [doc/tuned-eln-opt.md](doc/tuned-eln-opt.md).
- **Perfetto trace profiling support.** `tuned-perf-trace` records commands, timers, process callbacks, GC, font-lock and redisplay frames (with jank and window/phase detail) as a Perfetto timeline, with zero cost when off. See [doc/tuned-perf-trace.md](doc/tuned-perf-trace.md).
- **Asynchronous rewrite of popular packages/commands** like magit-status, package-install, git blame, etc. Status, staging, commit, blame and the commit view run as asynchronous processes, with a spinner instead of a frozen interface. See [doc/lisp-modules.md](doc/lisp-modules.md).
- **Async extras.** Asynchronous dired, Org babel with live output and cancellation, persistent scratch, a completion stack (vertico, consult, orderless, embark, cape) with a small Vim-style floating menu driven by Evil's `C-n`/`C-p`, `TAB`, `RET` and Up/Down, and a macOS UK keyboard fix for `#`. See the completion module in [doc/lisp-modules.md](doc/lisp-modules.md).
- **Async spell checking (tuned-consult-spell).** Buffer and region scans behind a consult list, using the installed `aspell`, `hunspell` or `ispell`. See [doc/tuned-consult-spell.md](doc/tuned-consult-spell.md).
- **Asynchronous lookup (tuned-lookup).** `K` looks up the word at point without blocking: a documented Emacs Lisp symbol opens help at once, everything else shows its man page, fetched in the background and rendered with buttons for cross references. See [doc/tuned-lookup.md](doc/tuned-lookup.md).
- **Tagbar-style imenu sidebar (tuned-tagbar).** Shows the tags of the current buffer in a narrow right side window, grouped, foldable, with type icons and following point. The candidates come from Consult's imenu and Embark acts on the tag at point. See [doc/tuned-tagbar.md](doc/tuned-tagbar.md).
- **One window policy (tuned-windows).** Git status, dired, the tagbar, the dired preview, eshell, lookup pages, the task list and the compile/install monitors never take each other's windows; a source file reuses an existing source-code window instead, and Help, Lookup and `*Messages*` share a reusable view window. The policy is a global minor mode over `display-buffer-alist`, and the modules can call it directly. See [doc/tuned-windows.md](doc/tuned-windows.md).
- **Task coordination (tuned-jobs).** One registry and policy for asynchronous work: `view`, `operation`, `maintenance` and `speculative` tasks; silent success, one failure message and a lasting record; a mode-line `⟳N`/`!N` indicator; `SPC a j` lists, cancels and shows the log of every task; Git network commands fail by themselves with git's low-speed limits and ssh keepalives. See [doc/tuned-jobs.md](doc/tuned-jobs.md).
- **Shared asynchronous layer.** One composable process API (`tuned-async`) runs Git, dired listings and previews, Org `:async` source blocks, and background Lisp evaluation.
- **Unified spinner animation UI for all async tasks.** One loader design (`tuned-spinner`) shows every asynchronous task: the mode-line spinner, the centre loader, and the progress lines of background work.
- **Spacemacs-style keys and a home page.** `SPC` trees, `,` major-mode leader, a Tuned Emacs home screen with its own logo and the recent files, and a restart command that returns to the same file and point.
- **Tested without a GUI.** ERT suites for each module run in `emacs --batch`.
- **VIM keybindings**.

Design documents are in [doc/](doc/).
Performance analysis and optimisation reports are [reports/](reports/).

`tuned-` is the namespace of this project (`tuned-key-bindings`, `tuned-git-status`, `tuned-spinner`). The version is in `VERSION`; `M-x tuned-version` shows it. The configuration lives in the `tuned-emacs/` folder of the dotfiles repository.

## Background compilation

`tuned-eln-opt` compiles, in a child Emacs, the source of what your
history uses. The sources are the commands in savehist, the minor modes
that were enabled, the major modes of your recent files, and the recent
Emacs Lisp files. Each file is native-compiled only if it lies under a
trusted folder (Emacs's library, the package folder, the profile, or
this distribution), and only if it does not opt out with
`no-native-compile` or `no-byte-compile`. Files over 1 MB are skipped.
A failed file is not retried until its source changes.

- The child starts once per session, after five seconds of idle time;
  it compiles only what is left, and exits at once when nothing is.
  `tuned-eln-opt-mode` and `tuned-eln-opt-idle` change this.
- `tuned-eln-opt-scope` chooses what is compiled by itself: commands,
  minor modes and recent files from your history, and the code from
  packages or from the distro. All are on by default.
- `M-x tuned-eln-opt-report` shows each source, its size, its status and
  the command that forces a compile. Nothing is compiled by the report.
- `M-x tuned-eln-opt-start` runs the compile now.
  `M-x tuned-eln-opt-compile-file` and `M-x tuned-eln-opt-compile` force
  one file or one function.
- `M-x tuned-eln-opt-clean` deletes the compiled files and keeps the
  subr trampolines.
- While `tuned-perf-trace-start` records, the child's run is
  recorded too, into `tuned-eln-opt-trace-*.json` next to the main
  trace.

Everything is described in [doc/tuned-eln-opt.md](doc/tuned-eln-opt.md).

## Requirements

- Emacs 30 or later (developed and tested on Emacs 31.1).
- `git`, `curl` and `gpg` for package installation. `gpg` is needed for signature checks on GNU ELPA.
- `aspell`, `hunspell` or `ispell` for `tuned-consult-spell`; Emacs has no built-in dictionary.
- `man` for man pages in `tuned-lookup`; without it `K` still opens help for Emacs Lisp symbols.
- `just` is optional. Every `just emacs-*` recipe is a thin wrapper around `bin/tuned`.

## What is guaranteed, and what is not

| Claim | How it is checked |
| --- | --- |
| The distribution layer is small | Line counts of `init.el`, `early-init.el`, `lisp/tuned-key-bindings.el` and the user config (see the table in `doc/startup.md`). |
| Git does not block the UI | Reads and writes all run through `make-process`. The ERT tests assert that the loader is shown while the content has not arrived. |

Not yet asynchronous, stated plainly: package installation and removal from `list-packages` (package transactions) still run synchronously. Archive refresh is asynchronous. Installation from the CLI is parallel; see `doc/startup.md`.

## Layout

```
tuned-emacs/
├── VERSION                  Version, shown by M-x tuned-version
├── CHANGELOG.md             One section per version
├── README.md                What it is and how to install it
├── early-init.el            Puts lisp/ on load-path and loads tuned-early.el
├── init.el                  The manifest: Crafted modules, packages, layers
├── configs/                 The starting point for users, and the author's configuration
│   ├── config.el                Blank start for your settings, with comments
│   ├── packages.el              Blank start for extra packages
│   ├── xueliang-config.el       The author's config.el (loaded with TUNED_AUTHOR_CONFIG=1)
│   ├── xueliang-packages.el     The author's packages.el
│   └── xueliang-utils.el        Helpers behind the author's bindings
├── assets/                  tuned-emacs-logo.svg, the home screen logo
├── lisp/                    Modules loaded with `require'
│   ├── tuned-early.el              Early startup: GC, frame chrome, package archives
│   ├── tuned-core.el               Version, paths and progress reporting
│   ├── tuned-crafted.el            The only file that names Crafted
│   ├── tuned-key-bindings.el       Spacemacs-style key bindings (SPC tree, M-m, ...)
│   ├── tuned-home.el               The home screen: logo, recent files 1-9, links, jobs, startup time
│   ├── tuned-bootstrap.el          Package installation: refresh, fetch, retry
│   ├── tuned-async.el              Asynchronous processes: ownership, slots, queues
│   ├── tuned-spinner.el            Shared loader: kernel and mode-line slot
│   ├── tuned-async-evaluate.el     Child Emacs command lines and evaluation
│   ├── tuned-git-core.el           Git processes and parsing
│   ├── tuned-git-show.el           Diff and commit views, faces
│   ├── tuned-git-status.el         Status rendering, mode and auto refresh
│   ├── tuned-git-commands.el       Gstatus, Gblame, Gwrite, Gcommit
│   ├── tuned-consult-spinner.el    Spinner for asynchronous consult lists
│   ├── tuned-consult-spell.el      Spell checks in a consult list
│   ├── tuned-tagbar.el             Tagbar-style imenu sidebar (F8)
│   ├── tuned-org-babel-async.el    `:async yes' for Org source blocks
│   ├── tuned-dired.el              Asynchronous dired listings and previews
│   ├── tuned-windows.el            Roles and one display policy for windows
│   ├── tuned-jobs.el               Task registry, policy, list and indicator
│   ├── tuned-perf-trace.el         Chrome JSON timelines of Lisp work
│   ├── tuned-perf-probes.el        Its probes for tuned-async, vertico, tuned-completion, pyim
│   ├── tuned-package-fetch.el      Parallel download and signature check of packages
│   ├── tuned-native-compile.el     Native-compile queue and its monitor
│   ├── tuned-package-install.el    Asynchronous package install
│   ├── tuned-eln-opt.el            Background native compilation of what you use
│   ├── tuned-doctor.el             Health checks behind M-x tuned-doctor
│   └── tuned-autoloads.el          Generated autoloads (do not edit)
├── bin/
│   └── tuned                     The CLI: install, sync, doctor, test, upgrade, run
├── install/
│   └── emacs-setup.sh            Compatibility shim for the old command names
├── tests/                   ERT suites (see "Testing")
├── doc/                     Design notes and reference documents
├── crafted.lock             Crafted Emacs repository URL and pinned commit
└── LICENSE                  License
```

## Your configuration

Your files live in a user folder outside the distribution.  It is looked up in
this order, and the first one that exists wins:

1. the profile stub's `tuned-user-dir` (a Dock-started Emacs does not see
   shell environment variables, so the stub comes first);
2. `$TUNED_EMACS_USER_DIR`;
3. `$XDG_CONFIG_HOME/tuned-emacs/` (usually `~/.config/tuned-emacs/`);
4. `~/.tuned-emacs.d/`.

The folder holds three optional files:

- `local.el`: machine-specific paths, loaded first;
- `packages.el`: `tuned-user-packages` and `tuned-user-vc-packages`;
- `config.el`: your own settings, loaded last.

`tuned install` copies `configs/config.el` and `configs/packages.el` into
the XDG folder when no user folder exists, and never overwrites a file.
`SPC f e d` opens your `config.el`, or `configs/config.el` when there is no
user folder.  Having no user folder is not an
error: Emacs starts with the distribution defaults, and `tuned doctor` says
how to create one.

The author's own configuration sits beside the blank start in `configs/`,
with the same file names behind a `xueliang-` prefix: `xueliang-config.el`,
`xueliang-packages.el`, plus `xueliang-utils.el` for its helpers.  A profile
installed with `TUNED_AUTHOR_CONFIG=1` (the dotfiles `justfile` sets it) loads
those in place of a user folder.  Copy from them into your `config.el`
freely.

## Installation

### macOS

```bash
just emacs-mac-setup                       # with just
bash tuned-emacs/bin/tuned install         # without just
```

The setup first creates a user folder from `configs/` when none exists, then runs eight steps: copy the dotfiles, clone Crafted at the pinned commit and write the profile stubs, install the packages, generate the autoloads, byte-compile the distribution's Lisp, build the advice trampolines, write `packages.lock`, and point `~/.emacs.d` at the Crafted profile. The last step needs Emacs to be closed. If it is running, rerun `just emacs-make-default` after quitting it.

Start Emacs with `just emacs-try`, `bash tuned-emacs/bin/tuned run`, or the Dock icon.

### Linux

```bash
just emacs-linux-setup                     # with just
bash tuned-emacs/bin/tuned install         # without just
```

### Windows

See [doc/windows.md](doc/windows.md).

### Setup output

Each setup step prints a `[i/N]` title. Package installation reports the archive refresh, the parallel fetch, and any packages that fell back to the serial path. `NO_COLOR=1` disables colors. Output from inside a step is hidden unless the step fails; `TUNED_VERBOSE=1` shows everything.

## Commands

Every `just` recipe has an equivalent in `bin/tuned`:

| `just` recipe | `tuned` command | What it does |
| --- | --- | --- |
| `emacs-mac-setup` | `install` | Full setup on this platform |
| `emacs-linux-setup` | `install` | Full setup on this platform |
| `emacs-windows-setup` | `install` | Full setup on this platform (Git Bash) |
| `emacs-crafted-install` | `crafted-install` | Clone Crafted and write the profile stubs |
| `emacs-smoke` | `smoke` | Load the whole profile in batch mode |
| `emacs-test` | `test` | Run all ERT suites |
| `emacs-check` | `sync`, then `test` | Sync and run all suites |
| `emacs-trampolines-cache-setup` | `trampolines` | Build advice trampolines by hand |
| `emacs-make-default` | `default` | Point `~/.emacs.d` at the Crafted profile |
| `emacs-restore-spacemacs` | `restore-spacemacs` | Switch back to the old Spacemacs profile |
| `emacs-try` | `run` | Start Emacs; arguments pass through |

Other commands: `sync` (packages, autoloads, byte code, trampolines,
`packages.lock`), `doctor` (what is wrong on this machine), `test NAME` (one
suite) and `upgrade` (pull the distro, move Crafted to the new pin, sync).
The old `install/emacs-setup.sh` names still work through a compatibility
shim.

Environment variables: `EMACS`, `PROFILE`, `PROFILES`, `PROFILE_DIR`, `DOTFILES`, `TUNED_SKIP_DOTFILES=1` (skip `env.sh` in setup), `TUNED_FORCE_WINDOWS=1` (exercise the Windows flow on another OS).

## Testing

```bash
just emacs-check                                      # sync + all ERT suites
bash tuned-emacs/bin/tuned test                       # without just
bash tuned-emacs/bin/tuned test async                 # one suite
```

The suites run in `emacs --batch`, without a graphical frame:

| File | Covers |
| --- | --- |
| `tests/smoke-tests.el` | Profile structure, key bindings, startup settings, Org, Magit, dired, completion, restart, and more |
| `tests/tuned-async-tests.el`, `tests/tuned-async-compat-tests.el`, `tests/tuned-async-evaluate-tests.el` | Asynchronous process layer, compatibility API and child Emacs |
| `tests/tuned-spinner-tests.el`, `tests/tuned-consult-spinner-tests.el` | Loader frames and mode-line slot, consult indicator |
| `tests/tuned-git-status-tests.el`, `tests/tuned-git-commands-tests.el` | Git status, auto refresh, the write queue, GBlame |
| `tests/tuned-org-babel-async-tests.el` | `:async yes' Org blocks |
| `tests/tuned-home-tests.el` | Home screen branding, text logo, recent files and digit keys, redraw, the jobs link |
| `tests/tuned-dired-tests.el` | Asynchronous dired listings and previews |
| `tests/tuned-windows-tests.el` | Window roles, source-window reuse and special-window isolation |
| `tests/tuned-jobs-tests.el` | Task policy, silent success, failures, cancel, history, indicator and child pool |
| `tests/tuned-tagbar-tests.el` | Tagbar sections, jumping, folding, refresh and the Embark target |
| `tests/tuned-perf-trace-tests.el` | Trace recording and JSON output |
| `tests/tuned-package-fetch-tests.el` | Parallel job runner, dependency plan, unsigned-archive policy, gpg check |
| `tests/tuned-consult-spell-tests.el` | Checker output parsing, word positions, region widening, program choice |
| `tests/tuned-lookup-tests.el` | Lookup topics, symbol/man dispatch, async command, page rendering, Evil wiring |
| `tests/tuned-doctor-tests.el` | Doctor formatting, version lookup, stale byte code, autoloads and `packages.lock` |

Every `tests/tuned-*-tests.el` runs on its own, without the profile, and every
suite is loaded by a glob so a new module needs no script change.

## Common changes

| Goal | Where |
| --- | --- |
| Add or remove a distribution package | `tuned-packages` in `init.el` (do not list packages that Crafted already provides) |
| Add a package of your own | `tuned-user-packages` in the user folder's `packages.el` |
| Change completion (vertico, cape, ...) | The completion section in the user folder's `config.el`; the Crafted switch is in `lisp/tuned-crafted.el` |
| Change a personal key binding or command | The user folder's `config.el` |
| Change the Spacemacs-style default bindings | `lisp/tuned-key-bindings.el` |
| Add or remove a Crafted module | The `require` lines in `init.el` |
| Upgrade Crafted | Change the commit in `crafted.lock`, then run `emacs-crafted-install` |
| Change startup settings (GC, native-compilation settings, package directories) | `lisp/tuned-early.el` |
| After upgrading Emacs or rebuilding a profile | Run `tuned sync` to rebuild the trampolines |

After a change, run `just emacs-check` (or `bin/tuned sync` then
`bin/tuned test`).

## Documentation

| Document | Topic |
| --- | --- |
| [doc/startup.md](doc/startup.md) | Startup sequence, package installation and the parallel fetch, the load order |
| [doc/lisp-modules.md](doc/lisp-modules.md) | The personal Lisp modules: Git status, G commands, key bindings, spinners, Org babel, dired, personal settings |
| [doc/tuned-consult-spell.md](doc/tuned-consult-spell.md) | Async buffer and region spell checks in a consult list |
| [doc/tuned-lookup.md](doc/tuned-lookup.md) | Async `K`: symbol help or a man page without blocking |
| [doc/tuned-tagbar.md](doc/tuned-tagbar.md) | The Tagbar-style imenu sidebar: keys, refresh, folding, Embark |
| [doc/tuned-windows.md](doc/tuned-windows.md) | Window roles and the display policy for source and special buffers |
| [doc/tuned-jobs.md](doc/tuned-jobs.md) | Task registry, policy, list, indicator, logs, stalls and Git network limits |
| [doc/tuned-git-write-queue.md](doc/tuned-git-write-queue.md) | One serial Git write queue per repository: Gwrite and Gcommit with pull |
| [doc/windows.md](doc/windows.md) | Windows setup, platform differences, line endings |
| [doc/tuned-async.md](doc/tuned-async.md) | The asynchronous process layer |
| [doc/tuned-eln-opt.md](doc/tuned-eln-opt.md) | Background native compilation: sources, verdicts, the child, reports |
| [doc/tuned-perf-trace.md](doc/tuned-perf-trace.md) | Chrome JSON timelines of Lisp work |
| [doc/tuned-perf-trace-prompt.md](doc/tuned-perf-trace-prompt.md) | Prompt for generating trace-based investigations |
| [doc/refactoring-plan.md](doc/refactoring-plan.md) | Architecture refactoring: target layers and the eight steps, all landed |
| [doc/distro-design.md](doc/distro-design.md) | Proposed distribution packaging with a flat lisp/: user folder, CLI, doctor, versioning, migration phases |
| [doc/tuned-jobs-design.md](doc/tuned-jobs-design.md) | Proposed job coordination: task kinds, a registry and policy table, `M-x tuned-jobs`, stall handling, the child Emacs pool |

New documents go in `doc/`. Documents are written in English.
