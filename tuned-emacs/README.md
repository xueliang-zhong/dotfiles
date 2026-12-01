# tuned-emacs

A distribution focused on performance and responsiveness, based on the
excellent [Crafted Emacs](https://github.com/SystemCrafters/crafted-emacs).

Measured on a MacBook Air M1:

| Metric                            |                Result |
|-----------------------------------|----------------------:|
| Distro installation time          |                  32 s |
| emacs-init-time                   | 1.0s cold / 0.5s warm |
| UI block of asynchronous commands |          under 100 ms |

**Main features and principles:**

- All optimisations live in the Emacs Lisp layer and should work on vanilla
  Emacs.
- Blocking operations are found with Perfetto trace analysis and fixed with
  asynchronous rewrites and configurations; see
  [reports/org-perf-tuning.md](reports/org-perf-tuning.md).
- **Background native compilation (`tuned-eln-opt`).** A child Emacs
  native-compiles the `.el` files used by the user's commands, modes and
  recent files, and builds the advice trampolines there, without blocking
  the editor. It runs once per session after an idle delay. See
  [Background compilation](#background-compilation) and
  [doc/tuned-eln-opt.md](doc/tuned-eln-opt.md).
- **Perfetto trace profiling.** `tuned-perf-trace` records commands, timers,
  process callbacks, GC, font-lock and redisplay frames (with jank and
  window/phase detail) as a Perfetto timeline, at no cost when recording is
  off. See [doc/tuned-perf-trace.md](doc/tuned-perf-trace.md).
- **Asynchronous rewrites of popular packages and commands** such as
  `magit-status`, `package-install` and `git blame`. Status, staging, commit,
  blame and the commit view run as asynchronous processes, with a spinner
  instead of a frozen interface. See
  [doc/lisp-modules.md](doc/lisp-modules.md).
- **Extras.** Asynchronous Dired; Org Babel with live output and cancellation;
  persistent scratch; a completion stack (Vertico, Consult, Orderless, Embark,
  Cape) with a small Vim-style floating menu driven by Evil's `C-n`/`C-p`,
  `TAB`, `RET` and Up/Down; and a macOS UK keyboard fix for `#`. See the
  completion module in [doc/lisp-modules.md](doc/lisp-modules.md).
- **Asynchronous spell checking (`tuned-consult-spell`).** Buffer and region
  scans behind a Consult list, using the installed `aspell`, `hunspell` or
  `ispell`. See [doc/tuned-consult-spell.md](doc/tuned-consult-spell.md).
- **Asynchronous lookup (`tuned-lookup`).** `K` looks up the word at point
  without blocking: a documented Emacs Lisp symbol opens help at once,
  everything else shows its man page, fetched in the background and rendered
  with buttons for cross references. See
  [doc/tuned-lookup.md](doc/tuned-lookup.md).
- **Tagbar-style imenu sidebar (`tuned-tagbar`).** Shows the tags of the
  current buffer in a narrow right side window, grouped, foldable, with type
  icons and following point. The candidates come from Consult's imenu and
  Embark acts on the tag at point. See
  [doc/tuned-tagbar.md](doc/tuned-tagbar.md).
- **Lightweight language support (`tuned-languages`).** Emacs's own
  tree-sitter modes replace the classic modes for syntax highlighting,
  indentation and imenu in C/C++, C#, Java, Python, JavaScript/TypeScript,
  Go, Rust, Ruby, PHP, Bash, Lua and more. Only grammars that are already
  installed are used, so opening a file never prompts or blocks; a missing
  grammar is built in a background child by
  `M-x tuned-languages-install-grammars`. There is no language server,
  completion backend or key binding. See
  [doc/tuned-languages.md](doc/tuned-languages.md).
- **One window policy (`tuned-windows`).** Git status, Dired, the tagbar and
  eshell never take each other's windows; every other window, source files
  included, can be reused. `tuned-windows-respected-roles` is the list of
  windows to keep; a recent file opened from the home screen replaces it,
  while a quick link splits a new window unless the target is already
  visible. The policy is a global minor mode over `display-buffer-alist`,
  and modules can call it directly. See
  [doc/tuned-windows.md](doc/tuned-windows.md).
- **Task coordination (`tuned-jobs`).** One registry and policy for
  asynchronous work: `view`, `operation`, `maintenance` and `speculative`
  tasks; silent success, one failure message and a lasting record; `SPC a j`
  lists, cancels and shows the log of every task; Git network commands fail
  by themselves with Git's low-speed limits and SSH keepalives. See
  [doc/tuned-jobs.md](doc/tuned-jobs.md).
- **Shared asynchronous layer.** One composable process API (`tuned-async`)
  runs Git, Dired listings and previews, Org `:async` source blocks, and
  background Lisp evaluation.
- **Unified spinner animation for all asynchronous tasks.** One loader design
  (`tuned-spinner`) shows every asynchronous task: the mode-line spinner, the
  centre loader, and the progress lines of background work.
- **Spacemacs-style keys and a home page.** `SPC` trees, a `,` major-mode
  leader, a Tuned Emacs home screen with recent files numbered 1-9 and
  letter-keyed tool links, and a restart command that returns to the same
  file and point.
- **Tested without a GUI.** ERT suites for each module run in `emacs --batch`.
- **Fault-isolated startup.** Every module, the package bootstrap and the
  user's `local.el`, `packages.el` and `config.el` load through a wrapper
  that records an error and continues. A broken module no longer leaves a
  half-initialised Emacs; startup names what failed and `M-x tuned-doctor`
  shows the full errors. See [doc/recovery.md](doc/recovery.md).
- **Recoverable package upgrades.** `packages.lock` records the versions the
  setup expects and `tuned sync`/`doctor` report drift. `tuned upgrade`
  copies `elpa-*` to `snapshots/` before it changes anything, and
  `tuned rollback` restores the packages and the lock. `M-x tuned-upgrade`
  runs the same sequence from inside Emacs, in a child process, and shows
  its progress with a spinner. See
  [doc/recovery.md](doc/recovery.md).
- **Vim key bindings (Evil).**

Design documents are in [doc/](doc/). Performance analysis and optimisation
reports are in [reports/](reports/).

`tuned-` is the namespace of this project (`tuned-key-bindings`,
`tuned-git-status`, `tuned-spinner`). The version is in `VERSION`;
`M-x tuned-version` shows it. The configuration lives in the `tuned-emacs/`
folder of the dotfiles repository.

## Background compilation

`tuned-eln-opt` native-compiles, in a child Emacs, the source files used by
the user's history. The sources are the commands in savehist, the minor
modes that were enabled, the major modes of the user's recent files, and
the recent Emacs Lisp files. Each file is native-compiled only if it lies
under a trusted folder (Emacs's library, the package folder, the profile,
or this distribution), and only if it does not opt out with
`no-native-compile` or `no-byte-compile`. Files over 1 MB are skipped. A
failed file is not retried until its source changes.

- The child starts once per session, after five seconds of idle time;
  it compiles only what is left, and exits at once when nothing is.
  `tuned-eln-opt-mode` and `tuned-eln-opt-idle` change this.
- The child also builds the cached trampolines of advised C primitives. It
  remembers primitives advised in earlier sessions in
  `tuned-eln-opt/advised.eld`, so a feature that advises one after startup
  does not make the next start compile its trampoline on the main thread.
- `tuned-eln-opt-scope` chooses what is compiled by itself: commands,
  minor modes and recent files from the user's history, and the code from
  packages or from the distribution. All are on by default.
- `M-x tuned-eln-opt-report` shows each source, its size, its status and
  the command that forces a compile. A source whose `.eln` is current but
  not loaded by this session is `eln ready`, and its row asks for a restart
  instead of another compile. Nothing is compiled by the report.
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

- Emacs 30 or later (developed and tested on Emacs 31.1). A build with
  tree-sitter is needed for `tuned-languages`; its background installer
  needs `git` and a C compiler.
- `git`, `curl` and `gpg` for package installation. `gpg` is needed for
  signature checks on GNU ELPA.
- `aspell`, `hunspell` or `ispell` for `tuned-consult-spell`; Emacs has no
  built-in dictionary.
- `man` for man pages in `tuned-lookup`; without it, `K` still opens help for
  Emacs Lisp symbols.
- `just` is optional. Every `just emacs-*` recipe is a thin wrapper around
  `bin/tuned`.

## What is guaranteed, and what is not

| Claim                           | How it is checked                                                                                                                 |
|---------------------------------|-----------------------------------------------------------------------------------------------------------------------------------|
| The distribution layer is small | Line counts of `init.el`, `early-init.el`, `lisp/tuned-key-bindings.el` and the user config (see the table in `doc/startup.md`).  |
| Git does not block the UI       | Reads and writes all run through `make-process`. The ERT tests assert that the loader is shown while the content has not arrived. |
| One broken module does not stop startup | `tests/tuned-init-tests.el` starts the real `init.el` with a module and the bootstrap failing, and asserts the user config still loads. |
| A package upgrade can be undone | `tuned upgrade` snapshots `elpa-*`; `tuned rollback` restores it (see [doc/recovery.md](doc/recovery.md)).                        |

Not yet asynchronous, stated plainly: package installation and removal from
`list-packages` (package transactions) still run synchronously. Archive
refresh is asynchronous. A single package can be installed without blocking
with `M-x tuned-package-install`, and installation during setup is parallel;
see `doc/startup.md` and
[reports/package-install-perf-tuning.md](reports/package-install-perf-tuning.md).

## Layout

```
tuned-emacs/
├── VERSION                  Version, shown by M-x tuned-version
├── CHANGELOG.md             One section per version
├── README.md                What it is and how to install it
├── early-init.el            Puts lisp/ on load-path and loads tuned-early.el
├── init.el                  The manifest: Crafted modules, packages, layers
├── configs/                 Templates for users, plus the author's configuration
│   ├── config.el                Template for the user's settings, with comments
│   ├── packages.el              Template for extra packages
│   ├── xueliang-config.el       The author's config.el (loaded with TUNED_AUTHOR_CONFIG=1)
│   ├── xueliang-packages.el     The author's packages.el
│   └── xueliang-utils.el        Helpers behind the author's bindings
├── lisp/                    Modules loaded with `require'
│   ├── tuned-early.el              Early startup: GC, frame chrome, package archives
│   ├── tuned-core.el               Version, paths, progress, fault isolation, packages.lock
│   ├── tuned-crafted.el            The only file that names Crafted
│   ├── tuned-key-bindings.el       Spacemacs-style key bindings (`SPC` tree, `M-m`, ...)
│   ├── tuned-home.el               The home screen: greeting, recent files 1-9, links, jobs, startup time
│   ├── tuned-bootstrap.el          Package installation: refresh, fetch, retry, lock check
│   ├── tuned-async.el              Asynchronous processes: ownership, slots, queues
│   ├── tuned-spinner.el            Shared loader: kernel and mode-line slot
│   ├── tuned-async-evaluate.el     Child Emacs command lines and evaluation
│   ├── tuned-git-core.el           Git processes and parsing
│   ├── tuned-git-show.el           Diff and commit views, faces
│   ├── tuned-git-status.el         Status rendering, mode and auto refresh
│   ├── tuned-git-commands.el       Gstatus, Gblame, Gwrite, Gcommit
│   ├── tuned-consult-spinner.el    Spinner for asynchronous Consult lists
│   ├── tuned-consult-spell.el      Spell checks in a Consult list
│   ├── tuned-tagbar.el             Tagbar-style imenu sidebar (F8)
│   ├── tuned-languages.el          Tree-sitter modes for programming languages
│   ├── tuned-org-babel-async.el    `:async yes` for Org source blocks
│   ├── tuned-dired.el              Asynchronous Dired listings and previews
│   ├── tuned-windows.el            Roles and one display policy for windows
│   ├── tuned-jobs.el               Task registry, policy, list and logs
│   ├── tuned-perf-trace.el         Chrome JSON timelines of Lisp work
│   ├── tuned-perf-probes.el        Its probes for tuned-async, Vertico, tuned-completion, pyim
│   ├── tuned-package-fetch.el      Parallel download and signature check of packages
│   ├── tuned-native-compile.el     Native-compile queue and its monitor
│   ├── tuned-package-install.el    Asynchronous package installation
│   ├── tuned-eln-opt.el            Background native compilation of what the user uses
│   ├── tuned-doctor.el             Health checks behind M-x tuned-doctor
│   ├── tuned-upgrade.el            M-x tuned-upgrade: the CLI upgrade, asynchronously
│   └── tuned-autoloads.el          Generated autoloads (do not edit)
├── bin/
│   └── tuned                     The CLI: install, sync, doctor, test, upgrade, run
├── install/
│   └── emacs-setup.sh       Compatibility shim for the old command names
├── tests/                   ERT suites (see "Testing")
├── reports/                 Performance analysis and optimisation reports
├── traces/                  Recorded Perfetto traces (created on demand)
├── doc/                     Design notes and reference documents
├── crafted.lock             Crafted Emacs repository URL and pinned commit
├── packages.lock            ELPA versions the setup expects (drift check)
└── LICENSE                  License
```

## The user's configuration

The user's configuration lives in a user folder outside the distribution.
The folder is looked up in this order, and the first one that exists wins:

1. the profile stub's `tuned-user-dir` (a Dock-started Emacs does not see
   shell environment variables, so the stub comes first);
2. `$TUNED_EMACS_USER_DIR`;
3. `$XDG_CONFIG_HOME/tuned-emacs/` (usually `~/.config/tuned-emacs/`);
4. `~/.tuned-emacs.d/`.

The folder holds three optional files:

- `local.el`: machine-specific paths, loaded first;
- `packages.el`: `tuned-user-packages` and `tuned-user-vc-packages`;
- `config.el`: the user's settings, loaded last.

`tuned install` copies `configs/config.el` and `configs/packages.el` into
the XDG folder when no user folder exists, and never overwrites a file.
`SPC f e d` opens the user's `config.el`, or `configs/config.el` when there is
no user folder.  Having no user folder is not an error: Emacs starts with the
distribution defaults, and `tuned doctor` says how to create one.

The author's own configuration sits beside the templates in `configs/`, with
the same file names behind a `xueliang-` prefix: `xueliang-config.el`,
`xueliang-packages.el`, plus `xueliang-utils.el` for its helpers.  A profile
installed with `TUNED_AUTHOR_CONFIG=1` (the dotfiles `justfile` sets it) loads
those in place of a user folder.  The user can copy from them into
`config.el` freely.

## Installation

### macOS

```bash
just emacs-mac-setup                       # with just
bash tuned-emacs/bin/tuned install         # without just
```

The setup first creates a user folder from `configs/` when none exists, then
runs eight steps:

1. copy the dotfiles;
2. clone Crafted at the pinned commit and write the profile stubs;
3. install the packages;
4. generate the autoloads;
5. byte-compile the distribution's Lisp;
6. build the advice trampolines;
7. check `packages.lock` (a fresh profile writes its first lock);
8. point `~/.emacs.d` at the Crafted profile.

The last step needs Emacs to be closed. If it is running, rerun
`just emacs-make-default` after quitting it.

Start Emacs with `just emacs-try`, `bash tuned-emacs/bin/tuned run`, or the
Dock icon.

### Linux

```bash
just emacs-linux-setup                     # with just
bash tuned-emacs/bin/tuned install         # without just
```

### Windows

See [doc/windows.md](doc/windows.md).

### Setup output

Each setup step prints a `[i/N]` title. Package installation reports the
archive refresh, the parallel fetch, and any packages that fell back to the
serial path. `NO_COLOR=1` disables colours. Output from inside a step is
hidden unless the step fails; `TUNED_VERBOSE=1` shows everything.

## Commands

Every `just` recipe has an equivalent in `bin/tuned`:

| `just` recipe | `tuned` command | What it does |
| --- | --- | --- |
| `emacs-mac-setup` | `install` | Full setup on this platform |
| `emacs-linux-setup` | `install` | Full setup on this platform |
| `emacs-windows-setup` | `install` | Full setup on this platform (Git Bash) |
| `emacs-upgrade` | `upgrade` | Snapshot, pull, re-pin Crafted, sync, relock |
| `emacs-crafted-install` | `crafted-install` | Clone Crafted and write the profile stubs |
| `emacs-smoke` | `smoke` | Load the whole profile in batch mode |
| `emacs-test` | `test` | Run all ERT suites |
| `emacs-check` | `sync`, then `test` | Sync and run all suites |
| `emacs-trampolines-cache-setup` | `trampolines` | Build advice trampolines by hand |
| `emacs-make-default` | `default` | Point `~/.emacs.d` at the Crafted profile |
| `emacs-restore-spacemacs` | `restore-spacemacs` | Switch back to the old Spacemacs profile |
| `emacs-try` | `run` | Start Emacs; arguments pass through |

Other commands: `sync` (packages, autoloads, byte code, trampolines and a
`packages.lock` check), `doctor` (what is wrong on this machine), `test NAME` (one
suite), `relock` (accept the installed package versions in `packages.lock`),
`snapshot [LABEL]`, `snapshots`, `rollback [SNAPSHOT]` (save and restore the
profile's `elpa-*` directories) and `upgrade` (snapshot, pull the
distribution, move Crafted to the new pin, sync, relock). The old
`install/emacs-setup.sh` names still work through a compatibility shim.

Inside Emacs, `M-x tuned-upgrade` runs the same `upgrade` in a child process:
its output and a spinner appear in `*tuned-upgrade*`, and the task is listed
in `SPC a j`. Restart Emacs with `SPC q r` afterwards to load the new code and
packages. On Windows it uses the `bash` of the Git installation (see
`tuned-async-windows-bash`), falling back to a `bash` on PATH.

Environment variables: `EMACS`, `PROFILE`, `PROFILES`, `PROFILE_DIR`,
`DOTFILES`, `TUNED_SKIP_DOTFILES=1` (skip `env.sh` in setup),
`TUNED_FORCE_WINDOWS=1` (exercise the Windows flow on another OS) and
`TUNED_STRICT_LOCK=1` (make `sync` fail when `packages.lock` has drifted).

## Testing

```bash
just emacs-check                                      # sync + all ERT suites
bash tuned-emacs/bin/tuned test                       # without just
bash tuned-emacs/bin/tuned test async                 # one suite
bash tuned-emacs/bin/tuned test --repeat 5            # local flake hunt
bash tuned-emacs/bin/tuned test cli                   # fake Emacs/git CLI cases
bash tuned-emacs/bin/tuned coverage --check           # testcover ratchet
bash tuned-emacs/bin/tuned bench async                # performance budgets
```

The suites run in `emacs --batch`, without a graphical frame:

| File | Covers |
| --- | --- |
| `tests/smoke-tests.el` | Profile structure, key bindings, startup settings, Org, Magit, Dired, completion, restart, and more |
| `tests/tuned-async-tests.el`, `tests/tuned-async-compat-tests.el`, `tests/tuned-async-evaluate-tests.el` | Asynchronous process layer, compatibility API and child Emacs |
| `tests/tuned-async-regression-tests.el`, `tests/tuned-async-interleaving-tests.el`, `tests/tuned-async-model-tests.el` | Defects D1 to D5, every order of one task's events, seeded model sequences |
| `tests/tuned-async-stress-tests.el`, `tests/tuned-async-fault-tests.el` | Scale (tag `:stress`) and fault injection (tag `:fault`) |
| `tests/tuned-test-fixture.el` | Leak check around every suite, loaded by `tuned test` |
| `tests/tuned-git-test-kit.el`, `tests/tuned-static-tests.el` | Shared Git fixtures and the static no-shell/no-raw-process/no-sleep rules |
| `tests/tuned-spinner-tests.el`, `tests/tuned-consult-spinner-tests.el` | Loader frames and mode-line slot, Consult indicator |
| `tests/tuned-git-status-tests.el`, `tests/tuned-git-commands-tests.el` | Git status, auto refresh, the write queue, GBlame |
| `tests/tuned-org-babel-async-tests.el` | `:async yes` Org blocks |
| `tests/tuned-home-tests.el` | Home screen branding, greeting, recent files and digit keys, redraw, the quick links (jobs, doctor, eln-opt, traces) and the tuned-emacs folder link |
| `tests/tuned-dired-tests.el` | Asynchronous Dired listings and previews |
| `tests/tuned-windows-tests.el` | Window roles, source-window reuse, special-window isolation, and home links splitting or reusing their own window |
| `tests/tuned-jobs-tests.el` | Task policy, silent success, failures, cancel, history, logs and child pool |
| `tests/tuned-tagbar-tests.el` | Tagbar sections, jumping, folding, refresh and the Embark target |
| `tests/tuned-languages-tests.el` | Tree-sitter mappings for installed grammars only, the background installer, imenu and the no-IDE promise |
| `tests/tuned-perf-trace-tests.el` | Trace recording and JSON output |
| `tests/tuned-package-fetch-tests.el` | Parallel job runner, dependency plan, unsigned-archive policy, gpg check, missing tools and failed downloads |
| `tests/tuned-bootstrap-tests.el` | Package presence, per-package failures, keyring rebuild and retry, the unsigned last resort, VC packages and step order |
| `tests/tuned-package-install-tests.el` | The installer's child command, monitor buffer and success/failure endings |
| `tests/tuned-native-compile-tests.el` | Compile queue, source resolution, monitor output and the no-libgccjit refusal |
| `tests/tuned-consult-spell-tests.el` | Checker output parsing, word positions, region widening, program choice and error paths |
| `tests/tuned-lookup-tests.el` | Lookup topics, symbol/man dispatch, async command, page rendering, hyphen topics and Evil wiring |
| `tests/tuned-core-tests.el` | User-folder lookup, the author config, init load order, the fault-isolation wrappers and `packages.lock` parsing (including CRLF) |
| `tests/tuned-init-tests.el` | The real `init.el` still reaches the user config after a module and the package bootstrap fail; a broken `config.el` is recorded |
| `tests/tuned-completion-tests.el` | Completion scanning, preview, menu keys and auto-preview |
| `tests/tuned-eln-opt-tests.el` | Source trust, opt-out cookies, verdicts, retry policy, report rendering and corrupt state |
| `tests/tuned-compile-tests.el` | Every module byte-compiles without warnings |
| `tests/tuned-doctor-tests.el` | Doctor formatting and highlighting, every check, guarded failures, stale byte code and autoloads, isolated load failures and `packages.lock` |
| `tests/tuned-upgrade-tests.el` | The in-Emacs updater: child command, pinned environment, bash discovery, monitor buffer and endings |

Each `tests/tuned-*-tests.el` suite runs on its own, without loading the
profile into the test process, and each suite is loaded by a glob so a new
module needs no script change. `tuned-init-tests` starts a child Emacs
through the throwaway profile to exercise the real startup path.

`bin/tuned test` runs every suite even when one fails, then exits non-zero,
so a single failure no longer hides the rest. The quick tier skips tests
tagged `:stress`, `:fault` and `:deep`; run them with `tuned test --stress`,
`--fault`, `--deep` or `--all`. `tuned test --repeat N` repeats the run and
stops at the first failing round. `tuned coverage` instruments each module
with testcover and writes `reports/coverage.json`; `--check` compares it with
`reports/coverage-baseline.json` and fails when a module drops more than two
points. `tuned bench async` records the L6 async budgets in
`reports/async-bench.json` and fails when one is broken.

The smoke suite loads the source (`load-prefer-newer`), never a stale `.elc`
left beside it.  The module suites have been run on Emacs 31.1 (macOS) and
Emacs 30.1 (Linux/aarch64).

## Common changes

| Goal | Where |
| --- | --- |
| Add or remove a distribution package | `tuned-packages` in `init.el` (do not list packages that Crafted already provides) |
| Add the user's own package | `tuned-user-packages` in the user folder's `packages.el` |
| Change completion (Vertico, Cape, ...) | The completion section in the user folder's `config.el`; the Crafted switch is in `lisp/tuned-crafted.el` |
| Change a personal key binding or command | The user folder's `config.el` |
| Change the Spacemacs-style default bindings | `lisp/tuned-key-bindings.el` |
| Add or remove a Crafted module | The `require` lines in `init.el` |
| Change tree-sitter modes or install grammars | `tuned-languages-enabled-modes` and `M-x tuned-languages-install-grammars` (see [doc/tuned-languages.md](doc/tuned-languages.md)) |
| Upgrade Crafted | Change the commit in `crafted.lock`, then run `just emacs-crafted-install` |
| Change startup settings (GC, native-compilation settings, package directories) | `lisp/tuned-early.el` |
| After upgrading Emacs or rebuilding a profile | Run `tuned sync` to rebuild the trampolines |

After a change, run `just emacs-check` (or `bin/tuned sync` then
`bin/tuned test`).

## Documentation

| Document | Topic |
| --- | --- |
| [doc/recovery.md](doc/recovery.md) | Fault-isolated startup, `packages.lock`, package snapshots and rollback |
| [doc/startup.md](doc/startup.md) | Startup sequence, package installation and the parallel fetch, the load order |
| [doc/lisp-modules.md](doc/lisp-modules.md) | The personal Lisp modules: Git status, G commands, key bindings, spinners, Org Babel, Dired, personal settings |
| [doc/tuned-consult-spell.md](doc/tuned-consult-spell.md) | Asynchronous buffer and region spell checks in a Consult list |
| [doc/tuned-lookup.md](doc/tuned-lookup.md) | Asynchronous `K`: symbol help or a man page without blocking |
| [doc/tuned-tagbar.md](doc/tuned-tagbar.md) | The Tagbar-style imenu sidebar: keys, refresh, folding, Embark |
| [doc/tuned-languages.md](doc/tuned-languages.md) | Lightweight tree-sitter modes, installed-grammar gating and the background installer |
| [doc/tuned-windows.md](doc/tuned-windows.md) | Window roles and the display policy for source and special buffers |
| [doc/tuned-jobs.md](doc/tuned-jobs.md) | Task registry, policy, list, logs, stalls and Git network limits |
| [doc/tuned-git-write-queue.md](doc/tuned-git-write-queue.md) | One serial Git write queue per repository: Gwrite and Gcommit with pull |
| [doc/windows.md](doc/windows.md) | Windows setup, platform differences, line endings |
| [doc/tuned-async.md](doc/tuned-async.md) | The asynchronous process layer |
| [doc/tuned-async-testing.md](doc/tuned-async-testing.md) | Test plan for the async layer: invariants, interleaving, model-based, stress, fault and performance tests; the five defects it found and fixed |
| [doc/quality-test-plan.md](doc/quality-test-plan.md) | The work packages that extend that discipline to the rest of the distribution |
| [doc/tuned-eln-opt.md](doc/tuned-eln-opt.md) | Background native compilation: sources, verdicts, the child, reports |
| [doc/tuned-perf-trace.md](doc/tuned-perf-trace.md) | Chrome JSON timelines of Lisp work |
| [doc/tuned-perf-trace-prompt.md](doc/tuned-perf-trace-prompt.md) | Prompt for generating trace-based investigations |
| [doc/refactoring-plan.md](doc/refactoring-plan.md) | Architecture refactoring: target layers and the eight steps, all landed |
| [doc/distro-design.md](doc/distro-design.md) | Proposed distribution packaging with a flat `lisp/`: user folder, CLI, doctor, versioning, migration phases |
| [doc/tuned-jobs-design.md](doc/tuned-jobs-design.md) | Proposed job coordination: task kinds, a registry and policy table, `M-x tuned-jobs`, stall handling, the child Emacs pool |
| [doc/quality-audit.md](doc/quality-audit.md) | Stability, robustness, security and performance review: findings, fixes, coverage and residual risks |
| [doc/quality-test-plan.md](doc/quality-test-plan.md) | Implementation design for quality tests across the distribution: shared test kits, static checks, coverage, Git, package, startup, conformance and CLI tests |

New documents go in `doc/`. Documents are written in English.
