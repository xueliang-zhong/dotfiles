# Changelog

## Unreleased

- **`tuned-eln-opt` is removed, and Emacs's native compilation stays off.** The
  background native compile of the user's history, its report, the `[E] Eln-opt`
  quick link on the home screen, its commands, its tests and its document are
  gone. `tuned-eln-opt-*` options in `config.el` no longer do anything, and a
  `tuned-eln-opt/` folder left in the profile can be deleted by hand. Packages
  run as byte code: `native-comp-jit-compilation` and `package-native-compile`
  are nil, as before. `tuned-native-compile` (the queue behind
  `tuned-async-native-compile`) stays, but nothing starts it by default.
- **The author's config is two files and is byte-compiled.** `xueliang-utils.el`
  is merged into `xueliang-config.el`, so the author's config is
  `xueliang-config.el` and `xueliang-packages.el`, as for other users. Both are
  byte-compiled by `compile-lisp` and no longer carry `no-byte-compile`; the
  template `config.el` keeps it. `tuned-load-file` prefers a newer source over
  a stale `.elc`, so an edit is never hidden by old byte code.
- **`TUNED_ALLOW_UNSIGNED=1` applies to the whole install.** It used to take
  effect only in the retry after a failed install, but a failed refresh raises
  its error first, so the retry never ran. It now turns signature checks off
  for the whole package install. The Windows CI job sets it, because its gpg
  cannot verify GNU ELPA archives.
- **`tuned-upgrade` finds the profile.** The updater got `PROFILE_DIR` from
  `user-emacs-directory` as the literal `~/.emacs.d`, and bash does not expand a
  `~` in an environment variable, so `bin/tuned upgrade` reported "no profile".
  The path is now expanded in Lisp, and `bin/tuned` expands a `~` in
  `PROFILE_DIR` itself.
- **Windows: `bin/tuned sync` passes drive paths to Emacs.** `autoloads` built
  its paths from the Git Bash `$DOTFILES` (`/c/Users/...`), which Windows Emacs
  read as `c:/c/Users/...`. It now converts them with `winpath`. Also documented
  that the CLI runs from eshell as `bash tuned-emacs/bin/tuned`, because the
  `#!/usr/bin/env bash` line cannot be used by a Windows Emacs.
- **Eln-opt forgets a failure once the file compiles.** A source that failed and
  then compiled again stayed in the failed list, so the job showed a failure that
  no longer existed. A successful compile now drops its record.
- **Home screen digit keys are named commands.** Keys 1 to 9 on the home screen
  ran anonymous lambdas, so a perf trace showed "(anonymous command)" for opening
  a recent file. They are now `tuned-home-open-recent-1` to `-9`.
- **Perf trace: minibuffer waits are idle, not `exit-minibuffer`.** A command
  that leaves the minibuffer exits through a throw, so its post-command hook
  never ran; its slice stayed open until the next command, and all the idle
  time in between was drawn as that command. The command that opened the
  minibuffer had the same problem while the minibuffer waited for input. The
  band now ends both at the minibuffer boundary and reopens the outer command
  when the minibuffer exits. Open commands are kept on a stack, so a nested
  command no longer overwrites its outer one.
- **Perf trace: fontification counts as main-thread work.** A `jit-lock` run
  outside a redisplay frame was recorded on the redisplay track only, so the
  main band showed idle time while Lisp was running (1.5 ms in one trace). It
  now also appears on the main band, and idle time there is only the time no
  Lisp ran.
- **The perf trace main band is pinned at the top.** `tuned-perf-trace` writes
  the `main` band (track 12) as its own Chrome process, "Main thread", with a
  process sort index of -1, so Perfetto shows it above the "Emacs" process that
  holds every other track. Its slices and track name are unchanged.
- **The home screen has the requested compact layout.** The title is
  `Welcome to Tuned Emacs`, without the exclamation mark.  `To start:` links
  Open a File, Open Home Directory and Open Tuned-Emacs Folder.  The four
  quick links are `[A] Async`, `[D] Doctor`, `[E] Eln-opt` and
  `[P] Profiling`; each capital is the tool's initial, and the keys work in
  Evil's normal and motion states too.

- **A home screen quick link opens a new window instead of replacing the
  screen.** The recent files still open directly and replace the home window,
  because a file is a destination; the `[A]`, `[D]`, `[E]` and `[P]` tool
  links split beside `*Tuned Emacs*` and keep it visible.  A window that
  already shows the tool's buffer is reused, and an unrelated window is never
  taken.  The home screen is no longer in
  `tuned-windows-replaceable-roles`, which is empty by default; add `home`
  there to restore the old behavior.

- **The home screen has a `Doctor` link, and the doctor report is
  highlighted.** `[D] Doctor` opens the health report, beside the recent
  files and the other tool rows; like them it is bound in Evil's normal and
  motion states. The `*tuned-doctor*` buffer now uses `tuned-doctor-mode`
  instead of plain `special-mode`: the version heading, the `ok`, `warn` and
  `FAIL` statuses, the check titles and the suggested commands each have a
  face, so a failure is visible at a glance. `g` runs the checks again.

- **Stale autoloads are a warning, not a failure.** An autoload file older
  than a source file still defines every command it already lists, so the
  install works; `tuned doctor` now warns and suggests `tuned sync`. A missing
  autoload file is still a failure.

- **Eln-opt is off where native compilation is unsupported (Windows).**
  `tuned-eln-opt-report` checks `native-comp-available-p` first. Where it is nil,
  the report says that the platform does not support native compilation, and
  no child Emacs starts. The idle timer and the compile commands already did
  nothing there.

- **Windows: a Unix script is run by Git's bash, and spawn failures name the
  program.** `tuned-async-start` used to hand every command to Windows as is.
  A bare name that resolved to an extensionless `#!` script (an npm shim, for
  example) failed with `Spawning child process: Exec format error`, which does
  not say which command failed. Such a script now runs through Git's bash, and
  a failed start reads `Cannot start PROGRAM: ...`, naming the program and, on
  Windows, the file `executable-find` found. Org `sh` and `bash` blocks use Git's
  bash on Windows too, not whichever `sh` comes first on PATH (possibly the WSL
  launcher). `tuned-git-core-git-string` ran git in the caller's directory
  instead of its ROOT, which only passed inside a git checkout; it now binds
  `default-directory` with `let*`. `bin/tuned` passes its paths to Emacs through
  `winpath`, so a Windows path inside an `--eval` form loads. New tests in
  `tests/tuned-async-windows-platform-tests.el`, and a CI job on `windows-latest`
  (`.github/workflows/tuned-emacs-windows.yml`).

- **`packages.lock` is scoped to the Emacs major version, and drift is
  classified.** A lock line may carry a third field, the Emacs major version it
  was recorded on, because a package can differ between Emacs 30 and 31:
  `lua-mode` is built into Emacs 31 and comes from the archive on 30. Relocking
  keeps the other version's lines. `tuned doctor` now fails only for a selected
  package with no lock line for this Emacs (it was never reviewed), and warns
  when the archive has a newer version than the lock or a locked package is not
  installed. A package built into this Emacs is skipped. Previously every
  version difference failed, which made a fresh install on a newer archive
  report a failure with exit 1.
- **Org blocks with `:async yes` run in the background for every user, and
  ask first.** When shell is not in `org-babel-load-languages` (the default),
  ob-shell is not loaded, the option that decides whether a block's results
  are its output was unbound and read as nil, and an `:async yes` block ran
  on org's synchronous path, freezing Emacs. It now runs in the background.
  The background path also asks `org-confirm-babel-evaluate` and honours
  `:eval no`, as org does, so an untrusted file cannot run a shell block just
  by asking for `:async yes`. Found by the monkey under the blank
  configuration.
- **A test run can no longer change the dotfiles repository.** An early
  lifecycle fixture ran its git commands in the real checkout: it set
  `user.name` to "Lifecycle", committed and pushed a fixture commit, and left
  HEAD detached. `tuned test` now records the repository's branch, HEAD,
  local config, stash and refs before a run and fails when any of them
  changed; it also clears `GIT_DIR` and friends so no test inherits a
  repository. The lifecycle helpers refuse to run git anywhere but in a
  fixture repository.
- **Test fixes.** `tuned-async-start` no longer passes `:pgroup`, which
  `make-process` does not know (a byte-compile warning); every subprocess
  already leads its own process group, and a test now pins that. The startup
  fault matrix breaks only the module under test, and checks a broken
  `tuned-windows` against a sentinel that does not need it. The gpg test
  keeps its home on a short path, since the agent socket cannot live under
  the runner's deep private `TMPDIR`. The smoke suite accepts the compiled
  `init.elc` as the file that defines `tuned-packages`; it had not run for a
  while, because loading the staged, unreviewed `tuned-archive` broke every
  `load` once `load-prefer-newer` was set.
- **System tests no longer hang, and a hang says where.** The monkey's
  shrinking loop stopped advancing after its first kept removal and spun at
  full CPU once its budget ran out; it now always ends, and a test checks
  that. A step that times out now waits for the daemon's backtrace before
  killing it. `tuned test --system monkey` (any `--integration`, `--system`
  or `--lifecycle` suite by name) works, `TUNED_MONKEY_SEED` and
  `TUNED_MONKEY_CONFIGS` replay one seed or configuration, the monkey's Org
  steps run unguarded in every configuration again, and the key suite
  answers every key reader, so a key that reads a character cannot block it.
- **The home screen is replaced, not split.** Opening a recent file or a
  quick link from `*Tuned Emacs*` now reuses the home window. The screen has
  its own `home` role in `tuned-windows`, which is not respected and which
  another buffer may replace even while it is selected; `SPC b h` likewise
  replaces the current view. The tuned-eln-opt report now follows the same
  policy instead of calling `pop-to-buffer` by itself.
- **A failed native compile now fails its job, and no longer piles up
  records.** The compile child used to exit 0 while recording per-file
  failures, so `*Tuned Jobs*` said "0 failures" for a run whose report said
  `failed`. A run that records a failure now exits non-zero, and `tuned-jobs`
  lists it as failed and keeps its log. `failed.eld` also keeps one record per
  source (the pid-lock race can record a file twice) and drops a record once
  the source changes. A test file of the distribution is no longer a compile
  candidate at all: its kit is not on the child's `load-path`, so the attempt
  could only fail.
- **`init` and `early-init` now run native, like the modules.** The profile
  stubs used `(load ".../init.el")`; an explicit suffix makes `load` read that
  exact file, so the `.elc`/`.eln` beside it were never used and the
  `tuned-eln-opt` report showed `init` as `eln ready` ("reboot to switch to
  eln") after every restart. The stubs now load `init` and `early-init`
  without the suffix, and `tuned sync` byte-compiles both top-level files
  along with `lisp/`, so an edit is active at the next start while the idle
  child builds the `.eln`. The report's loaded snapshot also names a
  defun-less source file as `lisp` instead of leaving its kind unknown.
- **Lightweight language support has landed.** `tuned-languages` uses Emacs's
  own tree-sitter modes for syntax highlighting, indentation and imenu in C,
  C++, C#, Java, JavaScript, TypeScript, Python, Ruby, PHP, Go, Rust, Bash,
  Lua and the other modes Emacs ships. A classic mode is mapped only when
  its grammar is already installed, so opening a file never prompts, builds
  or blocks. `M-x tuned-languages-install-grammars` builds missing grammars
  in a background child through `tuned-async` and maps them when it ends.
  No language server, completion backend or key binding is added. See
  `doc/tuned-languages.md`.
- **The Tagbar no longer asks Consult for an imenu index a mode cannot
  build.** Buffers such as the home screen and file formats without a usable
  imenu backend show no tags and no repeated "Cannot create Imenu" message.
- **The integration plan's test-volume ratchet has landed.** Atoms, not
  lines, compare each module's own tests with its code; the current debt
  list is explicit and may only shrink. Six guards cover line length,
  form density, tests that assert nothing, duplicate test bodies, large
  literal test data and distribution code that leaves `lisp/`.
  `tuned coverage` also writes `reports/test-volume.json`.
- **The integration plan's six static checks have landed.** `lisp/` may not
  gain a synchronous call or wait, a global hook, advice, a repeating timer
  or a load of a test kit; only the three agreed monitoring exceptions
  (`tuned-jobs`, `tuned-early`, `tuned-eln-opt`) carry that kind. The lists
  are explicit, so a new mechanism needs a review-visible entry.
- **The home screen no longer shows a logo.** `tuned-home` opens with the
  greeting and the recent files; the SVG asset, its ASCII fallback and the
  `tuned-home-logo-file` option are gone.
- **Task logs are hidden buffers again.** `tuned-jobs` renames each task's
  output buffer to ` *tuned-jobs: LABEL*`, with the leading space that the
  design calls for. Logs for Git writes, Dired listings, lookups and the
  background native compilation no longer appear in `switch-to-buffer`,
  `list-buffers` or the completion lists, while `RET` in `SPC a j` still
  shows them. `tuned-windows` gives the hidden logs the `jobs` role.
- **Quality test work package 1 has landed.** The Git suites share one
  fixture kit (`tests/tuned-git-test-kit.el`), a static suite refuses shell
  strings, raw processes, eval-of-read-data and new test sleeps
  (`tests/tuned-static-tests.el`), the leak fixture also catches temporary
  folders, the stall meter lives in the async kit, and `tuned test --repeat N`
  repeats a run until the first failure. The next work packages in
  `doc/quality-test-plan.md` are the Git write path, packages, startup,
  responsive modules, security and the CLI.
- **Git paths with spaces, a leading dash, non-ASCII, glob characters and
  a newline are staged exactly.** G4 now has a test that runs the real
  queue and checks the raw `git status --porcelain -z` output.
- **Git fault rows and the ELN pid race are covered.** An existing
  `index.lock` and a failing `pre-commit` hook now have `:fault` tests that
  prove the write fails truthfully and HEAD does not move; the ELN pid lock
  no longer turns two simultaneous starts into a `file-locked` error, and a
  race test accepts one winner or duplicate compilation. The dired and Git
  status suites also use the conformance kit, and the CLI harness checks
  that a rollback restores a package file exactly.
- **The Git core and commit renderer have their own suites.** G1 to G6 are
  now written in `doc/tuned-git-write-queue.md`; `tuned-git-core-tests`
  covers the parsers, queue key, network options and a clean cancel, and
  `tuned-git-show-tests` covers many-file diffs, hunk sections, binary
  diffs and log decoration. `tuned-git-commands-tests` now also checks the
  `Gwrite` and `Gcommit` jobs and their no-file errors.
- **The CLI has a fake-Emacs/fake-git test harness.** `tuned test cli`
  runs `tests/cli/run.sh` with a throwaway HOME and profile; the quick tier
  also runs it after the Lisp suites. It covers help, a missing profile,
  a smoke run, a missing rollback snapshot, a missing coverage profile and
  an unknown bench target.
- **Package downloads use the async layer, and unsigned installs are
  opt-in.** `tuned-fetch--run` now starts one owned task per download or gpg
  check, gives each `tuned-fetch-timeout` (120 s) and the batch an overall
  deadline, and turns a command that cannot start into a `127` result.
  `TUNED_ALLOW_UNSIGNED=1` is the only way to retry without signature
  checks; the default error explains how to fix gpg.
- **Org Babel redraws only the tail.** The live output tail now scans back
  from the end of the buffer instead of copying it, and a `:stress` scaling
  test keeps a 4 MB output within 1.5 times the cost of 1 MB. A conformance
  kit adds kill-buffer, missing-program and large-input tests; the Org Babel
  suite is the first caller.
- **Startup has a fault matrix, an offline check and a budget.** Every
  module named by `tuned-load-module` in `init.el` now has a `:fault` test
  that shadows it with a signalling file and proves init still reaches
  `config.el` and the last independent module. Startup is also checked to
  make no network request with the packages installed, and `tuned bench
  startup` records the median batch-start time, feature count and load
  count in `reports/startup-bench.json`. New suites cover the key tables and
  the slow-start recorder.
- **Trace files are private and state files are size-bounded.** A written
  trace is now mode 0600 because it can contain command, buffer and file
  names. `tuned-eln-opt--read-setq` ignores a history or recentf file over
  `tuned-eln-opt-state-max-bytes` (8 MB) with one message, so a runaway
  state file cannot make startup spend unbounded time or memory.
- **`tuned coverage` reports testcover form coverage.** `tuned coverage`
  instruments each module before its suite loads, writes
  `reports/coverage.json`, and `--check` compares it with
  `reports/coverage-baseline.json` with a two-point ratchet. Modules without
  their own suite are reported as `measured: false`.
- **The async layer is tested to a product standard, and five defects are
  fixed.** `doc/tuned-async-testing.md` now has its test kit, scripted child,
  interleaving and seeded model suites, stress and fault suites, a leak
  fixture on every `tuned test` suite, and `tuned bench async` with
  `reports/async-bench.json`. The fixes: the queue drains in a loop, so 2000
  synchronous jobs no longer overflow the stack; the end flow runs one task
  at a time with no timers inside it, so 1000 tasks ending together each run
  their `finally`; `:stdin` is written in chunks from the event loop, so an
  8 MB patch no longer freezes Emacs and a child that closed its input is not
  a start error; each child Emacs gets a random result marker nonce, so a
  form cannot forge its own result; and `tuned-async-queue-clear` calls
  ON-DRAIN once, with an optional polite mode that waits for the stopped
  process. `tuned test` skips `:stress`, `:fault` and `:deep` by default;
  pass `--stress`, `--fault`, `--deep` or `--all` to include them.
- **Runtime Evil keymaps survive a compile without Evil loaded.** The
  `with-eval-after-load 'evil` forms in `tuned-dired`, `tuned-tagbar`,
  `tuned-git-status` and `tuned-git-commands` used the `evil-define-key`
  macro, which a `.elc` compiled outside a loaded profile turned into a
  function call; loading it failed with `invalid-function: evil-define-key`.
  They now use the function `evil-define-key*`, which is safe either way.
  The smoke suite's function-key check also follows the current author
  config (F7 tagbar, F8 imenu or Org today, F11 tagbar).
- **The home screen's tool links have letter keys.** `a`, `b`, `c` and `d`
  open Async Jobs, the Eln-opt native compilation report, the Perfetto
  trace folder and the tuned-emacs source folder; they are shown as `[a]`,
  `[b]`, `[c]`, `[d]`, like the numbered recent files, and are bound in
  Evil's normal and motion states too.  The rows read Async, Eln-opt,
  Profiling, Tuned Emacs under a `Quick Links:` heading, like the
  `Recent Files:` one above; `To start:` heads its links the same way.
  See `tuned-home--actions`.
- **`M-x tuned-upgrade` updates the distribution without leaving Emacs.** The
  command runs `bin/tuned upgrade` in a child process: snapshot, pull, Crafted
  re-pin, sync and relock.  Its output goes to `*tuned-upgrade*` with a spinner
  in the mode line, and the task appears in `SPC a j`.  The running Emacs keeps
  the old code until `SPC q r`; a failed upgrade points at `tuned rollback`.
  The child gets this Emacs's `user-emacs-directory`, executable and checkout
  pinned, so a Dock- or Start-menu-started Emacs updates the profile it will
  load after the restart.  On Windows the command finds the `bash` of the Git
  installation beside the `git` on PATH.  See `doc/recovery.md` and
  `doc/windows.md`.
- **`tuned upgrade` works on Windows, and `just emacs-upgrade` exists.** On
  Windows the profile is `~/.emacs.d` itself, because Git Bash copies instead
  of linking, so `sync`, `doctor`, `rollback` and `upgrade` used to look in
  `~/.emacs-profiles/tuned-emacs` and fail with "no profile". The CLI now
  adopts `~/.emacs.d` when it holds the generated stub and `PROFILE_DIR` is
  not set, and the `just` recipes point `PROFILE_DIR` there on Windows.
  `just emacs-upgrade` wraps `tuned upgrade`, which snapshots the packages,
  pulls the dotfiles, moves Crafted to the new pin, syncs and relocks.
  `doc/windows.md` explains why `git pull` alone does not update the running
  configuration.

- **The `tuned-jobs` mode-line indicator is gone.**  The `⟳N`/`!N` slot no
  longer appears in the mode line.  The dashboard (`SPC a j`) still shows the
  running, queued, stalled and unseen counts and every task's log.
- **The window policy is now one protected-role list.**
  `tuned-windows-respected-roles` defaults to `(git-status dired tagbar
  eshell)`: those four keep their own windows and never take each other's.
  Every other window -- source files, Help, lookup pages, `*Messages*`, the
  task list, the monitors, the Dired preview and the commit view -- can be
  reused.  Add a role to the list to protect its window too; the old
  `tuned-windows-reusable-roles` and the `tuned-windows-roles` action
  override are gone.
- **Quality hardening and a much larger failure-path test suite.** A
  stability/robustness/security/performance review is in
  `doc/quality-audit.md`. It fixed CRLF `packages.lock` parsing, a directory
  masquerading as a lock or state file, doctor checks that aborted the whole
  report, async queue jobs and drain handlers that could wedge a queue,
  package fetch requiring curl/gpg with nothing to do and leaking its temp
  folder when a tool was missing, a fetch command that could not start
  hanging the wait loop, discarding an untracked symlink to a directory,
  Org Babel runs left spinning after a failed child start, `man` reading a
  hyphen-leading topic as an option, and circular/corrupt history or failed
  state in `tuned-eln-opt`. There are new suites for the package bootstrap,
  asynchronous package install and the native-compile queue; the suite now
  has 620 tests. `TUNED_AUTHOR_CONFIG=1` is also honoured as a startup
  fallback, so a profile stub rewritten without the author setting no longer
  silently loses the author's font and theme under the just recipes. `tuned test` runs every suite after a failure and the smoke
  suite no longer loads a stale `.elc`. The suite was also run on a
  Raspberry Pi with Emacs 30.1; that found and fixed the Emacs 31-only
  `package--archive-contents` call in `tuned-package-install` and two
  test-portability assumptions.  A runtime report from a build without
  native compilation also led to guarding `tuned-eln-opt` at arm, idle,
  spawn, run and verdict time, so a missing `comp-el-to-eln-filename` can no
  longer produce a failed child with exit 255.
- The home screen now links to three distribution tools: the `Background`
  row's `Tuned Async Jobs` link (the buffer it opens is still `*Tuned
  Jobs*`), a `Profiling` row that opens the Perfetto trace folder, and a
  `Native` row that opens the `*tuned-eln-opt report*` buffer. The new
  `tuned-perf-trace-open-directory` creates the folder when it does not
  exist, so the link works before the first recording. The tests and the
  documents follow the new labels.
- **Fault-isolated startup.** `init.el` no longer stops at the first failing
  `require`: `tuned-load-module`, `tuned-load-file` and `tuned-protect` (in
  `tuned-core.el`) record an error, keep going and let the rest of the
  profile load. This covers the distribution modules, the Crafted phases,
  `tuned-bootstrap`, `local.el`, `packages.el`, `custom.el` and the user's
  `config.el`. The end of `init.el` names the failed steps and points at
  `M-x tuned-doctor`, which has a new `load failures` check with the full
  errors. `tests/tuned-init-tests.el` starts the real init with a broken
  module and an offline bootstrap and asserts that the user config still
  loads. See `doc/recovery.md`.
- **The package bootstrap no longer takes startup with it.** An offline
  machine or an unusable GNU ELPA keyring still makes
  `tuned-install-missing-packages` signal at its last retry, but the error is
  recorded by the startup wrapper; the modules that do not need the missing
  packages start normally.
- **`packages.lock` is in the checkout and is checked, not silently
  overwritten.** `tuned-emacs/packages.lock` records the versions the setup
  expects. Startup, `tuned sync` and `tuned doctor` report drift;
  `tuned relock` accepts the installed versions; `TUNED_STRICT_LOCK=1` makes
  `sync` fail on drift. Exact archive pinning is still impossible
  (`package.el` cannot install a version the archive no longer serves), so the
  lock is a drift alarm rather than a pin.
- **Package snapshots and `tuned rollback`.** `tuned snapshot [LABEL]` copies
  every `elpa-*` directory and both lock files into
  `~/.emacs-profiles/tuned-emacs/snapshots/packages-TIMESTAMP/`;
  `tuned snapshots` lists them; `tuned rollback [SNAPSHOT]` restores the
  latest one (or the named one), moves the current packages aside, restores
  the lock and deletes `eln-cache`. `tuned upgrade` takes a snapshot before
  the pull and relocks after a successful sync. Snapshots are full copies,
  not hard links, because package files can be rewritten in place. See
  `doc/recovery.md`.
- `tuned-eln-opt` is enabled again: `init.el` loads it and arms the idle run.
  Normal starts now prefer the compiled `.elc`/`.eln`: Crafted sets
  `load-prefer-newer` to t, and `init.el` sets it back to nil after Crafted's
  modules, so a comment-only edit does not reload the file as source and
  re-run its advice; `TUNED_DEV=1` keeps the source-preferring behaviour while
  developing. The child remembers the advised C primitives in
  `tuned-eln-opt/advised.eld` and builds a missing trampoline itself, so a
  feature that advises a primitive after startup does not make the next start
  compile it on the main thread. `startup-slow.log` lists the trampolines
  built during a slow start. The idle timer re-checks `tuned-eln-opt-mode`
  when it fires, so setting the mode to 0 after arming still stops the run.
- Garbage collection no longer interrupts redisplay: after startup the
  allocation budget is 256 MiB, and a one-second timer collects after a
  second of idle time, at most every five seconds.  A repeating idle timer
  fires only once per idle stretch, so the first attempt could skip a
  collection forever; the old 30-minute timer almost never ran before a
  natural collection.  See `reports/gc-perf-tuning.md`.
- Window switches schedule a redraw of the newly selected window, so the
  cursor is painted without waiting for the next `j`/`k`.  The redraw runs
  from a zero-delay timer: `window-selection-change-functions` runs during
  redisplay, and forcing an update there made Emacs re-enter redisplay
  (89,761 frames in twelve seconds in a trace).  Set
  `tuned-windows-refresh-on-selection` to nil to turn it off.
  `M-x tuned-windows-cursor-state` reports `cursor-type`, point visibility,
  Evil state and blink state when a cursor is still missing.
- Normal-state `x` at end of line is now a silent no-op.  Evil's operator
  motion signalled and logged `End of line` for every keypress there; the
  author config binds `x` to `xueliang-evil-delete-char`, which returns
  before calling the operator.  Visual state still deletes the selection.
  `u` and `C-r` at the end of the undo/redo history are silent too: the
  advice on `evil-undo` and `evil-redo` swallows only Emacs's
  "No further undo/redo" user-errors and the informational messages, while
  a real error still signals.
- `tuned-perf-trace` now writes traces to `traces/` inside the tuned-emacs
  checkout by default, so a trace is easy to open from the repository and to
  attach to a report.  The recording marker stays at `traces/recording.eld`
  under `user-emacs-directory`; set `tuned-perf-trace-directory` to a path
  outside the checkout to keep `git status` clean.
- `tuned-perf-trace` gained a `main` track: the equivalent of a CPU row in a
  systrace.  Emacs Lisp is single-threaded, so the track shows at most one
  slice at any instant: the command, timer, process callback, redisplay frame
  or collection that holds the main thread.  Idle writes no event at all:
  the empty stretches of the row are the time Emacs spent waiting, so they
  cannot be selected or clicked, and a busy minute is a minute of visible
  slices.  Nested activities (a timer inside a command, a collection
  inside anything) split the outer slice and resume it, so the band never
  overlaps and the time stays honest.  A frame carries `visible-ms`, the time
  from the key to the end of that frame, which is what the user felt.  The
  metadata summarizes `main-busy-ms`, `main-idle-ms`, `main-blocks` and the
  longest block, so a trace answers "was Emacs busy?" without adding up
  overlapping spans first.
- `tuned-perf-trace` now measures its own redisplays properly, second try.
  Emacs redisplays after every timer, and the zero-delay timer that closes a
  redisplay frame therefore caused one more frame and another timer: a
  recording chased its own tail.  A real trace recorded 616,223 frames in
  71 s (about 9,600 per second, with 98.8% of them coalesced) while the user
  pressed a handful of keys, because the tracer was the workload.  The
  redisplay that the frame timer causes is now discarded, the count goes to
  `redisplay-echo-frames`, and the next command, timer or process callback
  re-arms measurement; an idle Emacs now records no frames at all.
  `tuned-perf-trace-frame-echo-suppression` turns the behaviour off for
  studying the tracer itself.
- The main band keeps its own books by identity now.  A redisplay frame ends
  when its timer runs, which is after the command that caused it returned, so
  closes arrive late and out of order; matching slices by name let a finished
  command or timer be resumed and stretched over the idle time that followed.
  A 41 s trace showed 27 s charged to 783 timer slices for 5.4 s of real
  timer work, and 93 `(anonymous command)` slices for one key.  Each slice
  now carries its own token, an activity that ends while something inside it
  is still open is cut at that inner slice, and nothing is counted twice.
  Measured in a terminal: three seconds with an instant command every 300 ms
  and a posframe-like timer every 100 ms now record 97 ms busy and 2,975 ms
  idle, where before the whole 3 s was charged as busy.
- `tuned-perf-trace` records every key sequence that starts a command, not
  only `RET`.  Each one writes an instant on its own `keys` track with the
  class of the key and the command it ran, so the timeline shows where a
  keystroke landed and how long the frame it caused took; typing a letter,
  `RET`, `C-a` and a whole `C-x C-s` all appear.  A typed character is never
  written as itself: it is `char`, or `text` for non-ASCII, unless
  `tuned-perf-trace-key-detail` is set to `name`, which replaces the old
  `tuned-perf-trace-keys` list and records the keys themselves.  Prefix keys
  still arrive with the command they complete, and a key read inside a
  command's own read loop (an evil operator waiting for a motion) is not
  visible: Emacs has no hook per raw input event.
- The tagbar no longer eats the key you type after a pause.  Its Org
  refresh went through `imenu-default-create-index-function`, which walks
  the buffer with `beginning-of-defun` (`org-backward-element`): 330 to
  580 ms of blocking on a 4,600-line file, after every typing pause, 29
  times in 51 s of one trace (9.8 s, 75% of the main thread's busy time).
  Org headings are now scanned directly, which takes about 20 ms and also
  returns clean titles instead of the raw `*`-prefixed lines.  Other modes
  keep `consult-imenu`.  Measured in the author's profile with the tracer:
  `tuned-tagbar--refresh-if-dirty` went from 330-344 ms to 20.2-20.7 ms.
- A key instant now says what the key waited behind.  Emacs reads no input
  while a timer runs, so a key pressed during a refresh is only taken when
  the refresh ends, and the tick lands after the block: in one trace 30 of
  150 keys were taken 3 ms after `tuned-tagbar--refresh-if-dirty`, which held
  the thread for 340 ms each time, 10.2 s in all.  A key taken within 10 ms
  of a slice of at least 10 ms carries `busiest` (its name) and
  `busiest-ms` (its length), so the timeline reads "the key was queued
  behind that slice" without pretending to know the press time.
- A command whose `this-command` is not a symbol now says why: the key was
  bound to a lambda (`(anonymous command)`, `command-type` `lambda`) or the
  command loop ran something with no command object (`(no command)`,
  `command-type` `none`).  Both tracks carry the field.
- `tuned-perf-trace-open` is now `tuned-perf-trace-browse`.  "Open" read as
  "open a trace inside Emacs", which the command never did: it opens
  ui.perfetto.dev in the browser and shows the trace files in Dired, so the
  newest one can be dragged into the page.
- `tuned-lookup` now sends both symbol help and man pages through the same
  window action: a source-code window is preferred (including `*scratch*`),
  then a Help, Lookup or `*Messages*` window, and only then a new split.
  `tuned-windows` gained `help` and `messages` roles,
  `tuned-windows-reusable-roles` (Help, Lookup and Messages by default), and
  a `tuned-windows-roles` action entry, so a caller can force which roles a
  buffer may reuse.
- Added `lisp/tuned-jobs.el`: one registry and policy for asynchronous tasks.
  Tasks have a kind (`view`, `operation`, `maintenance` or `speculative`), a
  resource, a label and a cancel function; success is silent, a failure is
  messaged once and kept until `SPC a j` (`M-x tuned-jobs`) has shown it.  The
  list cancels with `k` and shows the log with `RET`; the mode line shows
  `⟳N` while tasks run and `!N` for unseen failures.  Git writes are
  operations, lookup and Dired listings are views, native compile and package
  install are views in a `monitor` window, and tuned-eln-opt is maintenance.
  Git network commands get git's low-speed limits and ssh keepalives, so a
  dead remote fails by itself.  The module loads on the first task, not at
  startup.  Retry and wiring every child producer through the child pool are
  still open.  See `doc/tuned-jobs.md`.
- `M-x tuned-jobs` is a dashboard now, not a flat table: it opens with the
  counts of running, queued and stalled tasks and unseen failures, a line
  per contended resource and for the child Emacs pool, and then three groups
  (running and queued, failures, recent successes).  A row adds the process
  id and the state with its exit code; a failure keeps the last line of its
  output, indented under the row.  The mode-line `⟳N`/`!N` tooltip names the
  click.
- `M-x tuned-jobs-clear-history` forgets the finished tasks and their logs
  while keeping the queued and running ones; the `!N` goes with the failures
  it removes.  A finished `speculative` task is now dropped at once: the
  `file`, `head` and `git` helpers Emacs starts stay visible while they run,
  but no longer fill the history and push real tasks out of the last
  `tuned-jobs-history-size' entries.
- Org Babel blocks with `:async yes` are `operation` tasks in `tuned-jobs`:
  `M-x tuned-jobs` lists them as `Org block FILE:LINE`, `RET` shows the block's
  output buffer, and `k` stops the block exactly as `C-c C-k` does, writing
  `[cancelled]` into its results.
- The home screen gained a `Background` row with a `Tuned Jobs` link that
  opens `*Tuned Jobs*`.  The link is the name alone: the counts stay in the
  dashboard, so the home screen never redraws when a task starts or ends.
- `C-c C-k` in the Git status buffer (`M-x tuned-git-status-cancel` anywhere in
  the repository) stops a running push, pull, fetch or other Git write, for
  example when GitHub cannot be reached; `C-u` also drops the waiting ones.

- Added `lisp/tuned-windows.el`: one window policy for source and special
  buffers. Git status, Git show, Dired, the Dired preview, the tagbar, eshell
  and lookup pages never take each other's windows; a special buffer reuses a
  window of its own role or gets a new one split off the source area, and a
  source file reuses a source-code window. `tuned-windows-mode`, enabled by
  `init.el`, installs one `display-buffer-alist` entry, so `pop-to-buffer` in
  eshell, `find-file-other-window` and `switch-to-buffer` follow the same
  rules; a source buffer keeps a same-window request. `tuned-dired` now opens
  files and previews through the policy, `tuned-git-status-visit` opens the
  file in a source window instead of the status window,
  `xueliang-eshell-popup` no longer splits by hand, and `tuned-lookup` shows
  its page with an explicit `lookup` role. See `doc/tuned-windows.md`.
- Added `lisp/tuned-lookup.el`: `K` (Evil's `evil-lookup`) no longer uses
  `woman`, which formats a page synchronously and prompts for the topic. The
  word at point, or the active region, is the topic: a documented Emacs Lisp
  symbol opens `describe-symbol` at once, and anything else is fetched as a
  man page in the background through `tuned-async`, with the shared spinner,
  a timeout, cancellation of a newer request, and no window until the page
  arrives. `Man-fontify-manpage` supplies overstrikes and cross-reference
  buttons; the page is read-only, and `g` fetches it again.
  `tuned-lookup-man` always searches a man page. Loading `man.el` for the
  renderer runs `man -k apropos` at load time; the module answers that
  probe up front, so the first page appears in well under a second
  instead of freezing Emacs for the seconds the probe takes on macOS.
  See `doc/tuned-lookup.md`.
- Added `lisp/tuned-completion.el`: a Vim-like completion with a small
  menu. Evil's C-n/C-p insert and cycle; TAB cycles too while the menu is
  open, Up/Down work like C-p/C-n, and RET accepts the highlighted candidate
  without adding a newline. An idle timer opens a preview after one character
  without changing the buffer, and typing filters the cached candidates.
  Scans are bounded to nearby text and a fixed count, so it needs no
  CAPF popup machinery and never scans the whole buffer per keystroke.
  Underscores belong to the word even where the syntax table calls them
  punctuation, so `ARM_All_Applications` completes as one token.  Other
  visible windows add up to 20 words from their visible regions, so a long
  word in another split is available without reading that whole file. On a
  graphical display the menu is a posframe child frame that floats over the
  text and stays anchored at the word's first character (an inline overlay
  would push the lines below it down); a terminal falls back to an overlay.
  The menu reselects the editing window and measures the word's pixel
  position there, so the first TAB keeps it anchored instead of moving it to
  the frame edge.
  `tuned-completion-mode` is off by default; the author config enables it and
  wires TAB to `tuned-completion-tab` with `xueliang-tab-indent` and
  `xueliang-org-tempo-expand`.
- `tuned-completion` keeps its preview open while typing in modes that remap
  `self-insert-command`, such as Org's `org-self-insert-command`. Before, the
  command hook saw an unrelated command and closed the menu on every typed
  character, so it reopened only after the next idle pause and visibly
  flapped open and shut letter by letter.
- Corfu is no longer selected or installed: `tuned-completion` replaces it.
  In-buffer completion also remains available through Emacs's
  `completion-at-point` (C-M-i), whose candidates Crafted shows in the
  minibuffer through `consult-completion-in-region`. File names (C-x C-f,
  `cape-file`) and whole lines (C-x C-l, `xueliang-complete-line`) stay as
  on-demand minibuffer lists. `xueliang-tab-or-corfu-next` became
  `xueliang-tab-indent`, since it only inserts two spaces (or expands
  `org-tempo` templates) now.
- The home screen is now tuned-emacs's own, `lisp/tuned-home.el`, in place of
  Crafted's splash screen. It keeps the layout (logo, greeting, recent files
  opened with `1` to `9`, quick links, startup time) and shows the new logo,
  `assets/tuned-emacs-logo.svg`: hexagram 35, Jin, the sun rising over the
  earth. The buffer is `*Tuned Emacs*`; `SPC b h` and `<f10>` call
  `tuned-home`, and `crafted-startup-config` is no longer loaded.
- Moved the body of `early-init.el` to `lisp/tuned-early.el`; `early-init.el`
  now only puts `lisp/` on `load-path` and loads it.
- Added `lisp/tuned-core.el` with `tuned-version`, `tuned-root`,
  `tuned-lisp-dir`, `tuned-progress` and `tuned-report`.
- Moved every Crafted call and override to `lisp/tuned-crafted.el`; `init.el`
  is now the load order instead of the place where Crafted is configured.
- `tuned doctor` warns about old `xl-` names left in the profile's `custom.el`
  and savehist `history`, without rewriting them.
- `tuned --help` lists only the new subcommands; the old names still work.
- Added user-folder lookup (stub, environment, XDG, home) and loading of
  `local.el`, `packages.el` and `config.el`.
- `examples/` is now `configs/`: the folder holds the blank starting point
  and the author's real configuration, and the old name made the latter look
  like a demo. `TUNED_EXAMPLE` is now `TUNED_AUTHOR_CONFIG`,
  `tuned-load-example` is now `tuned-load-author-config`,
  `tuned-example-prefix` is now `tuned-author-prefix`, and the user-folder
  source is `author` instead of `example`. A stub written before the rename
  keeps working; `tuned install` rewrites it.
- `configs/` (was `example/`) holds both the starting point for users,
  `config.el` (was `personal.el`) and `packages.el`, and the author's
  filled-in copies, `xueliang-config.el` (was `xueliang.el`) and
  `xueliang-packages.el`, with `xueliang-utils.el`. A profile installed with
  `TUNED_AUTHOR_CONFIG=1` sets `tuned-load-author-config`, and the author's
  files then stand in for the user folder.
  The author's own symbols use `xueliang-` again, and `SPC f e d` opens the
  config in use, or the template.
- Split the package list: `tuned-packages` in `init.el` keeps only what the
  distribution needs, while the author's themes, file modes, Org decoration,
  pyim stack and persistent scratch live in `configs/xueliang-packages.el`.
  The pyim dictionary is now a user Git package.
- `tuned install` creates a user folder from `configs/` when none exists,
  never overwrites a file, and copies an old `personal.el` with code into the
  new `config.el`. `tuned doctor` reports the resolved folder and its source.
- The README and Windows notes now describe the user folder and its three
  files.
- The profile folder is now `~/.emacs-profiles/tuned-emacs`. `tuned install`
  moves an old `crafted` profile and leaves a `crafted` symlink for one
  version; `tuned doctor` warns while the symlink exists.
- `tuned-dired` previews only take over an editing window: live, not the
  selected window, not a side window, not dedicated, and visiting a file or
  derived from `prog-mode`, `text-mode` or `conf-mode`. Git status, eshell,
  the tagbar and other special windows keep their buffers; when no such
  window exists the preview opens one. A preview already on screen stays in
  its window, and `q` deletes a window the preview opened.
- `l` and RET in Dired and the F9 sidebar pick the same kind of window
  (`tuned-dired-find-file-other-window`): the window already showing the
  file, else the most recently used editing window, else a new one. Before,
  `display-buffer-use-some-window` could open the file in Git status,
  eshell or another special window. The author's `l` binding calls it.
- The F9 dired sidebar is a window of its own, split off the frame root
  instead of built with `evil-window-vsplit' and `evil-window-move-far-left',
  which closes and rebuilds every window. Opening it never deletes, reuses or
  rewrites another window, even one showing Dired; F9 again deletes only the
  sidebar.

## 0.1.0

Packaging basics:

- `VERSION` holds `0.1.0`; `M-x tuned-version` shows it.
- `bin/tuned` is the CLI: `install`, `sync`, `doctor`, `test`, `upgrade`,
  `run`, `default` and `restore-spacemacs`. `install/emacs-setup.sh` remains
  as a compatibility shim for one version.
- `tuned doctor` and `M-x tuned-doctor` report the Emacs build, programs, the
  ELPA keyring, profile stubs, stale byte code and autoloads, trampolines,
  `packages.lock` drift and the last slow start.
- `tuned sync` writes `packages.lock` in the profile.
- `frameworks.lock` is now `crafted.lock`; the three unused `doc/*.lock` files
  are gone.
- The Perfetto modules shortened their prefix: `tuned-perfetto-` is now
  `tuned-perf-`, with `tuned-perf-trace.el` and `tuned-perf-probes.el`.

Renamed the `xl-` code prefix to `tuned-` and the `XL_` environment prefix to
`TUNED_`. Symbols, features, files, buffers and state files follow the new
name; behaviour, key bindings and Ex commands are unchanged. The author's own
names in `example/` stay `xueliang-`, and `example/xl-utils.el` is now
`example/xueliang-utils.el`.

Environment variables:

| Old name | New name |
| --- | --- |
| `XL_PROGRESS` | `TUNED_PROGRESS` |
| `XL_VERBOSE` | `TUNED_VERBOSE` |
| `XL_EXAMPLE` | `TUNED_EXAMPLE` |
| `XL_ENV` | `TUNED_ENV` |
| `XL_SKIP_DOTFILES` | `TUNED_SKIP_DOTFILES` |
| `XL_FORCE_WINDOWS` | `TUNED_FORCE_WINDOWS` |

Profile variables:

| Old name | New name |
| --- | --- |
| `xl-dotfiles` | `tuned-dotfiles` |
| `xl-crafted-home` | `tuned-crafted-home` |
| `xl-load-example` | `tuned-load-example` |

State in the profile follows the same rename: `xl-eln-opt/` is now
`tuned-eln-opt/`, and `xl-restart-place.eld` is now `tuned-restart-place.eld`.
Rename them by hand before the first start.

Delete every `.elc` under `tuned-emacs/` after upgrading. The old `xl-*.elc`
files would otherwise stay on `load-path` next to the new sources.
