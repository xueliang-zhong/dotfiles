# Integration and system tests: design for implementation

Status: in progress. P0 is complete. P1 is complete: private TMPDIR isolation, `tests/tuned-system-kit.el`, the `--system` runner, and J1/J2; ten rounds and two simultaneous runs pass. P2 has the `--integration` runner, C1.1–C1.5, C2.1–C2.3, C2.4 as an expected-failing deep regression for a window-policy defect, C3.1–C3.3, C4.1–C4.3, C5.1, the full C6.1 key matrix (one known defect, `SPC y 2` reads the unbound `MV-YAO`), and C7.1 against Git porcelain; the Magit hunk comparison remains. P3 has J1–J8. P4 has the strict recorder (`tests/tuned-strict-kit.el`), the monkey (3 seeds of 100 steps), the five chaos actions, and the first `reports/sync-calls.json` (no violations, one allowlisted Dired `tar --version` probe). P6 has L1–L6 and the `--lifecycle` runner; the six cases pass in about three minutes. P5 has C4, C5.1 and `tuned bench system` with cold/warm budgets; C5.2 to C5.4 and J9 to J12 remain. P5b has `tuned mutate NAME|--all` and a first score for every R1 module (git-commands, git-status, package-fetch and eln-opt 100%; git-core 70%; upgrade 40%; package-install 20%; bootstrap 10% on the first ten mutants, recorded in `reports/test-volume.json`). P7 remains.

Audience: the agent (or person) who implements it. It follows the same
rules as [quality-test-plan.md](quality-test-plan.md) ("Rules for the
implementer") and reuses its kits; read that section first.

## Why

Almost every test in `tests/` checks one module, in a batch Emacs started
with `-Q`, with the module's neighbours either absent or stubbed. The smoke
suite loads the whole profile, but it checks state after startup (keymaps,
hooks, variables) rather than what happens when a user works. So today
nothing checks:

- **Modules working together.** A Git write goes through
  `tuned-git-status`, the write queue in `tuned-git-core`, `tuned-async`,
  `tuned-jobs`, `tuned-spinner` and `tuned-windows`. Each is tested alone;
  the chain is not.
- **The path from a key to a result.** S4 in `quality-test-plan.md` checks
  that every bound command is defined. Nothing checks that pressing the key
  in a real buffer does what the user expects.
- **Code that batch mode never runs.** In batch, `noninteractive` is t, idle
  timers hardly ever fire, and the command loop does not run. Eight places in
  `lisp/` branch on `noninteractive`, `daemonp`, `display-graphic-p` or
  `window-system` (`tuned-completion`, `tuned-eln-opt`, `tuned-spinner`,
  `tuned-tagbar`), and five modules rely on idle timers (`tuned-completion`,
  `tuned-eln-opt`, `tuned-dired`, `tuned-tagbar`, and the idle requires in
  the author's configuration).
- **A real startup.** `tuned bench startup` measures batch startup, where
  `init.el` is loaded with `-l` after Emacs's own init has finished, so its
  init-time number does not measure init at all (about 0.002 s). A real
  start's `emacs-init-time` is only available in a non-batch Emacs.
- **The whole life of an installation**: install, first start, upgrade,
  rollback, as one sequence.

This design adds two levels above the module suites, plus a lifecycle
level for `bin/tuned`.

## The three levels

| Level | What runs | Emacs | Speed | Files |
| --- | --- | --- | --- | --- |
| **Component integration** | Clusters of real modules, no stubs of our own code, checked against cluster contracts | One batch Emacs with the whole profile loaded, as the smoke suite does | seconds per file | `tests/integration-*-tests.el` |
| **System** | User journeys driven by keys in a real, non-batch Emacs: command loop, idle timers, `noninteractive` nil, real `init.el` start | An Emacs daemon per journey, started on a private socket and driven from the test runner | 2 to 10 s per journey | `tests/system-*-tests.el` |
| **Lifecycle** | `bin/tuned` install, start, upgrade, rollback, in a temporary home, end to end | Real `bin/tuned`, real Emacs, local Git remotes, no network | 30 to 90 s per case | `tests/lifecycle-*-tests.el` |

The file prefixes `integration-`, `system-` and `lifecycle-` keep these files
out of the module-suite glob (`tests/tuned-*-tests.el`), which runs suites in
`emacs -Q`. Each level gets its own runner (see [Runners](#runners)).

## Nothing runs in the main Emacs

This is a hard rule, decided on 2026-11-30. Every detector in this design
(the synchronous-call recorder, step timing, hang capture, the monkey, chaos
actions, traces) exists only in `tests/` and is loaded only into a test
process: the batch test runner or a test daemon started by the system kit.
`lisp/` gains no hook, no advice, no repeating timer and no monitoring of
any kind for these tests. Idle timers are acceptable.

The user's own Emacs is therefore exactly as it would be without this test
work. A test that needs to observe something does it from outside (timing a
step through the server protocol) or inside a test daemon only (advice
installed by a test kit after that daemon has started).

### Existing exceptions

Three monitoring mechanisms already exist in `lisp/` and are **kept as
accepted exceptions** (decided on 2026-11-30). They are listed here so that
the static checks below can name them, and so that a fourth one cannot
appear unnoticed:

| File | Mechanism | What it does |
| --- | --- | --- |
| `tuned-jobs.el` | `:filter-return` advice on `tuned-async-start`, and a repeating timer every 5 s (`tuned-jobs--stall-timer`), installed when the first task registers | Registers tasks started outside the registry; marks tasks that have written no output for their stall limit |
| `tuned-early.el` | `tuned--note-load` on `after-load-functions` during startup, removed by `tuned--slow-start-report` on `emacs-startup-hook` | The slow-start record (`startup-slow.log`) |
| `tuned-eln-opt.el` | `tuned-eln-opt--advised-remember` on `kill-emacs-hook` (not in batch) | Records advised primitives at exit, so their trampolines can be built before the next start |

`tuned-perf-trace` and `tuned-perf-probes` install hooks and advice only
while the user records a trace (`tuned-perf-trace-start` to
`tuned-perf-trace-stop`); they are **on-demand tools**, not monitoring. The
buffer-local `post-command-hook`s of Dired preview, `tuned-gblame`,
`tuned-tagbar` and `tuned-completion`'s active mode, and the other hooks and
advice that implement a feature, are **feature mechanics**.

### Static checks that keep the rule

Add these to `tests/tuned-static-tests.el` (created by WP1 of
`quality-test-plan.md`). They use the same reader and allowlist style as
its existing checks. Each allowlist entry is `(FILE SYMBOL KIND REASON)`,
where KIND is `monitoring-exception`, `on-demand` or `feature`.

| Test | Refuses in `lisp/` | Allowlist at the start |
| --- | --- | --- |
| `tuned-static-no-sync-io-in-lisp` | `call-process`, `call-process-region`, `process-file`, `process-lines`, `shell-command`, `shell-command-to-string`, `url-retrieve-synchronously`; `accept-process-output` with a non-zero wait | Empty for the first group: a check on 2026-11-30 found none of these calls in `lisp/`. For `accept-process-output`: the install-path wait loops in `tuned-bootstrap.el` and `tuned-package-fetch.el` (synchronous by design, at install time), and the zero-wait drains in `tuned-async.el` |
| `tuned-static-no-new-global-hooks` | `add-hook` without a non-nil LOCAL argument on a watched hook: `pre-command-hook`, `post-command-hook`, `after-load-functions`, `after-change-functions`, `pre-redisplay-functions`, `post-gc-hook`, `window-selection-change-functions`, `window-configuration-change-hook`, `window-buffer-change-functions`, `buffer-list-update-hook`, `focus-in-hook`, `kill-emacs-hook`, `after-save-hook`, `before-save-hook`, `after-change-major-mode-hook` | Every current use, each with its KIND and reason, built by reading the current code |
| `tuned-static-no-new-advice` | `advice-add` on any symbol | Every current use (`tuned-consult-spinner`, `tuned-eln-opt`, `tuned-jobs`, `tuned-org-babel-async`, `tuned-perf-probes`, `tuned-perf-trace`), each with its KIND and reason |
| `tuned-static-no-repeating-timers` | `run-with-timer` or `run-at-time` with a non-nil REPEAT argument (`run-with-idle-timer` is allowed) | Every current use, for example the `tuned-jobs` stall timer and the spinner's animation while a task runs, each with its KIND and reason |
| `tuned-static-monitoring-exceptions-are-three` | (a check on the allowlists themselves) | Fails unless exactly the three exceptions above carry KIND `monitoring-exception`. Adding a fourth means changing this test, which a reviewer sees |
| `tuned-static-lisp-never-loads-test-kits` | A `require` or `load` in `lisp/` of any file from `tests/` | none |

An allowlist entry that no longer matches any code fails its test too, so
the lists cannot grow stale.


## Minimum test volume

A second hard rule, decided on 2026-11-30, for the whole of `tuned-emacs/`,
not only for this design: **test code is at least as large as the code it
tests (1:1 or more).** It is the floor for "tested", not the goal; coverage,
invariants and the levels above still decide whether the tests are good.

A size rule invites gaming: squeezing feature code onto fewer lines,
padding tests with inline data or repeated assertions, or moving code where
it is not measured. The rule is therefore defined so that formatting cannot
change it, and it comes with guards for the remaining tricks. The guards are
part of the rule, not optional.

### What is measured: forms, not lines

- **Lisp size is the number of atoms** in all top-level forms of a file, as
  `read` returns them: every symbol, number, string, character and vector
  element counts one, wherever it is. Whitespace, comments, line breaks and
  the length of a line do not change the count, so writing a function on one
  line, or on twenty, gives the same size. A string counts one however long
  it is.
- **A quoted form counts as one atom**: `'(a b c ...)` and `(quote ...)` are
  one, however much data they hold. Large constant data therefore adds
  nothing to either side; it belongs in `tests/fixtures/` (not measured) or
  in a `defconst`, where it also counts one.
- **Shell size is the number of words** of the non-comment lines, split on
  whitespace and on the shell's operators and quotes. Joining commands with
  `;` or `&&` on one line does not change it.
- Lines are still counted and reported, but no rule depends on them.
- Generated files (`lisp/tuned-autoloads.el`) and files in `tests/fixtures/`
  are not measured.

### What counts on each side

- **A module's tests** are its own suites: `tests/tuned-NAME-tests.el`, plus
  `tests/tuned-NAME-WORD-tests.el` when no longer module name owns it (so
  `tuned-async-model-tests.el` counts for `tuned-async`, but
  `tuned-async-evaluate-tests.el` counts for `tuned-async-evaluate`).
- Shared kits, the fixture, the static checks, the smoke suite and the
  integration, system and lifecycle files count towards the repository total
  only, never towards one module, so that a module cannot reach its floor
  through tests that are mainly about something else.
- `configs/` is not measured: it is user configuration, and users change
  their configuration freely.

| Floor | Test side | Code side |
| --- | --- | --- |
| Per module | atoms of the module's own suites | atoms of `lisp/tuned-NAME.el` |
| The CLI | words of `tests/cli/` | words of `bin/tuned` |
| The repository | atoms of every Lisp file in `tests/` | atoms of all of `lisp/` |

### Where it stands (2026-11-30, after commit `ccd3af0`)

| | Code | Tests | Ratio |
| --- | ---: | ---: | ---: |
| Repository (Lisp) | 32,238 atoms | 39,030 atoms | 1.21 |
| CLI (Bash) | 3,973 words | 403 words | 0.10 |

14 of the 30 modules meet the floor (from `tuned-async` at 2.56 down to
`tuned-dired` at 1.07). The 16 below it, by ratio:

| Module | Atoms | Test atoms | Ratio |
| --- | ---: | ---: | ---: |
| `tuned-perf-probes` | 660 | 0 | 0.00 |
| `tuned-crafted` | 86 | 0 | 0.00 |
| `tuned-key-bindings` | 1,312 | 178 | 0.14 |
| `tuned-git-show` | 758 | 164 | 0.22 |
| `tuned-tagbar` | 1,706 | 598 | 0.35 |
| `tuned-spinner` | 817 | 327 | 0.40 |
| `tuned-early` | 342 | 175 | 0.51 |
| `tuned-completion` | 1,615 | 871 | 0.54 |
| `tuned-eln-opt` | 2,856 | 1,900 | 0.67 |
| `tuned-git-commands` | 1,056 | 748 | 0.71 |
| `tuned-perf-trace` | 4,572 | 3,273 | 0.72 |
| `tuned-jobs` | 1,697 | 1,237 | 0.73 |
| `tuned-async-evaluate` | 991 | 854 | 0.86 |
| `tuned-native-compile` | 427 | 402 | 0.94 |
| `tuned-home` | 420 | 402 | 0.96 |
| `tuned-git-core` | 477 | 476 | 0.998 |

(`tuned-crafted`, `tuned-key-bindings` and `tuned-early` are also checked by
the smoke suite, which does not count per module.)

### The ratchet

`tuned-static-test-volume` in `tests/tuned-static-tests.el`, in the quick
tier:

- It computes the three floors as defined above.
- The constant `tuned-static-test-volume-debt` lists the modules below the
  floor, and `bin/tuned`, with their test size when the check was written
  (the table above, recomputed at implementation time).
- It fails when a module **not** in the list is below 1:1 (a new module, or
  one that slipped back), when a listed entry's test size drops below the
  recorded size, or when a listed entry now meets 1:1 (remove it; the list
  may only shrink).
- It fails when the repository floor is below 1:1.
- `tuned coverage` writes the same numbers, with line counts beside them, to
  `reports/test-volume.json`.

A new module, or a new public function in an existing module, comes with
tests that keep its module at or above 1:1 in the same commit. When a phase
of this design or of `quality-test-plan.md` adds tests to a module, it
records the module's new numbers.

### Guards against gaming

Measuring forms removes the reason to compress lines. These checks, also in
`tests/tuned-static-tests.el` and in the quick tier, close the other ways
round the rule:

| Check | Fails when | Starting state (measured 2026-11-30) |
| --- | --- | --- |
| `tuned-static-line-length` | a code line in `lisp/` or `tests/` is wider than 100 columns | 19 such lines in `lisp/` (12 of them in `tuned-eln-opt.el`; the longest, 280 columns, in `tuned-bootstrap.el`) and 15 in `tests/`. They go in an allowlist of `(FILE LINE-TEXT REASON)` that may only shrink: long strings that are messages or URLs, nothing else |
| `tuned-static-form-density` | a file in `lisp/` or `tests/` averages more than 5 atoms per code line | the densest file today is `lisp/tuned-key-bindings.el` at 4.19 (its binding tables); the densest test file is `tests/tuned-doctor-tests.el` at 3.62. Together with the line length, which already bounds what one line can hold, this keeps code formatted as it is written today |
| `tuned-static-tests-assert-something` | an `ert-deftest` has no `should`, `should-not`, `should-error`, `ert-fail` or kit assertion, or its only assertions test constants (`(should t)`, `(should-not nil)`, `(should "x")`) | to be measured at implementation time; any existing case is fixed, not allowlisted |
| `tuned-static-no-duplicate-tests` | two `ert-deftest` forms have the same body (compared as read forms, with the test name and doc string removed) | to be measured; duplicates are merged |
| `tuned-static-test-data-in-fixtures` | a test file contains a quoted form or a string over 2,000 characters | such data moves to `tests/fixtures/` (it would count one atom anyway, so this keeps test files readable rather than closing a gap) |
| `tuned-static-distro-code-stays-in-lisp` | a file in `lisp/` loads or requires anything from `configs/`, or `init.el` loads a `configs/` file other than through `tuned-user-file` | code moved out of `lisp/` into `configs/` would leave the measurement; distribution code must stay where it is measured |

Two further measures check that the tests test something, which size alone
cannot:

- **Coverage must keep up with size.** `tuned coverage` (WP2 of
  `quality-test-plan.md`) records, per module, coverage beside test size.
  When a commit raises a module's test size by more than 10% and its
  coverage does not rise, the coverage report lists the module under
  "tests grew, coverage did not", for review. (A report, not a failure: some
  good tests add assertions to code that is already executed.)
- **Mutation score.** `tuned mutate NAME` (deep tier, report only at first)
  makes 50 seeded single-form changes to `lisp/tuned-NAME.el` in a temporary
  copy: swap `<` and `>`, `and` and `or`, `t` and `nil`, `car` and `cdr`; add
  or remove 1 from a number; delete one form from a `progn` body. For each
  change it runs the module's quick-tier suite against the changed copy, and
  reports the share of changes the suite caught. A suite padded to meet the
  size floor catches few; a module's score goes into
  `reports/test-volume.json`. After the first full report, a floor (for
  example 60% for the R1, data-integrity, modules of `quality-test-plan.md`)
  can be added; that is a later decision.

Review rule, written into the implementer rules: a commit that only
reformats code is separate from any commit that changes behaviour or tests,
and says so in its subject. Since the measures ignore layout, such a commit
leaves every number unchanged, which the ratchet shows.

## Isolation: the rules every test here follows

The concurrent-run failures seen while reviewing the quality work (suites
of one run blamed for temporary files created by another run on the same
machine) show what happens without isolation. Every test at these levels:

- runs with a **private `TMPDIR`**, `HOME`, `XDG_CONFIG_HOME`,
  `XDG_CACHE_HOME`, `GNUPGHOME` and `server-socket-dir`, all inside one
  temporary folder per test run that is deleted at the end
  (`TUNED_KEEP_TEST_DIRS=1` keeps it, and the failure message prints its
  path);
- uses a **throwaway profile**: `make_test_profile` in `bin/tuned`
  already copies the stubs and links `elpa-*` and `eln-cache`; system and
  lifecycle tests use the same function;
- uses the **Git test kit** (`tests/tuned-git-test-kit.el`) for every
  repository, so the user's git configuration, hooks and signing never apply;
- has **no network**: `http_proxy`, `https_proxy` and `ALL_PROXY` point at
  `127.0.0.1:9` (nothing listens there, so an accidental request fails at
  once), and remotes are local bare repositories or `file://` URLs;
- **never reads the real user folder**: the profile under test uses one of
  the three configurations below, chosen explicitly;
- turns **background native compilation off** unless the test is about it
  (`tuned-eln-opt-mode` set to 0 before init), so an idle child compile cannot
  appear in an unrelated test.

### The configurations under test

| Name | User folder | What it represents |
| --- | --- | --- |
| `blank` | a copy of `configs/config.el` and `configs/packages.el` | a new user right after `tuned install` |
| `sample` | the sample user folder of WP9 in `quality-test-plan.md` (`tests/fixtures/user-config/`) | a user who uses every documented option |
| `author` | `configs/xueliang-*.el` (`TUNED_AUTHOR_CONFIG=1`) | the author's daily setup |

A journey states which configurations it runs under. The default is
`blank` and `author`. `sample` is added when WP9 has landed; until then,
tests that name it are skipped with `ert-skip` and a message naming WP9.

## Shared kit: `tests/tuned-system-kit.el`

One kit for the system and lifecycle levels (`provide 'tuned-system-kit`).
It runs in the batch test runner and controls the Emacs under test through
Emacs's own server protocol, with `server-eval-at` from `server.el`: no
`emacsclient` binary, no shell.

A probe run while writing this design confirmed the approach on Emacs
31.1: a `--fg-daemon` started on a private `server-socket-dir` is ready in
about 0.16 s (with `-Q`); `server-eval-at` returns values with a round trip
of about 0.5 ms; inside the daemon `noninteractive` is nil, windows can be
split, idle timers fire, and `execute-kbd-macro` runs bound commands.

| Function | Contract |
| --- | --- |
| `(tuned-system-start &rest ARGS)` | Start an Emacs daemon on the throwaway profile and return a handle (a plist: `:name`, `:dir`, `:process`, `:profile`). ARGS: `:config` (`blank`, `sample`, `author`, or a folder), `:env` (extra `NAME=VALUE` strings), `:before-init` (forms evaluated before `init.el`, for example to turn a mode off), `:timeout` (seconds to wait for the socket, default 30). The daemon is started with `--fg-daemon=NAME`, so its process ends when it exits, with `--init-directory` set to the throwaway profile and the isolation environment above. Return only when the socket exists and `(boundp 'after-init-time)` is non-nil in the daemon; on timeout, fail the test with the daemon's output. |
| `(tuned-system-eval H FORM)` | Evaluate FORM in the daemon and return its value. An error inside the daemon comes back as a test failure carrying the error and a backtrace (the kit wraps FORM in `condition-case` and `backtrace-to-string` on the daemon side). Values must be readable; return a description string otherwise. |
| `(tuned-system-wait-until H FORM &optional SECONDS)` | Poll FORM in the daemon until it is non-nil; fail with FORM and the last value after SECONDS (default 10). This is the only way a system test waits. |
| `(tuned-system-keys H KEYS &optional BUFFER)` | Press KEYS (a `kbd` string) in the daemon. With BUFFER (a buffer name or a file to visit), first make a window show it and select that window: `execute-kbd-macro` acts on the selected window's buffer, not on the current buffer of the form. |
| `(tuned-system-messages H)` | The daemon's `*Messages*` text. |
| `(tuned-system-problems H)` | Lines in `*Messages*` and `*Warnings*` that look like failures: `error`, `Error running timer`, `tuned-async: ... failed`, `failed:`, and any warning. Each test asserts it is empty at the end, or lists the lines it expects. |
| `(tuned-system-leaks H)` | Inside the daemon: live async tasks, queue entries, slot entries and layer timers (`tuned-async-test-snapshot` from the async kit, loaded into the daemon). Outside: OS processes whose parent chain leads to the daemon. |
| `(tuned-system-windows H)` | The window layout as a list of `(ROLE BUFFER-NAME)`, using `tuned-windows-window-role`, for assertions about the display policy. |
| `(tuned-system-stop H)` | Check problems and leaks (the test fails if either is non-empty and the test did not expect it), then `(kill-emacs 0)` in the daemon, wait for the process to end, and delete its folders. Called by the macro below, also when the test fails. |
| `(tuned-system-with-emacs (VAR &rest ARGS) &rest BODY)` | Start, bind VAR to the handle, run BODY, and stop in `unwind-protect`. |
| `(tuned-system-restart H)` | Stop the daemon the way a user quits (`save-buffers-kill-emacs` with saving stubbed to yes) so that savehist, recentf, save-place and persistent-scratch write their files, then start a new daemon on the same profile and return its handle. |

On failure, the kit appends to the ERT failure: the daemon's `*Messages*`
(last 200 lines), `*Warnings*`, the window layout, the running and recent
jobs from `tuned-jobs-all`, and the path of the kept test folder when
`TUNED_KEEP_TEST_DIRS=1`.

The component-integration level runs in-process and does not need the
daemon. It uses the same isolation environment, set by its runner, and the
same problem and leak checks through a small in-process variant:
`tuned-integration-check-clean` in `tests/tuned-system-kit.el`.

## Component integration

Each file is one **cluster**: the modules that cooperate on one kind of
work. A cluster test loads nothing but the profile, uses real modules and
real child processes, and checks a **cluster contract**: a statement about
what the modules guarantee together. Contracts are numbered so tests can
name them.

### C1 Git: status, write queue, jobs, spinner, windows

`tests/integration-git-tests.el`. Modules: `tuned-git-status`,
`tuned-git-core`, `tuned-git-show`, `tuned-git-commands`, `tuned-async`,
`tuned-jobs`, `tuned-spinner`, `tuned-windows`.

- **C1.1** Every write started from the status buffer registers one task in
  `tuned-jobs` with the repository as its resource, and the task finishes
  when the write does: success is silent, a failure is stored once and
  reported once.
- **C1.2** While the repository queue is busy, the status buffer's spinner
  runs; when the queue drains, the spinner stops and the buffer refreshes
  exactly once.
- **C1.3** Cancelling from the status buffer (`tuned-git-status-cancel`) and
  cancelling the same task from the jobs list (`tuned-jobs-cancel`) have the
  same effect: the process group is stopped, no `index.lock` remains, the
  task is recorded as cancelled, not failed.
- **C1.4** Opening a file or a commit from the status buffer uses the window
  the display policy chooses: a file goes to a source window, a commit view to
  the `git-show` role, and the status window keeps its buffer.
- **C1.5** Two status buffers on the same repository share one write queue
  (one key), and both refresh after a write from either.

### C2 The display policy across modules

`tests/integration-windows-tests.el`. Modules: `tuned-windows` with every
module that displays a buffer: `tuned-git-status`, `tuned-git-show`,
`tuned-dired` (listing and preview), `tuned-tagbar`, `tuned-lookup`,
`tuned-jobs`, help and `*Messages*`.

- **C2.1** In a frame with one source window, opening each special view in
  turn never replaces the source window's buffer with a special buffer.
- **C2.2** A view whose role is in `tuned-windows-respected-roles` keeps its
  window when another view opens.
- **C2.3** Quitting a view (`q`) returns its window to the buffer it showed
  before, or deletes the window it created.
- **C2.4** The above hold for a seeded random sequence of 30 open and quit
  operations over all the views (10 sequences untagged, 200 with `:stress`),
  with the layout checked after each step through `tuned-windows-window-role`.
  Reuse the sequence generator and shrinking of the async kit
  (`tuned-async-test-random-sequence`, `tuned-async-test-shrink` once WP3 has
  moved them there).

### C3 The task registry and every producer

`tests/integration-jobs-tests.el`. Modules: `tuned-jobs` with each module
that starts background work: Git writes and network commands,
`tuned-org-babel-async`, `tuned-dired` listings and previews,
`tuned-lookup`, `tuned-native-compile`, `tuned-eln-opt`'s child,
`tuned-consult-spell`.

- **C3.1** Each producer registers its task with the kind, resource and
  label its policy names (`tuned-jobs-policy-for`), and finishes it exactly
  once.
- **C3.2** `tuned-jobs-cancel` on each producer's task stops the real work:
  the process and its children are gone (check by pid), the producer's own
  view shows the task as cancelled, and no further output arrives.
- **C3.3** The registry's history keeps the newest finished tasks within its
  limit while 100 tasks from mixed producers run and finish.

### C4 Tracing across modules

`tests/integration-trace-tests.el`. Modules: `tuned-perf-trace` and
`tuned-perf-probes` while the C1 and C3 scenarios run.

- **C4.1** With `tuned-perf-trace-start` before a scenario and
  `tuned-perf-trace-stop` after it, the trace file is valid JSON in the
  Chrome trace format.
- **C4.2** Every asynchronous begin event has a matching end event (the
  advice on `tuned-async-start`), including tasks that were cancelled or timed
  out.
- **C4.3** Tracing does not change behaviour: the C1 contracts still hold
  with tracing on.

### C5 Startup, user folder, packages and doctor

`tests/integration-startup-tests.el`. Modules: `tuned-early`, `tuned-core`,
`tuned-crafted`, `tuned-bootstrap`, `tuned-doctor`, `tuned-home`, with each
of the three configurations. These start a child Emacs through the init
harness of `tests/tuned-init-tests.el` (or the shared init kit once WP9 has
moved it).

- **C5.1** `tuned-doctor-report` lists exactly the failures in
  `tuned-load-failures`, no more and no fewer, for a start with no failure,
  one broken module and one broken `config.el`.
- **C5.2** With a package listed in the user's `packages.el` that is not
  installed and no network, startup finishes, the failure is recorded once,
  and the doctor names the package.
- **C5.3** `packages.lock` drift (a lock naming a different version) is
  shown by the doctor and does not stop startup.
- **C5.4** The home screen shows the recent files from the configuration's
  `recentf` file, and its links run their commands.

### C6 Every key runs

`tests/integration-keys-tests.el`. Modules: `tuned-key-bindings` and every
module a leader key reaches.

- **C6.1** For every binding in `tuned-leader-map` and the major-mode leader
  maps, pressing the key (through `execute-kbd-macro`, in a buffer of a mode
  where the key applies) either completes or stops at a prompt, and never
  signals any other error. Prompts are answered by binding
  `read-from-minibuffer`, `completing-read`, `read-file-name`, `y-or-n-p` and
  `yes-or-no-p` to functions that record the prompt and signal `quit`; a
  `quit` counts as success.
- Keys that would change the machine (restart Emacs, delete the visited file,
  open an external program) are listed in an exclusion constant at the top of
  the file, each with a reason, and are covered by their own tests elsewhere.
- Every key runs in a fresh scratch file inside the test folder, so a key that
  edits text cannot touch a real file.

### C7 Equivalence with Magit

`tests/integration-magit-diff-tests.el`. Modules: `tuned-git-status`,
`tuned-git-core`, `tuned-git-show`, compared with Magit, which the profile
installs. Magit is used here only as a reference implementation, inside the
test process.

The file list is already compared with `git status --porcelain=v2` (G6 in
`quality-test-plan.md`). What Magit adds as a reference is the hunk level,
where our own parsing of diffs could drift from what Git and Magit do.

- **C7.1 Same files.** For each repository state, the files
  `tuned-git-core-entries` reports as untracked, unstaged and staged are the
  ones `magit-untracked-files`, `magit-unstaged-files` and
  `magit-staged-files` report.
- **C7.2 Same hunks.** The hunks `tuned-git-show` draws for a file have the
  same headers and lines as the hunk sections in Magit's status buffer for
  that file.
- **C7.3 Same effect.** The repository is copied twice. In copy A, stage,
  unstage or discard hunk K of a file with the tuned status buffer; in copy B,
  do the same with Magit's command on the same hunk section. Afterwards
  `git diff --cached` and `git diff` are byte-for-byte equal in A and B.

Repository states come from the Git model's generator in
`quality-test-plan.md` WP3 once it exists, and until then from a fixed list
built with the Git kit: added and removed lines at the start and end of a
file, adjacent and separated hunks, a file without a final newline, CRLF
line ends, a file renamed with changes, non-ASCII content, and the unusual
path names of G4. 20 states untagged, 500 random states with `:stress`.

## System journeys

Each journey is one ERT test (tag `:system`) driving a daemon through the
kit. A journey is written as numbered steps; each step presses keys or runs
a command the way a user would, then waits for a visible result. The test
ends with no problems, no leaks, and the stated window layout.

**J1 First start of a new user** (`blank`).
1. Start. 2. `(funcall initial-buffer-choice)` returns the home screen
buffer and it renders without a problem line (a daemon has no initial frame,
so `initial-buffer-choice` runs only when asked, as it would for a new client
frame). 3.
`tuned-load-failures` is empty and `emacs-init-time` is recorded in the test
output (this is the real init time that `tuned bench startup` cannot
measure). 4. `SPC f e d` opens the user's `config.el` from the user folder.
5. `M-x tuned-doctor` shows a report with no failure lines. 6. Quit and
restart (`tuned-system-restart`): the profile holds the state files a session
writes, and nothing was written outside the test folder.

**J2 Edit, stage, commit, push** (`blank`, `author`). Uses a repository and
a local bare remote from the Git kit.
1. Visit a tracked file; change a line; save. 2. `:Gstatus RET`
(`Gstatus` is `tuned-git-status`; `SPC g s` opens Magit and is not part of
this journey). 3. The status buffer shows the file as modified. 4. `s` on the
file: it moves to staged. 5. `:Gcommit` with a message: HEAD has the message.
6. Push to the upstream from the status buffer: the bare remote has the
commit (`git -C REMOTE log -1`), the status shows nothing ahead. 7. `SPC a j`
opens the jobs list: the writes are listed as finished and none as failed.
8. The spinner has stopped and no task is live.

**J3 Cancel a slow commit** (`blank`). A `pre-commit` hook sleeps 30 s.
1. Stage and commit. 2. While the hook runs, `C-c C-k` in the status buffer.
3. Within 5 s: the task is cancelled, `.git/index.lock` does not exist, HEAD
is unchanged, the status refreshed once, and the message says cancelled.

**J4 Pull with a conflict** (`blank`). A peer clone pushes a conflicting
change to the remote.
1. Change the same line locally and commit. 2. Pull from the status buffer.
3. The status shows the file as conflicted. 4. Edit the file to resolve it,
save, stage, commit. 5. The status is clean; the log has the merge.

**J5 Browse and preview** (`blank`, `author`). A folder with text files, a
binary file, a large file and a subfolder.
1. `SPC f j` opens Dired on the visited file's folder. 2. Moving to a text
file shows its preview in the preview window after the idle delay
(`tuned-system-wait-until`, which needs real idle time: this step cannot be
written in batch). 3. The binary file's preview says it is binary. 4. `RET`
on a file opens it in the source window; the Dired window keeps Dired. 5.
Killing the Dired buffer while a listing of a 10,000-file folder loads leaves
no task.

**J6 An Org Babel run, watched and cancelled** (`blank`, `author`).
1. Visit an Org file with a shell block that prints 100,000 lines slowly. 2.
`C-c C-c`: the results show the last lines while it runs (the live tail). 3.
`SPC a j`, then cancel the task from the list. 4. The run stops, the spinner
stops, the results say the run was cancelled, and no `sh` process remains. 5.
Run it again with a short block: the results are replaced, not appended.

**J7 Look things up** (`blank`).
1. In an Emacs Lisp buffer, `K` on a function name: its help appears in the
lookup role window and point stays in the source. 2. In a shell-script
buffer, `K` on `ls`: the man page appears without blocking (the stall meter
from the async kit stays under 50 ms during the step). 3. `q` restores the
layout from before step 1.

**J8 Spell check** (`blank`; skipped with a message when no aspell or
hunspell is installed). 1. A buffer with three misspelled words. 2. The
spell-check command lists them in a Consult list. 3. Choosing a correction
replaces the word in the buffer.

**J9 Restart and come back** (`author`).
1. Visit a file and move to line 40. 2. Run a command so that
`extended-command-history` has an entry. 3. Run `tuned-sk-restart-emacs`
with `restart-emacs` replaced in the daemon (with `cl-letf`) by a function
that only records the call: the restart place is saved only by this command,
not by a plain quit. 4. `tuned-system-restart`. 5. In the new daemon,
`(funcall initial-buffer-choice)` returns the file's buffer with point on
line 40, the home screen's recent files list the file, and the history entry
is there. 6. A plain quit and start (no restart command) gives the home
screen instead.

**J10 Background native compilation** (`blank`, with
`tuned-eln-opt-mode` on and `tuned-eln-opt-idle` set to 1 s).
1. Start and stay idle. 2. Within 30 s the jobs list shows the child compile
task, and it finishes. 3. The `.eln` files it reports exist. 4. During the
run, the stall meter stays under 50 ms: the compile happens in the child,
not in the session.

**J11 A broken configuration still gives a working Emacs** (a `blank`
folder whose `config.el` signals halfway through).
1. Start. 2. The startup message names the failure and points at the doctor.
3. `M-x tuned-doctor` shows the error with its file. 4. J2 steps 1 to 4 still
work.

**J12 Offline with a missing package** (a `blank` folder whose
`packages.el` lists a package that is not installed; network blocked as
always). 1. Start: it finishes. 2. The doctor names the missing package. 3.
J5 steps 1 to 4 still work.

**J13 The sample user's configuration is honoured** (`sample`, after WP9).
1. Start. 2. Each option from the sample still has its value after the
journeys J2, J5 and J6 have run in this session (their modules load lazily,
so this checks the distribution's `with-eval-after-load` forms in a real
session). 3. The sample's key override and hook functions work when used
from keys.

## Randomized and destructive testing

Journeys check what we thought of. Bugs in asynchronous code hide in the
orders of events nobody thought of. This section adds a seeded random
driver, destructive actions, and two detectors, all inside test daemons.

### M1 The monkey

`tests/system-monkey-tests.el`, built on the system kit. One run is: a
seed, a sandbox, a daemon, and N random steps.

**The sandbox**, created by the runner in the test folder for each run:
a Git repository with a local bare remote and a peer clone (Git kit); an Org
file with three shell blocks (instant, a few seconds, and one that prints
100,000 lines); an Emacs Lisp file and a shell script; a folder with 500
files, a binary file and a 5 MB file. The daemon visits the source files
before the first step.

**The steps.** Each step is chosen with `random` seeded from the run's
seed, with weights, from this vocabulary:

| Group | Actions |
| --- | --- |
| Leader keys | Any binding of `tuned-leader-map` and the major-mode leaders, except the exclusion list of C6 (restart, deleting the visited file, external programs, quitting Emacs) |
| Editing | Evil motions and edits in a source buffer, then save |
| Git | `:Gstatus`, `:Gwrite`, `:Gcommit` (message from the seed); in the status buffer: stage, unstage, discard (answered yes, sandbox only), stage all, push, pull, `C-c C-k` |
| Dired | `SPC f j`, moving point (so previews start), `RET`, `q` |
| Org | `C-c C-c` on a random block |
| Lookup | `K` on the symbol at point |
| Jobs | `SPC a j`, cancel the task at point, `q` |
| Windows | Window motions and `q` in a special window, switching buffers |
| Chaos (M2) | See below |

Every prompt a step reaches is answered from the seed: a commit message,
yes or no for `y-or-n-p`, the first candidate for `completing-read`, or a
`quit`. The answers are given by binding the reading functions around the
step inside the daemon, so nothing is left bound between steps.

**The checks.**

- **No error.** After each step, `tuned-system-problems` is empty.
- **No hang.** Each step must return within 5 s. The runner wraps
  `tuned-system-eval` in `with-timeout`. On timeout it sends `SIGUSR2` to the
  daemon; the system kit sets, in the test daemon only, `debug-on-event` to
  `sigusr2` and `debugger` to a function that writes the backtrace to a file
  in the test folder, so a hang reports where the daemon was stuck.
- **No leftovers.** Every 20 steps and at the end, after
  `tuned-system-wait-until` the async layer is idle (30 s deadline): no live
  task, no queue entry, no OS process descended from the daemon, no
  `.git/index.lock`, `git fsck` clean.
- **Queues drain.** At the end, the repository's write queue is empty and
  its last refresh has run.
- **Windows stay valid.** The display-policy invariants of C2 hold after each
  step.
- **No synchronous calls** in commands, beyond the allowlist (M3).

**On failure**, the test prints the seed and the step list, shrinks the list
by delta debugging (the async kit's shrinking, generalized as described in
`quality-test-plan.md` WP3), and prints the shortest failing list as a Lisp
form that can be pasted into a journey as a regression test.

**Volumes.** With `--system`: 3 seeds of 100 steps per configuration. With
`--deep`: 50 seeds of 500 steps. A fixed seed can be replayed with
`TUNED_MONKEY_SEED=N bash tuned-emacs/bin/tuned test --system monkey`.

### M2 Chaos actions

Destructive actions join the monkey's vocabulary with a low weight, and each
also gets one deterministic journey-style test:

| Action | How | Expected |
| --- | --- | --- |
| Kill a running child | `signal-process` SIGKILL on a random live `tuned-async` process, from the runner | its task ends as failed or cancelled; its view says so; queues continue |
| Kill a worker | the same, on a `tuned-async-worker` child Emacs | outstanding requests get an error once |
| Kill a busy buffer | `kill-buffer` on a buffer that owns live tasks or queued jobs | its tasks abort, its jobs are dropped, no handler runs in a dead buffer |
| Lose the network | point the remote URL at a missing folder for a while, then restore it | push and pull fail with a message; a later push works |
| Fill the queue | issue 50 stage commands in a row | they run in order; the view is right afterwards |

### M3 The synchronous-call recorder

`tests/tuned-strict-kit.el`, loaded into the test daemon only, by the system
kit, for the monkey and for every journey (`:strict t` is the default;
`:strict nil` turns it off for a journey that needs to).

- It advises, in the daemon: `call-process`, `call-process-region`,
  `process-file`, `process-lines`, `shell-command`,
  `shell-command-to-string`, `url-retrieve-synchronously`, and
  `accept-process-output` when called with a non-zero wait.
- It records a call when it happens while a command runs (`this-command`
  non-nil) or inside a timer function (the kit marks timer runs by advising
  `timer-event-handler` in the daemon). A record holds the function, a short
  summary of the arguments, `this-command` or the timer's function, the
  duration, and the first 20 backtrace frames.
- Our own `lisp/` makes no such calls (the static check enforces it), so
  these records find synchronous work that our commands reach indirectly: in
  Emacs itself, in third-party packages and in the configurations under
  test.
- A journey or monkey run fails on any record not in the allowlist
  `tuned-strict-allowlist` in the kit, whose entries are `(COMMAND-OR-TIMER
  FUNCTION REASON)`. The first full run produces the initial list, written to
  `reports/sync-calls.json`; each entry is then either allowlisted with a
  reason or reported as a defect to make asynchronous.
- Calls longer than 50 ms are listed separately in the report, in order of
  duration, as the candidates for asynchronous rewrites.

### M4 Step timing

The runner times every step of every journey and monkey run from outside:
the wall time of the `tuned-system-eval` call that presses the keys, minus
the measured round trip (about 0.5 ms). No hook is used, in the test daemon
or anywhere else.

- A step over 100 ms is recorded as slow; a step over 1 s fails the test,
  unless the step is listed as expected to be long (for example a
  synchronous `:Gcommit` prompt waiting for the message, which the monkey
  answers at once).
- Each action group's p50, p95 and p99 go into `reports/system-bench.json`
  (next section).
- When a step fails on time, the runner replays the same seed up to that
  step in a new daemon with `tuned-perf-trace-start` called first, and saves
  the trace to the test folder. The trace exists only in that test daemon.

## Lifecycle

`tests/lifecycle-tests.el`, tag `:lifecycle`. Each case builds a
temporary home with:

- a local **upstream** of the dotfiles: a bare clone of this checkout at
  `HEAD`, plus a second commit made in the test that changes `VERSION`, so
  that an upgrade has something to pull;
- a **pre-seeded package folder**: the test profile's `elpa-*` copied (not
  linked, since upgrade and rollback rewrite it), so that installing needs no
  network;
- the isolation environment, with `DOTFILES` pointing at a clone of the
  local upstream at the first commit.

| Case | Steps | Checks |
| --- | --- | --- |
| L1 Install and first start | `bin/tuned install`, then start a daemon on the new profile | the stubs exist; the user folder holds copies of the templates; J1 steps 2 and 3 pass |
| L2 Upgrade | `bin/tuned upgrade` | the checkout is at the second commit; a snapshot exists; `tuned-version` in a new daemon is the new version; `packages.lock` matches what is installed |
| L3 Failed upgrade | make the upstream unreachable (remove it), `bin/tuned upgrade` | non-zero exit with a message; the checkout, `elpa-*` and the stubs are unchanged (compare a hash of the tree before and after) |
| L4 Rollback | after L2, `bin/tuned rollback` | `elpa-*` is byte for byte what it was before the upgrade (hash of names, sizes and contents); a new daemon starts without failures |
| L5 Doctor after each step | `bin/tuned doctor` after L1, L2 and L4 | exit 0, no failure lines |
| L6 Make default and restore | `bin/tuned default`, then `restore-spacemacs`, with a fake `~/.emacs.d` folder | the link and the moved folder are as documented, nothing is deleted |

These cases are slow (each runs `bin/tuned` and starts Emacs) and run only
with `--lifecycle` or `--all`.

## Benchmarks from real sessions

`tuned bench system` (add it to `cmd_bench` in `bin/tuned`) writes
`reports/system-bench.json` and fails when a median is more than 20% worse
than the committed budget. It runs locally; no CI.

| Metric | How |
| --- | --- |
| Cold start | `emacs-init-time` and the time from starting the daemon to its socket, for the first start of a fresh throwaway profile copy, five times, under `blank` and `author` |
| Warm start | the same for a second start of the same profile |
| Startup work | `(length features)` and `(length load-history)` after the start |
| Step latency | p50, p95 and p99 of each action group from M4, over the fixed seeds `1` to `5` of the monkey |
| Key journeys | the wall time of J2 steps 2 to 6 and J5 steps 1 to 4 |

This is the real startup measurement. The batch-based `tuned bench startup`
keeps its feature and load counts, and its init-time number is dropped once
this benchmark exists.

A daemon has no graphical frame, so redisplay is not part of any number
here: "latency" means until the command and its asynchronous work have
finished, not until the screen has been redrawn.

## Runners

Add to `cmd_test` in `bin/tuned`:

| Option | Runs | How |
| --- | --- | --- |
| `--integration` | `tests/integration-*-tests.el` | each file in a batch Emacs started like `run_smoke_suite` (whole profile loaded), once per configuration the file asks for, with the isolation environment |
| `--system` | `tests/system-*-tests.el` | each file in a plain batch Emacs that loads the system kit; the tests start their own daemons |
| `--lifecycle` | `tests/lifecycle-*-tests.el` | as `--system` |

`--all` includes all three. The quick tier includes none of them; the
integration tier should stay under 2 minutes, the system tier under 5, the
lifecycle tier under 10. `--repeat N` works with each. Large volumes (the
monkey's 50 seeds, C2.4 and C7 with `:stress`) carry `:stress` or `:deep`
and run with those options as in the module suites.

`TUNED_MONKEY_SEED=N` makes the monkey run only seed N, for replaying a
failure. `tuned bench system` runs the benchmarks of the previous section.
`tuned mutate NAME` runs the mutation report of [Guards against
gaming](#guards-against-gaming) for one module.


The static checks of [Nothing runs in the main
Emacs](#nothing-runs-in-the-main-emacs) are ordinary module-suite tests in
`tests/tuned-static-tests.el`, so they run in the quick tier.

The runner creates the private test folder and sets `TMPDIR` and the other
variables before starting any Emacs, so isolation does not depend on each test
remembering it. Making the module-suite runner do the same would also fix
the concurrent-run problem of the leak fixture; it is a one-line change in
`start_test_run` and belongs to this work.

## Order of work

| Phase | Work | Done when |
| --- | --- | --- |
| P0 | The six static checks that keep the main Emacs free of new hooks, advice, repeating timers and synchronous calls, with their allowlists built from the current code; the test-volume ratchet (`tuned-static-test-volume`) with its debt list recomputed from the code, and its six guards against gaming (line length, form density, tests assert something, no duplicate tests, test data in fixtures, distribution code stays in `lisp/`), with their starting allowlists; convert the remaining `sit-for` and `sleep-for` calls in the three test files that `tuned-static-no-sleep-in-tests` allowlists as whole files (`tuned-git-status-tests.el`, `tuned-org-babel-async-tests.el`, `tuned-perf-trace-tests.el`) to condition waits, and shrink that allowlist to single lines with reasons | the checks pass; exactly three `monitoring-exception` entries exist; the sleep allowlist names lines, not files; `reports/test-volume.json` exists with atoms and lines per module |
| P1 | The isolation environment in `bin/tuned` (all runners), `tests/tuned-system-kit.el` with the synchronous-call recorder (M3) and step timing (M4), the `--system` runner, J1 and J2 | J1 and J2 pass under `blank` and `author` with the recorder on, ten times in a row (`--repeat 10`), and in two runs started at the same time |
| P2 | The `--integration` runner, C1, C2, C3, C6, C7 | each contract has a test; C2.4 and C6.1 run over every view and every key |
| P3 | J3 to J8 | all pass under their configurations |
| P4 | The monkey (M1) and the chaos actions (M2); the first `reports/sync-calls.json`, with each entry allowlisted with a reason or filed as a defect | 3 seeds of 100 steps pass per configuration, 50 seeds of 500 with `--deep`; every chaos action has its own test |
| P5 | C4, C5, J9 to J12, `tuned bench system` with its first budgets | all pass; the real cold and warm start times are recorded |
| P5b | `tuned mutate NAME` and the first mutation report for every R1 module | every R1 module has a mutation score in `reports/test-volume.json` |
| P6 | Lifecycle L1 to L6 and the `--lifecycle` runner | all pass |
| P7 | J13 and the `sample` configuration everywhere, once WP9 of `quality-test-plan.md` has landed | the `sample` runs pass |

P0 comes first because it fixes the rule that everything later must obey.
P1 then proves the kit and fixes isolation for every later test. The other
phases touch different files, except `bin/tuned` (P1, P2, P5, P6),
`tests/tuned-system-kit.el` (all) and `tests/tuned-static-tests.el` (P0), so
they run in order in one checkout.

## Definition of done

1. The three levels have runners, and `--all` runs them.
2. Every contract C1.1 to C7.3 has a named test.
3. Journeys J1 to J12 pass under their configurations, and J13 once WP9 has
   landed.
4. Lifecycle cases L1 to L6 pass.
5. Every test at these levels ends with no problems in `*Messages*` or
   `*Warnings*`, no live task, no stray process and no file outside its test
   folder.
6. The system tier passes ten times in a row, and when two runs are started
   at the same time.
7. The monkey passes 50 seeds of 500 steps under `blank` and `author` with
   the synchronous-call recorder on; every recorded synchronous call is
   allowlisted with a reason or filed as a defect.
8. `tuned bench system` has committed budgets, and they hold.
9. The six static checks pass, `lisp/` has gained no hook, advice, repeating
   timer or synchronous call from this work, and exactly three monitoring
   exceptions exist.
10. The test-volume ratchet passes: the repository and every module not in
    the debt list are at 1:1 or more, and the debt list is shorter than when
    the check was written. The six guards against gaming pass, and
    every R1 module has a mutation score.
11. `doc/quality-audit.md` lists what these levels cover and what they still
    cannot (below).

## What this still does not cover

- **Graphical frames.** A daemon has no graphical frame: redisplay, faces,
  the frame title, fullscreen, fonts and the mouse are not exercised. A
  terminal frame could be attached later by running `emacsclient -t` in a
  pseudo-terminal; a graphical one needs a display.
- **Input methods.** The author's pyim setup and the macOS input-source
  switch are not driven.
- **Real networks and real package archives.** Network paths are covered by
  the fake archives and local remotes only. A manual `--network` run against
  the real archives can be added later.
- **Windows.** The kit uses Unix sockets and Unix process groups; a Windows
  variant needs TCP server sockets (`server-use-tcp`) and is left for later.

## What to report back

As in `quality-test-plan.md`, per phase: commits, tests added, tier times,
every defect found (with its failing test and fix), and every place where
this design was wrong and what was done instead. For P1, also report the
real `emacs-init-time` measured by J1 under each configuration, as the first
baseline for a startup budget that measures a real start. For P4, report the
synchronous calls the recorder found, the ten slowest first, and what was
decided for each. Whenever a module's numbers change, report its atoms, test
atoms, lines and, once it exists, its mutation score, before and after.

Never add a hook, advice, repeating timer or monitoring mechanism to
`lisp/` to make a test easier to write. If a test seems to need one, stop and
report it instead.
