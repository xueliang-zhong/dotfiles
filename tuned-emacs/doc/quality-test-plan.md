# Quality test development: design for implementation

Status: in progress. WP1, WP2, WP5 and WP7 have landed. WP3 has the invariants, core/show suites, Gwrite/Gcommit tests, the existing-lock and failing-hook fault rows, and the unusual-path G4 test; the conflict/detached/remote/credentials rows and the Git model are still open. WP4 has the async fetch, the unsigned opt-in and the exact rollback case; the install fault rows remain. WP6 has the conformance kit and Org tail fix, with Org Babel, Dired and Git status as callers; the other modules remain. WP8 has the harness, a first case set and an exact rollback case; the full command matrix and shellcheck remain.

Audience: the agent (or person) who implements it. Every work package names
the files to create or change, the functions to add, the tests to write and
how to check that the package is done. Read the whole document before
starting; then follow [Order of work](#order-of-work).

## Goal

The async layer is tested to a product standard
([tuned-async-testing.md](tuned-async-testing.md)): written invariants,
interleaving, model-based, stress, fault and performance tests, and a leak
fixture on every module suite. The rest of `tuned-emacs/` is not. This
design extends the same discipline to the rest of the distribution, ordered
by risk: first the code that can damage the user's repository, packages or
startup, then the code that can freeze or leak, then the tooling.

## Out of scope

- **Continuous integration.** No workflow files, no hosted runners. Every
  check here runs locally through `bin/tuned`. CI is designed separately
  later and will call the same commands.
- Splitting large files and the release process. Both depend on this work
  and come after it.
- An external security review, tests that drive a graphical frame, Windows
  test runs. Nothing here may break Windows, though: keep the existing
  `windows-nt` branches working.

## Rules for the implementer

These come from the repository (`AGENTS.md`, project conventions) and from
how the async work was done. They are not optional.

1. **Lisp stays flat.** New Lisp files go directly in `lisp/`; new test files
   directly in `tests/` (fixtures in `tests/fixtures/`, the CLI harness in
   `tests/cli/`). No other subfolders, no module system.
2. **Naming.** Lisp names start with `tuned-`; private ones with
   `tuned-MODULE--`. Test suites are `tests/tuned-NAME-tests.el`, so
   `bin/tuned test` finds them by its glob. Shared test helpers live in
   `tests/tuned-*-kit.el` files, which the glob does not run as suites
   because they do not end in `-tests.el`.
3. **Every file** has `-*- lexical-binding: t; -*-`, a `provide`, and
   byte-compiles without warnings (`tests/tuned-compile-tests.el` checks
   `lisp/`).
4. **Deterministic tests.** No `sleep-for` or `sit-for` in a test. Wait on a
   condition with a deadline: `tuned-async-test-wait-until`,
   `tuned-async-test-settle`, or a suite's own `--wait-for-` helper.
5. **Tags.** Long tests carry `:tags '(:stress)`, fault-injection tests
   `:tags '(:fault)`, large volumes `:tags '(:deep)`. Untagged tests form the
   quick tier, which must stay under about 150 s for the whole repository
   (it is about 138 s today).
6. **Leak-clean.** Every untagged test must pass the leak fixture
   (`tests/tuned-test-fixture.el`): no async task, queue, slot or layer timer
   left behind. Tagged tests check their own leaks with
   `tuned-async-test-snapshot` and `tuned-async-test-leaks`.
7. **A defect gets its test first.** When a work package finds a defect, add
   the failing test with `:expected-result :failed` in one commit, then fix
   it and remove the marker in the next.
8. **No behaviour change outside the package.** A work package changes only
   the behaviour it names. Do not touch `configs/xueliang-*.el`.
9. **Documents stay in sync.** Documents are in English. A change to
   behaviour described in `doc/` updates that document in the same commit, and
   each work package adds a line to `CHANGELOG.md` under `## Unreleased`.
10. **Commits.** Small, each with every suite green. Message style as in
    `git log`: `emacs: <what changed>` or `tests: <what changed>`, ending
    with the repository's `Signed-off-by:` line. Do not push.
11. **Check before each commit:**

    ```bash
    bash tuned-emacs/bin/tuned compile-lisp
    ```

    ```bash
    bash tuned-emacs/bin/tuned test
    ```

    When the package added tagged tests, also run the matching tier
    (`bash tuned-emacs/bin/tuned test --fault`, `--stress`, `--deep`).

## Where we start

Measured at commit `6c8cf6a`: 31 modules (15,687 lines), 36 test files
(14,097 lines), 678 ERT tests of which 102 test the async layer, a 1,054-line
`bin/tuned` with no tests of its own, no coverage report.

Tests per module, counting only the module's own suite (the smoke suite's
123 profile-level tests are not attributed to a module):

| Module | Lines | Own tests | Notes |
| --- | ---: | ---: | --- |
| `tuned-git-core` | 252 | 0 | The per-repository write queue; reached only through Git status and smoke tests |
| `tuned-git-show` | 337 | 0 | Reached through other Git suites |
| `tuned-key-bindings` | 387 | 0 | Smoke tests check the leader keys |
| `tuned-early` | 163 | 0 | Smoke tests check its settings |
| `tuned-crafted` | 70 | 0 | Smoke and core tests |
| `tuned-perf-probes` | 308 | 0 | Through `tuned-perf-trace` tests |
| `tuned-git-commands` | 511 | 5 | `Gwrite`, `Gcommit`, `Gblame`: writes to the user's repository |
| `tuned-tagbar` | 815 | 13 | |
| `tuned-spinner` | 422 | 7 | |
| `tuned-perf-trace` | 2,219 | 45 | |
| `tuned-completion` | 780 | 22 | |
| `tuned-jobs` | 792 | 24 | |
| `tuned-dired` | 890 | 31 | |
| `tuned-git-status` | 1,171 | 45 | |
| `tuned-eln-opt` | 1,107 | 44 | |
| `tuned-async` | 970 | 83 | Plus the kit, the bench and the L2/L3 volumes |

Known problems this design fixes (all verified at `6c8cf6a`):

| Problem | Where |
| --- | --- |
| Git repository helpers are copied between suites: `tuned-test--git-repo` three times (the smoke copy differs from the other two), `tuned-test--git-repo-hunks` three times, `tuned-test--git-repo-blame`, `tuned-test--git-output` and `tuned-test--wait-for-git-status` twice each | `tests/smoke-tests.el:40-118`, `tests/tuned-git-commands-tests.el:12-57`, `tests/tuned-git-status-tests.el:26-77` |
| `tuned-test--remote-with-peer` is defined twice in the same file, with the same body | `tests/tuned-git-status-tests.el:116` and `:1026` |
| `sleep-for` in tests | `tuned-async-evaluate-tests.el` (4), `tuned-async-regression-tests.el` (1), `tuned-perf-trace-tests.el` (1) |
| Package downloads bypass the async layer: raw `make-process`, a wait loop with no deadline, no reaper for a lost sentinel (a known Emacs 30.1 problem, see `tuned-async.md`) | `tuned-fetch--run`, `lisp/tuned-package-fetch.el:22` |
| Unsigned package installs as a silent last resort | `tuned-install-missing-packages`, `lisp/tuned-bootstrap.el:160` |
| Org Babel live output copies the whole output buffer on every redraw (quadratic for long, large runs) | `tuned-org-babel--output-lines`, `lisp/tuned-org-babel-async.el:109` |
| History and recentf files are read without a size limit | `tuned-eln-opt--read-setq`, `lisp/tuned-eln-opt.el:64` |
| Trace files are written with the default umask | `tuned-perf--write-file`, `lisp/tuned-perf-trace.el:603` |

Already in place, so do not rebuild it: fault-isolated startup
(`tuned-load-module`, `tuned-load-file`, `tuned-protect` in
`lisp/tuned-core.el`, tested by `tests/tuned-init-tests.el`); the polite
queue clear (`tuned-async-queue-clear KEY POLITE`), used by
`tuned-git-core-cancel`; the check that no file outside `tuned-async.el`
uses a `tuned-async--` name (`tuned-async-callers-do-not-touch-private-state`
in `tests/tuned-async-regression-tests.el`); the async test kit
(`tests/tuned-async-test-kit.el`) and bench (`tests/tuned-async-bench.el`).

## Risk classes and targets

Coverage is measured by `tuned coverage` (work package 2). The targets are
goals for this work, checked at the end; nothing blocks a commit on them
until the ratchet exists.

| Class | Risk | Modules | Levels required | Coverage target |
| --- | --- | --- | --- | --- |
| R1 Data integrity | The user's repository, packages or native code changed wrongly, or a failure reported as success | `tuned-git-core`, `tuned-git-commands`, the write commands of `tuned-git-status`, `tuned-bootstrap`, `tuned-package-fetch`, `tuned-package-install`, `tuned-upgrade`, `tuned-eln-opt`, `bin/tuned` | invariants, contract, fault, model-based for Git | 80% |
| R2 Availability | Emacs does not start, starts slowly, starts without keys, or a user's configuration stops working after an upgrade | `tuned-early`, `tuned-core`, `tuned-crafted`, `init.el`, `tuned-key-bindings`, `tuned-home`, `tuned-doctor` | invariants, contract, a fault matrix over every module, startup budgets, the user configuration contract (WP9) | 70% |
| R3 Responsiveness | The UI blocks, a task leaks, a view shows stale data | `tuned-dired`, `tuned-org-babel-async`, `tuned-lookup`, `tuned-consult-spell`, `tuned-tagbar`, `tuned-jobs`, `tuned-spinner`, `tuned-windows`, `tuned-completion`, `tuned-git-show`, the read paths of `tuned-git-status` | contract, the conformance kit, a stall budget | 60% |
| R4 Developer tools | A trace or report is wrong | `tuned-perf-trace`, `tuned-perf-probes`, `tuned-native-compile` | contract, leak fixture | reported only |

## Work packages

### WP1 Shared test infrastructure

Everything later builds on this.

**1a. A Git test kit.** Create `tests/tuned-git-test-kit.el`
(`provide 'tuned-git-test-kit`) and move the repository helpers there,
renamed to public kit names:

| Kit function | Replaces | Contents |
| --- | --- | --- |
| `tuned-git-test-repo` | the three `tuned-test--git-repo` | Repository with commits, edits and an untracked file. Merge the two different bodies into one that satisfies every current caller; where callers need different shapes, take keyword arguments (for example `:files`, `:modified`, `:untracked`). |
| `tuned-git-test-repo-hunks` | `tuned-test--git-repo-hunks` (three copies) | One file with two separate unstaged hunks |
| `tuned-git-test-repo-blame` | `tuned-test--git-repo-blame` (two copies) | A file spanning two commits plus an edit |
| `tuned-git-test-remote-with-peer` | `tuned-test--remote-with-peer` (two copies) | A bare remote plus a second clone |
| `tuned-git-test-output` | `tuned-test--git-output` (two copies) | Run git in a folder, return trimmed output, fail the test on a non-zero exit |
| `tuned-git-test-wait-for-status` | `tuned-test--wait-for-git-status` (two copies) | Wait until a status buffer has rendered and its queue is empty |
| `tuned-git-test-porcelain` | new | Parsed `git status --porcelain=v2 -z` as a list of `(PATH XY)` |
| `tuned-git-test-with-repo` | new macro | Bind a variable to a fresh repository, delete it afterwards with `unwind-protect` |

Every repository is created with `-c user.email=test@example.com -c
user.name=Test`, `GIT_CONFIG_GLOBAL=/dev/null` and `GIT_CONFIG_NOSYSTEM=1`
(set in `process-environment` by the kit), so the user's git configuration,
hooks and signing settings cannot change a test.

Update `smoke-tests.el`, `tuned-git-status-tests.el` and
`tuned-git-commands-tests.el` to `require` the kit and use it. No test may
change its assertions in this step. The smoke suite runs through
`emacs_batch` without `tests/` on `load-path`, so add `-L` for `tests/` in
`run_smoke_suite` in `bin/tuned`.

**1b. Static checks.** Create `tests/tuned-static-tests.el`. Each test reads
the files with `insert-file-contents`, skips comment lines and doc strings
where that matters, and fails with the file and line of the first offence.
Each check has an allowlist constant at the top of the file, holding
`(FILE . REASON)` pairs:

| Test | Refuses | Allowlist at the start |
| --- | --- | --- |
| `tuned-static-no-shell-in-lisp` | `"sh" "-c"`, `shell-command-to-string`, `call-process-shell-command`, `start-process-shell-command` in `lisp/` | the `!` key in `tuned-key-bindings.el`, which binds the user's own `shell-command` |
| `tuned-static-no-raw-processes` | `(make-process`, `(start-process`, `(start-file-process` in `lisp/` | `tuned-async.el`; `tuned-package-fetch.el` until WP4 removes it |
| `tuned-static-no-eval-of-read-data` | `(eval (read` in `lisp/` | `tuned-async-evaluate.el` (the child bootstrap) |
| `tuned-static-no-sleep-in-tests` | `(sleep-for` and `(sit-for` in `tests/` | `tuned-async-test-kit.el`, `tuned-async-bench.el` |

Do not duplicate `tuned-async-callers-do-not-touch-private-state`.

Then remove the six `sleep-for` calls in tests: replace each with a condition
wait. Where the sleep exists on purpose (for example to let a file's
modification time move forward), allowlist that line with the reason instead.

**1c. Temporary-folder leaks.** Extend `tuned-test-fixture.el`: before each
untagged test, record the names in `temporary-file-directory` that start with
`tuned-`; after it, fail when a new one remains. Fix the tests this exposes.

**1d. A stall meter.** Move the stall measurement out of
`tuned-async-bench-throughput` into the async kit as

```elisp
(defmacro tuned-async-test-with-stall-meter (var &rest body)
  "Run BODY while a 10 ms repeating timer measures the main thread.
Bind VAR to a cons whose car is updated to the worst lateness in ms.")
```

and make the bench use it. WP6 uses it for every responsive module.

**1e. Repeat runs.** Add `--repeat N` to `cmd_test` in `bin/tuned`: run the
chosen suites N times and stop at the first failure, printing which round
failed. This is the local flake hunt; WP-level acceptance below uses it.

**Acceptance.** Every helper listed above exists only once. The static suite
passes. `bash tuned-emacs/bin/tuned test --repeat 5` passes. The quick tier
time has not grown by more than 10 s.

### WP2 Coverage report

Add `tuned coverage [NAME] [--check]` to `bin/tuned` and
`tests/tuned-coverage.el` (a runner, not a suite).

- For each module `lisp/tuned-NAME.el` that has `tests/tuned-NAME-tests.el`
  (or the module given), start a batch Emacs set up exactly like
  `run_module_suite`, instrument the module with `testcover-start` **before**
  the suite loads it, run the suite's quick-tier selector, then count
  covered and total forms.
- Derive the counts from testcover's per-definition coverage data. Confirm
  where it is stored in this Emacs's `testcover.el` (it is kept per symbol,
  next to Edebug's form data) before relying on it, and note the method in
  the runner's header.
- Write `reports/coverage.json`:
  `{"emacs": "31.1", "when": "...", "modules": {"tuned-core": {"covered": N, "total": M, "percent": P}, ...}}`.
- `--check` compares with `reports/coverage-baseline.json` and exits non-zero
  when any module drops more than 2 points. The first run writes the baseline;
  commit it.
- A module whose suite loads it through the smoke suite only (`tuned-early`,
  `tuned-crafted`, `tuned-key-bindings` before WP5) is reported as
  `"measured": false`, not as 0%.
- Document the command in `README.md` (the table of commands) and the
  limits of testcover (forms, not lines; some macros not instrumented) in the
  runner's header.

**Acceptance.** `bash tuned-emacs/bin/tuned coverage` writes the report for
every module with a suite in under 10 minutes, and `--check` passes against
the committed baseline.

### WP3 The Git write path (R1)

**Invariants.** Write them into a new section, "Test invariants", at the end
of `doc/tuned-git-write-queue.md`, and name them in each test's doc string.

- **G1 One write at a time.** Per repository, at most one write runs; writes
  run in the order they were issued.
- **G2 Truthful result.** A write that fails, times out or is cancelled is
  never reported as done; its message names the reason.
- **G3 Clean cancel.** Cancelling a write leaves no `.git/index.lock` and no
  half-applied patch, and the status buffer refreshes once the process has
  gone.
- **G4 Exact paths.** Every path reaches git as its own argument, after `--`.
  Names with spaces, a leading `-`, non-ASCII characters, glob characters
  (`*`, `?`, `[`), and a newline are staged, unstaged and discarded exactly.
- **G5 No prompts.** A network command never waits for a prompt: with an
  unreachable remote or one that asks for credentials, it ends with a
  message within its timeout.
- **G6 The view tells the truth.** After any write and its refresh, the
  status buffer lists exactly the entries `git status --porcelain=v2` reports.

**New suites.**

- `tests/tuned-git-core-tests.el`: the parsers (`tuned-git-core-entries`,
  `-branch`, `-upstream`, `-subject`) on recorded porcelain output, including
  renames, copies, conflicts, unusual paths and a detached HEAD;
  `tuned-git-core-queue-key` for the same repository reached through a
  symlink and through a subfolder; `tuned-git-core-git-command` adds the
  network options only to network commands; `tuned-git-core-enqueue` and
  `tuned-git-core-write` order (G1); `tuned-git-core-cancel` with and without
  ALL (G3), asserting that no `index.lock` remains and that the refresh
  function ran once, after the process had gone.
- `tests/tuned-git-show-tests.el`: what each public entry point of
  `tuned-git-show` renders for a commit, a merge commit, a root commit and a
  binary file, and that a second request in the same buffer replaces the
  first (the slot contract).
- Extend `tests/tuned-git-commands-tests.el` to cover `Gwrite`, `Gcommit`,
  `tuned-gblame` and its commands with success and failure cases (G2).

**Fault rows** (tag `:fault`), each on a fresh repository from the kit:

| Fault | Set-up | Expected |
| --- | --- | --- |
| Existing lock | create `.git/index.lock` | stage fails with a message naming the lock; nothing is reported as done; the queue continues |
| Failing hook | `pre-commit` hook that exits 1 | `Gcommit` reports failure; HEAD unchanged |
| Slow hook | `pre-commit` hook that sleeps 5 s, then cancel | G3: no lock, refresh once, HEAD unchanged |
| Conflict | a merge with a conflict | the status buffer shows the conflict; stage of the conflicted file resolves it |
| Detached HEAD | `git checkout --detach` | status renders; push commands report that there is no branch |
| Missing remote | `origin` points to a deleted `file://` folder | push and pull end with a message (G5) |
| Credentials | `origin` is `https://127.0.0.1:9/x.git`, `GIT_TERMINAL_PROMPT` unset in the test | push ends within its timeout with a message, no prompt (G5) |
| Unusual paths | the G4 list of names | stage, unstage and discard each one exactly (G4, G6) |

Discard asks for confirmation: stub `y-or-n-p` and `yes-or-no-p` with
`cl-letf` in the tests.

**Model-based test.** `tests/tuned-git-model-tests.el`, built like
`tests/tuned-async-model-tests.el`. Read it first. Its sequence
generator, failure check and shrinking (`tuned-async-model--random-sequence`,
`--fails-p`, `--shrink`) are not specific to the async model: generalize them
to take the operation generator and the step function as arguments, move them
into the async kit under public names (for example
`tuned-async-test-random-sequence`, `tuned-async-test-shrink`), and use them
from both model suites instead of copying them.

- Model: a table from file name to state: `untracked`, `clean`, `modified`,
  `staged`, `staged+modified`, `deleted`. Files are drawn from a fixed pool
  that includes the G4 names.
- Operations, applied through the real commands in a real status buffer:
  edit file, create file, delete file, `tuned-git-status-stage`,
  `-unstage`, `-discard`, `-stage-all`, `-unstage-all`, commit (through the
  same path `Gcommit` uses), cancel.
- Step: apply to the real buffer and to the model, wait for the queue to
  drain and the buffer to refresh (`tuned-git-test-wait-for-status`), then compare the model, `tuned-git-test-porcelain` and the
  buffer's entries (G6).
- Volumes: 10 sequences of 12 operations untagged; 100 of 30 with `:stress`;
  1,000 with `:deep`. Print the seed on failure; shrink; print the shortest
  sequence as a Lisp form.

**Acceptance.** G1 to G6 each have at least one named test; all fault rows
pass; the model passes at every volume; `tuned coverage` shows
`tuned-git-core`, `tuned-git-commands` and `tuned-git-status` at 80% or
more, or the report explains each remaining gap in a comment in the suite.

### WP4 Packages and upgrade (R1)

**4a. Move package downloads onto the async layer.** Rewrite the process
handling in `tuned-fetch--run` (`lisp/tuned-package-fetch.el`) with
`tuned-async-start`, keeping its interface and results:

- one task per command, at most `tuned-fetch-max-jobs` at a time, as now;
- each task gets `tuned-async-timeout` (new `defcustom
  tuned-fetch-timeout`, default 120 s);
- the result of a task is `(EXIT-CODE . OUTPUT)` as today; a command that
  cannot start stays `(127 . MESSAGE)`;
- the wait loop keeps its shape (the install path is synchronous by design)
  but has an overall deadline of `(* tuned-fetch-timeout (ceiling count
  tuned-fetch-max-jobs))` plus a margin, after which the remaining tasks are
  aborted and reported as failed;
- remove `tuned-package-fetch.el` from the `tuned-static-no-raw-processes`
  allowlist.

The existing suite `tests/tuned-package-fetch-tests.el` must pass unchanged.
Add tests: a hung command ends at the timeout; a lost sentinel is reaped (run
a task with its sentinel replaced by `ignore`, as the async interleaving tests
do, and check the wait loop still ends); the bound on parallel jobs holds
with 20 commands.

**4b. Unsigned installs become opt-in.** In `tuned-install-missing-packages`
(`lisp/tuned-bootstrap.el`), the last retry without signature checks runs
only when the environment variable `TUNED_ALLOW_UNSIGNED` is `1`. Otherwise
it signals the existing "Still missing" error with one more sentence: how to
fix GPG, and that `TUNED_ALLOW_UNSIGNED=1` allows the unsigned retry for one
run. `tuned-doctor` shows a line when the variable is set. Update
`doc/startup.md` and `doc/recovery.md` where they describe the fallback.
Tests in `tests/tuned-bootstrap-tests.el`: with the fake archives and a
broken GPG home, no unsigned retry happens by default, and it does happen
with the variable set.

**4c. Fault rows** for the install path (tag `:fault`, using the fake
archives and GPG home already in `tests/tuned-package-fetch-tests.el` and
`tests/tuned-bootstrap-tests.el`): a corrupt tarball, a signature mismatch,
a truncated download, an archive that disappears between refresh and fetch,
a read-only `package-user-dir`. Each must leave the other packages
installed, name the failed package, and leave no temporary folder.

**4d. Upgrade and rollback.** In `tests/tuned-upgrade-tests.el`: after a
failed upgrade at each step (snapshot written, pull failed; packages half
installed), `tuned rollback` restores `elpa-*` exactly. Check it by hashing
every file name, size and content of the tree before and after
(`secure-hash` over a sorted listing). Also check that `packages.lock` matches
`tuned-packages-drift` after the rollback.

**Acceptance.** No raw process in `tuned-package-fetch.el`; unsigned
installs refused by default; every fault row passes; rollback is exact.

### WP5 Startup and recovery (R2)

**Invariants**, added to `doc/recovery.md`:

- **S1 Startup always completes.** With any one module, or the user's
  `local.el`, `packages.el` or `config.el`, signalling at load, init
  finishes, every other module loads, and the failure is reported once.
- **S2 Offline start.** With every package installed and no network,
  startup makes no network request.
- **S3 Budgets.** Batch init time, the number of features loaded at startup
  and the number of files loaded stay within committed budgets.
- **S4 Keys exist.** Every key in the leader tables and major-mode leaders is
  bound to a function defined after startup.

**5a. The fault matrix (S1).** In `tests/tuned-init-tests.el`, generate one
test per module from `init.el` itself: read its forms, collect every symbol
quoted in a `(tuned-load-module 'SYMBOL)` call (including the one inside
`with-eval-after-load`), and define a test per symbol with `ert-set-test` or
a macro that expands over the list at load time. Each test writes a shadow
`SYMBOL.el` that signals at load into the fixtures folder and runs the
existing harness (`tuned-init-tests--run-init`); it asserts that init
finished, that `:failures` names that module exactly once, and that a
sentinel module loaded after it in `init.el` is present. A new module in
`init.el` then gets a test without any change here. Tag the matrix `:fault`:
each case starts an Emacs, about 1 to 2 s.

**5b. Offline start (S2).** In the same harness, run init with
`url-retrieve`, `url-retrieve-synchronously` and `make-network-process`
advised to record a call, and assert that none happened.

**5c. Startup budgets (S3).** Add `tuned bench startup` to `bin/tuned` and
`tests/tuned-startup-bench.el`, built like `tests/tuned-async-bench.el`:
five batch starts of the test profile (`emacs_batch`), recording the median
of `(float-time (time-subtract after-init-time before-init-time))`, the
length of `features` and of `load-history`. Write
`reports/startup-bench.json`; exit non-zero when a median is more than 20%
above the committed values in the budget constant at the top of the bench
file. Record the first values on this machine and commit them.

**5d. Keys (S4).** Create `tests/tuned-key-bindings-tests.el`: one
table-driven test that walks every leader table and major-mode leader table
defined in `tuned-key-bindings.el` and asserts that each command is
`fboundp` or an autoload after the profile has loaded (run in the smoke suite
if the tables need the full profile; put it there and say so in the test).
Add tests for the binding helpers the module defines.

**5e. Early settings.** Create `tests/tuned-early-tests.el` for
`lisp/tuned-early.el`: the slow-start report writes its log only when init
took longer than `tuned-slow-start-seconds`, includes the longest stretches
and our files loaded from source, and removes its hook afterwards. Use a
temporary `user-emacs-directory` and bind `before-init-hook` times by hand;
do not start a child Emacs.

**Acceptance.** The matrix covers every `tuned-load-module` in `init.el` and
passes; offline start makes no request; `tuned bench startup` passes against
its committed budgets; S4 has its test; the R2 modules reach 70% or the
report explains each gap.

### WP6 Responsive modules: the conformance kit (R3)

Create `tests/tuned-conformance-kit.el` with one macro:

```elisp
(defmacro tuned-conformance-define (module &rest spec)
  "Define the conformance tests for MODULE.
SPEC is a plist:
  :start   (lambda () ...) starts the module's background work and returns
           the buffer that owns it
  :done-p  (lambda (buffer) ...) non-nil when the work has finished
  :large   (lambda () ...) like :start, with a large input
  :stall   the stall budget in ms for :large, default 50")
```

It defines, for MODULE:

1. `tuned-conformance-MODULE-kill-buffer-mid-run` (tag `:fault`): start,
   kill the owning buffer before `:done-p`, settle; no leak, no error in
   `*Messages*`.
2. `tuned-conformance-MODULE-child-fails-to-start` (tag `:fault`): run
   `:start` with `exec-path` and `process-environment` set so that the
   module's program cannot be found; the module reports a message and leaves
   no task.
3. `tuned-conformance-MODULE-large-input-within-stall-budget` (tag
   `:stress`): run `:large` inside `tuned-async-test-with-stall-meter`; the
   worst stall stays within `:stall`.

Apply it, with a few lines each, in the suites of `tuned-dired`
(directory listing and preview), `tuned-org-babel-async` (a block printing
many lines), `tuned-lookup` (a man page), `tuned-consult-spell` (a large
buffer), `tuned-tagbar` (a large Org file), `tuned-git-status` (a repository
with 5,000 changed files) and `tuned-git-show` (a commit touching 5,000
files). Where a case does not apply to a module (for example a module with
no external program), leave it out and say why in a comment next to the
call.

**Org Babel live tail.** Change `tuned-org-babel--tail` so it reads only
the last COUNT lines, scanning back from the end of the output buffer with
`forward-line`, without copying the buffer; keep
`tuned-org-babel--output-lines` for the final result, which needs all of
it. Add a scaling test (tag `:stress`): the time of one tail redraw with
4 MB of output is at most 1.5 times the time with 1 MB (median of five runs
each). Update `doc/lisp-modules.md` if it describes the redraw.

Raise `tuned-tagbar`, `tuned-spinner` and `tuned-completion` towards 60%,
starting from the uncovered forms in the coverage report.

**Acceptance.** Every listed module calls `tuned-conformance-define` and
passes; the Org scaling test passes; R3 modules reach 60% or the report
explains each gap.

### WP7 Security fixes

- **Trace files 0600.** In `tuned-perf--write-file`, create the temporary
  file with mode 0600 (wrap the write in `(with-file-modes #o600 ...)`), so the renamed trace is never readable by others. Test:
  the mode of a written trace is `#o600`. Note in `doc/tuned-perf-trace.md`
  that traces hold command, buffer and file names.
- **Size limit for state files.** Add `defcustom tuned-eln-opt-state-max-bytes`
  (default 8 MB). `tuned-eln-opt--read-setq` returns nil and logs one message
  for a file larger than that. Test with a sparse or generated file just over
  the limit.
- **Pid lock race.** Test `tuned-eln-opt--lock` from two child Emacs started
  together: at most one holds the lock, or, if both do, the only effect is a
  duplicate compilation (as `doc/tuned-eln-opt.md` documents). If the test
  shows any other outcome, that is a defect: add it with
  `:expected-result :failed` and stop to report it.

Mark residual risks 4 and 5 as closed in `doc/quality-audit.md`, and 1 once
WP4b has landed, and 6 once the Org tail fix in WP6 has landed.

**Acceptance.** Each fix has its test; `doc/quality-audit.md` is updated.

### WP8 Tests for `bin/tuned`

Create `tests/cli/run.sh`, a plain Bash harness (no bats, `set -euo
pipefail`, 4-space indentation as `AGENTS.md` asks), and one file per group
of cases, `tests/cli/test-*.sh`.

- Each case runs `bin/tuned` with a fresh temporary `HOME`, `PROFILES`,
  `PROFILE_DIR` and `DOTFILES`, `TUNED_SKIP_DOTFILES=1`, and `EMACS` and a
  `git` first on `PATH` pointing at fake scripts in `tests/cli/fake/` that
  record their arguments to a log and exit with a code chosen by the case.
- Helpers: `assert_exit CODE`, `assert_file PATH`, `assert_no_file PATH`,
  `assert_log_contains TEXT`, `assert_output_contains TEXT`.
- Cases, at least one success and one failure per command:
  - `test` with no profile: dies with the message naming the profile;
  - `default` when `~/.emacs.d` is a folder, a link to the profile, or a
    foreign link; `restore-spacemacs` without a backup;
  - `upgrade` when `git pull` fails: nothing changed, non-zero exit;
  - `rollback` with and without a snapshot;
  - `install` on a read-only checkout;
  - an interrupted Crafted clone (fake `git clone` exiting 128): the next
    `install` retries cleanly;
  - the test-state check: a fake Emacs that writes to the profile's
    `history` makes `tuned test` fail;
  - `TUNED_FORCE_WINDOWS=1` branches of `winpath` and of the commands that
    test for Windows.
- `tuned test cli` runs the harness (add the name to `cmd_test`); the quick
  tier runs it after the Lisp suites. Run `shellcheck` on `bin/tuned` and the
  harness when `shellcheck` is installed; skip with a note when it is not.

**Acceptance.** Every user command of `bin/tuned` has at least one success
case and one failure case; the harness runs in under 30 s.

### WP9 The user configuration contract (R2)

Users may change their own configuration freely: their user folder
(`config.el`, `packages.el`, `local.el`) is theirs, and no test checks what
is in it. In return, the distribution promises that a configuration written
against its documented options keeps working after an upgrade. Today
nothing checks that promise: a renamed option, a module that resets a
variable after `config.el` has set it, or a mode that turns itself back on
would only be noticed by a user after upgrading.

This package makes the promise a test. A **sample user configuration**
uses every documented option, the test suite loads it on every run, and a
change to the distribution that breaks it fails the suite.

**9a. Tests never read the real user folder.** The contract only means
something when the tests use the sample instead of whatever user folder
exists on the machine. Module suites run with `-Q` and the init tests use
their own fixture folders, but the smoke suite loads the profile normally,
so it loads the real user folder's `config.el` and then the author's on top.
Set `TUNED_AUTHOR_CONFIG=1` in `run_smoke_suite` in `bin/tuned`, so the
smoke suite uses only `configs/`, and add the smoke test
`tuned-smoke-ignores-the-user-folder`, which asserts
`(eq (car (tuned-user-folder)) 'author)`.

**9b. The sample user folder.** Create `tests/fixtures/user-config/` with
the three files a user folder can hold, written the way a user would: only
the documented interfaces, `lexical-binding`, the `no-byte-compile` cookie
on `config.el` as the template has it, and above each item a comment naming
the document that describes it.

- `local.el`: defines a variable and adds a folder to `load-path`, as a
  machine-specific file would.
- `packages.el`: sets `tuned-user-packages` to a package that is always
  present without a download (`transient`, which ships with Emacs 30 and 31
  and which `magit` needs), and
  `tuned-user-vc-packages` to a spec for an installed package in the format
  `tuned-vc-packages` documents.
- `config.el`, in sections:
  - **Options.** Every public `defcustom` in `lisp/` (73 at the time of
    writing; a public name has no `--`), set with `setopt` to a valid value
    different from its default. `setopt` checks the value against the
    option's `:type` and runs its `:set` function, as Customize does, so a
    wrong `:type` shows up here as a warning. Pick values that start no
    background work: an option that would start a timer or a child Emacs is
    set to its "off" value, or listed in the exclusion list (9c) with that
    reason.
  - **Modes.** Every public minor mode turned off as the documents say,
    for example `(tuned-windows-mode -1)` (`doc/tuned-windows.md`).
  - **Keys.** A new key in `tuned-leader-map` through `tuned-sk-bind`
    (`doc/lisp-modules.md` says the user's `config.el` extends that map), and
    an override of one key the distribution binds, with `keymap-set` on the
    same map.
  - **Hooks.** A function added to the mode hook of `tuned-git-status-mode`
    and of `dired-mode`, both modes the distribution also configures.
  - **Documented examples.** Every Lisp example in `README.md` and `doc/`
    that shows what to put in a user folder, copied as it is written there,
    for example the `tuned-windows-respected-roles` example in
    `doc/tuned-windows.md`. Where an example sets an option the Options
    section already sets, keep the example and drop the duplicate.
  - **Old names.** Empty at first. See the rules below.

**9c. The suite.** Create `tests/tuned-user-config-tests.el`. It needs the
child-Emacs init harness from `tests/tuned-init-tests.el`
(`tuned-init-tests--run-init`), which is private to that suite: move the
harness into `tests/tuned-init-test-kit.el` under public names (for example
`tuned-init-test-run`), use it from both suites, and change no assertion in
`tuned-init-tests.el` while doing so.

The harness gains two things:

- it removes `TUNED_AUTHOR_CONFIG` and `TUNED_EXAMPLE` from the child's
  environment, so author mode cannot hide the sample;
- it takes a list of checks to evaluate in the child after init and returns
  their results in the result plist. Comparisons are made in the child, and
  only readable results (symbols, strings, numbers, lists of them) come back.

The sample folder is copied to a temporary folder for each run, so nothing
in `tests/fixtures/` is ever written. One child Emacs start runs all the
checks below that need a started profile, so the suite stays in the quick
tier (one start takes about 1 to 2 s).

| Test | Checks |
| --- | --- |
| `tuned-user-config-loads-cleanly` | Init finishes; `tuned-load-failures` is empty; no warning was displayed (record `display-warning` calls in the child, which catches a `setopt` value that does not match its `:type`); `local.el` loaded before `packages.el`, and `config.el` last. |
| `tuned-user-config-options-keep-their-values` | For every `setopt` in the sample's `config.el`, the option still has the sample's value after init, and still has it after `(require 'org)`, `(require 'magit)` and `(require 'dired)`, which run the distribution's `with-eval-after-load` forms. The test reads the `setopt` forms from the file itself, sends each `(SYMBOL . VALUE-FORM)` to the child, and the child compares `(symbol-value SYMBOL)` with the value of VALUE-FORM. |
| `tuned-user-config-modes-stay-off` | Every mode the sample turns off is still off after init and after the same `require`s. |
| `tuned-user-config-keys-win` | The new leader key and the overridden key are bound to the sample's commands after init (`keymap-lookup` on `tuned-leader-map`). |
| `tuned-user-config-hooks-run` | Opening a Git status buffer on a temporary repository from the Git kit, and a Dired buffer on a temporary folder, runs the sample's hook functions once each. |
| `tuned-user-config-packages-are-selected` | `transient` is in `package-selected-packages`; no network request was made (reuse the offline check from WP5b). |
| `tuned-user-config-names-still-exist` | Every `tuned-` symbol the sample uses is `boundp` or `fboundp` after init. A `setq` or `setopt` of a name that no longer exists does not signal, so without this test a removed option would go unnoticed. |
| `tuned-user-config-covers-every-option` | Static, no child Emacs: every `(defcustom tuned-NAME` in `lisp/` (public names only) is set in the sample's `config.el` or listed, with a reason, in the constant `tuned-user-config-tests--not-in-sample` at the top of the suite. A new option without either fails the suite. |
| `tuned-user-config-covers-every-mode` | Static: the same rule for every public `define-minor-mode` and `define-globalized-minor-mode` in `lisp/`. |
| `tuned-user-config-covers-the-documents` | Static: every `(setq tuned-...)`, `(setopt tuned-...)` and `(tuned-...-mode -1)` form in a Lisp code block in `README.md` or `doc/` names a symbol the sample uses, or the document is listed in an exclusion constant with a reason (design notes such as this one, `tuned-async-testing.md` and `distro-design.md` describe code, not user settings). |

**Rules for changing the sample.** Add them to `README.md`, in the section
about the user folder, and to `CHANGELOG.md`.

1. The sample is the compatibility promise. Editing or removing a line of it
   is a change that can break users' configurations, and the commit that does
   it adds a `CHANGELOG.md` entry under **Changed** or **Removed** that says
   what a user has to change.
2. Renaming an option or a mode keeps the old name working for at least one
   minor version, with `define-obsolete-variable-alias` or
   `define-obsolete-function-alias`. The sample then moves the item to its new
   name and also keeps the old name in its **Old names** section, so the alias
   is tested too. The old name leaves the sample when the alias is removed,
   with its own **Removed** entry.
3. A new public option or mode is added to the sample, or to the exclusion
   list with a reason, in the commit that adds it. The coverage tests above
   enforce this.

**Acceptance.** 9a and the smoke test have landed. The sample exists and
covers every public option and mode, or lists each one it skips with a
reason. All ten tests pass. The harness is shared and `tuned-init-tests.el`
passes unchanged. The README section about the user folder states the rules.

## Order of work

```
WP1 infrastructure ─┬─ WP2 coverage ─────────────────────┐
                    ├─ WP3 Git ──────────────────────────┤
                    ├─ WP4 packages ── WP7 security ─────┼─ final check
                    ├─ WP5 startup ──────────────────────┤
                    ├─ WP6 conformance (needs 1d) ───────┤
                    ├─ WP8 CLI ──────────────────────────┤
                    └─ WP9 user configuration contract ──┘
```

WP1 comes first and alone. After it, the packages are independent in
behaviour, but several touch the same files:

| File | Touched by |
| --- | --- |
| `bin/tuned` | WP1 (smoke `-L`, `--repeat`), WP2 (`coverage`), WP5 (`bench startup`), WP8 (`test cli`), WP9 (smoke `TUNED_AUTHOR_CONFIG=1`) |
| `tests/tuned-init-tests.el` | WP5 (fault matrix), WP9 (harness moved to `tests/tuned-init-test-kit.el`) |
| `tests/tuned-static-tests.el` | WP1, WP4 (allowlist) |
| `tests/tuned-async-test-kit.el` | WP1 (stall meter), WP3 (shared model code) |
| `doc/quality-audit.md` | WP7 |
| `CHANGELOG.md`, `README.md` | every package; WP9 also adds the rules for changing the sample to the README |

So work packages run one at a time in one checkout, in the order WP1, WP2,
WP3, WP4, WP7, WP5, WP6, WP8, WP9. If several agents work in parallel, each needs
its own branch, and the `bin/tuned` changes must be merged one at a time.

## Final check

When every package has landed:

```bash
bash tuned-emacs/bin/tuned compile-lisp
```

```bash
bash tuned-emacs/bin/tuned test --all
```

```bash
bash tuned-emacs/bin/tuned test --repeat 10
```

```bash
bash tuned-emacs/bin/tuned test cli
```

```bash
bash tuned-emacs/bin/tuned coverage --check
```

```bash
bash tuned-emacs/bin/tuned bench async
```

```bash
bash tuned-emacs/bin/tuned bench startup
```

All must pass. Then update the README metrics (test count, coverage) and
the "Where we start" numbers in this document, and set its status to
implemented.

## Definition of done

1. Every invariant G1 to G6 and S1 to S4 has at least one named test.
2. The Git model, the startup fault matrix, the conformance kit and the CLI
   harness exist and pass.
3. No file in `lisp/` outside `tuned-async.el` starts a process, uses a
   shell or evaluates read data, except the allowlisted lines.
4. No test sleeps; no helper is defined twice; the leak fixture also checks
   temporary folders.
5. Residual risks 1, 4, 5 and 6 in `doc/quality-audit.md` are closed with
   tests.
6. `tuned coverage` reports every module; R1 modules are at 80%, R2 at 70%,
   R3 at 60%, or each gap is explained in its suite.
7. The ten-round repeat run passes.
8. The sample user configuration covers every public option and mode (or
   lists each one it skips with a reason) and loads cleanly on every run, and
   no test reads the real user folder.

## What to report back

At the end of each work package, report:

- the commits (hash and subject);
- the tests added, by file, and the new total from `grep -c '^(ert-deftest'`;
- the quick tier time before and after;
- every defect found: the failing test, the cause, and the fix commit, or why
  it was left open;
- every place where this design was wrong or had to be changed, and what was
  done instead;
- for WP2 and later, the coverage of each module the package touched, before
  and after.

## Decisions taken for this design

- Coverage targets (80, 70, 60%) are goals for this round, not gates. An
  unmet target is acceptable when the suite explains the gap.
- `shellcheck` is used only when installed; it is never required.
- Windows is not run here, but Windows branches must keep working and WP8
  tests them through `TUNED_FORCE_WINDOWS=1`.
