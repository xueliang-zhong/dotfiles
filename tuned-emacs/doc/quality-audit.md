# Quality audit: stability, robustness, security and performance

This note records a review of the distribution against the standards one
would expect from an industrial product, the defects that were found and
fixed, the tests that now guard them, and the risks that remain.  It is a
snapshot, not a certificate: the suite runs on Emacs 31.1 in batch mode on
macOS, without a graphical frame, Windows or a remote network.

## Verdict

The distribution is substantially stronger than a typical personal Emacs
configuration.  Its central architectural choices are sound:

- startup is fault-isolated, so one broken module or user file does not
  abort the profile;
- all long-running work goes through one process layer with ownership,
  cancellation, timeouts and one queue per resource;
- the window policy, task registry and spinner are shared rather than
  reimplemented by every feature;
- package downloads, signature checks and installs are separated, and the
  fetch path is parallel and bounded;
- the background native compiler only compiles files under trusted roots,
  refuses symlinks and honours opt-out cookies.

It is **not** an industrial-grade product in the formal sense: there is no
multi-platform CI, no fuzzing, no external security review, and several
trust boundaries are deliberately left to the user (package archives, GPG,
the profile folder and the Git repository).  The sections below state those
limits plainly.

## Scorecard

| Dimension | Assessment | Evidence |
| --- | --- | --- |
| Stability | Good | 620 ERT tests; startup, Git, Dired, Org and package paths have failure tests; every suite passes in `emacs --batch` |
| Robustness | Good after this audit | Malformed state, directories in place of files, broken queue jobs, failed child starts and CRLF lock files are now handled and tested |
| Security | Reasonable, with explicit trust boundaries | Argv commands, no `sh -c` in the distribution layer, GPG verification, trusted-root checks, symlink refusal; package installation still executes upstream code |
| Performance | Good, measured | UI work is asynchronous; parallel fetch is bounded; compile/trace overhead is off by default; no blocking reads in the tested views |
| Testability | Good | One suite per module, fake archives and GPG home, temporary repositories, no network in the suite |

## Defects found and fixed

| Area | Defect | Fix | Test |
| --- | --- | --- | --- |
| `tuned-core` | A CRLF `packages.lock` put `\r` in every version, so every package looked drifted on Windows | Accept an optional CR before the line end | `tuned-read-packages-lock-accepts-crlf` |
| `tuned-core` | A folder named `packages.lock` was chosen as the lock file and then signalled while read | Only regular files are lock candidates | `tuned-read-packages-lock-ignores-a-directory`, `tuned-packages-lock-file-ignores-a-directory` |
| `tuned-doctor` | One check that signalled aborted the whole report | Each check is guarded and becomes a `FAIL` row | `tuned-doctor-run-keeps-going-after-a-broken-check`, `tuned-doctor-guard-...` |
| `tuned-doctor` | A directory named `custom.el` or `startup-slow.log` made a check signal | Read only regular files | `tuned-doctor-directory-in-place-of-a-state-file-does-not-crash` |
| `tuned-async` | A queue job or drain handler that signalled left the queue permanently busy | Report the error, release the queue and continue | `tuned-async-queue-survives-a-job-that-signals`, `...-broken-drain-handler` |
| `tuned-async` | Empty attempt lists or a command that could not start could stop a retry chain | Treat both as a failed attempt and advance | `tuned-async-attempts-with-no-commands-finishes-the-job`, `...-start-error` |
| `tuned-package-fetch` | With nothing to fetch, curl and gpg were still required | Return before tool checks when the plan is empty | `tuned-fetch-packages-with-nothing-wanted-needs-no-tools` |
| `tuned-package-fetch` | A missing tool failed after a temporary folder was made, leaking it | Check tools before making the folder; clean up conditionally | `tuned-fetch-packages-without-curl-fails-before-a-temp-dir` |
| `tuned-package-fetch` | A command that could not start left the wait loop spinning forever | Record exit 127 and continue | `tuned-fetch-run-turns-a-command-that-cannot-start-into-a-result` |
| `tuned-package-fetch` | A progress callback that signalled could break a sentinel | Callbacks are guarded | `tuned-fetch-run-survives-a-broken-progress-callback` |
| `tuned-git-status` | Discarding an untracked symlink to a directory signalled instead of deleting the link | Delete a symlink with `delete-file`; recurse only into real folders | `tuned-git-status-delete-untracked-removes-a-link-not-its-target` |
| `tuned-org-babel-async` | A child that could not start left a phantom run and a spinning loader | Finish the run with a note before resignalling | `tuned-org-babel-async-start-failure-leaves-no-phantom-run`, `...-registration-failure-stops-the-process` |
| `tuned-lookup` | A topic beginning with `-` could be read by `man` as an option | Pass `--` before the topic | `tuned-lookup-man-keeps-a-leading-hyphen-a-topic` |
| `tuned-eln-opt` | Circular or dotted values in savehist/recentf could break the report | Accept only proper lists | `tuned-eln-opt-read-setq-rejects-circular-and-dotted-values` |
| `tuned-eln-opt` | A corrupt `failed.eld` was passed straight to `assoc` | Normalise the failed list | `tuned-eln-opt-corrupt-failed-state-is-ignored` |
| `tuned-package-install` | Emacs 30 has no `package--archive-contents` function, so the interactive command failed and byte-compilation warned | Use a helper that falls back to the `package-archive-contents` variable | `tuned-package-install-archive-contents-works-on-both-emacs-versions` |
| `tuned-eln-opt` | On a build without native compilation, the idle task still started a child, which exited 255 with `comp-el-to-eln-filename` undefined | Arm, idle, spawn, run and verdict now check availability and the helper before doing anything | `tuned-eln-opt-no-native-compilation-means-no-child`, `...-run-without-native-compilation-returns-zero`, `...-build-without-the-eln-helper-skips` |
| `bin/tuned test` | The first failing suite stopped all later suites | Run every suite, remember the failure, exit non-zero at the end | Test runner change |
| `bin/tuned test` | The smoke suite loaded a stale `.elc` beside the source | Set `load-prefer-newer` for the smoke suite too | Test runner change |

## Cross-version validation

The suite was copied to a Raspberry Pi (Linux/aarch64, Emacs 30.1) with the
Crafted profile's `elpa-30.1` package set and run there without the tuned
profile.  All 26 module suites passed: 488 tests executed, with the two
`tuned-init-tests` cases skipped because that machine has no tuned profile.
This run found two real portability issues:

- `tuned-package-install` called the Emacs 31 function
  `package--archive-contents` unconditionally.  Emacs 30 has only the
  variable `package-archive-contents`; the interactive command now uses a
  compatibility helper.  This also removed the byte-compiler warning that
  failed `tuned-compile-tests` on Emacs 30.
- Two window tests and one pyim trace test depended on Emacs 31 ordering
  or cleanup behaviour.  They now tolerate the Emacs 30 event order and do
  not kill buffers still referenced by a saved window configuration.

A runtime screenshot from a machine without native compilation also caught
a failure the batch suite had missed: the idle task started a child anyway
and the child died with `comp-el-to-eln-filename` undefined.  The module now
checks `native-comp-available-p` in `arm`, `idle`, `spawn` and `run`, and
checks the `comp` helper before using it in `verdict`, `existing-eln` and
`remove-stale`.

## Tests added

The suite grew from 487 to 620 ERT tests.  New coverage is concentrated on
the paths that only appear when something goes wrong:

- **Bootstrap** (`tests/tuned-bootstrap-tests.el`, new): package presence
  without package.el, per-package install failures, the complete-profile
  fast path, keyring rebuild and retry, the unsigned last resort, the
  still-missing error, VC package failure isolation and step order.
- **Package install** (`tests/tuned-package-install-tests.el`, new): child
  command construction, monitor appends, success/failure endings and the
  already-installed error.
- **Native compile** (`tests/tuned-native-compile-tests.el`, new): source
  resolution, request de-duplication, waiter counts, protocol filtering,
  monitor outcomes, no-libgccjit refusal and profile injection.
- **Async**: broken queue jobs, broken drain handlers, empty retries,
  start failures, queue inspection and one timeout timer.
- **Doctor**: every check family, guarded checks, directories in place of
  state files, start-up log, trampolines and batch exit codes.
- **Eln opt**: circular history, corrupt failed state, scoped rows, report
  text, child arguments, force-compile errors and status words.
- **Package fetch**: no-op plan, missing tools, start failure, callback
  failure, verified install, 404 signature policy, bad signature and
  install errors.
- **Git status/core**: rename/copy/conflict/unusual paths, branch and
  subject shapes, synchronous config lookup, symlinked repository keys and
  safe untracked-symlink deletion.
- **Jobs**: stall detection, detail truncation, resource/state columns,
  log cleanup, queued cancellation, broken child thunks and view failures.
- **Org Babel, lookup, Dired, Consult spell and windows**: cleanup after a
  failed start, hyphen topics, bounded reads and clipping, checker error
  paths, and role recognition from buffer names alone.

## Coverage snapshot

Measured with Emacs's `testcover` over each module and its own suite.  The
numbers are branch-and-form marks, not line coverage, and testcover does not
instrument every macro; treat them as a relative guide.

| Module | Before | After |
| --- | ---: | ---: |
| `tuned-core` | 69.7% | 76.0% |
| `tuned-async` | 82.8% | 83.7% |
| `tuned-jobs` | 73.6% | 78.8% |
| `tuned-doctor` | 50.1% | 60.2% |
| `tuned-eln-opt` | 55.0% | 62.4% |
| `tuned-package-fetch` | 55.6% | 84.1% |
| `tuned-lookup` | 70.4% | 76.4% |
| `tuned-consult-spell` | 55.3% | 68.7% |
| `tuned-windows` | 70.5% | 73.6% |
| `tuned-git-status` | 79.1% | 79.5% |
| `tuned-dired` | 68.0% | 69.4% |
| `tuned-bootstrap` | untested | 57.4% |
| `tuned-package-install` | untested | 51.4% |
| `tuned-native-compile` | untested | 56.8% |

## Residual risks

These are known and accepted, or deliberately left for a later change:

1. **Unsigned packages as a last resort.** `tuned-install-missing-packages`
   retries once with `package-check-signature` nil when a machine has no
   usable GPG.  This is documented in `doc/startup.md`, but an industrial
   product would make it opt-in (for example `TUNED_ALLOW_UNSIGNED=1`) and
   refuse by default.
2. **Packages execute code.** Any package installed by Emacs runs with the
   user's privileges.  GPG verification and HTTPS reduce the risk; they do
   not remove the trust decision.
3. **Advisory pid lock.** `tuned-eln-opt` uses a pid file to keep one child
   alive.  A race between two Emacsen starting at the same moment is
   possible; the consequence is duplicate compilation, not corruption.
4. **`read` of state files is eval-free but not size-bounded.**  The
   history, recentf and state files are read as data.  Circular and dotted
   values are rejected, but a very large file can still cost memory and
   time.
5. **Trace privacy.** Trace files can contain command, buffer and file
   names.  They follow the umask; a stricter mode (0600) would be better
   for shared machines.
6. **Large Org Babel output is copied in full for each live redraw.**  The
   final file is bounded, but the live tail still reads the whole output
   buffer every redraw.  Very large, long-running blocks can do quadratic
   work.
7. **No automated cross-platform CI.**  The suite has been run by hand on
   macOS/Emacs 31.1 and Linux-aarch64/Emacs 30.1.  Windows paths, Git Bash,
   a graphical frame and remote TRAMP folders are covered by code review
   and dedicated tests, not by the full suite.
8. **The shell CLI is tested through integration, not unit tests.**
   `bin/tuned` is a large Bash program; its failure paths (missing profile,
   interrupted clone, read-only checkout) are exercised by hand and by the
   ERT child tests, not by a shell test framework.
9. **Coverage is not exhaustive.**  The modules above still have 15-45% of
   instrumented forms untouched; the important failure paths are covered,
   but not every display and customisation branch.

## What to do next

The highest-value follow-ups, in order:

1. Make the unsigned package fallback opt-in and add a test for the default
   refusal.
2. Add a Windows CI job that runs the ERT suites under Git Bash.
3. Bound the live Org output read (last N lines only) and keep the current
   first-N-lines result behaviour.
4. Set trace files to mode 0600 and document what they contain.
5. Add a small shell test harness for `bin/tuned` (temporary `PROFILE_DIR`,
   fake `EMACS`, fake `git`).
6. Add a size cap to the history and recentf readers.
