# Testing tuned-async to a product standard

Status: implemented in phases A to E, plus the L7 leak fixture. The five
defects in [Defects found while writing this plan](#defects-found-while-writing-this-plan)
are fixed and their regression tests pass. Still open: running the deep
sets (`tuned test --deep`, and `TUNED_MODEL_SEQUENCES=10000` for the full
model volume), the `ulimit -n 64` fault row, the `tuned-package-fetch`
decision, the CI workflows, and two consecutive weeks of nightly evidence
(see [Definition of done](#definition-of-done)).

This document defines how the asynchronous layer (`lisp/tuned-async.el`,
`lisp/tuned-async-evaluate.el` and the queues built on them) should be tested
so that its stability, robustness and performance can be stated as measured
facts instead of hopes. The architecture itself is described in
[tuned-async.md](tuned-async.md); this document does not change it.

## Why the async layer needs more than example tests

Emacs gives a Lisp program processes, filters, sentinels and timers, and
nothing that orders them. A sentinel can run inside `accept-process-output`,
a timer can run inside a sentinel, `delete-process` runs the sentinel in the
caller's stack, and on Emacs 30.1 a sentinel can be lost when another one is
running. `tuned-async` was written from scratch to put hard guarantees on
top of that, so its correctness rests on our own reasoning, not on years of
upstream use.

Today's suites (`tuned-async-tests.el`, `tuned-async-compat-tests.el`,
`tuned-async-evaluate-tests.el`, 62 tests) give one example per contract:
one task, one owner, one queue, a few jobs. They pass. They cannot catch
bugs that need:

- **scale**: hundreds of tasks ending in the same event-loop turn, or
  hundreds of jobs in one queue;
- **interleaving**: the sentinel, the reaper, a timeout, an abort and an
  owner kill arriving in an unusual order;
- **re-entrancy**: one task's end flow running inside another's;
- **faults**: a full file-descriptor table, a child that dies before its
  stdin is written, a handler that kills its own owner;
- **budgets**: how long a public call may hold the main thread.

Short probes written for this plan found five defects in exactly those
areas (next section). The plan below exists to find the rest systematically
and to keep them from coming back.

## Defects found while writing this plan

Measured with `emacs -Q --batch` (Emacs 31.1, macOS, `max-lisp-eval-depth`
1600). The probe scripts were throwaway; each defect gets a regression test
in phase A below.

| # | Defect | Reproduction | Effect |
| --- | --- | --- | --- |
| D1 | **Queue recursion grows with the number of jobs.** When a job calls DONE in its own call stack (`:skip`, a dead owner, a thunk that returns no process, a job that signals), `tuned-async--queue-start` calls itself. | One running `sleep 0.2` job, then N jobs that call DONE at once. N = 300 drains; N = 1000 runs 393 jobs, then fails with `excessive-lisp-nesting` inside the sentinel. | The queue is wedged for good: the remaining jobs never run and ON-DRAIN is never called. Realistic paths are a repository queue where many jobs are skipped after a cancel, and the native-compile queue when many requests fail to start. |
| D2 | **The end flow re-enters itself.** `tuned-async--finish` and `tuned-async--reap-task` call `(accept-process-output proc 0 nil t)`. A non-integer JUST-THIS-ONE still runs timers, so other tasks' reapers run inside, and they do the same. | 20 to 500 `true` tasks: `tuned-async--finish` is observed nested 2 to 3 deep. 1000 tasks: 228 `excessive-lisp-nesting` errors and only 550 of 1000 `finally` handlers run. 1000 tasks aborted at once: Emacs exits with status 255. | Lost `finally` handlers mean wedged queues, stale slot entries and owner lists that are never cleared. A task can also be aborted by a timer while its own end flow is half done, so a task that exited normally reports `cancelled`. |
| D3 | **`tuned-async-start` can signal after the process exists.** `process-send-string` for `:stdin` signals when the child has already closed its input. | `(tuned-async-start '("true") :stdin (make-string 4194304 ?x))` signals "Output file descriptor of tuned-async is closed". | The caller gets an error instead of a process. That process has no handlers, no owner and no slot, but it still has a reaper, so it finishes unseen. In a queue the attempt counts as "could not start" although it did start. |
| D4 | **A large `:stdin` blocks the main thread.** `process-send-string` writes the whole string before `tuned-async-start` returns. | 8 MB of `:stdin` to `wc -c`: the call takes 3.0 s. | The UI freezes for as long as the write takes. Today's callers send small inputs (patches for `git apply`, one form for the child Emacs), so this is latent. |
| D5 | **A child Emacs can forge its own result.** The parent accepts the first `XL-ASYNC-RESULT <ID>` line it sees, and the marker is a fixed string. | `(tuned-async-evaluate (quote (progn (princ "\nXL-ASYNC-RESULT 0 (:ok spoofed)\n") (quote real))) ...)` yields `(:ok spoofed)`, not `(:ok real)`. | A form whose output happens to contain a marker line (for example, one that prints an earlier child's log) returns a wrong value with no error. In a worker, the forged line can carry another pending request's ID. |

What was checked and is correct: no hidden buffers, slot entries, queue
entries or timers are left after 200 tasks; UTF-8 text split across 64 KB
read chunks arrives intact; `tuned-async-abort` runs `finally` before it
returns, as documented; the child is the leader of its own process group, so
`tuned-async-interrupt` can signal its children, and `tuned-async-abort`
(`delete-process`) also left no grandchild behind in a `sh -c "sleep 300 &"`
test. The `tuned-async-start` call itself takes about 0.7 ms; a full
start-to-end round trip of `true` about 25 ms. Throughput was 50 MB of
output in 3.5 s (about 15 MB/s), which is the baseline for the benchmarks
below.

## The specification: invariants

Every test in this plan checks one or more of these. They are the contract
of `tuned-async.md` written as checkable statements. A *task* is a process
started by `tuned-async-start`; *terminal* means status `done`, `timeout` or
`cancelled`.

**Lifecycle**

- **I1 Exactly-once finally.** Every task reaches a terminal status, and its
  `finally` handlers each run exactly once.
- **I2 On-exit iff normal.** Each `on-exit` handler runs at most once. It runs
  exactly once when the terminal status is `done` or `timeout` and the owner
  (if any) is alive, and never otherwise.
- **I3 Order.** All `on-exit` handlers run before any `finally` handler.
  Within a list, handlers run in registration order. A late registration runs
  after the task's own handlers.
- **I4 Absorbing states.** A terminal status never changes.
- **I5 Silence after cancel.** After `tuned-async-abort` or
  `tuned-async-interrupt` returns, no `on-output` or `on-exit` handler of that
  task runs.

**Data**

- **I6 Complete output.** The output seen by `on-exit` equals what the child
  wrote, decoded. The concatenation of the `on-output` chunks equals the
  final output, and while the task runs `tuned-async-output` is always a
  prefix of it.
- **I7 Exit code.** `done` gives the child's code, `timeout` gives 124,
  `running` gives nil.

**Ownership, slots, queues**

- **I8 Owner affinity.** Handlers run with the owner current. Killing the
  owner makes every task it owns terminal and drops its waiting jobs before
  any of them can start.
- **I9 Slot uniqueness.** At most one non-terminal task per `(OWNER . SLOT)`.
  An old task's `finally` never removes a newer task's entry.
- **I10 Queue order and exclusion.** Per key, at most one job runs. Jobs start
  in push order, minus the ones that are dropped. DONE is idempotent.
- **I11 Queue progress.** Every pushed job eventually starts or is dropped.
  ON-DRAIN runs exactly once each time the queue becomes empty, including
  after `tuned-async-queue-clear` (see [Decided contracts](#decided-contracts)).

**Execution**

- **I12 Bounded stack.** No operation's Lisp stack depth grows with the
  number of tasks or jobs. Violated today by D1 and D2.
- **I13 No re-entrancy.** `tuned-async--finish` never runs inside another
  task's end flow or handler. Violated today by D2.
- **I14 Error containment.** An error in a handler, job, drain function,
  `:skip`, `:on-start` or `:on-process` never escapes into a sentinel, filter
  or timer, and never breaks I1 to I13.
- **I15 Start either returns a task or starts nothing.** If
  `tuned-async-start` signals, no process was created. Violated today by D3.

**Resources and time**

- **I16 Reclamation.** When every task is terminal: no hidden output
  buffers, no slot or queue entries, no `tuned-async` timers, empty owner
  lists, no live or zombie OS processes from the run (grandchildren
  included, for `tuned-async-interrupt`), and the same number of open file
  descriptors as before.
- **I17 Bounded blocking.** No public function holds the main thread longer
  than its budget (see [Performance](#l6-performance-budgets)). Violated today
  by D4.

## Test architecture

Seven levels. Each answers a different question, and each has its own
place in the CI tiers.

| Level | Question | Determinism | File |
| --- | --- | --- | --- |
| L1 Contract tests | Does each documented behaviour hold in the simple case? | Deterministic | existing suites, extended |
| L2 Interleaving tests | Does every order of the racing events give the specified outcome? | Exhaustive and deterministic | `tests/tuned-async-interleaving-tests.el` |
| L3 Model-based tests | Do random sequences of operations keep the invariants? | Seeded and replayable | `tests/tuned-async-model-tests.el` |
| L4 Stress tests | Do the invariants hold at scale? | Deterministic outcome, real timing | `tests/tuned-async-stress-tests.el` |
| L5 Fault injection | Does every failure keep the layer usable? | Deterministic | `tests/tuned-async-fault-tests.el` |
| L6 Performance budgets | Is the layer fast enough, and does it stay that way? | Statistical | `tests/tuned-async-bench.el`, `tuned bench async` |
| L7 Caller conformance | Do the modules that use the layer keep its invariants? | Deterministic | a fixture applied to every suite |

All of them use only ERT and Emacs itself, in keeping with the
minimal-dependencies rule: no external property-testing library.

### The test kit

A shared file, `tests/tuned-async-test-kit.el`, loaded by every async suite.
It needs no change to production code: every task is found through
`process-list` and the `tuned-async-status` property.

**A scripted child.** Most of today's tests use `sleep`, `printf` or
`sh -c`, and wait for real time to pass. The kit adds one portable child,
`tests/fixtures/async-child.sh`, that obeys one command per line on stdin.
Started with `:keep-input t`, the test decides exactly when the child writes,
exits or misbehaves:

```sh
#!/bin/sh
# One command per line on stdin; the test drives the child.
while IFS= read -r line; do
    case $line in
        "out "*)      printf '%s\n' "${line#out }" ;;
        "raw "*)      printf '%s' "${line#raw }" ;;
        "bytes "*)    head -c "${line#bytes }" /dev/zero | tr '\0' x ;;
        "err "*)      printf '%s\n' "${line#err }" >&2 ;;
        "sleep "*)    sleep "${line#sleep }" ;;
        closeout)     exec 1>&- ;;              # stdout closed, still alive
        spawn)        sleep 300 & echo "grandchild $!" ;;
        ignore-term)  trap '' TERM ;;
        "exit "*)     exit "${line#exit }" ;;
    esac
done
```

**An event log.** An advice on `tuned-async--call-handler` records each call
as `(TASK KIND STATUS CURRENT-BUFFER DEPTH)`, where DEPTH counts how many end
flows are active. The invariant checker reads the log: I1 to I5, I8 and I13
become simple queries over it.

**Quiescence.** `tuned-async-test-settle` waits until no task is live and
no `run-at-time 0` timer of the layer is due, with a hard deadline that
fails the test instead of hanging it.

**Leak snapshot.** `tuned-async-test-snapshot` records hidden buffers,
slot and queue tables, the layer's timers, live processes and, on macOS and
Linux, the open descriptors (`lsof -p` or `/proc/self/fd`). Comparing two
snapshots checks I16.

**Timer control.** `tuned-async-test-fire` runs a chosen pending timer now
(the reaper of one task, a timeout, a late handler) through
`timer-event-handler`, so a test can order timer events by hand.

**Depth canary.** `tuned-async-test-with-shallow-stack` binds
`max-lisp-eval-depth` to 400 and asserts that the end flow never nests.
Stack bugs then fail at a small N instead of hiding until a user has a big
queue.

### L1 Contract tests

Keep the 62 existing tests and close their gaps:

- one test per invariant for the **compatibility layer** too
  (`tuned-async-run`, `tuned-async-enqueue`), since most callers use it;
- `on-output` for a task whose owner is killed inside its own `on-output`
  handler;
- a handler that aborts its own task, and one that aborts another task of the
  same queue;
- late `on-exit` after the owner was killed between the end and the next
  event-loop turn;
- `tuned-async-timeout` on a task that has already exited but not been reaped
  (must be a no-op);
- `tuned-async-interrupt` and `tuned-async-abort` on grandchildren: assert
  that neither leaves a grandchild behind (true for both today), so a change
  of platform or Emacs version cannot quietly break it.

### L2 Interleaving tests

The racing events of a single task are few, so all their orders can be
tested. The kit can create a task that *has exited but has not been
finished*: start the scripted child, replace its sentinel with `ignore`,
cancel its reaper timer, send `exit 0` and wait until `process-live-p` is
nil. The test then delivers events itself, in every permutation of:

- the sentinel (`tuned-async--exit-sentinel`)
- the reaper (`tuned-async--reap-task`)
- `tuned-async-abort`
- the timeout timer firing
- killing the owner
- a late `on-exit` and a late `finally` registration

Seven events give 5040 orders, each a fresh child. That takes too long in
the quick tier, so the quick tier runs the 120 orders of the first five
events and the full set runs nightly. The expected outcome of each order comes
from a small table: the first of {sentinel, reaper} decides `done`, unless an
abort or an owner kill came first, which decides `cancelled`; a timeout timer
on an exited process changes nothing. Then I1 to I5 and I13 are checked from
the event log.

The same technique covers a running task (no `exit` sent yet), where the
timeout timer does decide `timeout`.

### L3 Model-based tests

L2 covers the micro-order of one task. L3 covers the macro-order of many
tasks, owners, slots and queues, which no list of hand-written examples can
cover.

**The model** is a pure Lisp state machine of about 200 lines: tasks with
status, owner, slot and handler counts; the slot table; queues with waiting
jobs, the running job and the drain count; the set of live owners. It knows
nothing about processes.

**The operations**, chosen at random with a seeded generator
(`(random "seed")`):

| Operation | Arguments |
| --- | --- |
| start | owner or none, slot or none, timeout or none, handlers to register |
| child writes | task, text or bytes |
| child exits | task, exit code |
| abort, interrupt | task |
| kill owner | buffer |
| late register | task, on-exit or finally |
| push job | key, owner, job kind: process, sync DONE, signals, DONE twice, DONE later from a timer, `:skip` true |
| clear queue | key |
| enqueue with attempts | key, list of exit codes |

**One step** applies the operation to the real layer and to the model, waits
for quiescence, and compares the real observable state (statuses, slot and
queue tables, the event log) with the model's. Because child exits are an
explicit operation and every step waits for quiescence, a sequence gives the
same result on every run: the remaining non-determinism, the order of racing
events, is L2's job.

**On failure**, the test prints the seed and the operation list, then shrinks
it by deleting operations while it still fails (a simple delta-debugging loop
of about 30 lines), and prints the shortest failing sequence as a Lisp form.
That form becomes a regression test as it is.

**Volume:** the quick tier runs 20 sequences of 12 operations.  The
`:deep` test runs 200 sequences of 30, and `TUNED_MODEL_SEQUENCES=10000`
asks for the full nightly volume.

### L4 Stress tests

Each runs under the depth canary and ends with a leak snapshot comparison.

| Scenario | Size | Checks |
| --- | --- | --- |
| Tasks ending in the same turn | 300, 1000 | I1, I12, I13, I16 (catches D2) |
| Jobs that finish synchronously behind a running job | 2000 | I11, I12 (catches D1) |
| Killing a buffer that owns many tasks and queued jobs | 500 tasks, 500 jobs | I8, I11, I16 |
| Aborting every task at once | 1000 | I1, I5, I12 |
| A task started from every `on-exit`, 1000 deep | chain of 1000 | I12 |
| One queue key shared by 50 buffers, buffers killed at random | 50 × 20 jobs | I8, I10, I11 |
| Long-running tasks for ten minutes (nightly) | 50 live tasks | timer count stays constant, no growth in memory |

A start-to-end round trip costs about 25 ms, so the largest scenarios run
in the CI tier and nightly, not in the quick tier.

### L5 Fault injection

Every row must keep the layer usable afterwards: a fresh task started after
the fault must complete normally.

| Fault | How it is injected | Expected behaviour |
| --- | --- | --- |
| Command not found | `'("tuned-no-such-command")` | `tuned-async-start` signals; no process exists (I15) |
| File-descriptor table full | run the suite in a child shell with `ulimit -n 64` | Start fails cleanly at the limit; tasks already running finish; nothing is lost |
| Child exits before its stdin is written | `'("true")` with a large `:stdin` | Returns a task that ends normally (catches D3) |
| Child closes stdout but keeps running | scripted `closeout` | No end before exit; the timeout still works |
| Child stopped | `SIGSTOP` to the child | Timeout ends it; the stall shows in `tuned-jobs` |
| Child ignores SIGTERM | scripted `ignore-term` | `tuned-async-interrupt` kills it after the grace period (exists today) |
| Output buffer killed by the user | `kill-buffer` on the hidden buffer | Output so far is kept or reported empty; the task still ends; no error escapes |
| Handler errors | one per position: on-output, on-exit, finally, job, drain, skip, on-start, on-process | I14: the error is reported once, all other handlers run, the queue advances |
| Handler kills its own owner | from `on-output` and from `on-exit` | I8 and I5 hold, no error |
| Handler calls `tuned-async-queue-clear` on its own queue | from `on-exit` of the running job | The queue is empty afterwards, nothing runs twice |
| Malformed child-Emacs result | evaluate a form that prints a fake `XL-ASYNC-RESULT` line, a marker split across two reads, a line over 8 MB, CRLF line ends | The parser rejects spoofed and oversized results, joins split lines, accepts CRLF |
| Child Emacs dies mid-line | `kill -9` while it prints a result | Callback gets `(:error ...)` exactly once |

### L6 Performance budgets

Numbers are only useful against a budget and a baseline. `tuned bench async`
runs each benchmark five times, takes the median, writes
`reports/async-bench.json`, and fails when a median is more than 25% worse than
the committed baseline. The first baseline is recorded on the author's
machine. CI compares against its own previous run, not against a laptop.

| Metric | How | Initial budget |
| --- | --- | --- |
| Start and end of `true` | p50 and p99 over 200 runs | to be recorded |
| `tuned-async-start` call time | wall time of the call itself, with and without 8 MB of stdin | under 5 ms regardless of stdin size (fails today: 3.0 s, D4) |
| Output throughput | 50 MB through the filter | at least 15 MB/s (measured today) |
| Main-thread stall while streaming | a 10 ms repeating timer records its worst lateness during the 50 MB run | under 50 ms |
| Idle cost of live tasks | CPU time of Emacs with 50 sleeping tasks for 60 s | to be recorded (each task has its own reaper waking 4 times a second) |
| Memory at the end of a task | bytes allocated for a 50 MB output | under 2.5 × the output (buffer plus string copy) |
| Child Emacs | `tuned-async-evaluate` round trip; 100 requests through one worker | to be recorded; today's note is 0.13 to 0.18 s per start |

### L7 Caller conformance

The layer's guarantees are only as good as its callers' use of them. Every
ERT suite in `tests/` runs inside a fixture that takes a leak snapshot before
each test and compares it after quiescence. A test that leaves a live task, a
queue entry or a timer behind fails, whichever module caused it. This covers
`tuned-git-core`, `tuned-git-status`, `tuned-dired`, `tuned-org-babel-async`,
`tuned-lookup`, `tuned-native-compile`, `tuned-package-install`,
`tuned-jobs` and `tuned-spinner` without new tests in each.

Two callers need direct attention:

- `lisp/tuned-package-fetch.el` calls `make-process` itself, outside the
  layer, so none of the guarantees apply to it. Either move it onto
  `tuned-async-start` or give it its own copy of the L4 and L5 rows.
- The queues with many jobs, `tuned-native-compile` and the per-repository
  Git queue, each get a stress test with 500 queued requests, half of them
  skipped or failing to start.

## Fix direction for the five defects

These are design notes for the fixes, so the regression tests know what to
expect. Each fix lands with its test from phase A.

- **D1: run the queue in a loop, not by recursion.** `tuned-async--queue-start`
  becomes a loop. A DONE called while the queue's own start is still on the
  stack only marks the job finished, and the loop picks the next job. A DONE
  called later, from a sentinel, starts the loop. Stack depth is then
  constant, whatever the number of jobs.
- **D2: no timers and no nesting inside the end flow.** Pass an integer
  JUST-THIS-ONE (`(accept-process-output proc 0 nil 1)`) in both
  `tuned-async--finish` and `tuned-async--reap-task`: the documented meaning is
  "don't run any timers either". Add a guard so that an end flow requested
  while another is running is queued and run by the outer one in a loop. Wrap
  the reaper's call in `condition-case` and reschedule on error, so one failure
  cannot lose a task. Consider one shared reaper timer for all live tasks
  instead of one per task: it removes the burst of simultaneous reapers and
  cuts idle wake-ups.
- **D3: never signal after `make-process`.** Catch the error from the stdin
  write inside `tuned-async-start`, close the input, and let the task end
  normally. The child's exit code tells the caller what happened.
- **D4: write stdin without blocking.** Send `:stdin` in chunks of at most
  64 KB from the event loop, then close the input after the last chunk. The
  call returns at once. `:keep-input` callers (the worker) keep using
  `tuned-async-send` for small requests.
- **D5: make results unforgeable.** Put a random nonce, made once per child,
  in the marker (`XL-ASYNC-RESULT <NONCE> <ID>`); the bootstrap receives it on
  the command line, which the form cannot see unless it looks. Accept only the
  last marker line for an ID, written after the form has returned. A test
  prints a marker with a wrong nonce and with the right ID, and expects the
  real value.
- **Contract change: ON-DRAIN after a clear.** Not a defect but a decided
  change (see [Decided contracts](#decided-contracts)). `tuned-async-queue-clear`
  calls the queue's ON-DRAIN once, after it has aborted the running job and
  removed the entry, inside the same `condition-case` as a normal drain. The
  aborted job's DONE, which runs in the same call stack, finds no entry and must
  not call ON-DRAIN a second time. `doc/tuned-async.md` is updated in the same
  commit.

  The clear also gains an optional POLITE argument: with it, the running job is
  stopped with `tuned-async-interrupt` (SIGTERM to the process group, SIGKILL
  after the grace period) instead of `tuned-async-abort`, and ON-DRAIN runs only
  once that process has gone. This is what `tuned-git-core-cancel` needs: today
  it empties the waiting list by writing into the private
  `tuned-async--queue-table`, so that the interrupted job's end drains the
  queue and refreshes the status after a stopped pull. With the new contract it
  calls `(tuned-async-queue-clear key t)` for "cancel all" and no longer touches
  the layer's private state. An L7 test then checks that no file outside
  `lisp/tuned-async.el` refers to a `tuned-async--` name.

## CI tiers

| Tier | When | Contents | Time budget |
| --- | --- | --- | --- |
| Quick | `tuned test`, before every commit | L1, L2 with 120 orders, L3 with 20 sequences, the leak fixture on every suite | under 150 s in total for the whole repository (measured 125 s on the author's Mac, Emacs 31.1) |
| CI | every push: Linux Emacs 30.1 and 31.1, macOS Emacs 31.1 | quick tier, plus L4 and L5 | under 10 min |
| Nightly or manual | scheduled workflow, or `tuned test --deep` | L2 with all 5040 orders, L3 with 10 000 fresh seeds, the 10-minute L4 run, L6 with baseline comparison, the whole suite 50 times in a row to find flaky tests, the `ulimit -n 64` run | under 60 min |

Windows (Git Bash, no process groups) joins the CI tier once the scripted
child has a Windows variant. Until then, `tuned-async-interrupt`'s Windows
path is covered by a direct test of its fallback.

ERT tags select the tiers: `:tags '(:stress)`, `:tags '(:deep)`. `bin/tuned
test` gains a selector argument for them.

## Definition of done

The async layer can be called product-grade when all of these hold:

1. Every invariant I1 to I17 has at least one L1 test and is checked by the L3
   model, and I12, I13 and I16 by L4.
2. D1 to D5 are fixed, and their regression tests pass under the depth
   canary.
3. 10 000 random L3 sequences and all 5040 L2 orders pass on every nightly
   run for two consecutive weeks.
4. The whole suite passes 50 times in a row on each CI platform: zero flaky
   tests.
5. Every L6 metric has a recorded baseline and a budget, and no budget is
   broken.
6. The leak fixture runs on every suite in the repository and passes.
7. Every async-capable caller, `tuned-package-fetch` included, either uses the
   layer or has the same L4 and L5 coverage.

## Phases

Each phase lands as a few commits, with every suite green.

| Phase | Work | Done when |
| --- | --- | --- |
| A | The test kit and the scripted child. Regression tests for D1 to D5. | **Done.** The tests are in `tests/tuned-async-regression-tests.el`. |
| B | Fix D1 to D5 and make the ON-DRAIN contract change, as described above. | **Done.** The regression tests and the ON-DRAIN tests pass; the existing suites still pass. |
| C | L2 interleaving tests and the L3 model. | **Done.** The quick tier runs 120 orders and 20 seeded sequences of 12 operations; `--deep` runs all 5040 orders and 200 sequences of 30, or 10 000 with `TUNED_MODEL_SEQUENCES=10000`. |
| D | L4 stress and L5 fault suites. | **Done for the rows in the suites.** The `ulimit -n 64` row is still manual. |
| E | L6 benchmarks, `tuned bench async`, the first baseline. | **Done.** `reports/async-bench.json` is committed and the budgets hold on this machine. |
| F | The leak fixture on every suite, `tuned-package-fetch` decision, the CI workflows. | **Partly done.** The fixture is loaded by `tuned test`; the package-fetch decision and CI workflows are open. |

## Decided contracts

Settled on 2026-11-30. Each one is pinned by L1 tests, and the L3 model
follows it.

- **ON-DRAIN runs after a clear.** `tuned-async-queue-clear` (and
  `tuned-async-clear-queue`, which uses it) calls ON-DRAIN exactly once. The Git
  status buffer refreshes from its drain function, so it must refresh after a
  cancel too. Tests:
  - a clear with a running job: the job is aborted, its on-exit does not run,
    and ON-DRAIN runs once;
  - a clear with waiting jobs only: none of them starts, and ON-DRAIN runs once;
  - the aborted job's DONE does not call ON-DRAIN a second time, and does not
    start a queue pushed again under the same key during the drain;
  - a clear caused by killing the buffer: ON-DRAIN runs while
    `tuned-async-buffer-dying-p` is true for that buffer, so a drain function
    that checks it starts no new work there (the Git status drain already
    checks it);
  - a drain function that signals during a clear: the error is reported once
    and the clear completes (I14);
  - a polite clear: ON-DRAIN runs after the interrupted process has gone, not
    before, also when the process ignores SIGTERM and is killed after the grace
    period;
  - `tuned-git-cancel-with-all-drops-waiting-jobs` keeps passing unchanged
    after `tuned-git-core-cancel` switches to the polite clear.
- **A timeout is a failed attempt.** `tuned-async-attempts` keeps treating a
  timeout (exit code 124) like any other non-zero exit: the next command runs.
  Only the last attempt's result reaches ON-DONE. A caller whose command must
  not run twice passes a single attempt. Tests:
  - attempts (time out, succeed): the second command runs and ON-DONE gets
    exit code 0;
  - attempts (time out, time out): ON-DONE runs once with exit code 124;
  - an attempt aborted before its timeout fires starts no further attempt;
  - with a queue key, the queue knows the retry's process, so a clear during
    the retry aborts it.
