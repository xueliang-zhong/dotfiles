# Job coordination: `lisp/tuned-jobs.el`

`tuned-async` runs a process. `tuned-jobs` remembers what the process is
for: whether the user waits to read its result, wants only its effect, or
never asked; where a failure is kept; and whether it gets a window. The
design is in [tuned-jobs-design.md](tuned-jobs-design.md).

## Kinds and policy

| Kind | Examples | Window | Report | Limits |
| --- | --- | --- | --- | --- |
| `view` | Git status/show, lookup, Dired listing, the native-compile and package-install monitors | Its own `tuned-windows` role | The result is the report; a failure stays in the task list | A newer request may replace the old |
| `operation` | Stage, commit, push, pull, fetch | None | Loader while running; silent on success; a failure is messaged once | One queue per resource; stall after 30 s without output |
| `maintenance` | tuned-eln-opt | None | Silent on success; a failure is messaged once | One child Emacs at a time when the pool is used |
| `speculative` | A process no feature registered | None | None | Listed while it runs, dropped when it ends |

`tuned-jobs-policy` holds the table; `tuned-jobs-policy-for` reads one
row. A user who wants pushes to be silent changes
`(operation :notify nil)`, not the Git code.

## Registering a task

```elisp
(let ((task (tuned-jobs-register
             :kind 'operation
             :resource (tuned-git-core-queue-key root)
             :label "Pushing master to origin"
             :cancel (lambda () (tuned-git-core-cancel root)))))
  ;; when the queued job starts:
  (tuned-jobs-adopt task process)
  ;; when it ends:
  (tuned-jobs-finish task 'failed output code))
```

`tuned-jobs-adopt` watches the process's output and end. A retry may adopt
a new process; only the current one settles the task. `tuned-jobs-finish`
is idempotent. A task logs are kept in `*tuned-jobs: LABEL*`, unless the
feature passes its own monitor buffer with `:log`.

Every process started through `tuned-async-start` after this module loads
and that no feature registers is recorded as a `speculative` task with its
command line as the label. Registering the same process replaces that
record.

## `M-x tuned-jobs`

`SPC a j` opens `*Tuned Jobs*`: the counts of running, queued and stalled
tasks and unseen failures, a line per contended resource and for the child
Emacs pool, then the tasks in three groups: running and queued, failures,
and recent successes. A row carries kind, label, resource, process id, time
and state; a failure keeps its exit code and the last line of its output.
On a row:

| Key | Does |
| --- | --- |
| `k` | Cancel the task (through its `:cancel' function, else SIGTERM) |
| `RET` | Show its log |
| `g` | Refresh |
| `q` | Quit |

`M-x tuned-jobs-clear-history` forgets every finished task and its log; it
leaves the queued and running tasks alone and takes the `!N` with the
failures it removes. A process no feature registered is listed as
`speculative` while it runs and dropped when it ends, so the `file`, `head`
and `git` helpers Emacs starts do not fill the history and push the real
tasks out of it.

The same counts sit on the home screen, next to a `Tuned Jobs` link that
opens this buffer; the home screen redraws them as tasks start and end.

A queued Git operation can be cancelled too: its job is skipped when it
reaches the front of the repository queue.

A failure is messaged once and stays `!N` in the mode line until the buffer
has shown it. `tuned-jobs-acknowledge` clears the mark by hand.

## Mode-line indicator

`tuned-jobs-indicator` returns `⟳N` while N tasks are queued or running and
`!N` for N unseen failures. It is added to `global-mode-string` when the
module loads. Clicking it opens the dashboard; the tooltip also counts
stalled tasks. It sits beside, not instead of, each buffer's own spinner.

## Logs and stalls

A running task that has written nothing for its policy `:stall` seconds
(or `tuned-jobs-stall-time`) is marked `(stalled)` in the list. Nothing is
killed automatically: `k` is the decision. A finished failure keeps its
output in the log until it falls out of `tuned-jobs-history-size`.

## Git

`tuned-git-core-enqueue` registers every write as an `operation` task:

- Success is silent. A failure is messaged once and kept in the task list.
- `C-c C-k` still cancels the repository's running write.
- Network commands (`push`, `pull`, `fetch`, `ls-remote`, `clone`,
  `submodule`) get `http.lowSpeedLimit=1000`, `http.lowSpeedTime=30`, and,
  when the user has no `GIT_SSH_COMMAND`, ssh's `ConnectTimeout=10`,
  `ServerAliveInterval=10` and `ServerAliveCountMax=3`. A dead remote then
  fails by itself in seconds instead of waiting for a cancel.

## Windows

The task list and logs have the `jobs` window role; the native-compile and
package-install monitors have the `monitor` role. Neither takes the Git
status, Dired, tagbar or eshell window. See
[tuned-windows.md](tuned-windows.md).

## Integrations

- **Git writes** are `operation` tasks and keep the repository queue.
- **lookup** is a `view` task, cancelled with `tuned-async-cancel`.
- **Dired listings** are `view` tasks; previews are not registered.
- **Native compile** and **package install** are `view` tasks with their
  monitor as the log and the `monitor` window role.
- **tuned-eln-opt** is a `maintenance` task; it opens no window and is
  silent on success.
- **Org Babel** blocks with `:async yes` are `operation` tasks: the block's
  output buffer is the log, `RET` shows it, and `k` stops the block exactly
  as `C-c C-k` does.

## Not yet

- `r` (retry) is not bound: the design leaves the retry policy open.
- The child Emacs pool (`tuned-jobs-run-child`, `tuned-jobs-children`) is
  available, but native compile, package install and tuned-eln-opt do not
  use it yet; they only carry the `child-emacs` resource.
- A queued Git operation is skipped on cancel; dropping an arbitrary
  waiting job from another queue is not implemented.

## Tests

`tests/tuned-jobs-tests.el` covers the policy rows, silent success, a
failure being messaged once and kept, cancel, history trimming, the
indicator, the dashboard and its failure reason, the child pool limit,
unknown-process registration, the Git network limits and a silent Git
operation. The Org Babel suite covers an async block as an `operation`
task and its cancel from the dashboard; the home suite covers the link and
its counts. The Git suite covers the queue with the new task registration;
the lookup, Dired and monitor suites cover their roles, and the smoke suite
checks that startup does not load the registry.
