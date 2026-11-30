# One Git write queue per repository

Status: implemented. `tuned-async` gained explicit queue keys and a per-job
owner; `tuned-git-core` owns the key of a repository and the queue;
`tuned-git-status` supplies the status loader and registers its refresh with
the core; `tuned-git-commands` queues `Gwrite` and `Gcommit` on the core.

## Problem

`tuned-git-status` serializes its own write operations (staging, unstaging,
discarding, push, fetch, pull) in one queue. The queue key was
`(CONS (current-buffer) 'queue)`, so it belonged to the status buffer.
`Gwrite` and `Gcommit` ran `git` directly with `tuned-async-run`, outside any
queue and unowned.

Two consequences:

- `git pull --ff-only` writes the index while it checks out, and `git add`
  from `Gwrite` writes it too. Run at the same time, one of them fails with
  `Unable to create '.git/index.lock': File exists`.
- `Gwrite` followed by `Gcommit` had no order. The commit could start
  before the add finished and commit the previous index.

The lock is per repository (per worktree index), not per buffer, so a
queue owned by a buffer cannot express the rule. Merging
`tuned-git-commands.el` and `tuned-git-status.el` into one file would not change
it either: `(current-buffer)` is still the file buffer in one case and the
status buffer in the other, so two queues would remain.

## Design

### The queue key

One key per repository:

```elisp
(cons (file-truename (file-name-as-directory (expand-file-name root)))
      'git-writes)
```

`file-truename` resolves symlinks, so the same repository reached through
two paths (macOS `/var` and `/private/var`, or a symlinked home) gets one
key. Forcing a trailing slash makes a caller's `root` and a status
buffer's `default-directory` agree. A linked worktree has its own index,
so its own key: two worktrees of one repository still write concurrently,
which is correct.

`tuned-git-core-queue-key` (in `tuned-git-core`) is the only place that builds
the key. Every queue operation must go through it; building a key by hand
would silently create a second queue.

### Explicit keys in `tuned-async`

The queue primitives (`tuned-async-queue-push`, `-length`, `-busy-p`,
`-clear`) always accepted any key. Only `tuned-async-enqueue` and
`tuned-async-clear-queue` mapped `(SLOT, BUFFER)` to `(BUFFER . SLOT)`. They
now treat a cons `SLOT` as a key of its own:

```elisp
(tuned-async-enqueue (cons "/repo/" 'git-writes) job)
```

A keyed queue also stops passing `:slot` to `tuned-async-run`. A slot is
"replace the older run", which the queue never needs: jobs of one queue
do not overlap. Passing the key as a slot would have made two jobs of the
same repository abort each other through the slot table.

### Ownership

A job now takes an optional `:owner`:

| `:owner` | Meaning |
|---|---|
| absent | the buffer that called `tuned-async-enqueue`, as before |
| a buffer | handlers run there; killing it aborts the running attempt |
| `nil` | unowned: survives every buffer kill, and `ON-DONE` always runs |

The two Git callers need different values:

- The status buffer owns its jobs. Killing the status buffer aborts a
  running pull, as before.
- `Gwrite` and `Gcommit` are unowned. Closing the file buffer must not
  kill a commit halfway through its hooks. This is why they could not
  simply be enqueued as they were.

A buffer-keyed queue is dropped when its buffer dies. A repository-keyed
queue is not, so a job carries its owner and the buffer's kill hook removes
the buffer's waiting jobs from every queue **before** aborting its running
tasks. The order is the whole point: aborting a task advances its queue in
the same call stack, so the next job must not be one of the dying
buffer's. `tuned-async-enqueue` also keeps a guard for a job that reaches the
front with a dead owner: it is skipped, calls no handler and runs no
command, and the queue moves on.

### Drain and refresh

`ON-DRAIN` is per queue and a new push replaces it, so it cannot capture
the buffer that enqueued. The core's default drain calls the refresh
function the status view registered; that function takes the root and finds
the status buffer that shows it:

- a visible status buffer reloads once, silently;
- a hidden one only ends its loader, and reloads when it is opened;
- no status buffer means nothing to do.

This removes `tuned-git-commands--refresh-status`: `Gwrite` no longer needs
its own refresh, because the shared drain refreshes the same buffer once,
after the last job of the repository, whichever command queued it. The
drain also skips a status buffer that is being killed, so aborting the
buffer's own task cannot start a new refresh in it.

The mode-line loader stays a status-buffer feature. A queued `Gwrite` from
a file buffer shows no window; it is an `operation` task in `tuned-jobs`,
so success is silent and a failure is messaged once and kept in
`M-x tuned-jobs`.

## Behaviour

| Situation | Before | After |
|---|---|---|
| `Gwrite` during a pull | may fail on `index.lock` | waits, then stages |
| pull or push during `Gwrite` | may fail | waits |
| `Gwrite` then `Gcommit` | no order | FIFO: add, then commit |
| file buffer killed after `Gwrite` | commit or stage continues | continues (unowned) |
| status buffer killed with queued jobs | queue dropped | jobs skipped, nothing runs |
| status visible when `Gwrite` ends | one extra refresh | one refresh, from the drain |
| two worktrees of one repository | separate indexes | separate queues |

## Network limits

A push, pull or fetch on a dead network can block the queue for minutes,
so `tuned-git-core-git-command` gives those subcommands
`http.lowSpeedLimit=1000` and `http.lowSpeedTime=30`: a transfer slower
than 1 KB/s for 30 seconds stops with git's own message. When the user has
no `GIT_SSH_COMMAND`, the process environment adds ssh's
`ConnectTimeout=10`, `ServerAliveInterval=10` and `ServerAliveCountMax=3`.
An unreachable host then fails in seconds without a cancel. See
[tuned-jobs.md](tuned-jobs.md).

## Cancelling

A push, pull or fetch on a dead network can block the queue for minutes.
`tuned-git-core-cancel` stops the running job of a repository's queue
(`tuned-git-status-cancel`, `C-c C-k`):

- `tuned-async-interrupt` marks the task cancelled, so its `on-done` never
  runs, then sends SIGTERM to its process group. Git removes its lock files
  and `ssh` goes with it. A process that ignores SIGTERM is killed after
  `tuned-async-interrupt-grace` seconds.
- The queue advances only when the process has gone, so the next write cannot
  meet a leftover lock.
- The waiting jobs run next, or are dropped with `C-u`. The drain refreshes
  the status, because a stopped pull may have changed files.

The queue records the process of every attempt, not only the first, so a
retry can be cancelled too.

## What does not join the queue

- Reads: `status`, `diff`, `log`, `blame`, `show`. They take no write
  lock (`tuned-git-core-git-command` adds `--no-optional-locks`), and
  queueing them would hold up a slow `pull` or block a refresh after it.
- The `git config` lookups of the push menu (`tuned-git-core-git-string`).
  They are small synchronous reads, not writes.
- Discarding an untracked file. It is a file deletion, not Git, followed
  by a synchronous status refresh; it is outside this queue.

An external `git` in a terminal is outside Emacs's control and can still
take `index.lock`.

## Test invariants

- **G1 One write at a time.** Per repository, at most one write runs; writes
  run in the order they were issued.
- **G2 Truthful result.** A write that fails, times out or is cancelled is
  never reported as done; its message names the reason.
- **G3 Clean cancel.** Cancelling a write leaves no `.git/index.lock` and no
  half-applied patch, and the status buffer refreshes once the process has
  gone.
- **G4 Exact paths.** Every path reaches git as its own argument, after `--`.
  Names with spaces, a leading `-`, non-ASCII characters, glob characters
  and a newline are staged, unstaged and discarded exactly.
- **G5 No prompts.** A network command never waits for a prompt: with an
  unreachable remote or one that asks for credentials, it ends with a
  message within its timeout.
- **G6 The view tells the truth.** After any write and its refresh, the
  status buffer lists exactly the entries `git status --porcelain=v2`
  reports.

## Tests

In `tests/tuned-git-core-tests.el`:

- the branch, upstream, subject and porcelain parsers, including a rename
  and a path with a newline;
- the queue key for the same repository through a symlink and a subfolder;
- network options only on network commands;
- cancel with ALL: one refresh, after the process has gone, and no
  `index.lock` left behind.

In `tests/tuned-git-show-tests.el`:

- many-file diffs split by path, spaces and renames;
- a hunk becomes a section with its patch and faces;
- a binary diff has no section but keeps its header notes;
- a log line keeps its hash property and drops `HEAD ->`.

In `tests/tuned-async-tests.el`:

- one explicit key serializes jobs enqueued from two different buffers;
- a job whose owner was killed is skipped, and a later unowned job of the
  same queue still runs;
- `tuned-async-clear-queue` accepts a key: waiting jobs are dropped and the
  running process becomes `cancelled`.

In `tests/smoke-tests.el`:

- `Gwrite` and `Gcommit` pass `:root`, `:attempts` and `:action` to the
  core queue instead of starting a process themselves;
- in a real repository, `Gwrite` then `Gcommit` produces the commit
  `Update <file>` and leaves that file out of `git status`;
- the queue key is equal for the same repository written with or without a
  trailing slash and different for another repository.

## Open items

- A job that never ends (a Git process waiting on credentials) keeps its
  repository queue busy forever. A timeout or a "clear this repository's
  queue" command would bound it; neither is implemented.
- The status buffer's name is `*git-status: <basename>*`, so two
  repositories with the same directory name collide. The drain finds the
  buffer by `default-directory`, so it does not refresh the wrong one, but
  the collision itself is older than this queue.
- A queued `Gwrite` does not update the mode line of a status buffer that
  is already showing another operation's loader, so its waiting-count can
  be one behind until the next job starts.
