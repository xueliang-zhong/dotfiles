# Job coordination

How tuned-emacs should decide, for every asynchronous task, how it is queued,
tracked, cancelled and reported, and whether it gets a window. Today each
feature decides for itself. This document proposes one thin policy layer on top
of `tuned-async`, `tuned-spinner` and `tuned-windows`.

Status: implemented in `lisp/tuned-jobs.el`; see
[tuned-jobs.md](tuned-jobs.md). The registry, policy, list, indicator,
failure retention, Git integration, monitor roles and the child pool API
landed. Retry and wiring every child producer through the pool are still
open.

## Where we are

Three layers are already shared and work well:

| Layer | File | What it gives |
| --- | --- | --- |
| Execution | `tuned-async.el` | Processes with an owner buffer, slots (a newer run cancels the older), per-resource queues, timeouts, `tuned-async-interrupt` (SIGTERM to the process group, then kill) |
| Progress | `tuned-spinner.el` | The mode-line slot and the centre loader, used by 13 modules |
| Windows | `tuned-windows.el` | A role per special buffer (`git-status`, `git-show`, `dired`, `preview`, `eshell`, `lookup`) and the direction a new window splits |

What each feature still decides on its own:

| Concern | Today |
| --- | --- |
| Cancel | Git writes: the repository queue (`C-c C-k`, added late, after a push hung on a dead network). Dired and lookup: a newer request replaces the older. Native compile: its own queue. tuned-eln-opt: a pid file. Most other tasks: no way to stop them |
| Timeout | Lookup, the Dired preview and Org Babel have one. Push, pull and fetch, the tasks most likely to hang, have none |
| Report | Git writes: one `message`, gone after the next one. Native compile and package install: a monitor buffer that pops up. tuned-eln-opt: a report buffer on request. `tuned-async-evaluate`: up to ten `*async-buffer N*` buffers, with no command that lists them |
| Window | Lookup opens one when the page arrives. Package install opens its monitor at once. Git writes open none |
| Child Emacs | tuned-eln-opt, `tuned-native-compile` and `tuned-package-install` each start child Emacs processes their own way. Nothing stops three of them compiling at the same time |

The execution layer is not missing anything. Two things are: a single view of
what is running, and one table that says how each kind of task is treated.

## Kinds of task

A task's kind follows from two questions: is the user waiting for it, and is
its result something to read, a change, or nothing?

| Kind | Examples | Window | Report | Concurrency | Cancel and time limits |
| --- | --- | --- | --- | --- | --- |
| `view`: the user asked and waits to read the result | Git status, Git show, lookup, Dired listing, GBlame, and the live output of a native compile or package install the user started | Yes, through its `tuned-windows` role | The result is the report; a failure is shown in the same buffer | A newer request in the same buffer replaces the older | Replaced automatically; short timeout |
| `operation`: the user wants the effect, not the output | Stage, commit, push, pull, fetch | No | Loader while it runs; silent on success; a failure is reported and stays findable | One queue per resource (repository, package folder) | Cancel by hand; stall detection for network work |
| `maintenance`: nobody asked | tuned-eln-opt, archive refresh, autoload generation | Never; never takes focus | Silent on success; a failure leaves a lasting record | One at a time across Emacs, only when idle | Cancel by hand; yields when the user is active |
| `speculative`: work done in case it is wanted | Dired preview, completion, spell check in a list | Only its own place (the preview window, the menu) | None | A newer request replaces the older | Short timeout; dropping the result is fine |

Two rules follow from the table:

1. **No window for anything the user did not ask to see.** A `view` gets its
   window; `operation` and `maintenance` tasks keep their output in a hidden log
   buffer that the user opens on request; `speculative` tasks have no log.
   A native compile or package install the user starts is a `view`: its
   output is what the user wants to watch, so its monitor opens at once. The
   same compile started by tuned-eln-opt is `maintenance` and opens nothing.
2. **A failure must outlive the echo area.** `*Messages*` is a record, not the
   only place a failure goes, because the next message pushes it out of sight.

### How loud a task may be

From least to most disruptive:

| Level | Means | Used by |
| --- | --- | --- |
| 0 | Silent | `speculative`; `maintenance` on success |
| 1 | Loader in the buffer, and the global indicator | `view`, `operation` while running; `maintenance` in the indicator only |
| 2 | One line in the echo area when done | Not used for success: a successful push or pull is silent |
| 3 | A lasting failure mark until it is seen | `operation` and `maintenance` failures |
| 4 | A window opens | `view` only |

## The proposal: a registry and a policy table

One new file, `lisp/tuned-jobs.el`, flat in `lisp/` like the rest. It is not a
new framework: `tuned-async` keeps running every process.

### Registry

Every task is registered with:

| Field | Meaning |
| --- | --- |
| `:kind` | `view`, `operation`, `maintenance` or `speculative` |
| `:resource` | What it competes for: a repository key, a buffer, `child-emacs`, or nil |
| `:label` | What the user reads: "Pushing master to origin" |
| `:process` | The running process; kept current across retries, as the Git queue already does |
| `:cancel` | How to stop it; defaults to `tuned-async-interrupt` on `:process` |
| `:log` | A hidden buffer with the output, kept for the last N tasks |
| `:started`, `:ended`, `:result` | Times and `done`, `failed`, `cancelled` or `timeout` |

`tuned-async-start` is already the one place every process starts (the
Perfetto recorder advises it), so a task that does not register still shows
up, as `unknown`, with its command line as the label.

### `M-x tuned-jobs`

A dashboard of the registry. Its head counts running, queued and stalled
tasks, unseen failures and the history; it names each contended resource and
the child Emacs pool. The tasks then follow in three groups, newest first: the
running and queued ones, the failures, and the recent successes. A row is
kind, label, resource, process id, time and state; a failure also keeps its
exit code and the last line of its output. On a row:

| Key | Does |
| --- | --- |
| `k` | Cancel (calls `:cancel`) |
| `RET` | Show the log |
| `g` | Refresh |

`SPC a j` opens it. `M-x tuned-jobs-clear-history` forgets the finished
tasks and their logs, keeping the queued and running work. `C-c C-k` in the
Git status buffer stays as a shortcut for the same cancel. This gives every
task one place to be found and stopped. The home screen carries a link to the
same buffer, so the registry is one keystroke away without putting its
changing counts on a screen that is otherwise static.

### Policy table

```elisp
(defcustom tuned-jobs-policy
  '((view        :window role :notify result  :timeout 30  :replace t)
    (operation   :window nil  :notify failure :timeout nil :stall 30 :queue resource)
    (maintenance :window nil  :notify failure :timeout nil :queue global :idle t)
    (speculative :window nil  :notify nil     :timeout 5   :replace t))
  "How each kind of task is shown, reported, limited and queued.")
```

A feature declares its kind and resource; the table decides the rest. A user
who wants pushes to be silent changes one entry, not the Git code.

### Global indicator

One fixed slot in the mode line: nothing when idle, `⟳2` while two operations
or maintenance tasks run, `!1` after a failure until `tuned-jobs` has shown it.
Clicking it, or `SPC a j`, opens `tuned-jobs`. It sits beside, not instead of,
the loader each buffer shows for its own work: the Git status keeps its
mode-line loader, lookup and Dired keep their centre loaders.

Because a successful operation is silent, the indicator is how the user sees
that a push is still running and that it ended: the count drops, and nothing
else happens unless it failed.

### Stalled network work

A fixed timeout does not fit: pushing a large repository can legitimately take
minutes. Two cheaper measures instead:

- **Let git give up by itself.** Run network commands with
  `-c http.lowSpeedLimit=1000 -c http.lowSpeedTime=30`, and ssh with
  `-o ConnectTimeout=10 -o ServerAliveInterval=10 -o ServerAliveCountMax=3`
  through `GIT_SSH_COMMAND` when the user has not set one. An unreachable host
  then fails in seconds, with git's own message, and nobody has to cancel.
- **Show a stall.** When an `operation` has written nothing for `:stall`
  seconds, its label gains "stalled" and the global indicator says so, as a
  hint that `k` may be wanted. Nothing is killed automatically.

### Child Emacs pool

tuned-eln-opt, `tuned-native-compile` and `tuned-package-install` register
with `:resource child-emacs`. The pool runs one at a time (`tuned-jobs-children`,
default 1), so a package install waits for a background compile instead of
competing for the CPU, and `maintenance` work steps aside when an `operation`
asks for a child. All three already build their command line with
`tuned-async-child-command` (native compile through `tuned-async-evaluate`),
so only the start goes through the pool.

### Monitor buffers

`*tuned-native-compile*` and `*tuned-package-install*` keep opening at once
when the user starts them, as today: they are `view` tasks. What changes:

- They open through `tuned-windows`, in a role of their own (`monitor`), so
  they never take the Git status, Dired or source window.
- They are also the task's log, so `RET` in `tuned-jobs` reopens one after it
  was closed, and the global indicator counts the task while it runs.
- A compile that tuned-eln-opt starts in the background stays `maintenance`
  and opens no monitor.

## What stays out

- **Completion.** `tuned-completion` is latency-critical and synchronous on
  each key; it does not register.
- **Startup.** `tuned-jobs.el` loads on the first registered task, not at
  init, so startup does not grow.
- **The execution layer.** Slots, queues, owners, timeouts and interrupts stay
  in `tuned-async`; the registry calls them.

## Migration

Each phase lands with the tests green and changes nothing a user notices
except what it names.

1. **Quick wins.** The git network options and ssh timeouts. Successful Git
   operations go silent; failures are reported and kept in a ring of the last
   N. A read-only `M-x tuned-jobs` built from what `tuned-async` already tracks
   (owners, slots, queues).
2. **One entry point.** Cancel and log in `tuned-jobs`; the policy table; the
   global indicator. Register the Git operations, lookup and Dired first.
3. **Resources.** The child Emacs pool; the `monitor` window role; stall
   display.
4. **The rest.** Register Org Babel, the spell check, `tuned-async-evaluate` and
   the Perfetto follower, and retire the ad hoc report paths they replace.

## Tests

- Each kind follows its row of the policy table: no window opens for an
  `operation`; a `view` failure appears in its buffer; a successful
  `operation` or `maintenance` task prints nothing.
- A successful push prints no message; a failed one prints git's error and
  appears in `tuned-jobs`.
- A native compile or package install the user starts opens its monitor in
  the `monitor` role; one started by tuned-eln-opt opens nothing.
- The indicator counts running tasks and shows a failure until it is seen,
  while a buffer's own loader still runs.
- Cancel from `tuned-jobs` stops a task and its children (reuse the hanging
  `ssh` stub of `tuned-git-cancel-stops-a-hanging-push-and-runs-the-next-job`).
- A failure is still listed after a hundred other messages.
- The pool never runs more child Emacs processes than `tuned-jobs-children`.
- With the git network options, a push to an unreachable host fails within
  `ConnectTimeout` plus a margin, without a cancel.
- Startup does not load `tuned-jobs.el` (a smoke test, like the one for
  `tuned-async-evaluate`).

## Decisions

Settled by the author:

| Question | Decision |
| --- | --- |
| A successful push or pull | Silent. Only a failure is reported, and it stays in `tuned-jobs` |
| The global indicator | Yes, in the mode line, beside each buffer's own loader |
| Native compile and package install monitors | Open at once when the user starts them, as today, through a `monitor` window role |

Still open:

- **Retry.** Is `r` in `tuned-jobs` worth having for every operation, or only
  for network ones? Phase 2 leaves it out until this is decided.
