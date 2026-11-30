# Recovery: broken loads and package upgrades

This document covers two failure paths that used to end in a half-started
Emacs or in an upgrade that could not be undone:

1. one module, the package bootstrap or a user file signals during startup;
2. `tuned upgrade` installs new package versions that turn out to be worse
   than the old ones.

Both are now recorded rather than fatal. The first is visible in
`M-x tuned-doctor`; the second is restorable with `tuned rollback`.

## Fault-isolated startup

`init.el` wraps each startup step in one of three functions from
`lisp/tuned-core.el`:

| Function | Used for | Equivalent to |
| --- | --- | --- |
| `tuned-load-module` | `(require 'tuned-windows)` and the other modules | `require` under `condition-case` |
| `tuned-load-file` | `local.el`, `packages.el`, `custom.el`, `config.el`, the generated autoloads | `load` under `condition-case` |
| `tuned-protect` | `package-activate-all`, `tuned-bootstrap`, enabling `tuned-windows-mode`, the Crafted phases | `funcall` under `condition-case` |

A failure is pushed onto `tuned-load-failures` as a plist with `:label`,
`:error` and `:time`, and a one-line message is printed at once. Startup then
continues with the next step. At the end of `init.el`,
`tuned-report-load-failures` prints:

```
tuned-emacs: 2 load step(s) failed (config.el, tuned-windows); run M-x tuned-doctor
```

`M-x tuned-doctor` (or `tuned doctor`) has a `load failures` check that lists
every label and its full error, and fails while any remain. The doctor also
runs the other checks, so a missing package or a stale `.elc` is reported in
the same report.

Only `tuned-core` itself is unguarded. Without its paths and version no later
step can run; a broken core is a broken installation, and Emacs should say so
rather than pretend to start.

The isolation is deliberately shallow: a module whose load failed leaves its
functions undefined, so a later module may fail with `void-function`. That is
also recorded, and the first failure in the report is the one to fix. The same
applies to the user's `config.el`: an error there does not stop the profile
from opening, but any settings after the failing form did not run.

`tests/tuned-init-tests.el` starts the real `init.el` in a child Emacs with a
fixture module that signals and a bootstrap that simulates an offline ELPA.
It asserts that the user config still loads and that both failures are
recorded. A second test makes `config.el` signal and asserts that init still
finishes and records it. `tests/tuned-core-tests.el` covers the wrappers and
the summary.

## packages.lock

`tuned-emacs/packages.lock` holds one `PACKAGE VERSION EMACS-MAJOR` line per
installed external package, sorted by name. The third field is the Emacs major
version the line was recorded on (`31`, `30`). A line without it applies to
every Emacs. The field exists because the same package can differ between
Emacs versions: `lua-mode` is built into Emacs 31 and comes from the archive on
Emacs 30, and dependency sets differ. Relocking on one Emacs keeps the lines of
the other version. `tuned relock` writes the lock and, on a profile that has
no lock yet, `tuned sync` does. It is meant to be committed with the dotfiles,
so a checkout describes the versions its setup expects for each Emacs.

The checks:

- `tuned-bootstrap-check-lock` runs after package installation at every
  startup and messages drift, without failing startup;
- `tuned sync` compares the installed versions with the lock and prints a
  diff (`TUNED_STRICT_LOCK=1` makes the step fail instead);
- `tuned doctor` fails for a selected package that has no lock line for this
  Emacs: it was never reviewed. A version that differs from the lock, or a
  locked package that is not installed, is a warning. A package built into
  this Emacs is skipped, since no archive installs it.

`tuned relock` accepts the installed versions. `tuned rollback` restores the
lock from the snapshot together with the packages.

The lock is not a pin. `package.el` installs the current archive version and
cannot be asked for an old one; MELPA keeps only the current build, and the
ELPA archives keep little more. A new machine therefore installs the current
archive version, which may be newer than the lock, and the doctor shows that as
a warning, not a failure. What the lock does guarantee: every package this
setup selects has been reviewed for each Emacs version it runs on, so a new
package cannot enter silently. If exact reproduction matters, take a snapshot
on a known-good machine and restore it, or install that machine's `elpa-*`
directory.

## Snapshots and rollback

Snapshots live in the profile, not in the checkout:

```
~/.emacs-profiles/tuned-emacs/snapshots/packages-YYYYmmdd-HHMMSS/
├── elpa-31.1/            full copy of every package directory
├── packages.lock         the profile's lock at snapshot time
├── packages.lock.repo    the checkout's lock at snapshot time
└── meta                  label, date, Emacs and distribution version, git commit
```

The copies are real copies, not hard links: package.el and byte-compilation
can rewrite a file in place, which would silently change a hard-linked
snapshot too.

| Command | What it does |
| --- | --- |
| `tuned snapshot [LABEL]` | Copy every `elpa-*` directory and the lock files into `snapshots/packages-TIMESTAMP/`. |
| `tuned snapshots` | List the snapshots and their metadata, oldest first. |
| `tuned rollback [SNAPSHOT]` | Restore the named snapshot, or the most recent one. |

`tuned upgrade` is the main caller:

1. `tuned snapshot before-upgrade`;
2. `git pull --ff-only` in the dotfiles;
3. check out the new Crafted pin and rewrite the profile stubs;
4. `tuned sync` (packages, autoloads, byte code, trampolines, lock check);
5. `tuned relock` and a reminder to commit `tuned-emacs/packages.lock`.

If a step fails, the command prints the rollback command. The snapshot from
step 1 is the state before the pull.

Inside Emacs, `M-x tuned-upgrade` runs exactly this sequence through the CLI
in a child process, so the editor never blocks.  Its output and a spinner are
in `*tuned-upgrade*`, the task appears in `SPC a j`, and a successful ending
asks for a restart: the running Emacs still holds the old Lisp and package
versions until `SPC q r`.  The command pins this Emacs's `user-emacs-directory`
and its own executable, so the child updates the profile that will be loaded
after the restart.  On Windows it needs Git Bash and looks for `bash` beside
the `git` on PATH.

`tuned rollback`:

1. refuses to run while an Emacs is open (`pgrep` finds
   `Emacs.app/Contents/MacOS` or `bin/emacs`); pass `--force` only when the
   packages really are not in use;
2. moves the current `elpa-*` directories to
   `snapshots/pre-rollback-TIMESTAMP/`, so the rollback itself can be undone;
3. copies the snapshot's `elpa-*` directories back;
4. restores the profile lock and, when present, the checkout's lock;
5. deletes `eln-cache`, because native code is keyed by package version;
6. prints where the previous state was saved.

The distribution's Lisp is not part of the snapshot. If `tuned upgrade` also
moved the dotfiles checkout, revert the code with Git:

```bash
git -C ~/workspace/dotfiles log --oneline -5
git -C ~/workspace/dotfiles checkout <commit-before-the-upgrade>
```

`meta` records the commit that was checked out when the snapshot was taken,
which is the value to use.

### Manual recovery

If the shell command is unavailable, the same steps by hand are:

```bash
cd ~/.emacs-profiles/tuned-emacs
ls snapshots
mv elpa-31.1 snapshots/elpa-broken
cp -R snapshots/packages-<stamp>/elpa-31.1 .
rm -rf eln-cache
```

Then restore `packages.lock` from the same snapshot and start Emacs again.
