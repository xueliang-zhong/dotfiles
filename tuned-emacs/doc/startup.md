# Startup

This document covers what happens when Emacs starts: the files involved, the order they load in, how packages are installed, and the startup settings that were chosen and why.

## Size of the personal layer

| File | Lines | Role |
| --- | ---: | --- |
| `early-init.el` | 11 | Put `lisp/` on `load-path`, load `tuned-early` |
| `lisp/tuned-early.el` | 163 | Early startup settings, package archives |
| `lisp/tuned-core.el` | 322 | Version, paths, progress reporting, fault isolation and `packages.lock` helpers |
| `lisp/tuned-crafted.el` | 70 | Crafted's base, package sets and modules |
| `init.el` | 136 | The manifest: packages and load order, each step protected |
| `configs/config.el` | 40 | Starting point for a user folder |
| `configs/xueliang-config.el` | 551 | The author's opinionated configuration |
| `lisp/tuned-key-bindings.el` | 376 | Spacemacs-style key bindings |
| `lisp/tuned-completion.el` | 771 | Vim-like completion menu |
| `lisp/tuned-bootstrap.el` | 216 | Package installation: refresh, fetch, retry, lock check |

Counts are from `wc -l`.

## The profile stubs

Emacs starts from `~/.emacs-profiles/tuned-emacs`, which holds two stub files written by `bin/tuned install`. Each stub defines where the dotfiles and Crafted live, then loads the real file:

```
~/.emacs-profiles/tuned-emacs/early-init.el  ->  tuned-emacs/early-init
~/.emacs-profiles/tuned-emacs/init.el        ->  tuned-emacs/init
```

The loads deliberately carry no `.el` suffix: `load` takes an explicit suffix literally and reads exactly that file, so `init.el` would run as source even when a current `.elc` or `.eln` exists. Without the suffix Emacs picks the compiled form; `tuned sync` byte-compiles these two files along with `lisp/`, so an edit is active at the next start while the idle child builds the `.eln`.

`~/.emacs.d` is a symbolic link to `~/.emacs-profiles/tuned-emacs` on macOS and Linux. On Windows it is a directory holding copies of the two stubs, because Git Bash's `ln -s` copies instead of linking. The old `~/.emacs-profiles/crafted` path is a symlink to the new profile for one version.

## Load order

1. Emacs reads the stub `early-init.el`, which loads `tuned-emacs/early-init` (compiled when it is byte- or native-compiled).
2. `tuned-emacs/early-init.el` puts `lisp/` on `load-path` and loads `lisp/tuned-early.el` by path. That file turns off the GC during startup, hides the menu, tool and scroll bars, sets the package archives and priorities, and loads nothing heavy.
3. Emacs runs `before-init-hook`. Crafted checks whether its package list is empty and refreshes if it is.
4. Emacs reads the stub `init.el`, which loads `tuned-emacs/init` (compiled when it is byte- or native-compiled).
5. `init.el` checks the Emacs version, loads `tuned-core` (version, paths and progress reporting), resolves the user folder, and loads its `local.el` if there is one. Then it loads `custom.el` (where Customize writes).
6. The user folder's `packages.el` loads before selection and can add `tuned-user-packages` and `tuned-user-vc-packages`. `tuned-crafted-select-packages` loads `crafted-init-config`, which puts the Crafted module folder on the load path, and the Crafted package sets. `init.el` adds `tuned-packages`, activates the installed packages, adds `lisp/` to the load path, then calls `tuned-bootstrap` (see "Package installation").
7. `lisp/tuned-autoloads.el`, generated from the `;;;###autoload` cookies, is loaded. Commands such as `tuned-dired`, `tuned-tagbar-toggle` and `tuned-perf-trace-start` stay undefined until first use.
8. `tuned-crafted-load-modules` loads Crafted's defaults, completion, evil and Org modules. Completion covers vertico, consult, marginalia, orderless, embark and cape; `tuned-completion` is required next and adds the in-buffer menu. Corfu is not selected.
9. `tuned-crafted-load-modules` restores a few Crafted defaults that conflict with this setup: `C-h` stays the help prefix in insert state, spell checking is off globally, and `consult-preview-at-point-mode` is removed from `embark-collect-mode-hook`, where Consult 3.4 no longer defines it.
10. `tuned-key-bindings` loads, then `tuned-windows` and its global `tuned-windows-mode` install the display policy for source and special windows. `tuned-completion`, `tuned-git-status`, `tuned-git-commands` and the other modules load with `require`; `tuned-jobs` stays autoloaded until the first task registers.
11. The user folder's `config.el` loads last, so its bindings win over the
    defaults. No user folder is not an error: Emacs starts with the
    distribution defaults and `tuned doctor` says how to create one.
12. `tuned-languages-enable` runs after the user configuration, so a plain
    `setq` of `tuned-languages-enabled-modes` in `config.el` reaches the
    tree-sitter mappings. It maps only modes whose grammar is already
    installed, pins `treesit-auto-install-grammar` to `never` and
    `treesit-enabled-modes` to nil, and never installs or prompts.
    `M-x tuned-languages-install-grammars` builds missing grammars in a
    child Emacs. See [tuned-languages.md](tuned-languages.md).
13. Startup finishes and the tuned home screen (`lisp/tuned-home.el`) appears. If the session started from `SPC q r`, the previous file or dired listing is restored instead.

Every module, the Crafted phases, the package bootstrap and the user's `local.el`, `packages.el` and `config.el` load through the fault-isolation wrappers in `lisp/tuned-core.el`: `tuned-load-module`, `tuned-load-file` and `tuned-protect`. An error is recorded in `tuned-load-failures`, the next step still runs, and the last line of `init.el` names the failed steps and points at `M-x tuned-doctor`. Only `tuned-core` itself is unguarded, because no later step can run without it. See [recovery.md](recovery.md).

Settings for Org, dired, magit and others go inside `with-eval-after-load`, so they run when the package is first used and do not slow startup.

## Package installation

`init.el` calls `tuned-bootstrap` (`lisp/tuned-bootstrap.el`) before any module needs a package. The distribution's own list is small; the user folder's `packages.el` adds `tuned-user-packages` and `tuned-user-vc-packages`. The steps are:

1. If any selected package is missing, refresh the archives with `package-refresh-contents`. This is the only network access on a normal start, and it happens only when a package is missing. The configuration turns off automatic refresh at startup, and `package-install-selected-packages` refreshes only when the cache is empty, so an old cache could report a new dependency as unavailable. Refreshing whenever something is missing avoids that.
2. **Parallel fetch** (`lisp/tuned-package-fetch.el`). The missing packages and their dependencies are planned with `package-compute-transaction`. Each archive file and its `.sig` are downloaded with `curl`, up to twice the CPU count at once. The signatures are then checked with `gpg --verify`, also in parallel. Each package that passes is unpacked from its local file with `package-install-file`, in dependency order.
3. Packages without a signature (HTTP 404) are accepted only when `package.el` would accept unsigned archives. A signature that fails, or a download that fails, leaves that package out.
4. **Serial fallback** (`tuned-install-packages`). Anything still missing runs through `package-install`, one package at a time.
5. If packages are still missing, the keyring is rebuilt and the archives are refreshed once more. If that fails too, startup reports the missing packages and, if none of the archives offers them, says so. Signature checks are turned off only when `TUNED_ALLOW_UNSIGNED=1` is set for that one startup; otherwise the error explains how to fix gpg and names the variable.

Packages are installed the normal way: `package.el` byte-compiles each package during installation, on both install paths (the serial fallback and the parallel fetch). Native compilation is left to `tuned-eln-opt`, which runs in the background after startup (see "Background compilation" in [README.md](../README.md)).

Built-in libraries such as `lua-mode` are not installed from the archive, because `package-installed-p` already reports them as installed. Emacs ships them with byte-compiled files, so there is nothing to copy.

### The lock and the way back

`tuned-emacs/packages.lock` records the external package versions the setup expects. After installing, `tuned-bootstrap-check-lock` compares it with what is installed and messages the drift; `tuned sync` repeats the check (and `M-x tuned-doctor` fails on drift). `tuned relock` accepts the installed versions and rewrites the lock.

The lock is a drift check, not a version pin: `package.el` cannot install a version an archive no longer serves, and MELPA keeps only the current build of each package. The reproducibility mechanism for an existing machine is a snapshot. `tuned upgrade` copies every `elpa-*` directory and both lock files into `~/.emacs-profiles/tuned-emacs/snapshots/packages-TIMESTAMP/` before it pulls or installs anything, and `tuned rollback` copies the latest one back, moves the current packages aside, restores the lock and clears `eln-cache`. `tuned snapshot [LABEL]` takes one by hand; `tuned snapshots` lists them. See [recovery.md](recovery.md).

The progress messages look like this:

```
refreshing package archives ...
fetching & compiling package(s) in parallel ...
fetched 38 package(s) in parallel
```

### Install time

The install time has not been measured since byte-compilation was restored during installation. Earlier figures came from an install that skipped byte-compilation and are not quoted here. Measure again before quoting any number.

Signature checks are not disabled for speed.

## Startup settings

These are startup settings, in `early-init.el` unless noted:

- **GC**: the threshold is raised during startup and set back to 128 MB on `emacs-startup-hook`.
- **Frame chrome**: the menu, tool and scroll bars are off before the first frame is drawn.
- **Native compilation**: JIT compilation and package native compilation are off. Emacs's own core Lisp is native. Packages run as byte code and, after `tuned-eln-opt` has compiled them, as native code. Advice on C primitives needs subr trampolines; the idle child builds them, and `bin/tuned sync` builds them in batch.
- **Source vs compiled files** (in `init.el`): Crafted sets `load-prefer-newer` to t while its modules load, so an edited `.el` wins over an older `.elc`. `init.el` sets it back to nil after Crafted, and normal starts use the compiled files. `TUNED_DEV=1` in the environment keeps Crafted's setting while developing, at the cost of loading edited sources and re-running their advice.
- **Package directories** are per Emacs version (`elpa-31.1`), so byte or native output never mixes between versions.
- **evil** and its companions come from MELPA. The NonGNU release 1.15.0 fails on Emacs 30 and later.
- **`crafted-early-init-config`** is not loaded. It loads 37 more files (`url`, `auth-source`, `json`, `eieio`, `cus-edit` and others) on every start. The package archives and priorities it sets are written out directly in `early-init.el` instead.
- **ffap** does not run the compiler at startup. The C header paths that ffap computes at load time run `gcc`, `clang` and `g++`; on macOS these are Xcode shims that occasionally stall. Two variables, `ffap-c-path` and `ffap-c++-path`, are predefined to `/usr/include` and `/usr/local/include`, so the `defvar` initialisers are skipped. The cost is that `#include <...>` lookups search only those two directories.
- **Slow-start record.** Each finished load is timed. If startup takes longer than `tuned-slow-start-seconds` (3 s), the slowest stretches, recent `.eln` files, the trampolines built during the start, our own files loaded from source and the full load order are written to `~/.emacs.d/startup-slow.log`. Fast starts write nothing.

Org files of at least 1 MB (`xueliang-org-big-buffer-size`, set in `configs/xueliang-config.el`) open unfolded. Folding every heading costs about 340 ms on a 5 MB file with 12000 headings. A `#+STARTUP:` line in the file still overrides this. org-indent-mode stays on for these files.

## Why the order matters

- Packages install before any module or personal file loads, because they need them.
- Crafted modules load before `tuned-key-bindings.el`, because key bindings need evil to be loaded.
- `tuned-key-bindings.el` loads before the user's `config.el`, which adds personal bindings to the leader map. When two bindings collide, the later file wins.
- `evil-collection-key-blacklist` is set before the Crafted modules load, so evil-collection does not take `SPC` or `,`.
