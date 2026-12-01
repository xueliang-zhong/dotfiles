# Windows

Setup on Windows runs from Git Bash. The same profile and packages are used as on macOS, with these differences.

## Prerequisites

1. **A working Emacs.** Use the GNU build for Windows from `https://ftp.gnu.org/gnu/emacs/windows/emacs-31/`. Download `emacs-31.1.zip` or the installer. Do not download `emacs-31-deps-mingw-w64-src.zip`; it contains library sources, not a program.
2. **Unpack and add to `PATH`.** For example, unpack to `C:\Emacs` and add `C:\Emacs\bin` to the user `PATH`. Keep the file modification times when unpacking; if they are lost, Emacs loads source instead of byte code and starts noticeably slower.
3. **Git Bash and `just`.** Both must be on `PATH`. If `emacs --version` works in Git Bash, Emacs is ready.

## Setup

```bash
just emacs-windows-setup                                 # with just
bash tuned-emacs/bin/tuned install                       # without just
```

The CLI:

1. Checks that `emacs` exists and is version 30 or later.
2. Sets the user environment variable `HOME` to your user folder, if it is not set. Emacs started from the Start menu only reads this variable. Without it, `~` points to `%APPDATA%`, and paths such as `~/workspace/...` are not found.
3. Moves any existing `~/.emacs`, `~/.emacs.el` and `~/.emacs.d` into `~/.emacs-profiles/backup-<date-time>/`. Nothing is deleted. Emacs reads `~/.emacs` and `~/.emacs.el` before `~/.emacs.d`, so they must go.
4. Clones Crafted at the pinned commit and writes the two stubs directly into `~/.emacs.d`. Unlike macOS, there is no symbolic link.
5. Loads the configuration in batch mode, which installs the packages, then generates the autoloads, byte-compiles, builds the trampolines and checks `packages.lock`.

The CLI can be rerun. If `~/.emacs.d` already points at the profile it created, it is kept, and only the stubs and missing packages are updated.

## Updating

`git pull` alone only changes the checkout. The installed packages, the
generated autoloads, the byte-compiled `.elc` files and the advice trampolines
are not updated by it. Emacs prefers the old byte code, so the previous version
keeps running even though the source files are new. Use the CLI, which does the
whole update:

```bash
just emacs-upgrade                       # with just
bash tuned-emacs/bin/tuned upgrade       # without just
```

In order, `upgrade` snapshots the installed packages, pulls the dotfiles with
`git pull --ff-only`, moves the Crafted checkout to the commit in
`crafted.lock`, then runs `sync` (autoloads, package installation, byte
compilation, trampolines and the `packages.lock` check) and finally accepts the
new package versions in `packages.lock`. If `sync` fails, `tuned rollback`
restores the packages from the snapshot.

On Windows the profile is `~/.emacs.d` itself, not
`~/.emacs-profiles/tuned-emacs`. The CLI recognises the generated stub there
when `PROFILE_DIR` is not set, and the `just` recipes set it correctly. To run
the script by hand against another profile folder, pass it explicitly:

```bash
PROFILE_DIR="$(cygpath -m "$HOME/.emacs.d")" bash tuned-emacs/bin/tuned upgrade
```

Only when the source changed and no package or Crafted pin did, `git pull`
followed by `bash tuned-emacs/bin/tuned sync` is enough.

From inside a running Emacs, `M-x tuned-upgrade` does the same as
`tuned upgrade` in a child process, with its progress in `*tuned-upgrade*`;
restart Emacs afterwards with `SPC q r`.  A GUI Emacs started from the Start
menu may not have `bash` on its PATH, so the command also looks for Git's
`bin/bash.exe` beside the `git` it finds.

## User folder

The user folder follows the same lookup order as on macOS: the profile stub's
`tuned-user-dir`, `TUNED_EMACS_USER_DIR`, `$XDG_CONFIG_HOME/tuned-emacs/`, then
`~/.tuned-emacs.d/`.  Under Git Bash and Start-menu Emacs, `~` is the `HOME`
path that setup pins, so the usual default is `~/.config/tuned-emacs/` under
that folder.  `tuned install` creates it from `configs/config.el` and `configs/packages.el` when none exists.
Keep `local.el`, `packages.el` and `config.el` there, not in the distribution.

## Platform differences

| Item | On Windows |
| --- | --- |
| Native compilation | Not supported: the official build has no libgccjit. tuned-eln-opt is off here, and `[E] Eln-opt` shows that the platform does not support native compilation. No child Emacs is started for it. |
| dired | Windows has no `ls`. Emacs uses the built-in `ls-lisp` emulation, which supports `-alh`. |
| Fonts and size | JetBrains Mono, then Consolas, is used for `default`, `fixed-pitch`, `fixed-pitch-serif` and `variable-pitch`. The Windows font size is set separately to 120. |
| Completion | `completion-at-point` (C-M-i) shows its candidates in the minibuffer. The C-n/C-p menu from `tuned-completion` is a posframe child frame on a graphical display (an overlay in a terminal), so it works the same on Windows. `cape-dabbrev` scans only the current buffer, and skips Chinese words and buffers over 200,000 characters. |
| macOS only | The macism input-source switch (started asynchronously), `s-x` and the UK keyboard Option-3 fix are skipped on Windows. |
| Search and fzf | `SPC *`, `SPC s p` and `SPC p s` need `rg` (ripgrep): install it with `winget install BurntSushi.ripgrep.MSVC`. eshell's fzf integration uses `consult-fd` when `fd` exists, otherwise `consult-find`. |
| Org shell blocks | `sh` and `bash` blocks run under Git's bash, the same one `tuned upgrade` uses, so blocks written for bash work. Other languages run as before. |
| Machine-specific paths | Put links, note folders and similar paths in `~/.emacs-profiles/local.el`. Keep that file out of the repository. |

## Troubleshooting

**`Cannot start PROGRAM: Spawning child process: Exec format error`.** Windows
could not start the file that the name resolved to. The message names it, and
`(executable-find "PROGRAM")` in `M-:` shows the same path. Typical causes:

- A Unix script (a file with no extension that starts with `#!`) found on PATH
  before the `.exe`. `tuned-async-start` runs such a script through Git's bash,
  so install Git for Windows if the message says bash is missing.
- A `.cmd` or `.bat` file, which Emacs usually cannot start directly. Put the `.exe`
  first on PATH, or call the program through its full `.exe` path.
- An `.exe` built for another architecture.

To see the search order that Emacs uses, evaluate this in `M-:` or in the
`*scratch*` buffer:

```elisp
(list invocation-name invocation-directory (exec-suffixes)
      (executable-find "sh") (executable-find "bash") (executable-find "git"))
```

**`/usr/bin/env: command not found` in eshell or `M-x shell`.** The script's
first line is `#!/usr/bin/env bash`. A Windows Emacs starts a script itself,
without Git Bash, and Windows has no `/usr/bin/env`. Run the CLI through
bash, which is on PATH with Git for Windows:

```bash
bash tuned-emacs/bin/tuned sync        # in eshell, or any Emacs shell
bash tuned-emacs/bin/tuned test async  # likewise
```

Do not run it as `tuned-emacs/bin/tuned` from eshell. `M-x tuned-upgrade`
already uses bash, so it does not need this.

## Tests

Three layers check the Windows code:

- `tests/tuned-async-windows-platform-tests.el` (the Windows OS branches, not
  the window policy in `tuned-windows`) runs on every platform. It stubs
  `tuned-async-windows-p` and the Windows lookups (`executable-find`, the
  bash search), so the branch logic is checked on macOS and Linux.
- `bin/tuned test` runs the quick tier. Its paths can contain spaces; the
  suites were checked from a copy under a folder with a space in its name.
- `.github/workflows/tuned-emacs-windows.yml` sets `TUNED_ALLOW_UNSIGNED=1`
  for its setup step, so GNU ELPA packages are installed without signature
  checks there. Do not use that setting on a machine you keep.
- `.github/workflows/tuned-emacs-windows.yml` runs the quick tier on
  `windows-latest` with the GNU Emacs build above and Git Bash. It is the only
  check that starts a real Windows Emacs. Its first runs may still show
  setup problems that a local run cannot, so read its log when it fails.

## Line endings

The `.gitattributes` file at the repository root keeps text files as LF on Windows too. Git for Windows converts files to CRLF by default, which makes the bash scripts in the `justfile` fail with `\r: command not found`, and adds a trailing `\r` to the commit read from `crafted.lock`.

A clone made before `.gitattributes` existed keeps CRLF endings. If the working tree has no uncommitted changes, renormalise it with:

```bash
git rm -r -q --cached . && git reset --hard
```

## Not yet verified on real Windows

The installation flow was tested on macOS, with a temporary `HOME`. It covered moving the old configuration aside, writing the stubs, installing packages and running a second time. These steps have only been checked on Windows itself and still need confirmation:

- setting the user `HOME` variable (`powershell.exe` and `setx`);
- path conversion with `cygpath`;
- whether the official Emacs package includes the gnutls DLLs that HTTPS needs for package installation.

Watch the output of these steps the first time you run setup on Windows.
