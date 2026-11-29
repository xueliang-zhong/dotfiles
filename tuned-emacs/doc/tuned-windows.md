# Window coordinator: `lisp/tuned-windows.el`

`tuned-windows` is one display policy for the buffers that are not source
files.  It keeps Git status, Dired, the tagbar, the Dired preview and eshell
from taking each other's windows, and makes a source file reuse a source-code
window instead of a special one.

## Roles

Every buffer gets a role:

| Role | Buffer |
| --- | --- |
| `source` | A file, `*scratch*`, or a buffer in `prog-mode`, `text-mode` or `conf-mode` |
| `git-status` | A `tuned-git-status-mode` buffer (`*git-status: repo*`) |
| `git-show` | A `tuned-git-show-mode` commit view |
| `dired` | A `tuned-dired-mode` or `dired-mode` buffer |
| `preview` | The `*tuned-dired-preview*` buffer |
| `tagbar` | The `*Tagbar*` sidebar |
| `eshell` | An eshell buffer |
| `lookup` | A `tuned-lookup-mode` man page (`*lookup: topic*`) |
| `jobs` | The `*Tuned Jobs*` list and a task log |
| `monitor` | A native-compile or package-install monitor |
| `special` / major mode | Any other special buffer |

`tuned-windows-buffer-role` returns the role of a buffer,
`tuned-windows-window-role` the role of the buffer in a window, and
`tuned-windows-source-buffer-p` / `tuned-windows-source-window-p` answer the
common questions about editing buffers.

## The policy

When a window must be chosen for a buffer:

1. A window already showing the buffer is reused.
2. Otherwise a buffer reuses the most recently used window of an allowed
   role.  A source buffer may reuse a `source` window; a special buffer only
   a window of its own role.
3. When no window qualifies, a new one is split off the source area: the
   selected source window, else the most recently used source window, else a
   non-side window, else the frame root.

The selected window, side windows (`window-side`) and dedicated windows are
never reused for another buffer.  That is what keeps the tagbar sidebar in
place.

The split direction comes from `tuned-windows-directions`: Git status,
Git show, Dired, the preview, lookup, jobs and the monitors split to the
right, and eshell below.  A role that is absent from the alist uses
`split-window-sensibly`.

A special window is never replaced by another special buffer.  If the frame
has no free window, a new window is created; the other special buffers keep
their buffers.

## `tuned-windows-mode`

`tuned-windows-mode` is a global minor mode, enabled by `init.el`.  It
installs one entry in `display-buffer-alist` for the roles above.  Every
`display-buffer` call for one of those buffers then follows the policy,
including the `pop-to-buffer` inside eshell and `find-file-other-window`.

A source buffer keeps a same-window request.  `switch-to-buffer` (and thus
`find-file`) still replaces the selected window when
`switch-to-buffer-obey-display-actions` is on, because the user asked for
that window.  A special buffer never keeps the request: that is how eshell
gets its own window instead of the selected Git status window.

Disable the mode with `(tuned-windows-mode -1)` in your `config.el` to get
Emacs's default window choices.

## Commands

`tuned-windows-display-buffer` shows a buffer with the policy, without
selecting its window unless asked; `tuned-windows-target-window` returns the
window without showing the buffer.  Both take optional roles to widen or
narrow reuse.  `tuned-windows-new-window` creates a window beside the source
area and marks it with the `tuned-windows--created` window parameter.

| Function | Use |
| --- | --- |
| `tuned-windows-buffer-role` | Role of a buffer |
| `tuned-windows-window-role` | Role of a window's buffer |
| `tuned-windows-source-buffer-p` | Is this an editing buffer? |
| `tuned-windows-source-window-p` | Is this a reusable source window? |
| `tuned-windows-reusable-window` | A window already suitable for a buffer |
| `tuned-windows-new-window` | A new window beside the source area |
| `tuned-windows-target-window` | The window a buffer should use |
| `tuned-windows-display-buffer` | Show a buffer with the policy |

## Integration

- `tuned-dired` uses `tuned-windows-reusable-window` and
  `tuned-windows-new-window` to open a file in a source window and to show a
  preview.  Opening a file may reuse a preview window, because selecting the
  preview is what replaces it with the file.
- `tuned-git-status-visit` (`RET` in the status buffer) shows the file in a
  source window with
  `display-buffer-overriding-action '(tuned-windows-display-buffer-action
  (inhibit-same-window . t))`, so the status window is kept.
- `eshell` and `find-file-other-window` go through `display-buffer`, so the
  global mode already places them.  `xueliang-eshell-popup` (F5) no longer
  splits by hand.
- `tuned-lookup` shows its man page with
  `pop-to-buffer` and an explicit
  `(tuned-windows-display-buffer-action)` action, so a page opens in a
  `lookup` window even when the global mode is off.  A second page reuses
  that window; a page never takes the Git status, Dired, tagbar or eshell
  window.
- `tuned-jobs` opens its list and logs in the `jobs` role.  The native
  compile and package install monitors open in the `monitor` role at once
  when the user starts them, and never replace another special window.
- The tagbar opens its own dedicated side window; the policy never reuses it.

## Tests

`tests/tuned-windows-tests.el` covers the roles, source-window reuse, the
isolation of Git status, eshell, Dired, lookup, jobs and monitor windows,
dedicated windows, the same-window request of a source buffer, the eshell
split direction, and the `display-buffer` entry installed by the mode.
`tests/tuned-dired-tests.el` covers the Dired paths that use the policy;
`tests/tuned-lookup-tests.el` checks that a page asks for the action.
