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
| `help` | A `help-mode` buffer such as `*Help*` |
| `messages` | The `*Messages*` buffer |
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

## Reusable view windows

`tuned-windows-reusable-roles` lists the roles whose windows any task may
reuse.  The default is `(help lookup messages)`: `*Help*`, a
`*lookup: topic*` page and `*Messages*` are views the user can afford to
lose.  A buffer tries its own role first, then these; a help or lookup buffer
tries a source-code window before them, while `*Messages*` reuses a view
window and never takes a source window on its own.  Removing a role from
the list protects its windows again.

This is what makes symbol help and man pages share a window: both prefer a
source window, then whichever of Help, Lookup or Messages is most recent,
instead of each opening a window of its own.  Scratch is a source window,
so it is in the same pool.

The split direction comes from `tuned-windows-directions`: Git status,
Git show, Dired, the preview, lookup, help, messages, jobs and the
monitors split to the right, and eshell below.  A role that is absent
from the alist uses `split-window-sensibly`.

A special window is never replaced by another special buffer.  If the frame
has no free window, a new window is created; the other special buffers keep
their buffers.

## Cursor after a window switch

On some GUI builds the cursor is not repainted immediately after a
window switch; it looks missing until the next `j`/`k` or other command
causes a redraw.  While `tuned-windows-refresh-on-selection` is non-nil
(the default), a function on `window-selection-change-functions`
schedules a zero-delay timer; the timer calls `force-window-update` and
refreshes Evil's cursor type.  The timing matters: the selection hook runs
during redisplay, and calling `force-window-update` there makes Emacs
redisplay again and run the hook again.  A trace of that mistake showed
89,761 redisplay frames in twelve seconds.  The timer runs after
redisplay, so the redraw happens once.

If the cursor still disappears, `M-x tuned-windows-cursor-state` prints
one line with the buffer, `cursor-type`,
`cursor-in-non-selected-windows`, whether point is visible in the window,
the Evil state and the blink state.  Run it while the cursor is missing:
a nil `cursor-type` means it is not drawn, a nil `point-visible` means it
is outside the window, and neither means the redisplay is late.  Set
`tuned-windows-refresh-on-selection` to nil to test whether the extra
redraw is involved.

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
- `tuned-lookup` passes one explicit action to both `describe-symbol` (as
  `display-buffer-overriding-action`) and `pop-to-buffer`.  The default
  policy already treats help, lookup and `*Messages*` as reusable and
  prefers a source window, so symbol help and man pages share the user's
  source-code window (scratch included) and never take the Git status,
  Dired, tagbar or eshell window.  The action works even when the global
  mode is off.
- `tuned-jobs` opens its list and logs in the `jobs` role.  The native
  compile and package install monitors open in the `monitor` role at once
  when the user starts them, and never replace another special window.
- The tagbar opens its own dedicated side window; the policy never reuses it.

## Tests

`tests/tuned-windows-tests.el` covers the roles, source-window reuse, the
isolation of Git status, eshell, Dired, lookup, help, messages, jobs and
monitor windows, a lookup reusing a source window, Help/Lookup/Messages
sharing a window, dedicated windows, the same-window request of a source
buffer, the eshell split direction, the selection redraw and cursor
report, and the `display-buffer` entry installed by the mode.
`tests/tuned-dired-tests.el` covers the Dired paths that use the policy;
`tests/tuned-lookup-tests.el` checks that a page asks for the action.
