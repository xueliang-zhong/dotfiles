# Window coordinator: `lisp/tuned-windows.el`

`tuned-windows` gives the windows of Git status, Dired, the tagbar and
eshell to their own buffers.  Everything else -- source files, Help, lookup
pages, `*Messages*`, the task list, the monitors, the Dired preview and the
commit view -- may reuse any window that is not reserved.  A recent file
opened from the home screen replaces it; a quick link gets a new window
unless a window already shows that buffer.

## Roles

Every buffer gets a role:

| Role | Buffer | Kept by default |
| --- | --- | --- |
| `source` | A file, `*scratch*`, or a buffer in `prog-mode`, `text-mode` or `conf-mode` | No |
| `git-status` | A `tuned-git-status-mode` buffer (`*git-status: repo*`) | Yes |
| `git-show` | A `tuned-git-show-mode` commit view | No |
| `dired` | A `tuned-dired-mode` or `dired-mode` buffer | Yes |
| `preview` | The `*tuned-dired-preview*` buffer | No |
| `tagbar` | The `*Tagbar*` sidebar | Yes |
| `eshell` | An eshell buffer | Yes |
| `lookup` | A `tuned-lookup-mode` man page (`*lookup: topic*`) | No |
| `help` | A `help-mode` buffer such as `*Help*` | No |
| `messages` | The `*Messages*` buffer | No |
| `jobs` | The `*Tuned Jobs*` list and a task log | No |
| `monitor` | A native-compile or package-install monitor | No |
| `home` | The `*Tuned Emacs*` home screen | No |
| major mode | Any other special buffer | No |

`tuned-windows-buffer-role` returns the role of a buffer,
`tuned-windows-window-role` the role of the buffer in a window, and
`tuned-windows-source-buffer-p` / `tuned-windows-source-window-p` answer the
common questions about editing buffers.

## Respected roles

`tuned-windows-respected-roles` is the list the user can change.  Its
default is:

```elisp
(git-status dired tagbar eshell)
```

A window whose role is in the list is never reused for another role, and a
buffer of the same role may reuse it: a status for another repository reuses
the status window, and another Dired listing reuses the Dired window.  These
windows therefore respect each other; any of them may still reuse a window
that is not in the list.

Every window not in the list is reusable, with one exception: the only
window showing a source buffer is never reused for a special view.  The view
splits beside it instead, so a special buffer can never hide the user's only
editing window.  When another source window exists, it can still be reused.

To keep Help, the task list, a monitor or a source window as well, add its
role:

```elisp
(setq tuned-windows-respected-roles
      '(git-status dired tagbar eshell help jobs))
```

The roles that may be added are the symbols in the table above: `source`,
`git-status`, `git-show`, `dired`, `preview`, `tagbar`, `eshell`, `lookup`,
`help`, `messages`, `jobs`, `monitor`, `home`, or a major mode symbol.

The home screen is a launch pad with two kinds of link.  A recent file is a
destination and enters directly, replacing the home window.  A quick link is
a tool and opens in a new window beside the home screen; if a window already
shows that tool's buffer, that window is reused instead.  A quick link never
takes an unrelated window, such as an open Help or source window.

`tuned-windows-replaceable-roles` lists roles whose *selected* window another
buffer may take; it is empty by default, because the home screen is not in
it.  Add a role to that list to let a buffer opened from it replace its
selected window.  A role that is also in `tuned-windows-respected-roles` is
never replaced this way.

## Choosing a window

When a window must be chosen for a buffer:

1. A window already showing the buffer is reused.
2. When the selected window is the home screen, a quick link uses this rule
   only: it opens a new window rather than taking an unrelated one.  A
   recent file is a source buffer and enters the selected window instead.
3. Otherwise the most recently used window the buffer's role may reuse is
   used.  A respected role may reuse a window of its own role; every role may
   reuse a window whose role is not in `tuned-windows-respected-roles`.
4. When no window qualifies, a new one is split off the source area: the
   selected source window, else the most recently used source window, else a
   non-side window, else the frame root.

The selected window, side windows (`window-side`) and dedicated windows are
never reused for another buffer, except that a selected window showing a
role in `tuned-windows-replaceable-roles` is replaced.  The default list is
empty.  The side and dedicated rule is also what keeps the tagbar sidebar in
place, since it opens in a dedicated side window.

The split direction comes from `tuned-windows-directions`: Git status, Git
show, Dired, the preview, lookup, help, messages, jobs and the monitors split
to the right, and eshell below.  A role that is absent from the alist uses
`split-window-sensibly`.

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

A source or home buffer keeps a same-window request.  `switch-to-buffer`
(and thus `find-file`) still replaces the selected window when
`switch-to-buffer-obey-display-actions` is on, because the user asked for
that window; `SPC b h` replaces the current view the same way.  A recent
file opened from the home screen enters that window directly.  A special
buffer opened from the home screen is the exception: it splits even when
the command asked for the selected window, so the tool gets a window of its
own.  Any other special buffer ignores the request: that is how eshell gets
its own window instead of the selected Git status window.

Disable the mode with `(tuned-windows-mode -1)` in your `config.el` to get
Emacs's default window choices.

## Commands

`tuned-windows-display-buffer` shows a buffer with the policy, without
selecting its window unless asked; `tuned-windows-target-window` returns the
window without showing the buffer.  `tuned-windows-new-window` creates a
window beside the source area and marks it with the `tuned-windows--created`
window parameter.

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
  `tuned-windows-new-window` to open a file or show a preview.  It asks for
  the `(source preview)` or `(source)` roles, so a file prefers an editing
  window.  The Dired window is respected; the preview is not, so selecting it
  (or opening the file from Dired) can replace it.
- `tuned-git-status-visit` (`RET` in the status buffer) shows the file with
  `display-buffer-overriding-action '(tuned-windows-display-buffer-action
  (inhibit-same-window . t))`, so the status window is kept.
- `eshell` and `find-file-other-window` go through `display-buffer`, so the
  global mode already places them.  `xueliang-eshell-popup` (F5) no longer
  splits by hand.
- `tuned-lookup` passes one explicit action to both `describe-symbol` (as
  `display-buffer-overriding-action`) and `pop-to-buffer`.  Help and man
  pages reuse a window that is not respected, so they never take the Git
  status, Dired, tagbar or eshell window.  The action works even when the
  global mode is off.
- `tuned-jobs` opens its list and logs through the policy, and the native
  compile, package install and tuned-eln-opt reports do the same.  None of
  them is respected by default, so they may share a window; opened from the
  home screen, they get a new window unless they are already visible.
- The home screen itself is a `home` role.  It is not respected and it keeps
  a same-window request, so returning to it replaces the current view.  A
  recent file opened from it uses `find-file`, so it replaces the home
  window; the policy splits for the quick-link commands.
- The tagbar opens its own dedicated side window; the policy never reuses it.

## Tests

`tests/tuned-windows-tests.el` covers the roles, source-window reuse, the
isolation of Git status, Dired, tagbar and eshell, reuse of the other roles,
a custom respected-role list, dedicated windows, the same-window request of
a source buffer and of the home screen, a recent file replacing the home
window, a quick link splitting a new window or reusing one that already
shows the target, the eshell split direction, the selection redraw and
cursor report, and the `display-buffer` entry installed by the mode.
`tests/tuned-dired-tests.el` covers the Dired paths that use the policy;
`tests/tuned-lookup-tests.el` checks that a page asks for the action.
