# Lisp modules

The modules in `lisp/` are loaded with `require` through the fault-isolation
wrapper `tuned-load-module` (see [recovery.md](recovery.md)). Some of them,
such as `tuned-async`, `tuned-spinner` and `tuned-git-status`, can be installed
without the rest of this layer. `tuned-key-bindings` and the user's `config.el` depend on `tuned-dotfiles` and on each other, so they are part of the layer, not standalone packages.

## Key bindings: `lisp/tuned-key-bindings.el`

Recreates the Spacemacs key habits that Crafted does not provide:

- The SPC tree (groups such as `b`, `f`, `g`, `j`, `p`, `q`, `r`, `s`, `t`, `w`) and `M-m`.
- `SPC i s` lists the snippets for the current mode; `SPC i S` creates one. The keys match Spacemacs' auto-completion layer.
- `,` and `SPC m` are the major-mode leaders. They work in Org and Emacs Lisp.
- `fd` leaves insert state, evil-surround is on, and `SPC 1` to `SPC 9` select windows.
- `SPC b h` shows the home screen (`lisp/tuned-home.el`), which replaces Crafted's splash screen. It shows the greeting `Welcome to Tuned Emacs`, the recent files (keys `1` to `9` open them directly, replacing the home window), `To start:` links to a file, the home directory and the tuned-emacs folder, four quick links to the distribution's own tools (`[A] Async` opens `*Tuned Jobs*`, `[D] Doctor` opens the health report, `[E] Eln-opt` opens the native compilation report and `[P] Profiling` opens the Perfetto trace folder) and the startup time; `g` redraws it. A quick link opens a new window beside the home screen, or reuses a window that already shows the same buffer; it never takes an unrelated window.
- `SPC q r` restarts Emacs. The restart returns to the current file and point, and a dired buffer returns to its directory. From a temporary buffer with no file, it returns to the home buffer. The state is kept in `tuned-restart-place.eld` under `user-emacs-directory` and is used once; cancelling a restart deletes it.
- It creates `tuned-leader-map`, which the user's `config.el` extends.

It loads before the user's `config.el`, so personal bindings override these defaults (for example `SPC SPC` and `SPC x`).

## Completion menu: `lisp/tuned-completion.el`

A Vim-like in-buffer completion that does not use a CAPF popup or `completion-at-point`. Evil's C-n/C-p insert and cycle candidates; TAB cycles while the menu is open (otherwise it runs `tuned-completion-tab-fallback`), RET accepts without a newline, and Up/Down work like C-p/C-n. An idle timer opens the menu in preview mode after `tuned-completion-auto-prefix` characters; preview never changes the buffer, and typing filters the cached candidates.

Candidates come from a scan bounded by `tuned-completion-auto-window` characters (200,000 by default) and `tuned-completion-auto-limit` matches (50), nearest first, and forward when the preceding text has too few. A manual C-n/C-p scans the whole accessible buffer. Other visible windows add up to `tuned-completion-other-windows-limit` (20) words from their visible regions, so a long word in another split is available without reading that whole file; `tuned-completion-other-windows` turns this off. The scan stops at `tuned-completion-time-limit` (20 ms), and underscores belong to the word even where the syntax table calls them punctuation, so `ARM_All_Applications` completes as one token.

On a graphical display the menu is a posframe child frame, anchored at the word's first character so it does not shift while typing and floating over the text (an inline overlay would push the lines below it down). A terminal uses an inline overlay; `tuned-completion-renderer` forces `posframe` or `overlay`. The overlay keeps the cursor on the typed text with the `cursor` text property.

`tuned-completion-mode` is global and off by default. It installs the auto-preview hook and swaps `evil-complete-next-func`/`evil-complete-previous-func`; disabling it restores Evil's originals. The author's `configs/xueliang-config.el` enables it, binds Evil insert-state TAB to `tuned-completion-tab`, sets the fallback to `xueliang-tab-indent` (two spaces), and sets the pre-TAB hook to `xueliang-org-tempo-expand` so `<s` + TAB still expands. Tests are in `tests/tuned-completion-tests.el`.

## Git core and views: `lisp/tuned-git-core.el` and `lisp/tuned-git-show.el`

The Git feature is split by what each part knows:

- `tuned-git-core` parses porcelain and diff output, builds the Git command lines, runs the per-repository write queue and looks up small configuration values. It draws nothing, so it is the easiest part to test.
- `tuned-git-show` owns the faces, turns a diff into foldable hunks, and draws the asynchronous commit view (`git show`).
- `tuned-git-status` draws the status buffer, owns its mode and keys, and keeps the visible buffer fresh. It depends on the two modules above; the G commands depend only on `tuned-git-show`.

The status view registers its refresh function with the core, so a `Gwrite` or `Gcommit` can queue its write and have the status refreshed when the queue drains, without `tuned-git-commands` loading the status module.

## Asynchronous Git status: `lisp/tuned-git-status.el`

A status summary that does not call Magit. It shows `Head:`, untracked files, unstaged changes, staged changes (with hunks under each file) and the ten most recent commits, in the same order as `magit-status`.

**Auto-refresh.** While the status window is visible, changes in the work tree refresh it without `g`. The watcher uses `file-notify`. macOS and Linux do not watch recursively, so the root, `.git`, and every directory containing a tracked or untracked file are watched separately. Lock files, editor backups and `.git` entries that do not affect status (objects, logs) are ignored. Changes are merged, and the refresh runs 0.5 seconds after the last change (`tuned-git-status-refresh-delay`). Auto-refresh is skipped while the window is hidden or the Git queue is busy, and `tuned-git-status-auto-refresh` turns it off. It has been tested in a GUI Emacs on macOS; the inotify path on Linux is not yet tested.

**Loader.** On first load, the mode line's leftmost slot and the centre of the window both show a spinner. The centre one is an overlay `before-string` at the start of the buffer and does not change the text. A status that is ready within 0.1 seconds shows no spinner. Later refreshes keep the old content on screen and replace it when the new content is ready, so there is no blank frame or `Loading...` flash. If a slow operation shows the loader, the label changes to `Refreshing` in the mode line and disappears when the render finishes.

**Keys.** The buffer is read-only. `g` refreshes, `q` quits, and `SPC g g` opens it. Folding works as in Magit: file diffs start collapsed, `TAB` toggles the file or hunk under point, and `S-TAB` toggles all file diffs.

- `s` stages the hunk, file or section at point; `u` unstages; `X` discards (with a `y/n` prompt; this also deletes untracked files); `S` and `U` stage and unstage everything.
- `p` opens a push menu, drawn with `set-transient-map` and which-key, with the target ref in the label. `p` pushes to the push remote, `u` to the upstream, and `e` to another remote, chosen in the minibuffer.
- `C-c C-k` (`tuned-git-status-cancel`, also usable from any file of the repository) stops the running push, pull, fetch or other write, for example when the remote cannot be reached. Git and its `ssh` helper get SIGTERM, so Git removes its lock files, and are killed only if they ignore it for two seconds. The next queued write then starts; `C-u C-c C-k` drops the waiting ones too. The status refreshes once the process has gone.
- Every write operation of a repository goes through one queue, keyed by the repository root (`tuned-git-core-queue-key`), and `Gwrite`/`Gcommit` join the same queue. One Git write per repository runs at a time, so `s s s` runs in order and a `Gwrite` waits for a running pull instead of failing on `.git/index.lock`. The loader appears only if an operation takes longer than `tuned-spinner-show-delay` (0.1 s).
- The loader sits in the mode line, not the header line. A header line that appears and disappears moves the whole buffer by a line; the mode line stays put, so a slow push does not shift the window. It is at the far left, because `mode-line-process` is cut off when a split window is narrow.
- After the queue drains, the status is refreshed once, silently.
- After `s` or `u`, point stays on the same file or hunk. Hunks are matched by content, so renumbering does not move point. If the target disappears, point goes to the nearest heading.
- With no HEAD commit, `u` falls back to `git rm --cached`. Failures are reported with `message`, so Git's output is not swallowed. A push without an upstream reports Git's own hint.
- `RET` opens a file on a file line, jumps to the hunk's line on a hunk, and shows the commit on a commit line.
- The commit view is asynchronous too: it opens at once with the hash and a spinner, and fills in the diff when `git show` returns. Opening the same commit again discards the older result.

Headings, status, file names, hashes, branch and tag names, and diff lines use the theme's `font-lock` and `diff-mode` colours.

## Git commands: `lisp/tuned-git-commands.el`

Commands in the style of vim-fugitive:

- `Gstatus` (`:Gstatus`) opens the status buffer.
- `Gblame` (`SPC g b`, or `:Gblame`) opens a blame column beside the current file. Each source line has its commit, author and date. Commit hashes use different colours, and uncommitted lines are dimmed. The column scrolls with the source window and highlights the current line. It is an ordinary window, so `C-w C-w` moves into it, and `:only`, `C-w c` and `:x` close it. `git blame` runs in the background: the window opens at once with placeholder lines matching the source line count, so scrolling and point stay aligned. The loader is shown in the mode line and, while the window is still empty, at its centre. Errors are written in place without moving the placeholders. `RET` shows the commit on the line, `g` refreshes and `q` closes.
- `Gwrite` (`:Gwrite`) stages the current file.
- `Gcommit` (`:Gcommit`) commits the current file with the message `Update <file name>`.

`Gwrite` and `Gcommit` queue their `git` command on the repository, the same queue the status buffer uses for staging, push and pull, then the queue's drain refreshes that repository's status buffer. Failures are shown with `message`. A slow pre-commit hook therefore does not block Emacs, the two cannot race over `.git/index.lock`, a `Gwrite` before a `Gcommit` always runs first, and the commands do not depend on evil.

## Shared async layer: `lisp/tuned-async.el`

The status, GBlame, commit view and G commands each used to have their own `make-process`, sentinel, output buffer and stale-result check. They now all use `tuned-async-run`:

```elisp
(tuned-async-run
 :command '("git" "blame" "--line-porcelain" "--" "init.el")
 :directory root
 :slot 'blame                          ; per-buffer slot: a new request cancels the old one
 :stdin patch                          ; optional: written to standard input
 :on-done (lambda (output code) ...))  ; called in the owner buffer
```

Killing the owner buffer kills its process, and changing major mode does not lose ownership. `:owner nil` is for commands that should outlive their buffer, such as the `Gcommit` hook. `tuned-async-enqueue` is a serial queue: one job at a time, and when a job fails the next command is tried. A cons queue key is shared by every buffer that passes it, and a job may set its own `:owner` (or `nil`); the status buffer and the G commands use one key per repository. Status uses it for `s`, `u`, `X`, push, fetch, pull, `Gwrite` and `Gcommit`.

See [tuned-git-write-queue.md](tuned-git-write-queue.md) for the repository queue, and [tuned-async.md](tuned-async.md) for the design of the async layer.

`tuned-async` runs processes and draws nothing. A caller that shows a loader requires `tuned-spinner` as well; the process layer no longer loads the UI layer on its behalf.

## Org source blocks: `lisp/tuned-org-babel-async.el`

`:async yes` on a source block runs it in the background, and `C-c C-c` returns at once. Without the header argument, blocks run synchronously as before. Blocks with `:session` cannot run asynchronously, so they run synchronously with a message.

The background path asks for confirmation exactly as org does (`org-confirm-babel-evaluate`) and honours `:eval no`, so a file cannot run a shell block just by asking for `:async yes`. It does not need shell in `org-babel-load-languages`: a block without `:results` counts as output, which is ob-shell's default, even before ob-shell is loaded.

Output has two stages, so long output does not slow editing:

- While running, all output goes to `*Org Babel Output: file:line*`. Below the block only the last `tuned-org-babel-live-lines` (default 20) lines are shown.
- After the run, the result written to the file is the first `tuned-org-babel-result-lines` (default 200) lines, followed by a note. The full output stays in the output buffer.

The result location is a marker, so text edited above it while the block runs does not misplace the result. If the block is deleted, the result stays only in the output buffer. `C-c C-k` cancels the block at point and keeps the output so far. Running the block again cancels the run in progress. `:timeout SECONDS` stops the process after the timeout.

A running block shows a spinner on its `#+RESULTS:` line (an overlay, so the file is not changed). The mode line shows `●·· 2 blocks running`, so a background job is visible even when its block is off screen.

Blocks run in parallel and are not queued. Blocks that depend on each other must be ordered by hand.

`tuned-async.el` gained two options for this: `:on-output` (called for each chunk of output) and `:timeout` (kills the process and exits with 124, as coreutils `timeout` does).

## Consult spinner: `lisp/tuned-consult-spinner.el`

Asynchronous consult lists such as `consult-ripgrep` and `consult-find` show a status character before the prompt: `*` while running and `:` when done. This module replaces the running character with a pulsing dot (`·` `•` `●` `•`, one frame every 0.15 s, a 0.6 s cycle; `. o O o` when the font cannot draw dots). The frames come from `tuned-spinner.el`. The width does not change, so typed text does not move. It wraps `consult--async-indicator`, so only asynchronous lists are affected.

## Languages: `lisp/tuned-languages.el`

Emacs's own tree-sitter modes replace the classic regexp-based modes for
syntax highlighting, indentation and imenu. The module has no language
server and no key bindings.

A classic mode is mapped to its tree-sitter version only when the grammar
is already installed and the mode is selected by
`tuned-languages-enabled-modes` (default `t`). A missing grammar therefore
leaves the classic mode in place: opening a file never prompts, never builds
anything, and never blocks a batch run. The module also pins
`treesit-auto-install-grammar` to `never` and `treesit-enabled-modes` to
nil, so Emacs's own lazy installation cannot reintroduce the prompt.

`M-x tuned-languages-install-grammars` builds every missing catalog grammar
in a child Emacs; a prefix argument installs one language. The command
returns at once, and when the child ends the new grammars are mapped for
files opened afterwards. `M-x tuned-languages-enable`,
`tuned-languages-disable` and `tuned-languages-toggle` change the mapping at
runtime. See [tuned-languages.md](tuned-languages.md).

## Tagbar sidebar: `lisp/tuned-tagbar.el`

`F8` opens a Tagbar-like sidebar: a dedicated side window on the right that lists the imenu tags of the buffer in the watched window, grouped into sections such as Functions and Variables.

- The candidates, sections and faces come from `consult-imenu` (`consult-imenu--items`); `consult-imenu--jump` performs the jump. Any mode with an imenu backend works, including Org headings. Sections and tags get a type icon: functions, variables, macros, types, packages and more, drawn from the Nerd Font (`tuned-tagbar-nerd-font`) when it is available and from Unicode symbols otherwise.
- `RET` or `mouse-1` jumps, `n`/`p` preview the next/previous tag while keeping the tagbar selected, `TAB` folds a section, `g` refreshes and `q` closes. `C-.` runs `embark-act` on the bare tag name (`tuned-tagbar--embark-target`).
- The list rebuilds after 0.3 s of idle editing, at once on save or revert, and when the watched window switches buffers. The tag enclosing point is highlighted and kept visible.
- The watched window is the one selected when the tagbar opens. Focus never moves when the sidebar opens, refreshes or follows point.

Details: [tuned-tagbar.md](tuned-tagbar.md).

## Window coordinator: `lisp/tuned-windows.el`

One display policy for the buffers that are not source files. `tuned-windows-mode` is a global minor mode, enabled by `init.el`, that installs one `display-buffer-alist` entry.

- Every buffer has a role: `source`, `git-status`, `git-show`, `dired`, `preview`, `tagbar`, `eshell`, `lookup`, `help`, `messages`, `jobs`, `monitor` or `home`. `tuned-windows-respected-roles` lists the roles that keep their windows; it defaults to `(git-status dired tagbar eshell)`. A window of one of those roles may only be reused by the same role, and every other window is reusable. The home screen is a launch pad that keeps its own window: a buffer opened from it gets a new window unless a window already shows that buffer, and it never takes an unrelated window. `tuned-windows-replaceable-roles` (default empty) lists roles whose selected window may instead be replaced.
- When no reusable window exists, a new window is split off the source area in the direction `tuned-windows-directions` gives. Side and dedicated windows are never reused, so the tagbar keeps its place.
- A source or home buffer keeps a same-window request, so `switch-to-buffer`, `find-file` and `SPC b h` still replace the selected window. Any other special buffer ignores it: eshell does not land in the selected Git status.
- The modules call the same policy directly: `tuned-dired` opens files and previews with `tuned-windows-reusable-window` and `tuned-windows-new-window`, `tuned-git-status-visit` opens the file in a source window, `tuned-lookup` passes the action to `pop-to-buffer` for its `lookup` page, and `tuned-jobs` and `tuned-eln-opt` show their lists and reports with `tuned-windows-display-buffer`.

Details: [tuned-windows.md](tuned-windows.md).

## Job coordination: `lisp/tuned-jobs.el`

`tuned-async` runs a process; `tuned-jobs` remembers what it is for. A task is registered with a kind (`view`, `operation`, `maintenance` or `speculative`), a resource, a label and a cancel function. `tuned-jobs-policy` decides the rest: no window for an operation, silent success, one message on failure, a log kept for the last `tuned-jobs-history-size` tasks, a stall mark after 30 seconds without output.

- `SPC a j` opens `*Tuned Jobs*`: a dashboard with the counts, the queues and the child pool, then running and queued tasks apart from failures and recent successes. `k` cancels, `RET` shows the log, `g` refreshes; `M-x tuned-jobs-clear-history` forgets the finished tasks. A failure stays in the task list until the dashboard shows it. The home screen links to the same buffer.
- Git writes are registered as operations: success is silent, failures are messaged once and kept. A queued write can be cancelled before it starts.
- Network Git commands get `http.lowSpeedLimit`, `http.lowSpeedTime` and, without a user `GIT_SSH_COMMAND`, ssh keepalives, so an unreachable remote fails without a cancel.
- Lookup and Dired listings are views; native compile and package install are views with a `monitor` window role; tuned-eln-opt is maintenance and opens nothing. Unregistered `tuned-async-start` processes appear as speculative tasks while they run and are dropped when they end.
- The child Emacs pool API (`tuned-jobs-run-child`, `tuned-jobs-children`) exists; the three child producers do not use it yet, and retry is not bound.

Details: [tuned-jobs.md](tuned-jobs.md).

## Lookup: `lisp/tuned-lookup.el`

Evil's `K` calls `evil-lookup-func`; Evil's default is `woman`, which formats a man page inside Emacs synchronously and prompts for the topic. `tuned-lookup` replaces it with a lookup that takes the word at point (or the active region), never prompts and never blocks.

- A documented Emacs Lisp function, macro, variable or face opens `describe-symbol` at once. Anything else is fetched as a man page with `tuned-async-run`, in the background, with the shared mode-line spinner and a 10 s timeout.
- No window opens until the page arrives, so a word with no man page only prints one message. `tuned-lookup-man` forces the man page for a word that is also a symbol.
- The page is inserted into `*lookup: TOPIC*`, a read-only `special-mode` buffer; `Man-fontify-manpage` removes overstrikes and makes cross references buttons, and `g`/`q` refetch/quit.
- Help and man pages share one display action: they reuse any window that is not in `tuned-windows-respected-roles`, and never take the Git status, Dired, tagbar or eshell window.
- `man.el` loads with the first page. Its load-time `man -k apropos` probe is skipped by pre-binding `Man-man-k-flags`, so the first `K` does not freeze Emacs for seconds.
- A second `K` replaces the request in flight, and killing the source buffer cancels it.

Details: [tuned-lookup.md](tuned-lookup.md).

## Spell checking: `lisp/tuned-consult-spell.el`

A consult front-end over the ispell-compatible checker that is installed: `aspell`, `hunspell` or `ispell`. The list behaves like `consult-line`: results appear when the asynchronous scan finishes, typing narrows them, preview follows the selection, and `RET` jumps.

- `tuned-consult-spell` scans the whole buffer, including unsaved text; `tuned-consult-spell-region` scans the active region, widened to whole lines.
- The checker runs in list mode (`aspell list`, `hunspell -l`, `ispell -l`) through `tuned-async-run`. List mode reports words without positions, so the words are found again in the buffer in the order the checker printed them.
- The list is for navigation. Correct the word at point with `ispell-word` (`M-$`); list mode does not return suggestions.
- `tuned-consult-spell-doctor` reports the selected program, its path and version, and the install hints when nothing was found.
- Project-wide scans are intentionally not supported: one checker process per file is slow and the reconstructed positions become less reliable.

The module never uses a shell string: commands are argument lists, output is decoded as UTF-8, and a trailing CR from Windows output is removed before a word is used. Details: [tuned-consult-spell.md](tuned-consult-spell.md).

## Shared loader: `lisp/tuned-spinner.el`

The goal is a loader that is visible but does not move the screen. It has two layers.

**Kernel.** Only the clock and the frame counter. The caller decides where to draw. The commit view uses it to draw in an overlay on an empty buffer, so nothing is pushed aside.

```elisp
(tuned-spinner-start
 (lambda (text)                       ; text is nil when stopping; the callee clears it
   (overlay-put my-overlay 'display text))
 :limit 600)                          ; optional: at most 600 frames (one minute at 0.1 s)
```

**Mode-line slot.** For buffers that already have content: status refreshes and the write queue, GBlame and the package menu. It sits at the far left of the mode line, where a narrow split cannot cut it off. Inserting a line in the buffer would push the content down, so it is never placed in the buffer.

```elisp
(tuned-spinner-mode-line-install)              ; once, in the major mode
(tuned-spinner-mode-line-start "Pushing main") ; appears after 0.1 s
(tuned-spinner-mode-line-label "Refreshing")   ; change the label
(tuned-spinner-mode-line-stop)                 ; or (tuned-spinner-mode-line-stop "git blame failed: ...")
```

The following rules keep the window still; each has a test.

- **Frames use only glyphs from the mode line's own font.** A glyph missing from the font is borrowed from a fallback font, and on a GUI that can make the mode line taller, so the loader makes the window jump. In tests with JetBrains Mono, Braille characters and `▰` made the mode line grow from 23 to 24 pixels. The default `tuned-spinner-style` is `auto`: on a GUI, dots (`●··`, `·●·`, `··●`) are used only when `char-displayable-p` says the mode-line font can draw them, otherwise ASCII `[|] [/] [-] [\]`. In a terminal, dots are used only in a UTF-8 locale with single-width characters. Set `tuned-spinner-style` to `ascii` if the terminal font lacks dots.
- **Wait 0.1 s before showing, then keep the loader at least 0.3 s** (`tuned-spinner-show-delay`, `tuned-spinner-min-duration`). An operation that finishes before the delay never shows anything, and a very short one does not flash.
- **The slot only grows while busy.** Changing the label from `Pushing main to origin` to `Refreshing` pads with spaces, so the buffer name does not move. A new operation during the linger time reuses the same loader and only changes the label.
- **Colour, not size, makes it noticeable.** The dot uses the `tuned-spinner` face, which inherits the theme's keyword colour. While busy, the mode-line background is tinted 20% toward that colour (`tuned-spinner-tint`; set it to nil to turn this off). Box and height do not change, and terminals with fewer than 256 colours get no tint.
- **0.1 s per frame** (`tuned-spinner-interval`). It is visibly moving without flickering, and it sends half the redraw traffic of a 0.05 s interval over SSH.

Measured in a GUI Emacs with JetBrains Mono at 18 pt: from idle, through appearance, tinting, three frames and a label change, back to hidden, the mode line stayed 23 pixels tall, and the text height and `window-start` did not change.

## Package installation and child Emacs: `lisp/tuned-bootstrap.el`, `lisp/tuned-native-compile.el`, `lisp/tuned-package-install.el`

`init.el` is a manifest. The install path lives in `tuned-bootstrap`: it refreshes the archives only when a selected package is missing, fetches and checks packages in parallel (`tuned-package-fetch`), falls back to `package-install`, retries after rebuilding the keyring, and installs the Git packages from `tuned-vc-packages` and the user folder's `tuned-user-vc-packages`.

Every child Emacs is built by `tuned-async-child-command` in `tuned-async-evaluate.el`, so the `--batch --init-directory` and init-loading order exist once. `tuned-native-compile` owns the native-compilation queue, its monitor buffer and `tuned-async-native-compile`; it depends on the evaluator, not the other way round. `tuned-package-install` installs one package in a child Emacs and shows its progress in a monitor buffer.

## Autoloads: `lisp/tuned-autoloads.el`

The file is generated by `bin/tuned sync` from the `;;;###autoload` cookies in `lisp/`; install and sync run it. `init.el` loads the generated file instead of listing autoloads by hand. Do not edit it. Its standard generator preamble is replaced with the project's own header, so the file does not claim to be part of GNU Emacs.

## Health checks: `lisp/tuned-doctor.el`

`M-x tuned-doctor` shows one line per check in a `*tuned-doctor*` buffer;
`bin/tuned doctor` prints the same report and exits non-zero when one fails.
It covers the version and Emacs build, load steps isolated by `init.el`,
external programs and the ELPA keyring, the profile stubs, the user folder and
where it came from, old `xl-` names in `custom.el` and the savehist `history`,
stale `.elc` files and autoloads, the subr trampolines, drift from
`packages.lock`, and the last slow start. Warnings do not fail the command;
only `FAIL` does. A stale autoload file is a warning: the commands it already
lists keep working, and `tuned sync` refreshes it; only a missing file fails.

The buffer uses `tuned-doctor-mode`, a `special-mode` derivative with
font-lock keywords instead of plain text: the version heading, the `ok`,
`warn` and `FAIL` statuses, the check titles and the suggested commands each
have their own face, so a failure stands out at a glance. `g` runs the checks
again and redraws the buffer. The home screen's `Doctor` row opens it.

`tuned-emacs/packages.lock` records the external package versions the setup
expects; the profile's copy is read when the checkout has none. `bin/tuned
sync` checks it and reports drift, `tuned relock` accepts the installed
versions, and `tuned upgrade` snapshots the packages before it changes
anything. See [recovery.md](recovery.md).

## User settings: `configs/config.el` and `configs/xueliang-config.el`

The user folder holds the settings. `configs/config.el` and
`configs/packages.el` are the starting point copied into a new folder; they
start empty, with comments that explain where to begin.
`configs/xueliang-config.el` is the author's full configuration, grouped by
topic below, and `configs/xueliang-packages.el` lists the author's extra
packages: the same two files, filled in, behind a `xueliang-` prefix. A
profile installed with `TUNED_AUTHOR_CONFIG=1` sets `tuned-load-author-config`, and then
the author's files stand in for the user folder (see
`tuned-author-prefix`). `configs/xueliang-config.el` holds the logic
behind the author's bindings and settings, and it is byte-compiled with the
rest of the code. `configs/` is on `load-path`.

- Platform, paths and fonts. All text faces use the selected font. The theme is set here. A user folder's `local.el` loads first and holds machine-specific paths; it is not part of the distribution. The author's machine paths are set at the top of `configs/xueliang-config.el`.
- macOS UK keyboard: Option-3 should type `#`, but Emacs treats Option as Meta and receives `M-3`. In insert, replace and Emacs states, in the minibuffer (including evil's `:` and search prompts) and in isearch, Option-3 types `#`. In normal state `M-3` keeps its numeric-prefix meaning.
- Global settings: backups, recentf, which-key, indentation, long lines not wrapped, parent directories created on save.
- evil habits: `vs` and `sp`, `C-u` scrolls up, `*` searches the whole symbol, and IME switching.
- Completion: Crafted turns on vertico, consult and cape; the profile drops corfu from the selection, and this file adds only the changes. In-buffer completion is Emacs's `completion-at-point` (`C-M-i`), which Crafted routes through `consult-completion-in-region`, so the candidates appear in the minibuffer under vertico. Words complete through `tuned-completion-mode`; see the completion module section above. The author config enables it, binds TAB to `tuned-completion-tab`, and wires its fallback and Org template hook to `xueliang-tab-indent` and `xueliang-org-tempo-expand`. File names have `C-x C-f` in insert state (`cape-file`), whole lines have `C-x C-l` (`xueliang-complete-line`, a minibuffer list of the buffer's lines). The candidate list is 38.2% of the frame height. `SPC r l` repeats the last list. In a candidate list, `C-.` opens embark actions, `C-q` and `M-w` export to a buffer. Orderless matches candidates only in the minibuffer; buffers use plain prefix matching, because matching every in-buffer candidate with orderless cost three times as much. cape's sources are added globally, dabbrev scans only the current buffer, and it is skipped after a Chinese word (where the candidates would be whole sentences) and in buffers over 200,000 characters (where the scan costs several milliseconds per query). On macOS, leaving insert state switches back to the English layout without waiting for `macism`.
- Chinese input: pyim, an input method in Emacs Lisp, instead of the macOS IME. The macOS Chinese IME handles keys inside Emacs's C key handler, so the first key after switching languages waited for it (about 200 ms, invisible to the Lisp tracer); pyim has no system round trip. `F2` turns it on and off (`C-\` also works). It passes keys through in the minibuffer, in isearch and in Evil normal/visual state, so single-key commands stay commands. Candidates appear at point through posframe, falling back to the minibuffer. While pyim is active the frame title starts with `(中文拼音)`, which is easier to notice than the mode line's `PYIM`. Two word lists are enabled: pyim-basedict (about 100,000 words, from libpinyin), and THUOCL from `pyim-tsinghua-dict`, which `init.el` fetches from Git (pinned like Crafted) because it is in no ELPA; the second one ranks everyday words such as 今天, 输入法 and 北京大学 correctly, where the first offers 进天, 术入发 and 北经大学. Neither list has tones, so pinyin is typed without them. The macOS input source should stay on English, otherwise the system IME consumes the keys first.
- Snippets: `SPC i s` lists the snippets for the current mode with yasnippet, and `SPC i S` creates one. yasnippet loads on first use.
- Org: `org-modules` stays empty, but `org-tempo` is required explicitly, so `<s` then TAB expands to a `#+begin_src` block.
- Persistent scratch: `SPC b s` opens `*scratch*`. persistent-scratch restores it at startup, saves it after 30 seconds idle and at exit, and `C-x C-s` saves at once. The file is `~/.emacs-profiles/tuned-emacs/persistent-scratch.eld`. An empty scratch buffer does not restore an autoloaded major mode: a *scratch* saved as `org-mode` used to load all of Org during startup (about 120 ms) for a buffer with no text. A buffer with text keeps its mode, and built-in modes such as `text-mode` are kept. Pressing `SPC b s` again switches to the existing scratch window rather than splitting. Batch runs (tests, the CLI) neither read nor write this file.
- dired, eshell, Org and magit settings and helper functions.
- Function keys F2 to F12, and personal commands under `SPC`. F2 toggles Chinese input (pyim), the other keys keep their vim/Neovim habits.
- F7 and `SPC c c` run `just` through `compile`, which keeps the output in `*compilation*`. On failure, `next-error` jumps to the `file:line` that failed.

This file must not refer to `spacemacs/`, `doom` or `crafted-` symbols, so that replacing the framework does not require changes to it.
