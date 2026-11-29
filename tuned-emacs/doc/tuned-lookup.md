# Asynchronous lookup: `tuned-lookup`

`K` in Evil runs `evil-lookup`, which calls `evil-lookup-func`. The Evil default is `woman`, which formats the page inside Emacs, synchronously, and prompts for the topic even when point is already on a word. A profile trace recorded one `evil-lookup` command of 4.0 s on a Markdown README, before the minibuffer prompt appeared. Measured in batch on this machine, `woman-find-file` needs 1.7 s for a page the size of `git(1)`, while `man` writes it in 0.3 s.

`tuned-lookup` replaces the function. The active region, or the word at point, is the topic; there is no prompt, and the lookup never blocks the UI.

## Commands

| Command | What it does |
| --- | --- |
| `tuned-lookup` (`K` through Evil) | Help for a documented Emacs Lisp symbol, otherwise a man page, decided automatically |
| `tuned-lookup-man` | Always a man page |
| `M-x tuned-lookup` with a prefix argument | Always a man page |

`K` cannot pass a prefix argument through Evil, so use `tuned-lookup-man` to force a man page for a word that is also a symbol.

## Choosing the topic

The topic keeps letters and digits from every script, and `_`, `-`, `.`, `/`, `+`, `@`, `~`, `%`, `#`, `!`, `$`, `?` and `:`. Surrounding punctuation is removed. So:

| Text under point | Topic |
| --- | --- |
| `tuned-consult-spell` | `tuned-consult-spell` |
| `(printf(3),` | `printf` |
| `doc/tuned-async.md,` | `doc/tuned-async.md` |
| `"git"` | `git` |

An active region is used as one topic, trimmed but not otherwise split.

## Symbol or man page

When `tuned-lookup-doc-first` is non-nil (the default), a topic that names an Emacs Lisp function, macro, variable or face with a docstring opens `describe-symbol` at once. Nothing is started and nothing waits. A name that is only interned, with no documentation, does not count: it would open an empty help buffer instead of the man page.

Everything else is fetched as a man page.

## The man page

The program is `tuned-lookup-program` (`man` by default), resolved with `executable-find`; `tuned-lookup-program-path` returns nil when it is missing. On Windows, where `man` is usually absent, `K` still opens help for symbols, and `tuned-lookup-man` reports that it needs the program.

The fetch is one `tuned-async-run`:

```elisp
(tuned-async-run
 :name "tuned-lookup"
 :command (list program topic)
 :owner (current-buffer)
 :slot 'lookup                 ; a second K replaces the request in flight
 :timeout tuned-lookup-timeout ; 10 s
 :on-done (lambda (output code) (tuned-lookup--finish topic output code)))
```

- The mode line shows the shared spinner (`tuned-spinner-mode-line-start "lookup"`) in the buffer where `K` was pressed. A page that arrives within the spinner's show delay never flashes a loader.
- No window opens until the page arrives, so a word with no man page does not make a buffer appear and disappear.
- Killing the source buffer cancels the run. Starting another lookup in the same buffer cancels the older one; only the newer answer is shown.
- A timeout prints one message and opens nothing.

When the page arrives, it is inserted into `*lookup: TOPIC*` in `tuned-lookup-mode`, a read-only `special-mode` buffer. `Man-fontify-manpage` removes overstrikes and turns the SEE ALSO, header-file and file references into buttons; the `font-lock-face` properties it writes become plain `face` properties, so the faces show without Font Lock. `g` fetches the page again, `q` quits, and a reference button opens that page through `man`, asynchronously.

Help and man pages use the same window policy. `tuned-lookup` passes one display action to both `describe-symbol` (through `display-buffer-overriding-action`) and `pop-to-buffer`: the default strategy of `tuned-windows` prefers a `source` window, then any window in `tuned-windows-reusable-roles`, which defaults to `(help lookup messages)`. The user's source-code window is therefore preferred, and `*scratch*` counts as one. If no source window is free, a Help, Lookup or `*Messages*` window is reused; only then is a new window split off the source area. The page never takes the window of Git status, Dired, the tagbar or eshell. The action is explicit, so the behaviour is the same when `tuned-windows-mode` is off.

The lookup is also a `view` task in `tuned-jobs`: `SPC a j` shows it while it runs, `k` cancels it, and a failure stays recorded with its log after the echo-area message is gone.

A non-zero exit, or an empty page, prints the program's own message once (for example `No manual entry for git`) and opens no buffer.

### The first page

The renderer needs `man.el` for `Man-fontify-manpage`, and that library is loaded when the first page arrives. Loading it runs `man -k apropos` synchronously to choose its completion flags. On macOS that rebuilds the whatis database (and reported dangling Homebrew symlinks here), which took 3.5 to 4.5 s. That probe would run inside the completion callback, so Emacs froze exactly once per session even though the lookup process itself was asynchronous.

The module binds `Man-man-k-flags` to `("-k")` before the library loads. The library's `defvar` then sees the variable bound and skips its initializer. The lookup passes its topic to `man` directly and never uses the completion table, so the value only changes `M-x man`'s completion; `-k` is also the value that detection falls back to. With the binding the library loads in about 20 ms, a first lookup of `ls` finishes in 0.4 s here, and the 4.6 s freeze in the trace is gone.

## What is not asynchronous

The help buffer is immediate, not asynchronous. Formatting the received page with `Man-fontify-manpage` runs in the parent; it took 48 ms for the 60 KB `git(1)` page. Loading `man.el` for the renderer takes about 20 ms with the probe skipped (see above). That is the only work on the UI thread, and it happens once, after the process has finished. A reference button opens the next page with `man`, which already runs a background process.

## Tests

`tests/tuned-lookup-tests.el` covers the topic around point and in a region, punctuation trimming, paths, documented functions, variables and doc-only stubs, the symbol/man dispatch, the prefix argument, the missing program error, the command handed to `tuned-async-run`, success, failure and timeout reporting, page insertion and faces, the window action handed to `pop-to-buffer`, the skipped `man -k apropos` probe, and the Evil wiring. The tests use a fixture page instead of running `man`; one test loads Evil to check `evil-lookup-func`.
