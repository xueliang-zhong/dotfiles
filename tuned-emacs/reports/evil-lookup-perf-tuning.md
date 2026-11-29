# Optimising evil-lookup

## Perfetto Trace Analysis

The trace was recorded with `tuned-perf-trace-start` while `K` was pressed
on a word in a Markdown README. The `evil-lookup` command took 4.0 s before
the minibuffer prompt appeared; the timeline shows no asynchronous work, so
the whole command held the UI thread.

Three costs are visible:

1. **`woman` formats the page synchronously.** `woman-find-file` needs
   1.7 s for a page the size of `git(1)` on this machine. The command waits
   for the whole page before anything appears.
2. **The first page loads `man.el`.** Its top-level `man -k apropos` probe
   rebuilds the whatis database on macOS, which took 3.5 to 4.5 s here. It
   runs once per session, inside the first lookup, and is the longest single
   block in the trace.
3. **`Man-fontify-manpage` renders the received page.** It took 48 ms for
   the 60 KB `git(1)` page. This part needs Emacs text properties and stays
   on the UI thread.

The trace therefore names the problem precisely: `evil-lookup` is not slow
because `man` is slow; it is slow because WoMan formats the page in Emacs
and because loading its renderer runs a synchronous system probe.

| Phase                                  |    Before |
|----------------------------------------|----------:|
| `woman-find-file`, `git(1)`-sized page |     1.7 s |
| `man.el` first load (`man -k apropos`) | 3.5–4.5 s |
| `Man-fontify-manpage`, 60 KB           |     48 ms |
| Whole `evil-lookup` in the trace       |     4.0 s |

To record it again: `M-x tuned-perf-trace-start`, press `K` on a word,
`M-x tuned-perf-trace-stop`, then open the generated JSON at
`ui.perfetto.dev`.

## Async Lookup

`tuned-lookup` replaces `evil-lookup-func`. It never prompts: the active
region, or the word at point, is the topic. A documented Emacs Lisp symbol
opens `describe-symbol` at once; everything else runs `man` in the
background through `tuned-async-run`.

- `:slot 'lookup` makes a second `K` in the same buffer cancel the older
  request; only the newer page is shown.
- The run has a 10 s timeout. A timeout prints one message and opens no
  buffer.
- No window opens until the page arrives. A word with no man page prints
  the program's own message and leaves the windows alone.
- The mode line shows the shared spinner in the buffer where `K` was
  pressed. A page that arrives within the spinner's show delay never
  flashes a loader.
- `man.el`'s `man -k apropos` probe is pre-answered by binding
  `Man-man-k-flags` before the library loads. The library then loads in
  about 20 ms, and the first lookup of `ls` finishes in about 0.4 s.
- The page is inserted into `*lookup: TOPIC*` in `tuned-lookup-mode`, a
  read-only `special-mode` buffer. `Man-fontify-manpage` removes overstrikes
  and creates reference buttons; the `font-lock-face` properties become
  plain `face` properties so the page shows without Font Lock.
- The page has the `lookup` role of `tuned-windows`: it reuses a lookup
  window or is split off the source area, and never takes the Git status,
  Dired, tagbar or eshell window.
- The lookup is a `view` task in `tuned-jobs`: `SPC a j` shows it while it
  runs, `k` cancels it, and a failure stays recorded with its log after the
  echo-area message is gone.
- `g` fetches the page again, `q` quits, and a reference button opens the
  next page through `man`, asynchronously.

| Phase                                        |                   After |
|----------------------------------------------|------------------------:|
| First lookup of `ls` (load + `man` + render) |                  ~0.4 s |
| `man.el` load with the probe skipped         |                  ~20 ms |
| UI block after the process ends              |        ~48 ms for 60 KB |
| Waiting for `man`                            | background; no UI block |

The only synchronous work left is the final `Man-fontify-manpage` pass.
It is bounded by the page size and is acceptable at 48 ms for a large page;
splitting it into idle slices would only be worth it for much larger pages.
The GUI acceptance (opening the trace and a lookup in a graphical session)
is left to the user; the measurements above are from batch runs and the
recorded profile trace.
