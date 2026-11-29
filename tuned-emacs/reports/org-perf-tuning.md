# Optimising Large Org File Opening

## Perfetto Trace Analysis

The trace was recorded while opening a large Org file (about 5 MB and
12,000 headings in the measurement, on this machine). The `find-file` /
`org-mode` command is the long event; two blocks dominate it:

1. **Startup folding.** `org-startup-folded 'content` folds every heading
   while the file opens. On the 5 MB / 12,000-heading file this is about
   **340 ms** of the open time, before the buffer is usable.
2. **`org-indent` initialization.** `org-indent-mode` computes indentation
   for every line. It does the work in idle slices, but the default slice
   is up to 2 s; on a 2 MB file that produced a **1.4 s** freeze while the
   slice ran. The frame stalls once rather than per line.

Loading `org` itself is not the main cost: the configuration sets
`org-modules` to nil and requires only `org-tempo`, so the package and its
extra modules do not add a large startup block. `org-superstar-mode` and
`org-indent-mode` are the per-buffer modes that remain.

| Phase | Before |
| --- | ---: |
| Folding 12,000 headings on open | ~340 ms |
| One default `org-indent` slice on a 2 MB file | ~1.4 s |
| Opening a large file | `org-mode` blocks for the sum above |

To record it again: `M-x tuned-perf-trace-start`, open the file,
`M-x tuned-perf-trace-stop`, then inspect the `find-file` command and the
`org-indent` timer events at `ui.perfetto.dev`.

## Org-Indent

`org-indent-mode` keeps one indentation overlay per line up to date in idle
time. The work is necessary for the visual result, so the fix is to bound
each slice rather than remove the mode:

```elisp
(setq org-indent-agent-active-delay '(0 0 60000)) ; about 0.1 s
```

With the default, one slice can hold Emacs for up to 2 s on a large file;
with the short slice the same work is spread over many idle moments. The
single-dot spinner after `org-indent`'s lighter shows that the buffer is
still being processed, so a short pause is visible instead of looking like
a freeze.

The mode is enabled from `xueliang-org-setup` on `org-mode-hook`, so this
applies to every Org buffer. The spinner advice is installed when
`org-indent` loads.

## Org-Mode

### Startup folding

`org-startup-folded 'content` gives the familiar folded outline, but folding
all headings is proportional to the number of headings. For buffers at
least `xueliang-org-big-buffer-size` (1 MB by default), the
`xueliang-org--around-mode` advice opens them with `showeverything` for
that open:

```elisp
(advice-add 'org-mode :around #'xueliang-org--around-mode)
```

The trade-off is deliberate: a large file opens unfolded, and the user
folds what they need. A `#+STARTUP:` line in the file still wins, so a file
can opt back into folding. Normal-sized files keep `content` folding and
its 340 ms-scale cost is not paid on the large ones.

### Loading

`org-modules` is nil, and `org-tempo` is required explicitly because the
`<s` + TAB template expansion is still wanted. This keeps the number of
Org libraries loaded at startup small. `org-superstar-mode` and
`org-indent-mode` are enabled in `xueliang-org-setup`; both are per-buffer
and their cost appears in the opening command, not in loading `org` itself.

### Babel

`org-confirm-babel-evaluate` is nil, so evaluating a source block does not
prompt, and shell blocks run asynchronously by default:

```elisp
(setq org-babel-default-header-args:bash '((:async . "yes"))
      org-babel-default-header-args:sh   '((:async . "yes")))
```

`tuned-org-babel-async` runs those blocks in the background, streams their
output and allows cancellation, so a slow shell block does not hold the Org
buffer. A block can opt out with `:async no`.

## What remains

- `org-indent` still does the same total work; it is only sliced. A file
  with hundreds of thousands of lines will still spend time on it in the
  background.
- A large file opens unfolded by design. Re-enabling `content` folding on
  such a file pays the folding cost again.
- The GUI acceptance (opening the trace and the files in a graphical
  session) is left to the user; the measurements above are from the
  recorded profile and the batch measurements noted in the configuration.
