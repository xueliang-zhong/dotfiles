# Lightweight language support

`tuned-languages` turns on Emacs's own tree-sitter major modes for the
languages Emacs ships with. The modes replace the regexp-based ones for
syntax highlighting, indentation, navigation and imenu. There is no language
server, no completion popup and no extra key binding: the file keeps the mode
it always had, with a syntax-tree engine behind it.

## What it enables

The module has a catalog of mainstream modes: C, C++, C#, Java, JavaScript,
TypeScript, Python, Ruby, PHP, Go, Rust, Bash, Lua, Elixir, HTML, CSS, JSON,
YAML, TOML, CMake and Dockerfiles. Their tree-sitter modes set
`treesit-simple-imenu-settings` or their own imenu function, so `imenu`,
`consult-imenu` (F3 in the author's configuration) and `tuned-tagbar` (F8)
list functions, classes and sections from the syntax tree.

A classic mode is mapped to its tree-sitter version only when both are true:

- the grammar is already installed and loadable; and
- the ts-mode is selected by `tuned-languages-enabled-modes`.

A missing grammar therefore leaves the classic mode in place. Opening a file
never asks a question, never builds a grammar and never blocks an editing
session or a batch run.

The module also pins two Emacs options so its rule cannot be bypassed:

- `treesit-auto-install-grammar` is `never`;
- `treesit-enabled-modes` is `nil`.

Emacs's own lazy installation is what prompts from a major mode. Both options
are set after the user configuration, on every start. A user who wants the
built-in behaviour can disable `tuned-languages` and set them by hand.

## Options

| Option | Default | Meaning |
| --- | --- | --- |
| `tuned-languages-enabled-modes` | `t` | `t` uses every catalog mode whose grammar is installed, `nil` uses none, and a list names the ts-modes to use. An unavailable grammar still leaves the classic mode in place. |

Set it in `M-x customize-variable` or in the user's `config.el`; `init.el`
enables the module after the user configuration loads, so a plain `setq`
takes effect. After a change at runtime, call `M-x tuned-languages-enable`.

## Commands

| Command | Effect |
| --- | --- |
| `M-x tuned-languages-install-grammars` | Build every missing catalog grammar. |
| `C-u M-x tuned-languages-install-grammars` | Read one language and build only its grammar. |
| `M-x tuned-languages-enable` | Apply the current mappings. |
| `M-x tuned-languages-disable` | Return to the classic modes. |
| `M-x tuned-languages-toggle` | Switch between the two. |

`tuned-languages-install-grammars` starts a child Emacs with
`tuned-async` and returns at once. The editor keeps running; when the child
ends, the command maps any grammar that became available, and the next file
opened uses it. A failure writes the child's output to
`*tuned-languages-install*` instead of losing it.

## Grammars

A tree-sitter grammar is a small shared library, built from its source once
per language. It needs `git` and the system C compiler (occasionally a C++
compiler). The installer writes to `~/.emacs.d/tree-sitter/`; the first
build for a language can take a few seconds, but it runs in the child and
not in the editor.

The child verifies each library with `treesit-language-available-p` before
reporting success. An incompatible build (for example an `x86_64` library
next to an `arm64` Emacs) is reported as a failure and is not mapped. Delete
the bad library and run the command again from the Emacs that should use it.

The built-in `M-x treesit-install-language-grammar` also installs one
grammar, but it runs synchronously; the `tuned-languages` command is the one
that fits this profile.

Languages with no built-in tree-sitter mode keep their classic mode. This
includes Kotlin, Swift, Scala, R, Dart and Zig. A third-party ts-mode can be
added later by adding its entry to `tuned-languages--catalog`.

## What is deliberately absent

- No Eglot or LSP client. Diagnostics, refactoring, hover documentation and
  project-wide symbol search are IDE features with a language server and a
  different cost model.
- No completion backend. `tuned-completion` and the Cape/CAPF setup are
  unchanged.
- No formatter, linter, debugger, test runner or structural-editing package.
- No key bindings. `imenu` and `tuned-tagbar` already have theirs.

## Tests

`tests/tuned-languages-tests.el` covers the catalog, mapping only installed
grammars, the no-grammar fallback, the prompt being pinned off, the promise
that enabling never installs synchronously, the background child, failure
output, disable and toggle, imenu setup and the no-IDE promise. The suite runs
in `emacs --batch` and does not download a grammar.
