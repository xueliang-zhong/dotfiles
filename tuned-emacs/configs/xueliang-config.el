;;; xueliang-config.el --- My Emacs habits, framework-neutral -*- lexical-binding: t; no-byte-compile: t; -*-

;; ============================================================
;; Platform, Paths and Appearance
;; ============================================================
(defconst xueliang-mac-p (eq system-type 'darwin))
(defconst xueliang-win-p (eq system-type 'windows-nt))
;; The same font weight looks different per platform: `semi-bold' is right on
;; macOS, while Windows needs `medium' to get the same visual weight.
(defconst xueliang-font-weight (if xueliang-win-p 'medium 'semi-bold))
(defvar xueliang-dotfiles-dir "~/workspace/dotfiles/")
(defvar xueliang-links-file "~/workspace/xzhong-links.txt")
(defvar xueliang-personal-el-pattern "~/workspace/life-notes/*.el"
  "Wildcard for my personal Emacs Lisp files, loaded after this file.")
(require 'xueliang-utils)           ; the logic behind these settings and bindings
(require 'tuned-completion)         ; the Vim-like completion menu and its TAB
;; TAB's normal behaviour in my setup, and the Org template check that must
;; win even while the menu is open.
(setq tuned-completion-tab-fallback #'xueliang-tab-indent
      tuned-completion-tab-before #'xueliang-org-tempo-expand)

;; First installed font wins, so the same file works on macOS, Windows, Linux.
;; Every text face uses it: `fixed-pitch', `fixed-pitch-serif' and
;; `variable-pitch' carry families of their own ("Monospace", "Sans Serif"),
;; so the home buffer, Info and prose would otherwise use other fonts.
;; Only `default' gets the height; the others inherit it, so text scaling
;; still applies to them all.
(when (display-graphic-p)
  (when-let* ((font (seq-find (lambda (f) (find-font (font-spec :name f)))
                              '("JetBrains Mono" "Menlo" "Consolas" "DejaVu Sans Mono"))))
    (dolist (face '(default fixed-pitch fixed-pitch-serif variable-pitch))
      (set-face-attribute face nil :family font :weight xueliang-font-weight))
    (set-face-attribute 'default nil
                        :height (if (eq system-type 'windows-nt) 120 180)))
  (setq-default line-spacing 0.06)
  ;; Direct Chinese and symbol fallback on MacOS: avoids a slow full
  ;; system-font scan when drawing at the first time
  (when xueliang-mac-p
    (set-fontset-font t 'han (font-spec :family "PingFang SC"))
    (set-fontset-font t 'cjk-misc (font-spec :family "PingFang SC"))
    (set-fontset-font t '(#x4dc0 . #x4dff) (font-spec :family "Apple Symbols")))
  (set-frame-parameter nil 'fullscreen 'maximized))

(add-to-list 'default-frame-alist '(fullscreen . maximized)) ; new frames too

;; Same look as Spacemacs; fall back to tokyo-night if the theme is missing
;; `spacemacs-theme` passes :background nil unless this is non-nil, which
;; Emacs 31 warns about.  Load with highlights on, then clear them below.
(setq spacemacs-theme-org-highlight t)
(or (ignore-errors (load-theme 'spacemacs-dark t))
    (ignore-errors (load-theme 'doom-tokyo-night t)))
;; Remove the muddy background strip behind comments in `spacemacs-dark'
(set-face-attribute 'font-lock-comment-face nil :background 'unspecified)
;; The theme also passes nil for these two; Emacs 31 warns about nil values.
(set-face-attribute 'trailing-whitespace nil :foreground 'unspecified :background 'unspecified)
(set-face-attribute 'which-key-separator-face nil :background 'unspecified)
;; make sure M-x works on MacOS
(when xueliang-mac-p (keymap-global-set "s-x" #'execute-extended-command))

(when xueliang-mac-p
  (with-eval-after-load 'evil
    (dolist (map (list evil-insert-state-map
                       evil-replace-state-map
                       evil-emacs-state-map
                       ;; Ex and evil-search command lines do not inherit
                       ;; from `minibuffer-local-map'.
                       evil-command-line-map
                       evil-eval-map))
      (keymap-set map "M-3" #'xueliang-insert-hash)))
  (keymap-set minibuffer-local-map "M-3" #'xueliang-insert-hash)
  (keymap-set isearch-mode-map "M-3" #'xueliang-isearch-insert-hash))

;; Priority Suggestions: 1 = high, 2 = medium, 3 = low
(xueliang-idle-require 'org    0.5)
(xueliang-idle-require 'eshell 1.0)

;; Garbage collection: keep the allocation budget high while working and
;; collect when idle.  tuned-early.el sets 128 MiB after startup; raise it
;; here so a burst of typing does not collect in the middle of a redisplay.
;; A regular timer checks whether Emacs has been idle for a second; a
;; repeating idle timer is not enough, because it fires only once per idle
;; stretch, so the five-second guard would postpone a collection forever.
(defvar xueliang-gc-last-collection (float-time)
  "Wall-clock time of the last garbage collection.")

(defvar xueliang-gc-timer nil
  "The repeating timer that collects garbage when Emacs is idle, or nil.")

(defconst xueliang-gc-cons-threshold (* 256 1024 1024)
  "Allocation budget while working, in bytes.")

(defun xueliang-gc-note-collection ()
  "Remember when the last collection finished."
  (setq xueliang-gc-last-collection (float-time)))

(defun xueliang-gc-raise-threshold ()
  "Raise the allocation budget after startup."
  (setq gc-cons-threshold xueliang-gc-cons-threshold))

(defun xueliang-gc-collect-when-idle ()
  "Collect garbage after a second of idle time, at most every five seconds.
The timer that calls this runs every second; it does nothing while the user
is typing, so a collection never interrupts a redisplay.  The minibuffer is
left alone because a collection there would stall completion."
  (let ((idle (current-idle-time)))
    (when (and idle
               (> (float-time idle) 1)
               (not (active-minibuffer-window))
               (> (- (float-time) xueliang-gc-last-collection) 5))
      (garbage-collect))))

(add-hook 'post-gc-hook #'xueliang-gc-note-collection)
;; Append: tuned-early.el also sets the threshold from `emacs-startup-hook',
;; and `add-hook' puts a new function at the front, so ours must come after.
(add-hook 'emacs-startup-hook #'xueliang-gc-raise-threshold t)
(setq xueliang-gc-timer
      (run-with-timer 1 1 #'xueliang-gc-collect-when-idle))

;; ============================================================
;; Global Settings - Preserving your existing habits
;; ============================================================
(setq auto-revert-verbose nil
      global-auto-revert-non-file-buffers t ; keep dired etc. fresh too
      initial-major-mode 'text-mode         ; *scratch* is notes
      initial-scratch-message nil)          ; *scratch* starts empty, no boilerplate

;; No beeps: C-g, reaching a buffer edge and similar errors stay silent
(setq ring-bell-function #'ignore
      visible-bell nil)

;; Recent files: keep a long history and never prune it behind my back
(setq recentf-max-saved-items 1000
      recentf-max-menu-items 50
      recentf-auto-cleanup 'never)

;; Backups: numbered copies in one folder instead of foo~ next to every file
(setq backup-directory-alist `(("." . ,(expand-file-name "backups" user-emacs-directory)))
      backup-by-copying t
      version-control t
      delete-old-versions t
      kept-new-versions 6
      kept-old-versions 2)

;; Performance: read more from subprocesses (git, rg, LSP) per chunk
(setq read-process-output-max (* 1024 1024))

;; Performance: while keys are waiting, skip font-lock so typing stays
;; responsive in big or complex buffers (Prelude does the same)
(setq redisplay-skip-fontification-on-input t)

;; ffap must not ping a host name under point to check it exists: that
;; causes network lookups and freezes.  `reject' keeps only known files/URLs.
(setq ffap-machine-p-known 'reject)

;; Better help and discoverability: which-key pops up fast, keys in order
(setq which-key-idle-delay 0.3
      which-key-sort-order 'which-key-key-order
      which-key-sort-uppercase-first nil
      which-key-add-column-padding 1)

;; Small defaults from Crafted's newcomers settings, kept here so they are
;; visible and easy to revert.  Column number in the mode line and the compact
;; mode line come from `crafted-defaults-config'; imenu rescans on every call;
;; compile output scrolls to the first error.
(setq mode-line-compact 'long
      imenu-auto-rescan t
      compilation-scroll-output 'first-error)

;; Performance: Disable bidirectional text for speed
(setq-default bidi-display-reordering nil
              bidi-paragraph-direction 'left-to-right
              scroll-margin 0)

;; Keep indentation and tab behaviour aligned with Neovim
(setq-default indent-tabs-mode nil
              tab-width 2
              standard-indent 2)

;; Split side by side only on wide frames; works better for org-timestamp
(setq-default split-width-threshold 160)

;; Kill ring survives restarts, like savehist keeps search history.  Text
;; properties are stripped before saving: propertized strings bloat the
;; history file and can fail to load.  Duplicate kills are not stored twice.
;; Explicit on purpose: savehist must not depend on crafted's defaults.
(require 'savehist)
(add-to-list 'savehist-additional-variables 'kill-ring)
(add-hook 'savehist-save-hook
          (lambda ()
            (setq kill-ring
                  (mapcar #'substring-no-properties
                          (seq-filter #'stringp kill-ring)))))
(setq kill-do-not-save-duplicates t)
(savehist-mode 1)
(recentf-mode 1)
(global-hl-line-mode -1)                ; no current-line highlight

;; Long lines stay on one line, like `set nowrap' in my vimrc: no wrapping
;; by default in any buffer, not only dired, org and prog modes.
(setq-default truncate-lines t)

(add-hook 'before-save-hook #'xueliang-create-missing-directories-h)

;; ============================================================
;; Evil Mode Settings - Preserving your vim habits
;; ============================================================
;; Flash yanked text briefly, like Neovim's highlight-on-yank
(defface xueliang-yank-flash '((t (:background "#e0af68" :foreground "#1a1b26")))
  "Face for flashing yanked text." :group 'faces)
;; IME: back to the English layout when leaving insert state (macOS + macism)
(defvar xueliang-macism (or (executable-find "macism")
                      (car (file-expand-wildcards "~/.local/bin/macism"))))

(with-eval-after-load 'evil
  ;; better evil behaviour: every buffer starts in normal state
  (setq evil-emacs-state-modes nil
        evil-insert-state-modes nil
        evil-motion-state-modes nil
        evil-shift-width 2
        evil-want-fine-undo t           ; undo in small steps, not whole inserts
        evil-flash-delay 0.15)
  (customize-set-variable 'evil-want-Y-yank-to-eol t) ; Y yanks to end of line
  ;; * and # take the whole symbol: foo-bar is one word, not foo
  (setq-default evil-symbol-word-search t)

  (define-keymap :keymap evil-insert-state-map
    "C-v"     #'yank                    ; modern style 'paste' in insert mode
    "C-g"     #'evil-normal-state
    "TAB"     #'tuned-completion-tab   ; cycle the menu, else two spaces
    "C-x C-f" #'cape-file               ; vim style completions: file names,
    "C-x C-l" #'xueliang-complete-line) ; and whole lines
  (define-keymap :keymap evil-normal-state-map
    "C-x C-l" #'xueliang-complete-line
    ;; vim habit: C-u scrolls up half a page (C-d already scrolls down).
    ;; Direct rebind: `evil-want-C-u-scroll' must be set before evil loads,
    ;; which is too late here. Motion state keeps C-u as universal-argument.
    "C-u"     #'evil-scroll-up)
  (keymap-set evil-visual-state-map "C-u" #'evil-scroll-up)

  ;; Make vs and sp behave like vim
  (dolist (cmd '("vs" "vsplit")) (evil-ex-define-cmd cmd #'xueliang-split-right))
  (dolist (cmd '("sp" "split")) (evil-ex-define-cmd cmd #'xueliang-split-below))

  (advice-add 'evil-yank :after #'xueliang-flash-yanked-text)
  (when xueliang-macism (add-hook 'evil-insert-state-exit-hook #'xueliang-ime-english)))

;; ============================================================
;; Vertico Stack - modern minibuffer completion
;; ============================================================
;; Crafted's completion module turns on vertico (list UI), marginalia
;; (annotations), orderless (matching; file names use partial-completion)
;; and consult; only my additions to it are here.
(require 'vertico-repeat)                ; `SPC r l': repeat the last list
(add-hook 'minibuffer-setup-hook #'vertico-repeat-save)

(add-hook 'minibuffer-setup-hook #'xueliang-vertico-golden-count)

;; minibuffer may grow past the default 25%
(setq max-mini-window-height 0.5)

;; Same minibuffer habits as the old ivy-mode-map: C-k deletes to end of
;; line, C-q turns the candidates into a buffer (Embark's exporter, the
;; modern `ivy-occur'), M-w does the same as C-q so the result is visible
;; instead of only landing in the kill ring, C-. opens Embark's actions.
;; RET enters a directory and DEL goes up one level, like counsel-find-file.
;; C-. is only bound here: in normal state Evil keeps it for `evil-repeat-pop'.
(define-keymap :keymap vertico-map
  "RET"   #'vertico-directory-enter
  "DEL"   #'vertico-directory-delete-char
  "M-DEL" #'vertico-directory-delete-word
  "C-k"   #'evil-delete-line
  "C-q"   #'embark-export
  "M-w"   #'embark-export
  "C-."   #'embark-act)

;; ============================================================
;; Completion in buffers - cape sources, no popup
;; ============================================================
;; Corfu is not installed (`tuned-crafted-select-packages' drops it); the
;; generic entry point is `completion-at-point' (C-M-i).  Crafted points
;; `completion-in-region-function' at `consult-completion-in-region', so the
;; candidates appear in the minibuffer and vertico, marginalia and orderless
;; work as they do for M-x.  File names (C-x C-f) and whole lines (C-x C-l)
;; have their own keys in Evil insert state; both are minibuffer lists too.

;; Orderless is a search style: it matches every candidate.  In a buffer the
;; backends hand it hundreds per query (1844 Emacs Lisp symbols for a
;; two-letter prefix), and orderless tripled the cost (20 ms against 6 ms).
;; Multi-word search pays off in the minibuffer (M-x, find-file, ...), so
;; buffers match by prefix and the minibuffer keeps orderless.
(setq completion-styles '(basic))
(add-hook 'minibuffer-setup-hook #'xueliang-minibuffer-orderless)

;; Text modes (org, markdown, text) put `ispell-completion-at-point' in
;; `completion-at-point-functions'.  Each query starts a spell checker
;; (about 230 ms here), so C-M-i in notes stalled.  Take it out of
;; completion; `ispell-complete-word' still works on demand.
(add-hook 'text-mode-hook
          (lambda ()
            (remove-hook 'completion-at-point-functions
                         #'ispell-completion-at-point t)))

;; `cape-dabbrev' scans every buffer with the same major mode for candidates
;; by default.  Cape's own docstring recommends against that for completion;
;; it is a major source of input lag, especially on Windows.  Complete from
;; the current buffer only.
(setq cape-dabbrev-buffer-function #'current-buffer)

;; Crafted adds cape-dabbrev and cape-file with `add-to-list', which changes
;; the buffer current at load time: *scratch* (lisp-interaction-mode has its
;; own local value), not the global default.  Add them globally here.
;; `xueliang-cape-dabbrev' skips CJK words (where dabbrev's candidates are
;; whole sentences) and very large buffers (where the scan is slow), so it
;; replaces Crafted's plain `cape-dabbrev'.
(remove-hook 'completion-at-point-functions #'cape-dabbrev)
(add-hook 'completion-at-point-functions #'xueliang-cape-dabbrev t)
(add-hook 'completion-at-point-functions #'cape-file t)

;; Vim-like word completion: C-n/C-p insert and cycle through buffer words,
;; and a small menu shows the candidates.  The scan is bounded, so a pause
;; costs about a millisecond; this does not use a CAPF popup.
;; See lisp/tuned-completion.el.
(tuned-completion-mode 1)

(add-hook 'emacs-lisp-mode-hook #'xueliang-elisp-completion-setup)

;; ============================================================
;; Chinese input - pyim, in Lisp instead of the macOS IME
;; ============================================================
;; The macOS Chinese IME handles each key inside Emacs's C key handler,
;; synchronously; the first key after switching languages waited for it
;; (about 200 ms, and a Lisp trace cannot see the wait).  pyim runs the
;; input method in Lisp: no system round trip, and the tracer sees every
;; step.  Its stock dictionary is small (about 100,000 words, from
;; libpinyin), so candidates are plainer than Apple's; a larger dictionary
;; or the Rime backend can be added later.  Keep the macOS input source on
;; English (see `xueliang-ime-english'): an active system IME would consume
;; the keys before pyim ever sees them.
(require 'pyim-basedict)                 ; registers the dictionary, lazily
(pyim-basedict-enable)
;; A second, bigger word list (THUOCL, fetched from Git by init.el): the small
;; dictionary ranks 进天/术入发/北经大学 where this one gives 今天/输入法/北京大学.
;; Without it pyim still works; the require below is then just nil.
(when (require 'pyim-tsinghua-dict nil t)
  (pyim-tsinghua-dict-enable))
(setq default-input-method "pyim"
      pyim-default-scheme 'quanpin
      pyim-page-length 9
      ;; candidate popup at point in a child frame; the minibuffer if missing
      pyim-page-tooltip '(posframe minibuffer)
      ;; searching the buffer for words stalls on large Org files
      pyim-candidates-search-buffer-p nil)
;; F2 turns it on and off (C-\ works too, it is Emacs's own binding).
;; `xueliang-pyim-english-p' passes keys through in the minibuffer, in
;; isearch and in Evil normal/visual state, so commands stay commands.
(setq-default pyim-english-input-switch-functions
              '(xueliang-pyim-english-p))

;; The mode line's "PYIM" is small; put the state in the frame title too.
;; Crafted sets `frame-title-format' to "%b", so keep the buffer name and
;; prefix a marker while pyim is active.  The title is re-evaluated on
;; redisplay; these hooks ask for one when the input method changes.
(setq frame-title-format
      '((:eval (xueliang-chinese-input-title)) "%b"))
(add-hook 'input-method-activate-hook #'xueliang-refresh-frame-title)
(add-hook 'input-method-deactivate-hook #'xueliang-refresh-frame-title)

;; ============================================================
;; Snippets - SPC i s, like the Spacemacs auto-completion layer
;; ============================================================
;; yasnippet loads on first use, so it costs nothing at startup.  Turning
;; on `yas-minor-mode' loads the snippets for the current mode; the
;; completing prompt displays them in Vertico.
(setq yas-prompt-functions '(yas-completing-prompt))

;; ============================================================
;; Dired Settings
;; ============================================================
(setq dired-use-ls-dired nil)           ; BSD ls on macOS has no --dired
(setq-default dired-listing-switches "-alh") ; List file details in human-readable format
(with-eval-after-load 'dired
  (require 'dired-x)                    ; Enable dired-x for extra features
  ;; h goes up a folder; l and RET open the file in the code window.
  ;; Bound in normal state: evil-collection binds RET there too, and a
  ;; normal-state binding beats one in plain `dired-mode-map'.
  (evil-define-key 'normal dired-mode-map
    "h"              #'dired-up-directory
    "l"              #'xueliang-dired-open
    (kbd "RET")      #'xueliang-dired-open
    (kbd "<return>") #'xueliang-dired-open)
  (keymap-set dired-mode-map "TAB" #'dired-display-file)) ; preview, stay in dired

(add-hook 'eshell-mode-hook #'xueliang-eshell-setup)

;; Shell words that open files the vim way
(defalias 'eshell/e   #'find-file-other-window)
(defalias 'eshell/vi  #'eshell/e)
(defalias 'eshell/vim #'eshell/e)
(defalias 'eshell/fzf (if (executable-find "fd") #'consult-fd #'consult-find))

;; ============================================================
;; Org Mode Settings - Enhanced appearance
;; ============================================================
;; Set once when org loads (not on every org buffer); only buffer-local
;; work happens in `xueliang-org-setup'
(with-eval-after-load 'org
  (setq org-superstar-headline-bullets-list '("◉" "●" "○" "◆" "●" "○" "◆")
        ;; changes +/- symbols in item lists
        org-superstar-item-bullet-alist '((?* . ?•) (?+ . ?➜) (?- . ?✓))
        org-ellipsis " ▶"
        org-log-done nil
        org-hide-emphasis-markers nil   ; Crafted hides *bold* markers; show them
        ;; [[SC:VWRL.L]] and [[piano:Cmaj7]] style links
        org-link-abbrev-alist '(("SC"    . "https://stockcharts.com/h-sc/ui?s=%s")
                                ("piano" . "https://www.scales-chords.com/chord/piano/%s"))
        org-todo-keywords '((sequence "FOCUS(f)" "TODO(t)" "STORY(s)" "PROG(p)" "|" "DONE(d)"))
        org-startup-folded 'content
        org-cycle-separator-lines 2
        org-src-fontify-natively t
        org-src-tab-acts-natively t
        org-pretty-entities nil
        org-confirm-babel-evaluate nil  ; run shell blocks without asking
        ;; SVG links open in the system viewer, everything else in Emacs
        org-file-apps '(("\\.svg\\'" . default) (auto-mode . emacs)
                        (directory . emacs) (remote . emacs)))
  ;; keep Org's load light, but bring back its structure templates:
  ;; `org-tempo' makes `<s' + TAB expand to a src block, as before.
  (setq org-modules nil)
  (require 'org-tempo)

  ;; org-babel improvements
  (org-babel-do-load-languages 'org-babel-load-languages '((shell . t)))
  ;; shell blocks run in the background unless a block says `:async no'
  (setq org-babel-default-header-args:bash '((:async . "yes"))
        org-babel-default-header-args:sh   '((:async . "yes")))
  ;; better org-mode CMD key behaviour on MacOS
  (define-keymap :keymap org-mode-map
    "s-<right>"  #'org-metaright
    "s-<left>"   #'org-metaleft
    "s-<return>" #'org-meta-return)
  ;; RET on a link follows it; anywhere else it is a normal RET
  (evil-define-key 'normal org-mode-map
    (kbd "<return>") #'org-open-at-point
    (kbd "RET")      #'org-open-at-point)
  ;; Face settings: headings same size and weight as body text
  (dolist (face '(org-level-1 org-level-2 org-level-3 org-level-4 org-level-5
                  org-level-6 org-link org-table))
    (set-face-attribute face nil :bold nil :height 1.0 :weight xueliang-font-weight))
  ;; `spacemacs-theme-org-highlight' is enabled only to avoid nil face specs;
  ;; keep headings without the theme's background highlight.
  (dolist (face '(org-level-1 org-level-2 org-level-3 org-level-4))
    (set-face-attribute face nil :background 'unspecified))
  (advice-add 'org-open-at-point :around #'xueliang-org-open-at-point-split-advice))

;; org-indent keeps the indentation of every line up to date in idle time.  Its
;; default slice is up to 2 s, which freezes Emacs for that long on a large file
;; (1.4 s on a 2 MB file).  A 0.1 s slice does the same work in short pieces.
(with-eval-after-load 'org-indent
  (setq org-indent-agent-active-delay '(0 0 60000)))

;; The single-dot spinner that shows org-indent working: see xueliang-utils.el.
(with-eval-after-load 'org-indent (xueliang-org-indent-spinner-install))

(defun xueliang-org-setup ()
  (org-indent-mode 1)
  (org-superstar-mode 1)
  (evil-org-mode 1))
(add-hook 'org-mode-hook #'xueliang-org-setup)

;; ============================================================
;; Git settings - Improve magit experience
;; ============================================================
(setq magit-display-buffer-function #'display-buffer
      magit-diff-refine-hunk t)         ; refine only the current hunk

;; Vim-style navigation in Magit: h,j,k,l stay for moving around
(with-eval-after-load 'magit
  (define-keymap :keymap magit-mode-map
    "h" #'evil-backward-char
    "j" #'magit-next-line
    "k" #'magit-previous-line
    "l" #'evil-forward-char))

;; ============================================================
;; Git gutter - changed lines in the margin (diff-hl, as in Prelude)
;; ============================================================
;; Added, changed and deleted lines show in the left margin, updated on save
;; and after magit operations.  Loaded when idle, so it never slows startup;
;; the margin appears a moment after the first file opens.
(xueliang-idle-require 'diff-hl 1.0)
(with-eval-after-load 'diff-hl
  (global-diff-hl-mode 1)
  (add-hook 'dired-mode-hook #'diff-hl-dired-mode)                 ; changed files
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh)) ; refresh after magit
;; SPC g n / p jump between hunks, SPC g h shows the hunk at point
(keymap-set tuned-leader-map "g n" '("next hunk" . diff-hl-next-hunk))
(keymap-set tuned-leader-map "g p" '("previous hunk" . diff-hl-previous-hunk))
(keymap-set tuned-leader-map "g h" '("show hunk" . diff-hl-show-hunk))

(defun xueliang-eshell-popup ()
  "Open eshell below the source area, in the current file's directory.
`tuned-windows-mode' splits the window: eshell reuses its own window when
it has one and never replaces Git status, Dired or the tagbar."
  (interactive)
  (xueliang-cd-current-dir)
  (eshell)
  (evil-append-line 1))

;; ============================================================
;; Persistent scratch - like Doom's scratch notes
;; ============================================================
;; `persistent-scratch' restores *scratch* at startup and saves it when
;; Emacs is idle and on exit, so notes survive restarts.  C-x C-s in
;; scratch saves it immediately instead of asking for a file name.
(require 'persistent-scratch)
(setq persistent-scratch-save-file
      (expand-file-name "persistent-scratch.eld" user-emacs-directory)
      persistent-scratch-autosave-interval '(idle . 30))

(defun xueliang-persistent-scratch-drop-empty-modes ()
  "Forget the major mode saved for an empty scratch buffer.
`persistent-scratch-restore' calls the saved mode even when the buffer is
empty.  A *scratch* saved as `org-mode' therefore loads all of Org during
startup: about 120 ms for a buffer with no text.  Drop an autoloaded mode
from every saved empty buffer; a buffer with text keeps its mode, and a
built-in mode such as `text-mode' costs nothing and is kept."
  (when (and persistent-scratch-save-file
             (file-readable-p persistent-scratch-save-file))
    (condition-case nil
        (let ((data (with-temp-buffer
                      (insert-file-contents persistent-scratch-save-file)
                      (read (current-buffer))))
              (changed nil))
          (dolist (buffer data)
            (when (and (vectorp buffer) (>= (length buffer) 4)
                       (equal (aref buffer 1) "")
                       (let ((mode (aref buffer 3)))
                         (and (symbolp mode) (fboundp mode)
                              (autoloadp (symbol-function mode)))))
              (aset buffer 3 nil)
              (setq changed t)))
          (when changed
            (with-temp-file persistent-scratch-save-file
              (let ((print-length nil) (print-level nil))
                (prin1 data (current-buffer))))))
      (error nil))))

;; Only interactive sessions read/write the save file: `just emacs-test'
;; and other batch runs must not overwrite the real scratch notes.
(unless noninteractive
  (xueliang-persistent-scratch-drop-empty-modes)
  (persistent-scratch-setup-default)
  (with-current-buffer (get-scratch-buffer-create)
    (persistent-scratch-mode 1)))

;; My one liner commands
(defun xueliang-find-file-in-dotfiles () (interactive)
  (let ((default-directory xueliang-dotfiles-dir)) (call-interactively #'find-file)))
(defun xueliang-replace-tab-trailing-spaces () (interactive)
  (untabify (point-min) (point-max)) (delete-trailing-whitespace))
(defun xueliang-dired-jump () (interactive)
  (tuned-dired default-directory) (dired-hide-details-mode -1) (hl-line-mode 1))
(defun xueliang-just-make ()
  "Run `just all' in the dotfiles, asynchronously."
  (interactive)
  (xueliang-just-run "all"))

(defun xueliang-daily-websites ()
  "Run the `daily-websites' recipe, asynchronously."
  (interactive)
  (xueliang-just-run "daily-websites"))

;; Some useful alias
(defalias 'xueliang-what-face  #'describe-face)
(defalias 'xueliang-cap-region #'capitalize-region)
(defalias 'xueliang-org-sort   #'org-sort)

;; ============================================================
;; Help keys - symbol lookup with live completion
;; ============================================================
;; The stock C-h a (`apropos-command') reads a pattern first, then builds the
;; buffer.  `describe-symbol' offers functions, variables and faces as Vertico
;; candidates, so Orderless filters while typing; C-q exports the matches to
;; an *Apropos* buffer.  This is the modern replacement for `consult-apropos'.
(keymap-set help-map "a" #'describe-symbol)

;; ============================================================
;; Function keys - match with vim/nvim, plus F2 for Chinese input
;; ============================================================
(define-keymap :keymap global-map
  "<f2>"   #'xueliang-toggle-chinese-input ; pyim on/off, see above
  "<f3>"   #'consult-imenu
  "<f4>"   #'evil-window-delete
  "<f5>"   #'xueliang-eshell-popup
  "<f6>"   #'consult-yank-pop
  "<f7>"   #'tuned-tagbar-toggle      ; Tagbar-like imenu sidebar
  "<f8>"   #'xueliang-imenu-or-org-today
  "<f9>"   #'xueliang-dired-sidebar
  "<f10>"  #'tuned-home
  "<f11>"  #'tuned-tagbar-toggle
  "<f12>"  #'xueliang-open-knowledge-links
  "C-<f4>" #'kill-buffer-and-window)

;; ============================================================
;; Leader keys - my overrides on top of the Spacemacs defaults
;; ============================================================
;; Only my own commands here; Spacemacs-position keys are in
;; tuned-key-bindings.el
(defun xueliang-leader (&rest specs)
  "Bind KEY LABEL COMMAND triples from SPECS under the SPC leader."
  (while specs
    (keymap-set tuned-leader-map (pop specs) (cons (pop specs) (pop specs)))))

(xueliang-leader "b s" "scratch window" #'xueliang-open-scratch-buffer-window
           "c c" "just all"       #'xueliang-just-make
           "f p" "dotfiles"       #'xueliang-find-file-in-dotfiles
           "g b" "blame"          #'tuned-gblame
           "g g" "git status"     #'xueliang-git-status-window)

;; ============================================================
;; Personal modules outside this repo
;; ============================================================
;; My notes folder also holds Emacs Lisp that builds on the settings above
;; (YI.el today, more later).  `file-expand-wildcards' returns nothing when
;; the folder or the files are missing, so a new machine still starts; the
;; files load in name order, so one can rely on another loading first.
;; Errors inside a personal file still surface: they are my own code, and a
;; silent failure is harder to find than a broken start.
(dolist (file (sort (file-expand-wildcards xueliang-personal-el-pattern) #'string<))
  (load file nil 'nomessage))
