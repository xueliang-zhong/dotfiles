;;; xueliang-config.el --- Framework-neutral settings and bindings -*- lexical-binding: t -*-

;; ============================================================
;; Platform, Paths and Appearance
;; ============================================================
(defconst xueliang-mac-p (eq system-type 'darwin))
(defconst xueliang-win-p (eq system-type 'windows-nt))
;; The same font weight looks different per platform: `semi-bold' is right on
;; macOS, while Windows needs `medium' to get the same visual weight.
(defconst xueliang-font-weight (if xueliang-win-p 'medium 'semi-bold))
(defvar xueliang-dotfiles-dir
  (or (and (boundp 'tuned-dotfiles) tuned-dotfiles) "~/workspace/dotfiles/")
  "The dotfiles checkout: the one the profile stub names, when there is one.")
(defvar xueliang-links-file "~/workspace/xzhong-links.txt")
(defvar xueliang-personal-el-pattern "~/workspace/life-notes/*.el"
  "Wildcard for my personal Emacs Lisp files, loaded after this file.")
;; ============================================================
;; Util functions
;; ============================================================

;;; Code:

;; Set by config.el; declared here so the byte compiler knows them.
(defvar xueliang-dotfiles-dir)
(defvar xueliang-links-file)
(defvar xueliang-macism)

;; ============================================================
;; macOS: insert # with a key chord
;; ============================================================
;; On some macOS keyboard layouts # is Option-3.  Emacs treats Option as Meta, so the
;; key arrives as M-3 (`digit-argument') and # cannot be typed.  Insert it
;; wherever text is entered; normal state keeps M-3 as a numeric prefix.
(defun xueliang-insert-hash ()
  "Insert `#', the Option-3 character on a UK Mac keyboard."
  (interactive)
  (let ((last-command-event ?#))
    (self-insert-command 1)))

(defun xueliang-isearch-insert-hash ()
  "Add `#' to the current isearch string."
  (interactive)
  (isearch-printing-char ?#))

;; ============================================================
;; First-use latency - pay one-time costs while idle
;; ============================================================
;; Emacs cannot load packages asynchronously in-process.
;; Idle timers are the safe compromise: they run only when you are not typing.
(defun xueliang-require-silently (feature)
  "Require FEATURE without echo-area or *Messages* output."
  (let ((inhibit-message t) (message-log-max nil)) (ignore-errors (require feature))))

(defun xueliang-idle-require--load (package)
  "Load PACKAGE for `xueliang-idle-require', reporting a failure.
Named, not a lambda, so a profiler or a perf trace shows which package it loads."
  ;; Outside the silent `let' in the helper, so a failure still shows.
  (unless (xueliang-require-silently package)
    (message "xueliang-idle-require: could not load %s" package)))

(defun xueliang-idle-require (package priority)
  "Load PACKAGE once Emacs has been idle for PRIORITY half-seconds.
PRIORITY 0 or below disables the load: no timer is registered, so a
line can be switched off without deleting it."
  ;; Deliberately a plain `when': Emacs treats a zero or negative idle
  ;; delay as "ripe now", the opposite of switching the load off.
  (when (> priority 0)
    (run-with-idle-timer (* 0.5 priority) nil
                         #'xueliang-idle-require--load package)))

;; Saving a file in a new folder creates the folder, like `mkdir -p'
(defun xueliang-create-missing-directories-h ()
  "Create missing parent directories before saving current file."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (make-directory (file-name-directory buffer-file-name) t)))

;; Completion in file order: vertico or any sorter would otherwise re-sort lists
;; such as a links file or the lines of the buffer
(defun xueliang-read-in-order (prompt candidates &optional initial)
  "Pick one of CANDIDATES with PROMPT, keeping their order (the UI may re-sort)."
  (completing-read prompt
                   (lambda (str pred action)
                     (if (eq action 'metadata)
                         '(metadata (display-sort-function . identity)
                                    (cycle-sort-function . identity))
                       (complete-with-action action candidates str pred)))
                   nil nil initial))

(defun xueliang-flash-yanked-text (beg end &rest _)
  (when (called-interactively-p 'any)
    (pulse-momentary-highlight-region beg end 'xueliang-yank-flash)))

;; Split and move into the new window, like vim's :vs / :sp
(defun xueliang-split-right () (interactive) (select-window (split-window-right)))

(defun xueliang-split-below () (interactive) (select-window (split-window-below)))

;; Vim's `x' on an empty line does nothing.  Evil's operator motion instead
;; signals `end-of-line', and `evil-motion-range' logs it as a message for
;; every keypress, which fills *Messages* with "End of line".  The error
;; happens while `evil-delete-char' reads its interactive range, before its
;; body, so an advice on the function cannot stop it.  Bind normal-state `x'
;; to a command that returns before calling the operator.
(defun xueliang-evil-delete-char ()
  "Delete the character at point, doing nothing at end of line.
Visual state keeps Evil's own command, which deletes the selection."
  (interactive)
  (unless (eolp)
    (call-interactively #'evil-delete-char)))

(with-eval-after-load 'evil
  (keymap-set evil-normal-state-map "x" #'xueliang-evil-delete-char))

;; Vim's `u' and `C-r' at the end of the undo history do nothing; Emacs's
;; `undo-only' and `undo-redo' signal a user-error, and the command loop
;; logs it as "No further undo information" for every keypress.  Swallow
;; only those history-end errors; a real error is signalled as before.
(defun xueliang-evil-undo--around (command &rest args)
  "Call COMMAND; an exhausted undo or redo history is a silent no-op.
The informational \"Undo\"/\"Redo\" messages are suppressed too."
  (condition-case err
      (let ((inhibit-message t)
            (message-log-max nil))
        (apply command args))
    (user-error
     (if (string-match-p
          "\\`\\(No .*\\(undo\\|redo\\)\\|Nothing to \\(undo\\|redo\\)\\)"
          (error-message-string err))
         nil
       (signal (car err) (cdr err))))))

(with-eval-after-load 'evil
  (dolist (command '(evil-undo evil-redo))
    (advice-add command :around #'xueliang-evil-undo--around)))

;; TAB inserts two spaces, the common Vim indentation.  In Org it also expands
;; structure templates: `<s' + TAB is a src block, which `org-cycle' does in
;; normal state but this command would hide.
(defun xueliang-org-tempo-expand ()
  "Expand the Org structure template at point; non-nil when it did."
  (when (and (derived-mode-p 'org-mode)
             (fboundp 'org-tempo-complete-tag))
    (org-tempo-complete-tag)))

(defun xueliang-tab-indent ()
  (interactive)
  (unless (xueliang-org-tempo-expand)
    (insert "  ")))

(defun xueliang-ime-english ()
  "Switch the macOS input source to the British layout, without waiting.
`macism' needs about 75 ms (it starts a process and asks the system to
switch), and `call-process' put that time between ESC and normal state:
every insert-state exit froze for that long after typing CJK text.  Nothing
depends on the result, so start the process and return."
  (when xueliang-macism
    (make-process :name "xueliang-macism" :noquery t :buffer nil
                  :command (list xueliang-macism "com.apple.keylayout.British"))))

;; ============================================================
;; Input method - pyim behind one key
;; ============================================================
;; pyim runs the input method in Emacs Lisp, so the macOS IME never has to
;; talk to Emacs while a key is being read.  These helpers keep it out of the
;; way where the keys are commands rather than text.
(declare-function evil-insert-state-p "evil")
(declare-function evil-replace-state-p "evil")

(defun xueliang-pyim-english-p ()
  "Non-nil when pyim should pass keys through as English.
CJK input is for typing text: pyim stays out of the minibuffer, out of
isearch, and out of every Evil state except insert and replace."
  (or (minibufferp)
      (bound-and-true-p isearch-mode)
      (and (bound-and-true-p evil-mode)
           (not (or (evil-insert-state-p) (evil-replace-state-p))))))

(defun xueliang-toggle-chinese-input ()
  "Turn pyim on or off and say which one is active (F2).
Turning it on also switches the macOS input source to English: a system
IME left active would consume the keys before pyim sees them."
  (interactive)
  (toggle-input-method)
  (if (equal current-input-method "pyim")
      (progn (xueliang-ime-english)
             (message "中文输入 (pyim)"))
    (message "English")))

(defun xueliang-chinese-input-title ()
  "Frame-title prefix while pyim is the buffer's input method.
The mode line's \"PYIM\" is easy to miss, the frame title is not."
  (if (equal current-input-method "pyim") "(中文拼音) " ""))

(defun xueliang-refresh-frame-title (&rest _)
  "Recompute the frame title, which shows the pyim state.
Runs from `input-method-activate-hook' and `input-method-deactivate-hook';
the title is evaluated at the next redisplay, after the state changed."
  (force-mode-line-update t))

;; Golden ratio: the candidate list takes 38.2% of the frame height, like
;; the F9 sidebar.  Computed for every minibuffer, so a resized frame gets
;; a resized list, exactly like the old `ivy-height-alist' function.
(defun xueliang-vertico-golden-count ()
  "Size the Vertico list to the golden ratio of the frame height."
  (setq-local vertico-count (max 5 (round (* 0.382 (frame-height))))))

;; Orderless is a search style: it matches every candidate.  In a buffer the
;; backends hand it hundreds per keystroke (1844 Emacs Lisp symbols for a
;; two-letter prefix), and it cost three times as much as prefix matching
;; (20 ms against 6 ms).  Multi-word search pays off in the minibuffer
;; (M-x, find-file, ...), so buffers keep the global prefix style and the
;; minibuffer switches to orderless.
(defun xueliang-minibuffer-orderless ()
  "Match minibuffer candidates with orderless, then plain prefix matching."
  (setq-local completion-styles '(orderless basic)))

;; Project search: ripgrep where it is installed, grep where it is not (on
;; Windows, by default).  consult-grep is asynchronous too, so the same
;; indicator animates.  `SPC p s', `SPC s p' and `SPC *' all go through it.
(defun xueliang-search-project (&optional initial)
  "Search the project with ripgrep, or with grep where ripgrep is not installed.
INITIAL is the text the search starts with."
  (interactive)
  (if (executable-find "rg")
      (consult-ripgrep nil initial)
    (consult-grep nil initial)))

;; `SPC *': like Vim's <leader>*, search the project for the symbol
;; under the cursor.  No symbol under point just opens an empty prompt.
(defun xueliang-search-project-at-point ()
  "Search the project for the symbol at point."
  (interactive)
  (xueliang-search-project (thing-at-point 'symbol t)))

;; ============================================================
;; Dabbrev for CJK and large buffers
;; ============================================================
;; `cape-dabbrev' scans the whole buffer for every candidate list, so the
;; query grows with the file: 20 ms in a 1.2 MB Org file.  In CJK text a
;; "word" has no spaces around it, so the only candidates are whole
;; sentences: useless and slow.  Skip both cases; `M-/' completes on demand.
(defvar xueliang-cape-dabbrev-max-buffer-size 200000
  "Buffers larger than this do not complete from dabbrev automatically.
Above this size the full-buffer scan costs several milliseconds per
query; set it higher only if completion matters more than the lag.")

(declare-function cape-dabbrev "cape")
(declare-function cape-capf-super "cape")
(declare-function cape-file "cape")

(defun xueliang--cjk-word-char-p (char)
  "Non-nil when CHAR is a word character of a CJK script."
  (and char
       (memq (char-syntax char) '(?w ?_))
       (memq (aref char-script-table char)
             '(han kana bopomofo hangul cjk-misc))))

(defun xueliang-cape-dabbrev ()
  "Complete from buffer words, where that is cheap and useful.
Acts like `cape-dabbrev' except after a CJK word, where the candidates
would be whole sentences, and in buffers larger than
`xueliang-cape-dabbrev-max-buffer-size'."
  (unless (or (> (buffer-size) xueliang-cape-dabbrev-max-buffer-size)
              (xueliang--cjk-word-char-p (char-before)))
    (cape-dabbrev)))

;; `emacs-lisp-mode' installs its own buffer-local CAPF, so the global
;; dabbrev entry never runs. Merge it in: symbols typed in this file (even
;; before they are evaluated) now complete too.
(defun xueliang-elisp-completion-setup ()
  "Merge buffer words into Emacs Lisp completion."
  (setq-local completion-at-point-functions
              (list (cape-capf-super #'elisp-completion-at-point
                                     #'xueliang-cape-dabbrev
                                     #'cape-file)
                    t)))

(defun xueliang-insert-snippet ()
  "Insert a yasnippet for the current mode (Spacemacs SPC i s)."
  (interactive)
  (require 'yasnippet)
  (yas-minor-mode 1)
  (yas-insert-snippet))

(defun xueliang-new-snippet ()
  "Create a new yasnippet for the current mode."
  (interactive)
  (require 'yasnippet)
  (yas-new-snippet))

;; Layout stays  | sidebar | code window |  : open the file in the code
;; window, never in Git status, eshell, the tagbar or another special
;; window.  `tuned-dired-find-file-other-window' picks the window, and
;; splits only when there is no editing window to reuse.
(defun xueliang-dired-open ()
  "Open the file at point in a source window, reusing it if there is one."
  (interactive)
  (tuned-dired-find-file-other-window))

;; ============================================================
;; Eshell Settings - Shell keys like in a terminal
;; ============================================================
(defun xueliang-eshell-setup ()
  "Insert-state keys for eshell, then start ready to type a command."
  (define-keymap :keymap evil-insert-state-local-map
    ;; RET submits the command. Newer evil-collection binds it to `newline'
    ;; (repl-newline theme), which silently swallows the command.
    "RET"        #'eshell-send-input
    "<return>"   #'eshell-send-input
    "s-<return>" #'eshell-send-input
    ;; Readline-style keys: C-a line start, C-k kill, C-r history, C-d quit
    "C-a"        #'eshell-bol
    "C-k"        #'kill-line
    "C-r"        #'consult-history
    "TAB"        #'completion-at-point
    "C-d"        #'kill-buffer-and-window
    "<f1>"       #'evil-force-normal-state) ; F1 acts like ESC, just like tmux
  (evil-insert-state))

(defun xueliang-org-open-at-point ()
  "Open Org links, otherwise keep normal RET behavior." (interactive)
  (if (and (derived-mode-p 'org-mode)
           (eq (org-element-type (org-element-context)) 'link))
      (org-open-at-point)
    (evil-ret)))

;; Links to notes open in a split so the current note stays visible
(defun xueliang-org-open-at-point-split-advice (orig-fn &optional arg)
  "Open Org links with RET in a split, except web URLs and files."
  (let* ((ret-pressed (member (key-description (this-single-command-keys))
                              '("RET" "<return>")))
         (context (and (derived-mode-p 'org-mode) (org-element-context)))
         (linkp (and context (eq (org-element-type context) 'link)))
         (web-linkp (member (and linkp (org-element-property :type context))
                            '("http" "https" "file"))))
    (when (and (null arg) ret-pressed linkp (not web-linkp))
      (select-window (or (ignore-errors (split-window-right)) (split-window-below))))
    (funcall orig-fn arg)))

(defun xueliang-org-sort-upheading ()
  "Sort org tree entries by todo order." (interactive)
  (when (derived-mode-p 'org-mode)
    (evil-next-line 1) (outline-up-heading 1 t) (org-sort-entries nil ?o)))

;; ============================================================
;; Helper functions
;; ============================================================
(defun xueliang-cd-current-dir ()
  "cd to directory of current buffer/file." (interactive)
  (when buffer-file-name
    (cd (file-name-directory buffer-file-name))
    (message "pwd: %s" default-directory)))

(defun xueliang-complete-line ()
  "Like vim's Blines completion." (interactive)
  (let ((line (xueliang-read-in-order "Complete Line > "
                                      (split-string (buffer-string) "\n" t)
                                      (string-trim-right (or (thing-at-point 'line) "")))))
    (delete-region (line-beginning-position) (line-end-position))
    ;; Drop font-lock's face properties; redisplay adds them back where needed.
    (insert (substring-no-properties line))))

;; F9: file tree, a narrow async dired window on the far left
(defconst xueliang-dired-sidebar--parameter 'xueliang-dired-sidebar
  "Window parameter that marks the window F9 opened.")

(defun xueliang-dired-sidebar--window ()
  "Return the window F9 opened, or nil."
  (seq-find (lambda (window)
              (window-parameter window xueliang-dired-sidebar--parameter))
            (window-list)))

(defun xueliang-dired-sidebar--dired-p (window)
  "Non-nil when WINDOW shows a `tuned-dired' buffer."
  (with-current-buffer (window-buffer window)
    (derived-mode-p 'tuned-dired-mode)))

(defun xueliang-dired-sidebar--width ()
  "Return the sidebar width in columns, a fifth of the frame."
  (max 20 (round (* 0.2 (frame-width)))))

(defun xueliang-dired-sidebar ()
  "Toggle an async dired sidebar on the far left.
The sidebar is its own window split off the frame root, so opening it
never deletes, reuses or replaces another window; closing it deletes only
the sidebar, never the windows beside it."
  (interactive)
  (if-let* ((sidebar (xueliang-dired-sidebar--window)))
      (if (xueliang-dired-sidebar--dired-p sidebar)
          ;; A sole window cannot be deleted; replacing its buffer closes the view.
          (if (one-window-p)
              (kill-buffer (window-buffer sidebar))
            (delete-window sidebar))
        ;; The window was turned into something else; give it back to Dired.
        (select-window sidebar)
        (tuned-dired default-directory)
        (dired-hide-details-mode 1))
    (xueliang-cd-current-dir)
    (let ((buffer (tuned-dired-noselect default-directory))
          (window (split-window (frame-root-window)
                                (- (xueliang-dired-sidebar--width)) 'left)))
      (set-window-parameter window xueliang-dired-sidebar--parameter t)
      (set-window-buffer window buffer)
      (select-window window)
      (dired-hide-details-mode 1)
      (hl-line-mode 1))))

(defun xueliang-imenu-or-org-today ()
  "In Org jump to today's timestamp, elsewhere imenu." (interactive)
  (if (derived-mode-p 'org-mode)
      (consult-line (format-time-string "<%Y-%m-%d"))
    (consult-imenu)))

;; F12: fast search in a pre-compiled URL list
(defun xueliang-open-knowledge-links ()
  "Pick a line from my links file and open its URL or file link." (interactive)
  (let ((line (xueliang-read-in-order
               "Knowledge Link: "
               (with-temp-buffer (insert-file-contents xueliang-links-file)
                                 (split-string (buffer-string) "\n" t)))))
    (when (string-match "\\(\\(?:https?://\\|file:\\)[^ \t]+\\)" line)
      (require 'org) (org-link-open-from-string (match-string 1 line)))))

(defun xueliang-sum-numbers-in-region (start end)
  (interactive "r")
  (message "Sum: %s" (apply #'+ (mapcar #'string-to-number
                                        (split-string (buffer-substring start end))))))

(defun xueliang-open-scratch-buffer-window ()
  "Show the persistent scratch buffer on the right, or jump to it."
  (interactive)
  (let ((buffer (get-scratch-buffer-create)))
    (if-let* ((window (get-buffer-window buffer t)))
        (select-window window)
      (xueliang-split-right)
      (switch-to-buffer buffer))))

(defun xueliang-git-status-window ()
  "Open my Git status, preferring a right split." (interactive)
  (setq-local split-width-threshold 10) ; prefer vsplit
  (xueliang-cd-current-dir)
  (turn-on-diff-hl-mode) (tuned-git-status))

(defun xueliang-just-run (&rest args)
  "Run `just' with ARGS in the dotfiles, asynchronously.
ARGS are the recipe and its arguments.  Output streams into
`*compilation*', so `next-error' jumps to the failing file:line, the
buffer keeps the log, and a failed recipe stays visible instead of
disappearing with the shell command's temporary buffer."
  (let ((default-directory (expand-file-name xueliang-dotfiles-dir)))
    (compile (mapconcat #'identity (cons "just" args) " "))))

;; ============================================================
;; org-indent spinner - a single dot after org-indent's lighter while it works
;; ============================================================
;; org-indent initializes a buffer in idle slices (see `org-indent-agent-active-delay'
;; in config.el).  While a buffer is still on its list, a single-dot spinner
;; follows the lighter in the minor-mode list, so the work is visible.
(require 'tuned-spinner)
(defvar org-indent-agentized-buffers)

(defvar-local xueliang-org-indent--glyph nil
  "Single-dot spinner frame shown after org-indent's lighter, or nil.")

(defun xueliang-org-indent--draw (frame)
  "Show FRAME after org-indent's lighter; nil clears it."
  (setq xueliang-org-indent--glyph frame)
  (force-mode-line-update))

(defun xueliang-org-indent--around (original buffer delay)
  "Run ORIGINAL on BUFFER for DELAY, with a spinner while org-indent is busy."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless (tuned-spinner-running-p)
        (tuned-spinner-start #'xueliang-org-indent--draw
                          :frames tuned-spinner-one-dot-frames
                          :interval tuned-spinner-one-dot-interval))))
  (unwind-protect
      (funcall original buffer delay)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (unless (memq buffer org-indent-agentized-buffers)
          (tuned-spinner-stop))))))

(defun xueliang-org-indent-spinner-install ()
  "Advise org-indent's buffer initialization and extend its lighter with the spinner."
  (advice-add 'org-indent-initialize-buffer :around #'xueliang-org-indent--around)
  (let* ((entry (assq 'org-indent-mode minor-mode-alist))
         (lighter (cadr entry)))
    (when entry
      (setcdr entry
              (list `(:eval (concat ,lighter
                                    (if xueliang-org-indent--glyph
                                        (concat " " xueliang-org-indent--glyph)
                                      ""))))))))

;; ============================================================
;; Big org files skip folding at startup
;; ============================================================
;; `org-startup-folded' 'content folds every heading when a file opens: on a
;; 5 MB file with 12000 headings that is about 340 ms of the open time.  For
;; buffers at least `xueliang-org-big-buffer-size' characters, the fold is
;; skipped for that open.  A #+STARTUP: line in the file still wins.
(defvar org-startup-folded)

(defvar xueliang-org-big-buffer-size (* 1024 1024)
  "Org buffers at least this many characters open unfolded.")

(defun xueliang-org--around-mode (original &rest args)
  "Run ORIGINAL (`org-mode') with folding off when the buffer is big."
  (let ((org-startup-folded
         (if (>= (buffer-size) xueliang-org-big-buffer-size)
             'showeverything
           org-startup-folded)))
    (apply original args)))

(with-eval-after-load 'org
  (advice-add 'org-mode :around #'xueliang-org--around-mode))

(require 'tuned-completion)         ; the Vim-like completion menu and its TAB
;; TAB's normal behaviour, and the Org template check that must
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
  ;; Direct CJK and symbol fallback on MacOS: avoids a slow full
  ;; system-font scan when drawing at the first time
  (when xueliang-mac-p
    (set-fontset-font t 'han (font-spec :family "PingFang SC"))
    (set-fontset-font t 'cjk-misc (font-spec :family "PingFang SC"))
    (set-fontset-font t '(#x4dc0 . #x4dff) (font-spec :family "Apple Symbols")))
  (set-frame-parameter nil 'fullscreen 'maximized))

(add-to-list 'default-frame-alist '(fullscreen . maximized)) ; new frames too

;; Fall back to tokyo-night if the theme is missing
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
;; Global Settings
;; ============================================================
(setq auto-revert-verbose nil
      global-auto-revert-non-file-buffers t ; keep dired etc. fresh too
      initial-major-mode 'text-mode         ; *scratch* is notes
      initial-scratch-message nil)          ; *scratch* starts empty, no boilerplate

;; No beeps: C-g, reaching a buffer edge and similar errors stay silent
(setq ring-bell-function #'ignore
      visible-bell nil)

;; Recent files: keep a long history and never prune it silently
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

;; Keep indentation and tab behaviour consistent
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

;; Long lines stay on one line, like Vim's `set nowrap': no wrapping
;; by default in any buffer, not only dired, org and prog modes.
(setq-default truncate-lines t)

(add-hook 'before-save-hook #'xueliang-create-missing-directories-h)

;; ============================================================
;; Evil Mode Settings
;; ============================================================
;; Flash yanked text briefly, like Vim's highlight-on-yank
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
    ;; Vim-style: C-u scrolls up half a page (C-d already scrolls down).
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
;; and consult; only the additions to it are here.
(require 'vertico-repeat)                ; `SPC r l': repeat the last list
(add-hook 'minibuffer-setup-hook #'vertico-repeat-save)

(add-hook 'minibuffer-setup-hook #'xueliang-vertico-golden-count)

;; minibuffer may grow past the default 25%
(setq max-mini-window-height 0.5)

;; Minibuffer keys as in the old ivy-mode-map: C-k deletes to end of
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
;; Input method - pyim, in Lisp instead of the macOS IME
;; ============================================================
;; The macOS input method handles each key inside Emacs's C key handler,
;; synchronously; the first key after switching languages waited for it
;; (about 200 ms, and a Lisp trace cannot see the wait).  pyim runs the
;; input method in Lisp: no system round trip, and the tracer sees every
;; step.  Its stock dictionary is small (about 100,000 words, from
;; libpinyin), so candidates are plainer than Apple's; a larger dictionary
;; or the Rime backend can be added later.  Keep the macOS input source on
;; English (see `xueliang-ime-english'): an active system IME would consume
;; the keys before pyim ever sees them.
(require 'pyim-basedict nil t)           ; registers the dictionary, lazily
(when (featurep 'pyim-basedict) (pyim-basedict-enable))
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

;; The single-dot spinner that shows org-indent working: see the Util functions in this file.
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

;; One-line commands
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
;; Function keys - match Vim, plus F2 for the input method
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
;; Leader keys on top of the Spacemacs defaults
;; ============================================================
;; Only the commands defined here; Spacemacs-position keys are in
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
;; Modules outside this repo
;; ============================================================
;; A folder outside this repo may hold Emacs Lisp that builds on these
;; settings.  `file-expand-wildcards' returns nothing when the folder or the
;; files are missing, so a fresh machine still starts; the files load in name
;; order, so a file can rely on another loading first.  Errors inside such a
;; file still surface, so a failure is not silent.
(dolist (file (sort (file-expand-wildcards xueliang-personal-el-pattern) #'string<))
  (load file nil 'nomessage))
