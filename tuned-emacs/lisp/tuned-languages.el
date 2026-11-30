;;; tuned-languages.el --- lightweight tree-sitter modes  -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: languages, tree-sitter

;;; Commentary:
;; Programming languages without an IDE: Emacs's tree-sitter major modes
;; replace the regexp-based ones for syntax highlighting, indentation and
;; imenu.  Nothing here starts a language server, opens a completion popup
;; or adds a key binding.
;;
;; A missing grammar never starts a build from a major mode.  The module
;; maps a classic mode to its tree-sitter version only when the grammar is
;; already installed, so a new language file opens in its classic mode, a
;; batch run never stops at a prompt, and opening a file never blocks the
;; editor.  `treesit-auto-install-grammar' is pinned to `never' and
;; `treesit-enabled-modes' to nil, so Emacs's own lazy installation cannot
;; reintroduce the prompt.
;;
;; `tuned-languages-install-grammars' builds the missing grammars in a child
;; Emacs.  The editor keeps running, and when the child ends the new
;; grammars are mapped for the next file opened.
;;
;; The catalog covers the mainstream modes Emacs ships: C, C++, C#, Java,
;; JavaScript, TypeScript, Go, Rust, Python, Ruby, PHP, Bash, Lua, Elixir,
;; HTML, CSS, JSON, YAML, TOML, CMake and Dockerfiles.  Their tree-sitter
;; modes set `treesit-simple-imenu-settings' or their own imenu function, so
;; `imenu', `consult-imenu' and `tuned-tagbar' list functions, classes and
;; sections from the syntax tree.
;;
;; Languages with no built-in tree-sitter mode (Kotlin, Swift, Scala and
;; others) keep their classic mode.  A package can add a ts-mode later; add
;; its entry to `tuned-languages--catalog' when its grammar should be built
;; by the command.

;;; Code:

(require 'seq)
(require 'treesit nil t)

(declare-function tuned-async-child-command "tuned-async-evaluate" (&rest args))
(declare-function tuned-async-live-p "tuned-async" (proc))
(declare-function tuned-async-run "tuned-async" (&rest args))

(defgroup tuned-languages nil
  "Lightweight programming language support."
  :group 'languages
  :prefix "tuned-languages-")

(defconst tuned-languages--catalog
  '((python-mode python-ts-mode python (python))
    (c-mode c-ts-mode c-ts-mode (c))
    (c++-mode c++-ts-mode c-ts-mode (cpp))
    (c-or-c++-mode c-or-c++-ts-mode c-ts-mode (c cpp))
    (cmake-mode cmake-ts-mode cmake-ts-mode (cmake))
    (conf-toml-mode toml-ts-mode toml-ts-mode (toml))
    (csharp-mode csharp-ts-mode csharp-mode (c-sharp))
    (css-mode css-ts-mode css-mode (css))
    (dockerfile-mode dockerfile-ts-mode dockerfile-ts-mode (dockerfile))
    (elixir-mode elixir-ts-mode elixir-ts-mode (elixir))
    (go-mode go-ts-mode go-ts-mode (go))
    (go-mod-mode go-mod-ts-mode go-ts-mode (gomod))
    (go-work-mode go-work-ts-mode go-ts-mode (gowork))
    (heex-mode heex-ts-mode heex-ts-mode (heex))
    (java-mode java-ts-mode java-ts-mode (java))
    (javascript-mode js-ts-mode js (javascript))
    (js-json-mode json-ts-mode json-ts-mode (json))
    (lua-mode lua-ts-mode lua-ts-mode (lua))
    (mhtml-mode mhtml-ts-mode mhtml-ts-mode (html css javascript))
    (php-mode php-ts-mode php-ts-mode (php))
    (ruby-mode ruby-ts-mode ruby-ts-mode (ruby))
    (rust-mode rust-ts-mode rust-ts-mode (rust))
    (sh-mode bash-ts-mode sh-script (bash))
    (typescript-mode typescript-ts-mode typescript-ts-mode (typescript))
    (tsx-mode tsx-ts-mode typescript-ts-mode (tsx))
    (yaml-mode yaml-ts-mode yaml-ts-mode (yaml)))
  "Tree-sitter modes this profile knows.
Each entry is (FALLBACK TS-MODE FEATURE LANGUAGES).  FALLBACK is the
classic major mode, TS-MODE its tree-sitter replacement, FEATURE the
library to load before building a grammar, and LANGUAGES the grammar
languages the mode needs.  An entry is used only when FALLBACK is
defined and every language is installed.")

(defvar tuned-languages--enabled nil
  "Non-nil after `tuned-languages-enable' applied the current settings.")

(defvar tuned-languages--added nil
  "Remappings added by this module, as (FALLBACK . TS-MODE).")

(defvar tuned-languages--install-process nil
  "The child Emacs installing grammars, while it runs.")

(defcustom tuned-languages-enabled-modes t
  "Which tree-sitter major modes to use by default.
`t' uses every catalog mode whose grammar is installed, nil uses none,
and a list names the ts-modes to use.  A mode is still skipped when its
grammar is missing; installing it later enables the mode."
  :type '(choice (const :tag "All available tree-sitter modes" t)
                 (const :tag "No tree-sitter modes" nil)
                 (repeat symbol))
  :set (lambda (symbol value)
         (set-default symbol value)
         (when tuned-languages--enabled
           (tuned-languages-enable)))
  :group 'tuned-languages)

(defun tuned-languages-available-p ()
  "Return non-nil when this Emacs can run tree-sitter modes."
  (and (fboundp 'treesit-available-p)
       (treesit-available-p)))

(defun tuned-languages--entry-enabled-p (entry)
  "Return non-nil when catalog ENTRY should be used.
That needs a defined fallback mode, a selected ts-mode and every
grammar in the entry."
  (pcase-let ((`(,fallback ,ts-mode ,_feature ,languages) entry))
    (and (fboundp fallback)
         (fboundp ts-mode)
         (or (eq tuned-languages-enabled-modes t)
             (memq ts-mode tuned-languages-enabled-modes))
         (seq-every-p #'treesit-language-available-p languages))))

(defun tuned-languages--wanted-remaps ()
  "Return the (FALLBACK . TS-MODE) pairs whose grammars are installed."
  (let (pairs)
    (dolist (entry tuned-languages--catalog)
      (when (tuned-languages--entry-enabled-p entry)
        (push (cons (car entry) (cadr entry)) pairs)))
    (nreverse pairs)))

(defun tuned-languages--apply-remaps ()
  "Add the remappings for installed grammars to `major-mode-remap-alist'."
  (dolist (pair tuned-languages--added)
    (setq major-mode-remap-alist (delete pair major-mode-remap-alist)))
  (setq tuned-languages--added nil)
  (dolist (pair (tuned-languages--wanted-remaps))
    ;; A mapping the user already has is left alone and never removed.
    (unless (assoc (car pair) major-mode-remap-alist)
      (push pair major-mode-remap-alist)
      (push pair tuned-languages--added))))

;;;###autoload
(defun tuned-languages-enable ()
  "Use tree-sitter major modes whose grammars are already installed.
The command never installs a grammar and never prompts.  It also pins
`treesit-auto-install-grammar' to `never' and `treesit-enabled-modes' to
nil so Emacs's own lazy installation cannot prompt from a mode body."
  (interactive)
  (if (not (tuned-languages-available-p))
      (progn
        (setq tuned-languages--enabled nil)
        (message "tuned-languages: this Emacs was built without tree-sitter")
        nil)
    (when (boundp 'treesit-auto-install-grammar)
      (customize-set-variable 'treesit-auto-install-grammar 'never))
    (when (boundp 'treesit-enabled-modes)
      (customize-set-variable 'treesit-enabled-modes nil))
    (tuned-languages--apply-remaps)
    (setq tuned-languages--enabled t)))

;;;###autoload
(defun tuned-languages-disable ()
  "Return to the classic regexp-based major modes.
Only the mappings this module added are removed; unrelated mappings the
user made stay."
  (interactive)
  (dolist (pair tuned-languages--added)
    (setq major-mode-remap-alist (delete pair major-mode-remap-alist)))
  (setq tuned-languages--added nil
        tuned-languages--enabled nil))

;;;###autoload
(defun tuned-languages-toggle ()
  "Toggle between tree-sitter and classic major modes."
  (interactive)
  (if tuned-languages--enabled
      (tuned-languages-disable)
    (tuned-languages-enable)))

;;; Installing grammars in a child Emacs

(defun tuned-languages--catalog-languages ()
  "Return every grammar language the catalog names, once."
  (seq-uniq
   (apply #'append
          (mapcar (lambda (entry) (nth 3 entry)) tuned-languages--catalog))))

(defun tuned-languages--missing-languages ()
  "Return the catalog grammars that are not installed."
  (seq-filter (lambda (language)
                (not (treesit-language-available-p language)))
              (tuned-languages--catalog-languages)))

(defun tuned-languages--features (languages)
  "Return the libraries that carry recipes for LANGUAGES."
  (seq-uniq
   (delq nil
         (mapcar (lambda (entry)
                   (when (seq-intersection languages (nth 3 entry))
                     (nth 2 entry)))
                 tuned-languages--catalog))))

(defun tuned-languages--read-language ()
  "Read one missing grammar language."
  (let ((missing (tuned-languages--missing-languages)))
    (unless missing
      (user-error "Every catalog grammar is already installed"))
    (intern (completing-read "Tree-sitter grammar: "
                             (mapcar #'symbol-name missing)
                             nil t))))

(defun tuned-languages--install-form (languages)
  "Return the child Emacs form that installs LANGUAGES.
The child checks for a recipe before calling the installer, so a missing
recipe becomes one recorded failure instead of a prompt."
  `(progn
     (require 'treesit)
     (dolist (feature ',(tuned-languages--features languages))
       (require feature nil t))
     (let (failed)
       (dolist (language ',languages)
         (unless (treesit-language-available-p language)
           (cond
            ((not (assq language treesit-language-source-alist))
             (push (cons language "no recipe") failed))
            (t
             (condition-case err
                 (progn
                   (treesit-install-language-grammar language)
                   (unless (treesit-language-available-p language)
                     (push (cons language "not loadable after install") failed)))
               (error
                (push (cons language (error-message-string err)) failed)))))))
       (when failed
         (princ (format "tuned-languages: failed: %S\n" failed))
         (kill-emacs 1)))))

(defun tuned-languages--install-finished (languages output code)
  "Record the child result for LANGUAGES, OUTPUT and CODE."
  (setq tuned-languages--install-process nil)
  (when tuned-languages--enabled
    (tuned-languages--apply-remaps))
  (if (zerop code)
      (message "tuned-languages: installed %s; reopen the file to use it"
               (mapconcat #'symbol-name languages ", "))
    (let ((buffer (get-buffer-create "*tuned-languages-install*")))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert output)))
      (display-buffer buffer)
      (message "tuned-languages: grammar installation failed; see %s"
               (buffer-name buffer)))))

;;;###autoload
(defun tuned-languages-install-grammars (&optional language)
  "Install missing tree-sitter grammars in a child Emacs.
With no argument install every missing catalog grammar.  With a prefix
argument, or LANGUAGE, install one language.  The child runs in the
background, so editing and batch jobs never block; when it ends, the new
grammars are mapped for files opened afterwards."
  (interactive
   (list (when current-prefix-arg (tuned-languages--read-language))))
  (unless (tuned-languages-available-p)
    (user-error "This Emacs was built without tree-sitter"))
  (require 'tuned-async)
  (require 'tuned-async-evaluate)
  (when (and tuned-languages--install-process
             (tuned-async-live-p tuned-languages--install-process))
    (user-error "A tree-sitter grammar installation is already running"))
  (let ((languages (if language
                       (ensure-list language)
                     (tuned-languages--missing-languages))))
    (unless languages
      (user-error "Every catalog grammar is already installed"))
    (setq tuned-languages--install-process
          (tuned-async-run
           :command (tuned-async-child-command
                     :form (format "%S" (tuned-languages--install-form
                                         languages)))
           :owner nil
           :name "tuned-languages-install"
           :on-done (lambda (output code)
                      (tuned-languages--install-finished
                       languages output code))))
    (message "tuned-languages: installing %s in the background"
             (mapconcat #'symbol-name languages ", "))
    tuned-languages--install-process))

(provide 'tuned-languages)
;;; tuned-languages.el ends here
