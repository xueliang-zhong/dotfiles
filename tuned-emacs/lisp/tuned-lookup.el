;;; tuned-lookup.el --- Asynchronous keyword lookup for K -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (tuned-async "0.1.0") (tuned-spinner "0.2.0") (tuned-windows "0.1.0"))
;; Keywords: help, tools

;;; Commentary:

;; `K' in Evil calls `evil-lookup-func', whose default is `woman'.  WoMan
;; formats the page inside Emacs, synchronously: on a large page the call
;; blocks for seconds before anything appears, and the default function
;; prompts for the topic even though Evil already knows the word at point.
;;
;; This file gives Evil a lookup that never blocks.  The active region, or
;; the word at point, is the topic; there is no prompt.  An Emacs Lisp
;; symbol with a docstring opens its help buffer at once, because most
;; lookups in this configuration are symbols.  Everything else runs `man'
;; in the background through `tuned-async'; the page is inserted into a
;; read-only buffer, and its cross references become buttons.  A word with
;; no man page prints one message and opens no buffer.
;;
;; The man page is fetched once, and only when the page arrives is a
;; window opened.  Starting another lookup in the same buffer replaces the
;; one in flight, and killing the buffer stops it.
;;
;; The page is a special buffer with its own `lookup' window role.  It reuses
;; any window that is not in `tuned-windows-respected-roles', so it never
;; takes the window of Git status, Dired, the tagbar or eshell.  See
;; `tuned-windows' and doc/tuned-windows.md.
;;
;; See doc/tuned-lookup.md.

;;; Code:

(require 'subr-x)
(require 'tuned-async)
(require 'tuned-spinner)
(require 'tuned-windows) ; the page is a `lookup' special window

;; `tuned-jobs' loads on the first task, not at startup.
(autoload 'tuned-jobs-register "tuned-jobs" nil nil)

(declare-function describe-symbol "help-fns" (symbol))
(declare-function Man-fontify-manpage "man" ())
(defvar Man-arguments)
(defvar evil-lookup-func)

;; `man.el' picks its `man -k' arguments at load time by running
;; `man -k apropos' synchronously.  On macOS that rebuilds the whatis
;; database (and chokes on dangling Homebrew symlinks), which took 3.5 to
;; 4.5 s here -- inside the completion callback of the first lookup, so it
;; froze Emacs.  Bind the variable before the library loads: its `defvar'
;; then leaves the value alone, and the lookup never uses that detection
;; anyway (it passes the topic to `man' directly).  See doc/tuned-lookup.md.
(defvar Man-man-k-flags '("-k"))

(defgroup tuned-lookup nil
  "Asynchronous keyword lookup for `evil-lookup'."
  :group 'help
  :prefix "tuned-lookup-")

(defcustom tuned-lookup-program "man"
  "Program that writes a manual page to standard output.
Set it to a full path when `man' is not on the executable path.  With
no program, only Emacs Lisp symbols are looked up."
  :type 'string
  :group 'tuned-lookup)

(defcustom tuned-lookup-timeout 10
  "Seconds before a manual page lookup is abandoned."
  :type 'number
  :group 'tuned-lookup)

(defcustom tuned-lookup-doc-first t
  "Whether a documented Emacs Lisp symbol opens its help.
When nil, `tuned-lookup' always searches a man page, as WoMan does.
`tuned-lookup-man' always searches a man page."
  :type 'boolean
  :group 'tuned-lookup)

(defconst tuned-lookup--window-action
  '(tuned-windows-display-buffer-action)
  "Display action shared by help and man pages.
The default strategy already treats help, lookup and `*Messages*' as
reusable: both prefer a source-code window, including scratch, then a
result window, and only then split a new one.")

;; ============================================================
;; The topic
;; ============================================================

(defconst tuned-lookup--topic-chars "-[:alnum:]_+./@~%#!$?:"
  "Characters kept in a topic found around point.
A leading hyphen is literal in `skip-chars' syntax, and `[:alnum:]'
takes letters and digits from every script, not only ASCII.")

(defun tuned-lookup--clean (text)
  "Return TEXT without surrounding whitespace or punctuation."
  (string-trim
   (replace-regexp-in-string "\\`[^[:alnum:]_]+" ""
                             (replace-regexp-in-string
                              "[^[:alnum:]_]+\\'" "" text))))

(defun tuned-lookup-word-at-point ()
  "Return the lookup topic at point, or an empty string.
The topic keeps letters, digits, `_', `-', `.', `/', `+', `@', `~',
`%', `#', `!', `$', `?' and `:'; surrounding punctuation is removed,
so `(printf(3),' gives `printf' and `doc/tuned-async.md,' keeps its
path and drops the comma."
  (save-excursion
    (skip-chars-backward tuned-lookup--topic-chars)
    (let ((start (point)))
      (skip-chars-forward tuned-lookup--topic-chars)
      (tuned-lookup--clean (buffer-substring-no-properties start (point))))))

(defun tuned-lookup-topic ()
  "Return the active region, or else the topic at point."
  (if (use-region-p)
      (tuned-lookup--clean
       (buffer-substring-no-properties (region-beginning) (region-end)))
    (tuned-lookup-word-at-point)))

;; ============================================================
;; Emacs Lisp symbols
;; ============================================================

(defun tuned-lookup--function-doc (symbol)
  "Return SYMBOL's function documentation, or nil.
Emacs 31 keeps an interpreted function as an `interpreted-function'
object; when the only body form is the docstring, `documentation'
misses it, so read that slot directly."
  (let ((function (and (fboundp symbol) (symbol-function symbol))))
    ;; A macro is `(macro . FUNCTION)'; look inside it.
    (when (eq (car-safe function) 'macro)
      (setq function (cdr function)))
    (or (and function (ignore-errors (documentation function t)))
        (when (and function
                   (fboundp 'interpreted-function-p)
                   (interpreted-function-p function)
                   (> (length function) 1))
          (let ((body (aref function 1)))
            (and (consp body) (stringp (car body)) (car body)))))))

(defun tuned-lookup--documentation (symbol)
  "Return SYMBOL's documentation string, or nil."
  (or (tuned-lookup--function-doc symbol)
      (and (boundp symbol)
           (ignore-errors
             (documentation-property symbol 'variable-documentation t)))
      (and (facep symbol)
           (ignore-errors
             (documentation-property symbol 'face-documentation t)))))

(defun tuned-lookup-documented-symbol (topic)
  "Return the symbol TOPIC names when it has documentation, or nil.
A symbol that is only interned, with no docstring, does not count: it
would open an empty help buffer instead of a man page."
  (when-let* ((symbol (intern-soft topic))
              (doc (tuned-lookup--documentation symbol)))
    (when (and (not (eq symbol t))
               (not (string-empty-p (string-trim doc))))
      symbol)))

;; ============================================================
;; Man pages
;; ============================================================

(defun tuned-lookup-program-path ()
  "Return the resolved `tuned-lookup-program', or nil."
  (and (stringp tuned-lookup-program)
       (not (string-empty-p tuned-lookup-program))
       (executable-find tuned-lookup-program)))

(defun tuned-lookup--apply-faces ()
  "Turn `font-lock-face' properties into plain `face' ones.
`Man-fontify-manpage' uses `font-lock-face', which a buffer without Font
Lock would ignore; the lookup buffer is a plain `special-mode' buffer."
  (let ((position (point-min)))
    (while (< position (point-max))
      (let ((next (next-single-property-change
                   position 'font-lock-face nil (point-max))))
        (when-let* ((face (get-text-property position 'font-lock-face)))
          (put-text-property position next 'face face))
        (setq position next)))))

(defvar-local tuned-lookup--topic nil
  "The topic shown in this lookup buffer.")

(defun tuned-lookup--show (topic output)
  "Show man page OUTPUT for TOPIC in its own buffer, and return it."
  ;; `Man-fontify-manpage' for overstrikes and references.  The library's
  ;; slow `man -k' probe is pre-answered at the top of this file.
  (require 'man)
  (let ((buffer (get-buffer-create (format "*lookup: %s*" topic))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            ;; `Man-fontify-manpage' reads it to find the SEE ALSO section.
            (Man-arguments topic))
        (erase-buffer)
        (insert output)
        (Man-fontify-manpage)
        (tuned-lookup--apply-faces)
        (tuned-lookup-mode)
        (setq tuned-lookup--topic topic)
        (goto-char (point-min))))
    ;; Ask for the coordinator's action explicitly, so the page keeps its
    ;; place even if `tuned-windows-mode' is off.  The forced roles make it
    ;; use a source-code window, as the help buffer does.
    (pop-to-buffer buffer tuned-lookup--window-action)
    buffer))

(defun tuned-lookup--finish (topic output code)
  "Report the end of a lookup of TOPIC with OUTPUT and exit CODE."
  (tuned-spinner-mode-line-stop)
  (cond
   ((= code tuned-async-timeout-code)
    (message "Lookup of %s timed out after %s s" topic tuned-lookup-timeout))
   ((and (zerop code) (not (string-blank-p output)))
    (tuned-lookup--show topic output))
   (t
    (let ((text (string-trim output)))
      (message "%s" (if (string-empty-p text)
                        (format "No manual entry for %s" topic)
                      text))))))

;;;###autoload
(defun tuned-lookup-man (topic)
  "Look up TOPIC as a man page in the background.
Interactively, use the active region, or the word at point, without
prompting.  A window opens only when the page arrives; a topic with no
page prints one message.  This is `evil-lookup-func'."
  (interactive
   (list (let ((topic (tuned-lookup-topic)))
           (if (string-empty-p topic)
               (read-string "Man topic: ")
             topic))))
  (setq topic (string-trim topic))
  (when (string-empty-p topic)
    (user-error "No word at point"))
  (let ((program (tuned-lookup-program-path)))
    (unless program
      (user-error
       "No `%s' program on PATH, so only Emacs Lisp symbols can be looked up"
       tuned-lookup-program))
    (tuned-spinner-mode-line-start "lookup")
    (condition-case err
        (let* ((owner (current-buffer))
               (process
                (tuned-async-run
                 :name "tuned-lookup"
                 ;; `--' keeps a topic that starts with a hyphen a topic,
                 ;; not an option to `man' (for example a pager override).
                 :command (list program "--" topic)
                 :owner owner
                 :slot 'lookup
                 :timeout tuned-lookup-timeout
                 :on-done (lambda (output code)
                            (tuned-lookup--finish topic output code)))))
          (when (processp process)
            (tuned-jobs-register
             :kind 'view
             :resource owner
             :label (format "Look up %s" topic)
             :process process
             :cancel (lambda () (tuned-async-cancel 'lookup owner))))
          process)
      (error
       (tuned-spinner-mode-line-stop)
       (signal (car err) (cdr err))))))

;;;###autoload
(defun tuned-lookup (&optional force-man)
  "Look up the word at point, or the active region.
A documented Emacs Lisp symbol opens its help buffer at once; anything
else is looked up as a man page in the background.  With FORCE-MAN, a
prefix argument, always look for a man page."
  (interactive "P")
  (let ((topic (tuned-lookup-topic)))
    (when (string-empty-p topic)
      (user-error "No symbol or word at point"))
    (let ((symbol (and tuned-lookup-doc-first
                       (not force-man)
                       (tuned-lookup-documented-symbol topic))))
      (if symbol
          ;; Put help through the same policy as a man page: a source-code
          ;; window is preferred, and scratch counts as one.
          (let ((display-buffer-overriding-action tuned-lookup--window-action))
            (describe-symbol symbol))
        (tuned-lookup-man topic)))))

;; ============================================================
;; The page buffer
;; ============================================================

(defun tuned-lookup-revert (&optional _ignore-auto _noconfirm)
  "Look this buffer's topic up again."
  (interactive)
  (unless tuned-lookup--topic
    (user-error "No topic in this buffer"))
  (tuned-lookup-man tuned-lookup--topic))

(defvar-keymap tuned-lookup-mode-map
  :doc "Keymap for `tuned-lookup-mode'."
  "g" #'tuned-lookup-revert)

(define-derived-mode tuned-lookup-mode special-mode "Lookup"
  "Major mode for man pages shown by `tuned-lookup'.
The page is read-only.  `g' looks it up again, `RET' or a mouse click
on a cross reference opens that page, and `q' quits."
  (setq-local truncate-lines t))

;; Evil owns `K'; replacing only its lookup function keeps every other
;; Evil motion and every mode that remaps `K' unchanged.
(with-eval-after-load 'evil
  (setq evil-lookup-func #'tuned-lookup))

(provide 'tuned-lookup)

;;; tuned-lookup.el ends here
