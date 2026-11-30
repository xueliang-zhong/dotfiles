;;; tuned-home.el --- The tuned-emacs home screen  -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: convenience

;; `tuned-home' draws and shows it; `SPC b h' and the start of Emacs call it.

;;; Code:

(require 'seq)
(require 'recentf)
(require 'evil nil t) ; optional: digit keys in normal and motion state

(autoload 'tuned-jobs "tuned-jobs")
(autoload 'tuned-perf-trace-open-directory "tuned-perf-trace")
(autoload 'tuned-eln-opt-report "tuned-eln-opt")

;; ============================================================
;; Options
;; ============================================================

(defgroup tuned-home nil
  "The tuned-emacs home screen."
  :group 'convenience)

(defcustom tuned-home-logo-file
  (expand-file-name "../assets/tuned-emacs-logo.svg"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The image shown at the top of the home screen in a graphical frame."
  :type 'file)

(defcustom tuned-home-recent-count 9
  "How many recent files the home screen lists.  At most 9 have a key."
  :type 'natnum)

(defface tuned-home-greeting
  '((t (:inherit font-lock-comment-face :weight bold :height 1.5)))
  "The greeting under the logo.")

(defconst tuned-home-buffer-name "*Tuned Emacs*")

;; The logo in text, for terminals: the sun over Kun's broken lines.
(defconst tuned-home-ascii-logo
  '("  \\    |    /  "
    "──   ╭───╮   ──"
    "━━━━ ━━━━━━ ━━━"
    "━━ ━━ ━━━━━━ ━━"
    " ━━━━ ━━━ ━━━━ "
    "     ━ ━━━     "
    "      ━━ ━     "))

;; ============================================================
;; Drawing
;; ============================================================

(defvar-local tuned-home--files nil "The recent files listed, in key order.")

(defun tuned-home--insert-centered (text face)
  "Insert TEXT in FACE, centred in the window, then a newline.
Centred by pixel width, so a variable-pitch or larger face is centred too."
  (let ((width (string-pixel-width (propertize text 'face face))))
    (insert (propertize " " 'display `(space :align-to (- center (,(/ width 2))))))
    (insert (propertize text 'face face) "\n")))

(defun tuned-home--insert-logo ()
  "Insert the logo: the image in a graphical frame, text otherwise."
  (let ((image (and (display-graphic-p)
                    (image-type-available-p 'svg)
                    (file-readable-p tuned-home-logo-file)
                    (create-image tuned-home-logo-file 'svg nil :ascent 'center))))
    (if image
        (progn
          (insert (propertize " " 'display
                              `(space :align-to (+ center (-0.5 . ,image)))))
          (insert-image image "Tuned Emacs")
          (insert "\n"))
      (dolist (line tuned-home-ascii-logo)
        (tuned-home--insert-centered line 'fixed-pitch)))))

(defun tuned-home--insert-head ()
  "Insert the logo and the greeting."
  (tuned-home--insert-logo)
  (tuned-home--insert-centered "Welcome to Tuned Emacs!" 'tuned-home-greeting))

(defun tuned-home--insert-recent ()
  "Insert the recent files, each with the digit that opens it."
  ;; One spelling per file: /Users/me/x and ~/x are the same entry.
  (setq recentf-list (seq-uniq (mapcar #'abbreviate-file-name recentf-list)))
  (setq tuned-home--files (seq-take recentf-list tuned-home-recent-count))
  (when tuned-home--files
    (fancy-splash-insert :face '(variable-pitch font-lock-string-face italic)
                         "\n\nRecent Files:\n")
    (seq-do-indexed
     (lambda (file i)
       (fancy-splash-insert
        :face 'default (if (< i 9) (format "[%d]  " (1+ i)) "     ")
        :link (list file (lambda (_button) (find-file file)))
        "\n"))
     tuned-home--files)))

(defvar tuned-dotfiles)

(defun tuned-home--jobs-label ()
  "Return the text of the home screen's link to `*Tuned Jobs*'.
The name alone: the buffer, not the home screen, carries the counts, so
the home screen never has to redraw when a task starts or ends."
  "Tuned Async Jobs")

(defun tuned-home--open-tuned-emacs ()
  "Open the tuned-emacs distribution folder in Dired."
  (interactive)
  (dired (expand-file-name "tuned-emacs" tuned-dotfiles)))

(defconst tuned-home--actions
  `(("a" "Async" ,(tuned-home--jobs-label) tuned-jobs
     "Open *Tuned Jobs*: running, queued and failed tasks, with their logs")
    ("b" "Eln-opt" "Eln-opt Native Compilation Report" tuned-eln-opt-report
     "Show what tuned-eln-opt compiles: one row per source")
    ("c" "Profiling" "Perfetto Trace Folder" tuned-perf-trace-open-directory
     "Open the trace folder; drag a trace file into ui.perfetto.dev")
    ("d" "Tuned Emacs" "Open Project Folder" tuned-home--open-tuned-emacs
     "Open the tuned-emacs source folder in Dired"))
  "Quick links at the bottom of the home screen.
Each entry is (KEY GROUP LABEL COMMAND HELP).  KEY opens COMMAND, the way
the digit keys open the listed recent files.")

(defun tuned-home--insert-tail ()
  "Insert the quick links, the distro links and the startup time."
  (fancy-splash-insert :face '(variable-pitch font-lock-string-face italic)
                       "To start:")
  (fancy-splash-insert
   :face 'variable-pitch
   "\n"
   :link `("Open a File" ,(lambda (_button) (call-interactively #'find-file)))
   "     "
   :link `("Open Home Directory" ,(lambda (_button) (dired "~")))
   "     "
   :link `("Open Dotfiles" ,(lambda (_button) (dired tuned-dotfiles)))
   "\n")
  (fancy-splash-insert :face '(variable-pitch font-lock-string-face italic)
                       "\nQuick Links:")
  (dolist (action tuned-home--actions)
    (let ((command (nth 3 action)))
      (fancy-splash-insert
       :face 'variable-pitch
       (format "\n[%s] %-16s" (nth 0 action) (nth 1 action))
       :link (list (nth 2 action)
                   (lambda (_button) (funcall command))
                   (nth 4 action)))))
  (insert "\n")
  (fancy-splash-insert
   :face '(variable-pitch font-lock-comment-face italic)
   (format "\nEmacs loaded in %.2f seconds\n"
           (float-time (time-subtract after-init-time before-init-time)))))

;; ============================================================
;; The buffer
;; ============================================================

(defvar-keymap tuned-home-mode-map
  :parent special-mode-map
  "TAB" #'forward-button
  "<backtab>" #'backward-button)

(define-derived-mode tuned-home-mode special-mode "Home"
  "The tuned-emacs home screen.
\\<tuned-home-mode-map>Keys 1 to 9 open the listed recent files; the letter
in brackets opens the link beside it.  \\[forward-button] moves to the next
link and \\[revert-buffer] redraws."
  (setq-local revert-buffer-function (lambda (&rest _) (tuned-home--draw)))
  (setq tab-width 22))

(defun tuned-home--open-nth (n)
  "Return a command that opens the Nth listed recent file."
  (lambda () (interactive)
    (when-let* ((file (nth n tuned-home--files)))
      (find-file file))))

(defun tuned-home--bind-actions ()
  "Bind the action keys, in Emacs and in Evil's normal and motion states."
  (dolist (action tuned-home--actions)
    (let ((key (kbd (nth 0 action)))
          (command (nth 3 action)))
      (local-set-key key command)
      (when (fboundp 'evil-local-set-key)
        (dolist (state '(normal motion))
          (evil-local-set-key state key command))))))

(defun tuned-home--bind-digits ()
  "Bind 1 to 9 in this buffer, in Emacs and in Evil's normal and motion states."
  (dotimes (n 9)
    (let ((key (number-to-string (1+ n)))
          (command (tuned-home--open-nth n)))
      (local-set-key (kbd key) command)
      (when (fboundp 'evil-local-set-key)
        (dolist (state '(normal motion))
          (evil-local-set-key state (kbd key) command)))))
  (when (fboundp 'evil-local-set-key)
    (dolist (state '(normal motion))
      (evil-local-set-key state (kbd "TAB") #'forward-button)
      (evil-local-set-key state (kbd "<backtab>") #'backward-button))))

(defun tuned-home--draw ()
  "Draw the home screen into the current buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (tuned-home--insert-head)
    (tuned-home--insert-recent)
    (insert "\n")
    (tuned-home--insert-tail)
    (set-buffer-modified-p nil)
    ;; Start on the first link, the guide, as Crafted's screen did.
    (goto-char (point-min))
    (ignore-errors (forward-button 1))))

;;;###autoload
(defun tuned-home ()
  "Draw the home screen, show it and return its buffer."
  (interactive)
  (let ((buffer (get-buffer-create tuned-home-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'tuned-home-mode) (tuned-home-mode))
      (setq default-directory command-line-default-directory)
      ;; Draw once the buffer is in a window: centring needs the window width.
      (switch-to-buffer buffer)
      (tuned-home--draw)
      (tuned-home--bind-digits)
      (tuned-home--bind-actions))
    buffer))

;; The home screen lists recent files, so recentf must be on before it draws.
;; Its size and cleanup settings are personal, in configs/xueliang-config.el.
(recentf-mode 1)

(provide 'tuned-home)
;;; tuned-home.el ends here
