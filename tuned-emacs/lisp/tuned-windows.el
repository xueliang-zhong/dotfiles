;;; tuned-windows.el --- One window policy for source and special buffers -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: windows, convenience

;;; Commentary:
;; The distribution shows a few buffers that are not source files: the Git
;; status, Dired, the tagbar and eshell.  Left to itself, `display-buffer'
;; treats them as ordinary buffers and puts one in the window of another:
;; the Git status lands in the eshell window, and a file opened from Dired
;; replaces the Git status.
;;
;; This module protects those windows and leaves every other window
;; reusable.  It gives each buffer a role:
;;
;;   source      a file or other editing buffer
;;   git-status  a `tuned-git-status-mode' buffer
;;   git-show    a `tuned-git-show-mode' commit view
;;   dired       a `tuned-dired-mode' or `dired-mode' buffer
;;   preview     the `tuned-dired' preview buffer
;;   tagbar      the `*Tagbar*' sidebar
;;   eshell      an eshell buffer
;;   lookup      a `tuned-lookup-mode' man page
;;   help        a `help-mode' buffer such as `*Help*'
;;   messages    the `*Messages*' buffer
;;   jobs        the `tuned-jobs' task list and a task log
;;   monitor     a native-compile or package-install monitor
;;   home        the `*Tuned Emacs*' home screen
;;   other       a special buffer without a role of its own, named by its
;;               major mode
;;
;; `tuned-windows-respected-roles' lists the roles that keep their windows.
;; Its default is `(git-status dired tagbar eshell)': these four never take
;; each other's windows, but a buffer of the same role may reuse its own
;; window (a status for another repository, a second Dired listing).  Every
;; other window -- source files, help, lookup, the task list, the monitors,
;; the Dired preview, the commit view -- can be reused by anyone.  The
;; selected home screen is left alone: a buffer opened from it splits.
;;
;; A source buffer keeps a same-window request from `switch-to-buffer', so
;; `C-x b' and `find-file' still replace the selected window when
;; `switch-to-buffer-obey-display-actions' is on.  The home screen keeps it
;; too: `SPC b h' replaces the current view.  Any other special buffer
;; ignores it: eshell must not land in the selected Git status.
;;
;; The home screen is a launch pad, but it keeps its own window: a buffer
;; opened from it gets a new window beside it unless a window already
;; shows that buffer, in which case that window is reused.  It never takes
;; an unrelated window.  `tuned-windows-replaceable-roles' names the roles
;; whose selected window may be replaced; it is empty by default.
;;
;; `tuned-windows-mode' installs one `display-buffer-alist' entry for the
;; roles above, so every `display-buffer' call, including the one inside
;; eshell and `find-file-other-window', follows the same rules.  The mode is
;; enabled by init.el.
;;
;; The modules can also call the policy directly:
;;
;;   `tuned-windows-buffer-role'      role of a buffer
;;   `tuned-windows-window-role'      role of the buffer in a window
;;   `tuned-windows-source-buffer-p'  an editing buffer
;;   `tuned-windows-source-window-p'  a reusable source-code window
;;   `tuned-windows-reusable-window'  a window already suitable for a buffer
;;   `tuned-windows-new-window'       a new window beside the source area
;;   `tuned-windows-target-window'    the window a buffer should use
;;   `tuned-windows-display-buffer'   show a buffer with the policy
;;
;; `tuned-dired' uses the same functions for opening a file and for showing a
;; preview, so the policy has one implementation.

;;; Code:

(require 'seq)

(defgroup tuned-windows nil
  "One window policy for source and special buffers."
  :group 'windows
  :prefix "tuned-windows-")

(defcustom tuned-windows-respected-roles '(git-status dired tagbar eshell)
  "Window roles that keep their own windows.
A window showing one of these roles is never reused for another role;
a buffer of the same role may reuse it (a status for another
repository, another Dired listing).  Every other window is reusable:
source files, help, lookup pages, `*Messages*', the task list, the
monitors, the Dired preview and the commit view.  The only window
showing a source buffer is never reused for another role: the new view
splits beside it, so a special buffer cannot hide the last editing
window.

The roles are the symbols `tuned-windows-buffer-role' returns:
`source', `git-status', `git-show', `dired', `preview', `tagbar',
`eshell', `lookup', `help', `messages', `jobs', `monitor', `home', or a
major mode symbol.  Add a role here to protect its window too."
  :type '(repeat symbol)
  :group 'tuned-windows)

(defcustom tuned-windows-replaceable-roles nil
  "Window roles whose selected window may be replaced.
The selected window is normally left alone: it shows what the user is
looking at, or a special view that asked for its own window.  A role
listed here is a launch pad, so a buffer opened from it replaces it
instead of splitting the frame.  A role in
`tuned-windows-respected-roles' is never replaced this way.

The home screen is not listed: a buffer opened from `*Tuned Emacs*'
gets a new window, unless a window already shows that buffer.  Add
`home' here to restore the old replace-the-home-window behavior."
  :type '(repeat symbol)
  :group 'tuned-windows)

(defcustom tuned-windows-refresh-on-selection t
  "Non-nil forces a redisplay of the selected window after a switch.
On some GUI builds the cursor is not repainted until the next input
event, so it looks missing for a moment after `C-x o', `SPC w j' or a
mouse click.  `force-window-update' marks the newly selected window for
a full redraw.  Set this to nil if the extra redraw costs more than it
is worth."
  :type 'boolean
  :group 'tuned-windows)

(defcustom tuned-windows-directions
  '((git-status . right)
    (git-show . right)
    (dired . right)
    (preview . right)
    (eshell . below)
    (lookup . right)
    (help . right)
    (messages . right)
    (jobs . right)
    (monitor . right))
  "How a new window for each role is split.
The value is an alist of (ROLE . DIRECTION), where DIRECTION is
`right', `left', `below', `above' or nil to let
`split-window-sensibly' decide.  A role that is absent uses that
default."
  :type '(alist :key-type symbol
                :value-type (choice (const right)
                                    (const left)
                                    (const below)
                                    (const above)
                                    (const :tag "Sensible" nil)))
  :group 'tuned-windows)

;;; ============================================================
;;; Roles
;;; ============================================================

(defun tuned-windows-source-buffer-p (&optional buffer)
  "Return non-nil when BUFFER, or the current buffer, is an editing buffer.
A buffer is a source buffer when it visits a file, is an Emacs Lisp
interaction buffer such as *scratch*, or derives from `prog-mode',
`text-mode' or `conf-mode'.  Dired, Git status, the tagbar, eshell,
the Dired preview, lookup, help, `*Messages*`, the task list and the
monitors are not source buffers."
  (with-current-buffer (or buffer (current-buffer))
    (and (not (derived-mode-p 'tuned-dired-mode 'dired-mode
                              'tuned-git-status-mode 'tuned-git-show-mode
                              'tuned-tagbar-mode 'tuned-dired-preview-mode
                              'tuned-lookup-mode 'help-mode
                              'messages-buffer-mode 'tuned-jobs-mode
                              'tuned-jobs-log-mode
                              'tuned-native-compile-mode
                              'tuned-package-install-mode 'eshell-mode))
         (not (derived-mode-p 'special-mode))
         (or buffer-file-name
             (eq major-mode 'lisp-interaction-mode)
             (derived-mode-p 'prog-mode 'text-mode 'conf-mode)))))

(defun tuned-windows-buffer-role (&optional buffer)
  "Return the window role of BUFFER, or of the current buffer.
The named roles are `source', `git-status', `git-show', `dired',
`preview', `tagbar', `eshell', `lookup', `help', `messages', `jobs',
`monitor' and `home'.  Any other special buffer gets `special'; other
buffers are named by their major mode."
  (with-current-buffer (or buffer (current-buffer))
    (let ((name (buffer-name)))
      (cond
       ((or (derived-mode-p 'tuned-tagbar-mode)
            (string= name "*Tagbar*"))
        'tagbar)
       ((or (derived-mode-p 'tuned-git-status-mode)
            (string-prefix-p "*git-status:" name))
        'git-status)
       ((or (derived-mode-p 'tuned-git-show-mode)
            (string-prefix-p "*git-show" name))
        'git-show)
       ((or (derived-mode-p 'tuned-dired-preview-mode)
            (string-prefix-p "*tuned-dired-preview" name))
        'preview)
       ((or (derived-mode-p 'tuned-dired-mode 'dired-mode)
            (string-prefix-p "*tuned-dired:" name))
        'dired)
       ((or (derived-mode-p 'eshell-mode)
            (string-prefix-p "*eshell" name))
        'eshell)
       ((or (derived-mode-p 'tuned-lookup-mode)
            (string-prefix-p "*lookup: " name))
        'lookup)
       ((or (derived-mode-p 'help-mode)
            (string= name "*Help*"))
        'help)
       ((or (derived-mode-p 'messages-buffer-mode)
            (string= name "*Messages*"))
        'messages)
       ((or (derived-mode-p 'tuned-jobs-mode 'tuned-jobs-log-mode)
            (string-prefix-p "*Tuned Jobs*" name)
            ;; Logs are hidden, so their names start with a space.
            (string-prefix-p "*tuned-jobs:" name)
            (string-prefix-p " *tuned-jobs:" name))
        'jobs)
       ((or (derived-mode-p 'tuned-native-compile-mode
                            'tuned-package-install-mode)
            (string-prefix-p "*tuned-native-compile*" name)
            (string-prefix-p "*tuned-package-install*" name))
        'monitor)
       ((or (derived-mode-p 'tuned-home-mode)
            (string= name "*Tuned Emacs*"))
        'home)
       ((tuned-windows-source-buffer-p) 'source)
       ((derived-mode-p 'special-mode) 'special)
       (t major-mode)))))

(defun tuned-windows-window-role (&optional window)
  "Return the role of the buffer shown in WINDOW, or nil.
WINDOW defaults to the selected window."
  (let ((window (or window (selected-window))))
    (when (window-live-p window)
      (tuned-windows-buffer-role (window-buffer window)))))

(defun tuned-windows--home-splits-p ()
  "Non-nil when a buffer opened from the selected home screen splits.
The home screen keeps its window unless the user adds `home' to
`tuned-windows-replaceable-roles'."
  (and (eq (tuned-windows-window-role (selected-window)) 'home)
       (not (memq 'home tuned-windows-replaceable-roles))))

(defun tuned-windows-source-window-p (&optional window)
  "Non-nil when WINDOW is a reusable source-code window.
The window is live, not a side window, not dedicated, and shows a
buffer whose role is `source'.  WINDOW defaults to the selected
window."
  (let ((window (or window (selected-window))))
    (and (window-live-p window)
         (not (window-parameter window 'window-side))
         (not (window-dedicated-p window))
         (eq (tuned-windows-window-role window) 'source))))

;;; ============================================================
;;; Choosing a window
;;; ============================================================

(defun tuned-windows--window-showing (buffer)
  "Return a live window showing BUFFER, on this frame when possible."
  (or (get-buffer-window buffer nil)
      (get-buffer-window buffer t)))

(defun tuned-windows--most-recent-window (predicate)
  "Return the most recently used window satisfying PREDICATE, or nil."
  (car (sort (seq-filter predicate (window-list nil 'nomini))
             (lambda (a b) (> (window-use-time a) (window-use-time b))))))

(defun tuned-windows--only-source-window-p (window)
  "Return non-nil when WINDOW is the only live window showing a source buffer."
  (and (eq (tuned-windows-window-role window) 'source)
       (null (seq-filter (lambda (other)
                           (and (not (eq other window))
                                (window-live-p other)
                                (eq (tuned-windows-window-role other)
                                    'source)))
                         (window-list nil 'nomini)))))

(defun tuned-windows--reusable-p (window role &optional roles)
  "Non-nil when WINDOW may show a buffer with ROLE.
Side windows and dedicated windows are never reused.  Nor is the
selected window, unless it shows a role in
`tuned-windows-replaceable-roles'.  With ROLES, only a window whose
role is in ROLES qualifies.  Without ROLES, a respected role may only
reuse a window of its own role; every other window is reusable."
  (and (window-live-p window)
       (not (window-parameter window 'window-side))
       (not (window-dedicated-p window))
       (let ((window-role (tuned-windows-window-role window)))
         (and (or (not (eq window (selected-window)))
                  (and (memq window-role tuned-windows-replaceable-roles)
                       (not (memq window-role
                                  tuned-windows-respected-roles))))
              (if roles
                  (memq window-role roles)
                (or (eq window-role role)
                    ;; Never take the last editing window: split beside it,
                    ;; so a special view cannot hide the only source buffer.
                    (and (not (memq window-role
                                    tuned-windows-respected-roles))
                         (not (tuned-windows--only-source-window-p
                               window)))))))))

(defun tuned-windows-reusable-window (buffer &optional roles)
  "Return a window already suitable for BUFFER, or nil.
A window showing BUFFER is reused first.  Otherwise the most recently
used window that BUFFER's role may reuse is returned: a window of the
same role, or any window whose role is not in
`tuned-windows-respected-roles'.  With ROLES, only a window whose role
is in ROLES qualifies.  Side windows and dedicated windows are
skipped, as is the selected window unless it shows a role in
`tuned-windows-replaceable-roles'.

When the selected window is the home screen, only a window already
showing BUFFER is reused: a home link opens a new window instead of
taking an unrelated one."
  (let ((role (tuned-windows-buffer-role buffer)))
    (or (tuned-windows--window-showing buffer)
        (unless (tuned-windows--home-splits-p)
          (tuned-windows--most-recent-window
           (lambda (window)
             (tuned-windows--reusable-p window role roles)))))))

(defun tuned-windows--split-parent ()
  "Return the window to split for a new window.
Prefer the selected source window, then the most recently used
source window, then a non-side non-dedicated window, and finally
the frame root.  A special window is never chosen in place of a
source window."
  (let ((selected (selected-window)))
    (or (and (tuned-windows-source-window-p selected) selected)
        (car (sort (seq-filter #'tuned-windows-source-window-p
                               (window-list nil 'nomini))
                   (lambda (a b) (> (window-use-time a) (window-use-time b)))))
        (and (not (window-parameter selected 'window-side))
             (not (window-dedicated-p selected))
             selected)
        (frame-root-window))))

(defun tuned-windows--split (parent direction)
  "Split PARENT in DIRECTION and return the new window, or nil.
DIRECTION is `right', `left', `below', `above' or nil for a
sensible split."
  (pcase direction
    ('right (or (ignore-errors (split-window parent nil 'right))
                (ignore-errors (split-window parent nil 'below))))
    ('left (or (ignore-errors (split-window parent nil 'left))
               (ignore-errors (split-window parent nil 'below))))
    ('below (or (ignore-errors (split-window parent nil 'below))
                (ignore-errors (split-window parent nil 'right))))
    ('above (or (ignore-errors (split-window parent nil 'above))
                (ignore-errors (split-window parent nil 'below))))
    (_ (or (ignore-errors (split-window-sensibly parent))
           (ignore-errors (split-window parent nil 'right))))))

(defun tuned-windows-new-window (&optional direction)
  "Create a window beside the source area and return it.
DIRECTION is `right', `left', `below', `above' or nil for a
sensible split.  The new window is marked with the window
parameter `tuned-windows--created', so a command that opened it
can close it again."
  (let* ((parent (tuned-windows--split-parent))
         (window (tuned-windows--split parent direction))
         (created (window-live-p window)))
    (unless created
      ;; A frame too small for a split: use the selected window as the last
      ;; resort rather than failing to display anything.  It was not created
      ;; here, so it is not marked as ours.
      (setq window (selected-window)))
    (when created
      (set-window-parameter window 'tuned-windows--created t))
    window))

(defun tuned-windows-target-window (buffer &optional roles)
  "Return the window BUFFER should use, without showing it.
ROLES limits the window roles that may be reused.  Without it, the
default policy applies.  When no window qualifies, a new one is split
in the direction `tuned-windows-directions' gives for BUFFER's role."
  (or (tuned-windows-reusable-window buffer roles)
      (tuned-windows-new-window
       (cdr (assq (tuned-windows-buffer-role buffer)
                  tuned-windows-directions)))))

(defun tuned-windows--show (window buffer)
  "Show BUFFER in WINDOW, remembering what the window showed before."
  (unless (eq (window-buffer window) buffer)
    (display-buffer-record-window
     (if (window-parameter window 'tuned-windows--created) 'window 'reuse)
     window buffer)
    (set-window-buffer window buffer))
  window)

(defun tuned-windows-display-buffer (buffer &optional select roles)
  "Show BUFFER in the window its role calls for, and return the window.
Windows in `tuned-windows-respected-roles' keep their buffers; every
other window may be reused.  With ROLES, only a window whose role is in
ROLES is reused.  With SELECT, select the window; otherwise focus stays
where it is."
  (let* ((buffer (get-buffer buffer))
         (window (tuned-windows-target-window buffer roles)))
    (tuned-windows--show window buffer)
    (when select
      (select-window window))
    window))

;;; ============================================================
;;; Cursor after a window switch
;;; ============================================================

(defvar tuned-windows--refresh-timer nil
  "Pending redraw scheduled after a window selection, or nil.")

(defun tuned-windows--refresh-selected-window (&optional frame)
  "Schedule a redraw of the selected window after a selection change.
FRAME is the frame whose selected window changed.

`window-selection-change-functions' runs during redisplay.  Calling
`force-window-update' there marks the window dirty before the current
redisplay has cleared the selection flag, so Emacs redisplays again, runs
the hook again, and loops: the trace showed 89,761 redisplay frames in
twelve seconds.  A zero-delay timer runs after redisplay instead.  The
cursor type is refreshed there too, in case the switch happened outside
`select-window'."
  (when (and tuned-windows-refresh-on-selection
             (window-live-p (selected-window))
             (or (null frame) (eq frame (selected-frame)))
             (not (timerp tuned-windows--refresh-timer)))
    (setq tuned-windows--refresh-timer
          (run-at-time 0 nil #'tuned-windows--refresh-now))))

(defun tuned-windows--refresh-now ()
  "Redraw the selected window and refresh its cursor type."
  (setq tuned-windows--refresh-timer nil)
  (when (and tuned-windows-refresh-on-selection
             (window-live-p (selected-window)))
    (when (fboundp 'evil-refresh-cursor)
      (ignore-errors (evil-refresh-cursor)))
    (force-window-update (selected-window))))

(add-hook 'window-selection-change-functions
          #'tuned-windows--refresh-selected-window)

(defun tuned-windows-cursor-state (&optional window)
  "Return a one-line report on WINDOW's cursor, for a missing cursor.
WINDOW defaults to the selected window.  The report names the cursor
type, whether point is visible, the Evil state and whether the cursor
blinks.  Run it while the cursor is missing: `cursor-type' nil means it
is not drawn, a nil `point-visible' means it is off screen, and neither
means the redisplay is late."
  (interactive)
  (let* ((window (or window (selected-window)))
         (buffer (window-buffer window))
         (point (window-point window))
         (visible (pos-visible-in-window-p point window))
         (cursor (buffer-local-value 'cursor-type buffer))
         (non-selected (buffer-local-value 'cursor-in-non-selected-windows
                                           buffer))
         (evil (and (boundp 'evil-state)
                    (buffer-local-value 'evil-state buffer)))
         (blink (and (boundp 'blink-cursor-mode) blink-cursor-mode))
         (selected (eq window (selected-window)))
         (text
          (format
           (concat "cursor: buffer=%s selected=%s cursor-type=%S"
                   " non-selected=%S point-visible=%S evil-state=%S blink=%S")
           (buffer-name buffer) selected cursor non-selected visible evil
           blink)))
    (when (called-interactively-p 'interactive)
      (message "%s" text))
    text))

;;; ============================================================
;;; display-buffer integration
;;; ============================================================

(defun tuned-windows--coordinated-buffer-p (name &rest _)
  "Non-nil when the buffer named NAME follows the window policy.
Every source buffer does, as do the buffer families this module
recognises as special roles."
  (when-let* ((buffer (get-buffer name)))
    (let ((role (tuned-windows-buffer-role buffer)))
      (or (eq role 'source)
          (memq role '(git-status git-show dired preview tagbar eshell
                       lookup help messages jobs monitor home))))))

(defconst tuned-windows--display-entry
  '(tuned-windows--coordinated-buffer-p . (tuned-windows-display-buffer-action))
  "The `display-buffer-alist' entry installed by `tuned-windows-mode'.")

(defun tuned-windows--same-window-requested-p (alist)
  "Non-nil when ALIST asks for the selected window.
`display-buffer-same-window' marks its request with an
`inhibit-same-window' entry whose value is nil."
  (let ((entry (assq 'inhibit-same-window alist)))
    (and entry (null (cdr entry)))))

(defun tuned-windows-display-buffer-action (buffer alist)
  "`display-buffer' action that applies the tuned window policy.
BUFFER is the buffer to display.  An entry `direction' in ALIST
overrides `tuned-windows-directions'.  A window whose role is in
`tuned-windows-respected-roles' may only be reused for a buffer of the
same role; every other window may be reused by any buffer.

A source or home buffer keeps a same-window request: switching to a
file with `switch-to-buffer', or returning to the home screen with
`SPC b h', still uses the selected window.  A source file opened from
the home screen enters it directly, replacing the home window, because
a recent file is a destination rather than a tool.  A special buffer
opened from the home screen splits instead, even when the command asked
for the selected window.  Any other special buffer never keeps it,
because that would put it in another buffer's window."
  (let* ((role (tuned-windows-buffer-role buffer))
         (home-splits (tuned-windows--home-splits-p))
         (same-window (and (or (not home-splits) (eq role 'source))
                           (memq role '(source home))
                           (tuned-windows--same-window-requested-p alist)
                           (not (window-minibuffer-p))
                           (not (window-dedicated-p))))
         (window (if same-window
                     (selected-window)
                   (or (tuned-windows-reusable-window buffer)
                       (tuned-windows-new-window
                        (or (cdr (assq 'direction alist))
                            (cdr (assq role tuned-windows-directions))))))))
    (tuned-windows--show window buffer)))

;;;###autoload
(define-minor-mode tuned-windows-mode
  "Keep the Git status, Dired, tagbar and eshell windows to themselves.
While the mode is on, `display-buffer' follows `tuned-windows':
the roles in `tuned-windows-respected-roles' never take each other's
window, and a buffer of the same role may reuse its own window.  Every
other window, source files included, is reusable, except the only
window showing a source buffer: a special view splits beside it.  A
recent file opened from the home screen replaces it; a quick link
splits, unless a window already shows that buffer.  A new window is
split off the source area."
  :global t
  :group 'tuned-windows
  (if tuned-windows-mode
      (add-to-list 'display-buffer-alist tuned-windows--display-entry)
    (setq display-buffer-alist
          (delete tuned-windows--display-entry display-buffer-alist))))

(provide 'tuned-windows)
;;; tuned-windows.el ends here
