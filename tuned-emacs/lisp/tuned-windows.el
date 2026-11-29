;;; tuned-windows.el --- One window policy for source and special buffers -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: windows, convenience

;;; Commentary:
;; The distribution shows a few buffers that are not source files: the Git
;; status, Dired, the tagbar, eshell and the Dired preview.  Left to itself,
;; `display-buffer' treats them as ordinary buffers and puts one in the window
;; of another: the Git status lands in the eshell window, the preview in the
;; tagbar, and a file opened from Dired in the Git status.
;;
;; This module gives every buffer a role and one display policy:
;;
;;   source      a file or other editing buffer
;;   git-status  a `tuned-git-status-mode' buffer
;;   git-show    a `tuned-git-show-mode' commit view
;;   dired       a `tuned-dired-mode' or `dired-mode' buffer
;;   preview     the `tuned-dired' preview buffer
;;   tagbar      the `*Tagbar*' sidebar
;;   eshell      an eshell buffer
;;   lookup      a `tuned-lookup-mode' man page
;;   jobs        the `tuned-jobs' task list and a task log
;;   monitor     a native-compile or package-install monitor
;;   other       a special buffer without a role of its own, named by its
;;               major mode
;;
;; A source buffer is shown in a source window when one exists, and a special
;; buffer reuses only a window of its own role.  A special buffer never takes
;; the window of another special buffer; a new window is split off the source
;; area instead.  Side windows and dedicated windows are never reused, so the
;; tagbar sidebar keeps its place.
;;
;; A source buffer keeps a same-window request from `switch-to-buffer', so
;; `C-x b' and `find-file' still replace the selected window when
;; `switch-to-buffer-obey-display-actions' is on.  A special buffer never
;; keeps that request: eshell must not land in the selected Git status.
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

(defcustom tuned-windows-directions
  '((git-status . right)
    (git-show . right)
    (dired . right)
    (preview . right)
    (eshell . below)
    (lookup . right)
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
the Dired preview, lookup, the task list and the monitors are not
source buffers."
  (with-current-buffer (or buffer (current-buffer))
    (and (not (derived-mode-p 'tuned-dired-mode 'dired-mode
                              'tuned-git-status-mode 'tuned-git-show-mode
                              'tuned-tagbar-mode 'tuned-dired-preview-mode
                              'tuned-lookup-mode 'tuned-jobs-mode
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
`preview', `tagbar' and `eshell'.  Any other special buffer gets
`special'; other buffers are named by their major mode."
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
       ((or (derived-mode-p 'tuned-jobs-mode 'tuned-jobs-log-mode)
            (string-prefix-p "*Tuned Jobs*" name)
            (string-prefix-p "*tuned-jobs:" name))
        'jobs)
       ((or (derived-mode-p 'tuned-native-compile-mode
                            'tuned-package-install-mode)
            (string-prefix-p "*tuned-native-compile*" name)
            (string-prefix-p "*tuned-package-install*" name))
        'monitor)
       ((tuned-windows-source-buffer-p) 'source)
       ((derived-mode-p 'special-mode) 'special)
       (t major-mode)))))

(defun tuned-windows-window-role (&optional window)
  "Return the role of the buffer shown in WINDOW, or nil.
WINDOW defaults to the selected window."
  (let ((window (or window (selected-window))))
    (when (window-live-p window)
      (tuned-windows-buffer-role (window-buffer window)))))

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

(defun tuned-windows--reusable-p (window roles)
  "Non-nil when WINDOW may be reused for a buffer with one of ROLES.
The selected window, side windows and dedicated windows are never
reused."
  (and (window-live-p window)
       (not (eq window (selected-window)))
       (not (window-parameter window 'window-side))
       (not (window-dedicated-p window))
       (memq (tuned-windows-window-role window) roles)))

(defun tuned-windows-reusable-window (buffer &optional roles)
  "Return a window already suitable for BUFFER, or nil.
A window showing BUFFER is reused first.  Otherwise the most
recently used window whose role is in ROLES is returned.  ROLES
defaults to `source' for a source buffer and to the buffer's own
role for a special buffer."
  (let* ((role (tuned-windows-buffer-role buffer))
         (roles (or roles (list (if (eq role 'source) 'source role)))))
    (or (tuned-windows--window-showing buffer)
        (car (sort (seq-filter (lambda (window)
                                 (tuned-windows--reusable-p window roles))
                               (window-list nil 'nomini))
                   (lambda (a b) (> (window-use-time a) (window-use-time b))))))))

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
ROLES overrides which window roles may be reused.  When no window
qualifies, a new one is split in the direction
`tuned-windows-directions' gives for BUFFER's role."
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
A source buffer reuses an existing source window; a special buffer
reuses a window of its own role, never another special buffer's
window.  With SELECT, select the window; otherwise focus stays
where it is.  ROLES overrides the reusable window roles."
  (let* ((buffer (get-buffer buffer))
         (window (tuned-windows-target-window buffer roles)))
    (tuned-windows--show window buffer)
    (when select
      (select-window window))
    window))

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
                       lookup jobs monitor))))))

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
overrides `tuned-windows-directions'.

A source buffer keeps a same-window request: switching to a file
with `switch-to-buffer' still uses the selected window.  A special
buffer never keeps it, because that would put it in another
buffer's window."
  (let* ((role (tuned-windows-buffer-role buffer))
         (same-window (and (eq role 'source)
                           (tuned-windows--same-window-requested-p alist)
                           (not (window-minibuffer-p))
                           (not (window-dedicated-p))))
         (roles (if (eq role 'source) '(source) (list role)))
         (window (if same-window
                     (selected-window)
                   (or (tuned-windows-reusable-window buffer roles)
                       (tuned-windows-new-window
                        (or (cdr (assq 'direction alist))
                            (cdr (assq role tuned-windows-directions))))))))
    (tuned-windows--show window buffer)))

;;;###autoload
(define-minor-mode tuned-windows-mode
  "Keep source files and special buffers in their own windows.
While the mode is on, `display-buffer' follows `tuned-windows':
a source buffer is shown in an existing source window when there
is one, and Git status, dired, the tagbar, eshell, lookup, jobs and
the monitors reuse only a window of their own role, never the
window of another special buffer.  A new window is split off the
source area."
  :global t
  :group 'tuned-windows
  (if tuned-windows-mode
      (add-to-list 'display-buffer-alist tuned-windows--display-entry)
    (setq display-buffer-alist
          (delete tuned-windows--display-entry display-buffer-alist))))

(provide 'tuned-windows)
;;; tuned-windows.el ends here
