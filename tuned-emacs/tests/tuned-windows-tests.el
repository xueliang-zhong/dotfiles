;;; tuned-windows-tests.el --- Tests for tuned-windows -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-windows-tests.el \
;;        -f ert-run-tests-batch-and-exit
;; The tests use the batch frame's real windows.  Every test restores the
;; window configuration and kills the buffers it made.

(require 'ert)
(require 'tuned-windows)

(defun tuned-windows-test--kill (buffers)
  "Kill the live BUFFERS that are not shown in a window.
The cleanup runs inside `save-window-excursion'.  On Emacs 30, killing a
buffer that the saved window configuration still references makes the
restore signal \"Marker does not point anywhere\".  Buffers still on screen
are left for the batch process to reclaim; buffers no window shows are
killed as before."
  (dolist (buffer buffers)
    (when (and (buffer-live-p buffer)
               (not (get-buffer-window buffer t)))
      ;; Cleanup must not abort a test: Emacs 30 can signal from
      ;; `kill-buffer' when a window point marker still refers to it.
      (condition-case _err
          (kill-buffer buffer)
        (error nil)))))

(defun tuned-windows-test--buffer (name &optional mode)
  "Create a buffer called NAME and put it in MODE."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (funcall (or mode #'fundamental-mode)))
    buffer))

(defun tuned-windows-test--source (name)
  "Create an Emacs Lisp source buffer called NAME."
  (tuned-windows-test--buffer name #'emacs-lisp-mode))

(ert-deftest tuned-windows-roles ()
  "Source files and each special family get their own role."
  (let ((source (tuned-windows-test--source "tuned-windows-test-source.el"))
        (git (tuned-windows-test--buffer "*git-status: repo*"))
        (show (tuned-windows-test--buffer "*git-show: abc*"))
        (dired (tuned-windows-test--buffer "*tuned-dired: /tmp/*"))
        (preview (tuned-windows-test--buffer "*tuned-dired-preview*"))
        (tagbar (tuned-windows-test--buffer "*Tagbar*"))
        (eshell (tuned-windows-test--buffer "*eshell*"))
        (lookup (tuned-windows-test--buffer "*lookup: git*"))
        (messages (tuned-windows-test--buffer "*Messages*"))
        (jobs (tuned-windows-test--buffer "*Tuned Jobs*"))
        (log (tuned-windows-test--buffer " *tuned-jobs: test*"))
        (native (tuned-windows-test--buffer "*tuned-native-compile*"))
        (package (tuned-windows-test--buffer "*tuned-package-install*"))
        (help (tuned-windows-test--buffer "*tuned-windows-test-help*"
                                         #'special-mode)))
    (unwind-protect
        (progn
          (should (eq (tuned-windows-buffer-role source) 'source))
          (should (tuned-windows-source-buffer-p source))
          (should (eq (tuned-windows-buffer-role help) 'special))
          (should-not (tuned-windows-source-buffer-p help))
          (dolist (case `((,git . git-status)
                          (,show . git-show)
                          (,dired . dired)
                          (,preview . preview)
                          (,tagbar . tagbar)
                          (,eshell . eshell)
                          (,lookup . lookup)
                          (,messages . messages)
                          (,jobs . jobs)
                          (,log . jobs)
                          (,native . monitor)
                          (,package . monitor)))
            (should (eq (tuned-windows-buffer-role (car case)) (cdr case)))
            (should-not (tuned-windows-source-buffer-p (car case)))))
      ;; These are role probes, not windows: leave them for batch exit.
      nil)))

(ert-deftest tuned-windows-default-respects-four-roles ()
  "Only Git status, Dired, tagbar and eshell keep their windows by default.
No role replaces its selected window: the home screen keeps its own."
  (should (equal '(git-status dired tagbar eshell)
                 tuned-windows-respected-roles))
  (should-not tuned-windows-replaceable-roles))

(ert-deftest tuned-windows-respects-a-custom-role ()
  "A role added to `tuned-windows-respected-roles' keeps its window."
  (save-window-excursion
    (delete-other-windows)
    (let ((tuned-windows-respected-roles '(help))
          (source (tuned-windows-test--source "tuned-windows-test-custom-a.el"))
          (other (tuned-windows-test--source "tuned-windows-test-custom-b.el"))
          (help (tuned-windows-test--buffer "*tuned-windows-test-custom-help*"
                                           #'help-mode)))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) source)
            (let ((source-window (selected-window))
                  (help-window (split-window (selected-window) nil 'right)))
              (set-window-buffer help-window help)
              (let ((target (tuned-windows-display-buffer other)))
                ;; Help is protected, so another file gets a new window.
                (should-not (eq target help-window))
                (should (eq (window-buffer help-window) help))
                (should (= (length (window-list)) 3))
                (should (eq (window-buffer source-window) source)))))
        (tuned-windows-test--kill (list source other help))))))

(ert-deftest tuned-windows-reuses-a-source-window ()
  "A file is shown in the other source window, not in a new one."
  (save-window-excursion
    (delete-other-windows)
    (let ((first (tuned-windows-test--source "tuned-windows-test-a.el"))
          (second (tuned-windows-test--source "tuned-windows-test-b.el"))
          (third (tuned-windows-test--source "tuned-windows-test-c.el")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) first)
            (let ((other (split-window (selected-window) nil 'right)))
              (set-window-buffer other second)
              (let ((target (tuned-windows-display-buffer third)))
                (should (eq target other))
                (should (eq (window-buffer other) third))
                (should (= (length (window-list)) 2)))))
        (tuned-windows-test--kill (list first second third))))))

(ert-deftest tuned-windows-home-splits-a-new-window ()
  "A buffer opened from the home screen leaves home in its own window."
  (save-window-excursion
    (delete-other-windows)
    (let ((home (tuned-windows-test--buffer "*Tuned Emacs*" #'special-mode))
          (jobs (tuned-windows-test--buffer "*Tuned Jobs*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) home)
            (let ((home-window (selected-window))
                  (target (tuned-windows-display-buffer jobs t)))
              (should-not (eq target home-window))
              (should (eq (window-buffer home-window) home))
              (should (eq (window-buffer target) jobs))
              (should (= (length (window-list)) 2))))
        (tuned-windows-test--kill (list home jobs))))))

(ert-deftest tuned-windows-home-reuses-its-own-window ()
  "A home link reuses a window already showing the same buffer."
  (save-window-excursion
    (delete-other-windows)
    (let ((home (tuned-windows-test--buffer "*Tuned Emacs*" #'special-mode))
          (jobs (tuned-windows-test--buffer "*Tuned Jobs*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) home)
            (let* ((home-window (selected-window))
                   (jobs-window (split-window home-window nil 'right)))
              (set-window-buffer jobs-window jobs)
              (select-window home-window)
              (should (eq (tuned-windows-display-buffer jobs t) jobs-window))
              (should (eq (window-buffer home-window) home))
              (should (eq (window-buffer jobs-window) jobs))
              (should (= (length (window-list)) 2))))
        (tuned-windows-test--kill (list home jobs))))))

(ert-deftest tuned-windows-home-does-not-take-an-unrelated-window ()
  "A home link splits instead of reusing an open help or source window."
  (save-window-excursion
    (delete-other-windows)
    (let ((home (tuned-windows-test--buffer "*Tuned Emacs*" #'special-mode))
          (help (tuned-windows-test--buffer "*Help*" #'help-mode))
          (jobs (tuned-windows-test--buffer "*Tuned Jobs*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) home)
            (let* ((home-window (selected-window))
                   (help-window (split-window home-window nil 'right)))
              (set-window-buffer help-window help)
              (select-window home-window)
              (let ((target (tuned-windows-display-buffer jobs t)))
                (should-not (memq target (list home-window help-window)))
                (should (eq (window-buffer home-window) home))
                (should (eq (window-buffer help-window) help))
                (should (eq (window-buffer target) jobs))
                (should (= (length (window-list)) 3)))))
        (tuned-windows-test--kill (list home help jobs))))))

(ert-deftest tuned-windows-home-keeps-a-same-window-request ()
  "Returning to the home screen replaces the current view.
`SPC b h' asks for the selected window, and the home screen keeps it."
  (save-window-excursion
    (delete-other-windows)
    (let ((first (tuned-windows-test--source "tuned-windows-test-home-a.el"))
          (second (tuned-windows-test--source "tuned-windows-test-home-b.el"))
          (home (tuned-windows-test--buffer "*Tuned Emacs*" #'special-mode)))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) first)
            (let ((other (split-window (selected-window) nil 'right)))
              (set-window-buffer other second)
              (let ((target (tuned-windows-display-buffer-action
                             home '((inhibit-same-window)))))
                (should (eq target (selected-window)))
                (should (eq (window-buffer (selected-window)) home))
                (should (eq (window-buffer other) second)))))
        (tuned-windows-test--kill (list first second home))))))

(ert-deftest tuned-windows-home-ignores-a-same-window-request ()
  "A file opened from home splits even when the command asks for this window.
`find-file' on a recent file sends a same-window request; the home screen
keeps its window anyway."
  (save-window-excursion
    (delete-other-windows)
    (let ((home (tuned-windows-test--buffer "*Tuned Emacs*" #'special-mode))
          (file (tuned-windows-test--source "tuned-windows-test-recent.el")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) home)
            (let ((home-window (selected-window))
                  (target (tuned-windows-display-buffer-action
                           file '((inhibit-same-window)))))
              (should-not (eq target home-window))
              (should (eq (window-buffer home-window) home))
              (should (eq (window-buffer target) file))
              (should (= (length (window-list)) 2))))
        (tuned-windows-test--kill (list home file))))))

(ert-deftest tuned-windows-special-buffers-keep-their-windows ()
  "Git status, eshell and dired never take each other's window."
  (save-window-excursion
    (delete-other-windows)
    (let ((source (tuned-windows-test--source "tuned-windows-test-main.el"))
          (eshell (tuned-windows-test--buffer "*eshell*"))
          (dired (tuned-windows-test--buffer "*tuned-dired: /tmp/*"))
          (git (tuned-windows-test--buffer "*git-status: repo*"))
          (other-git (tuned-windows-test--buffer "*git-status: other*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) source)
            (let* ((source-window (selected-window))
                   (eshell-window (split-window source-window nil 'right))
                   (dired-window (split-window eshell-window nil 'right)))
              (set-window-buffer eshell-window eshell)
              (set-window-buffer dired-window dired)
              (select-window source-window)
              (let ((git-window (tuned-windows-display-buffer git)))
                (should (eq (window-buffer git-window) git))
                (should-not (memq git-window (list source-window eshell-window
                                                   dired-window)))
                (should (eq (window-buffer source-window) source))
                (should (eq (window-buffer eshell-window) eshell))
                (should (eq (window-buffer dired-window) dired))
                (should (= (length (window-list)) 4))
                ;; A status for another repository reuses the status window.
                (should (eq (tuned-windows-display-buffer other-git) git-window))
                (should (= (length (window-list)) 4))
                ;; Eshell reuses its own window too.
                (should (eq (tuned-windows-display-buffer eshell)
                            eshell-window))
                (should (eq (window-buffer dired-window) dired)))))
        (tuned-windows-test--kill
         (list source eshell dired git other-git))))))

(ert-deftest tuned-windows-lookup-keeps-the-special-windows ()
  "A lookup page gets its own window and leaves eshell and Dired alone.
A second page reuses the lookup window instead of adding another."
  (save-window-excursion
    (delete-other-windows)
    (let ((source (tuned-windows-test--source "tuned-windows-test-doc.el"))
          (eshell (tuned-windows-test--buffer "*eshell*"))
          (dired (tuned-windows-test--buffer "*tuned-dired: /tmp/*"))
          (lookup (tuned-windows-test--buffer "*lookup: git*"))
          (other (tuned-windows-test--buffer "*lookup: printf*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) source)
            (let ((source-window (selected-window))
                  (eshell-window (split-window (selected-window) nil 'right)))
              (set-window-buffer eshell-window eshell)
              (let ((dired-window (split-window eshell-window nil 'right)))
                (set-window-buffer dired-window dired)
                (select-window source-window)
                (let ((lookup-window (tuned-windows-display-buffer lookup)))
                  (should (eq (window-buffer lookup-window) lookup))
                  (should-not (memq lookup-window
                                    (list source-window eshell-window
                                          dired-window)))
                  (should (eq (window-buffer eshell-window) eshell))
                  (should (eq (window-buffer dired-window) dired))
                  (should (eq (window-buffer source-window) source))
                  (should (eq (tuned-windows-display-buffer other)
                              lookup-window))
                  (should (= (length (window-list)) 4))))))
        (tuned-windows-test--kill
         (list source eshell dired lookup other))))))

(ert-deftest tuned-windows-lookup-reuses-a-source-window ()
  "A page with forced source roles uses the other source window.
Scratch is a source window too."
  (save-window-excursion
    (delete-other-windows)
    (let ((source (tuned-windows-test--source "tuned-windows-test-page.el"))
          (scratch (tuned-windows-test--buffer "*scratch*"
                                               #'lisp-interaction-mode))
          (page (tuned-windows-test--buffer "*lookup: git*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) source)
            (let ((other (split-window (selected-window) nil 'right)))
              (set-window-buffer other scratch)
              (let ((target (tuned-windows-display-buffer-action page nil)))
                (should (eq target other))
                (should (eq (window-buffer other) page))
                (should (= (length (window-list)) 2)))))
        (tuned-windows-test--kill (list source scratch page))))))

(ert-deftest tuned-windows-reusable-views-share-a-window ()
  "Help, lookup and Messages reuse each other's window."
  (save-window-excursion
    (delete-other-windows)
    (let ((source (tuned-windows-test--source "tuned-windows-test-view.el"))
          (help (tuned-windows-test--buffer "*Help*" #'help-mode))
          (lookup (tuned-windows-test--buffer "*lookup: git*"))
          (messages (tuned-windows-test--buffer "*Messages*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) source)
            (let ((other (split-window (selected-window) nil 'right)))
              (set-window-buffer other help)
              (should (eq (tuned-windows-display-buffer-action lookup nil)
                          other))
              (should (eq (window-buffer other) lookup))
              (should (eq (tuned-windows-display-buffer-action help nil)
                          other))
              (should (eq (window-buffer other) help))
              (should (eq (tuned-windows-display-buffer-action messages nil)
                          other))
              (should (eq (window-buffer other) messages))
              (should (= (length (window-list)) 2))))
        (tuned-windows-test--kill (list source help lookup messages))))))

(ert-deftest tuned-windows-messages-reuses-a-reusable-window ()
  "Messages reuses another non-respected window, as any role may."
  (save-window-excursion
    (delete-other-windows)
    (let ((source (tuned-windows-test--source "tuned-windows-test-msg.el"))
          (other (tuned-windows-test--source "tuned-windows-test-msg2.el"))
          (messages (tuned-windows-test--buffer "*Messages*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) source)
            (let ((source-window (selected-window))
                  (other-window (split-window (selected-window) nil 'right)))
              (set-window-buffer other-window other)
              (let ((target (tuned-windows-display-buffer-action messages nil)))
                (should (eq target other-window))
                (should (eq (window-buffer other-window) messages))
                (should (eq (window-buffer source-window) source))
                (should (= (length (window-list)) 2)))))
        (tuned-windows-test--kill (list source other messages))))))

(ert-deftest tuned-windows-file-never-replaces-a-special-window ()
  "With no source window, a file gets a new window, not a special one."
  (save-window-excursion
    (delete-other-windows)
    (let ((eshell (tuned-windows-test--buffer "*eshell*"))
          (dired (tuned-windows-test--buffer "*tuned-dired: /tmp/*"))
          (source (tuned-windows-test--source "tuned-windows-test-file.el")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) eshell)
            (let ((eshell-window (selected-window))
                  (dired-window (split-window (selected-window) nil 'right)))
              (set-window-buffer dired-window dired)
              (select-window eshell-window)
              (let ((target (tuned-windows-display-buffer source)))
                (should-not (memq target (list eshell-window dired-window)))
                (should (eq (window-buffer eshell-window) eshell))
                (should (eq (window-buffer dired-window) dired))
                (should (eq (window-buffer target) source))
                (should (= (length (window-list)) 3)))))
        (tuned-windows-test--kill (list eshell dired source))))))

(ert-deftest tuned-windows-skips-dedicated-windows ()
  "A dedicated source window is not reused for another file."
  (save-window-excursion
    (delete-other-windows)
    (let ((first (tuned-windows-test--source "tuned-windows-test-one.el"))
          (second (tuned-windows-test--source "tuned-windows-test-two.el"))
          (third (tuned-windows-test--source "tuned-windows-test-three.el")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) first)
            (let ((other (split-window (selected-window) nil 'right)))
              (set-window-buffer other second)
              (set-window-dedicated-p other t)
              (let ((target (tuned-windows-display-buffer third)))
                (should-not (eq target other))
                (should (eq (window-buffer other) second)))))
        (tuned-windows-test--kill (list first second third))))))

(ert-deftest tuned-windows-eshell-opens-below ()
  "The eshell role splits the source window below it.
Eshell passes a same-window action to `pop-to-buffer'; a special buffer
must ignore it rather than replace the selected source window."
  (save-window-excursion
    (delete-other-windows)
    (let ((source (tuned-windows-test--source "tuned-windows-test-shell.el"))
          (eshell (tuned-windows-test--buffer "*eshell*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) source)
            (let ((target (tuned-windows-display-buffer-action
                           eshell '((inhibit-same-window)))))
              (should-not (eq target (selected-window)))
              (should (eq (window-buffer target) eshell))
              (should (eq (window-in-direction 'below) target))))
        (tuned-windows-test--kill (list source eshell))))))

(ert-deftest tuned-windows-source-keeps-a-same-window-request ()
  "Switching to a source buffer still uses the selected window.
`switch-to-buffer' asks for the selected window; only special buffers
override that request."
  (save-window-excursion
    (delete-other-windows)
    (let ((first (tuned-windows-test--source "tuned-windows-test-same-a.el"))
          (second (tuned-windows-test--source "tuned-windows-test-same-b.el"))
          (third (tuned-windows-test--source "tuned-windows-test-same-c.el")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) first)
            (let ((other (split-window (selected-window) nil 'right)))
              (set-window-buffer other second)
              (let ((target (tuned-windows-display-buffer-action
                             third '((inhibit-same-window)))))
                (should (eq target (selected-window)))
                (should (eq (window-buffer other) second))
                (should (= (length (window-list)) 2)))))
        (tuned-windows-test--kill (list first second third))))))

(ert-deftest tuned-windows-refresh-selection-schedules-one-redraw ()
  "A selection schedules one redraw outside redisplay, not inside it."
  (let (updated scheduled)
    (cl-letf (((symbol-function 'force-window-update)
               (lambda (window) (setq updated window)))
              ((symbol-function 'run-at-time)
               (lambda (_time _repeat function &rest _args)
                 (setq scheduled function)
                 'fake-timer)))
      (setq tuned-windows--refresh-timer nil)
      (tuned-windows--refresh-selected-window nil)
      (should (functionp scheduled))
      ;; The hook runs during redisplay: it must not redraw immediately.
      (should-not updated)
      (funcall scheduled)
      (should (eq updated (selected-window)))
      (should-not tuned-windows--refresh-timer))))

(ert-deftest tuned-windows-cursor-state-reports-the-important-fields ()
  "The cursor report names the fields that explain a missing cursor."
  (let ((report (tuned-windows-cursor-state)))
    (should (string-match-p "cursor-type" report))
    (should (string-match-p "point-visible" report))
    (should (string-match-p "evil-state" report))))

(ert-deftest tuned-windows-mode-routes-display-buffer ()
  "The global mode makes plain `display-buffer' follow the policy."
  (save-window-excursion
    (delete-other-windows)
    (let ((display-buffer-alist nil)
          (source (tuned-windows-test--source "tuned-windows-test-mode.el"))
          (eshell (tuned-windows-test--buffer "*eshell*"))
          (git (tuned-windows-test--buffer "*git-status: repo*")))
      (unwind-protect
          (progn
            (tuned-windows-mode 1)
            (should (member tuned-windows--display-entry display-buffer-alist))
            (set-window-buffer (selected-window) source)
            (let ((eshell-window (split-window (selected-window) nil 'right)))
              (set-window-buffer eshell-window eshell)
              (let ((window (display-buffer git)))
                (should (window-live-p window))
                (should (eq (window-buffer window) git))
                (should-not (eq window eshell-window))
                (should (eq (window-buffer eshell-window) eshell))))
            (tuned-windows-mode -1)
            (should-not (member tuned-windows--display-entry
                                display-buffer-alist)))
        (tuned-windows-mode -1)
        (tuned-windows-test--kill (list source eshell git))))))

(ert-deftest tuned-windows-role-from-buffer-names ()
  "A buffer name alone is enough for every special role this policy knows."
  (dolist (case '(("*git-status: /repo*" . git-status)
                  ("*git-show*" . git-show)
                  ("*tuned-dired-preview*" . preview)
                  ("*tuned-dired: /tmp*" . dired)
                  ("*eshell*" . eshell)
                  ("*lookup: git*" . lookup)
                  ("*Help*" . help)
                  ("*Messages*" . messages)
                  ("*Tuned Jobs*" . jobs)
                  ("*tuned-jobs: push*" . jobs)
                  (" *tuned-jobs: push*" . jobs)
                  ("*tuned-native-compile*" . monitor)
                  ("*tuned-package-install*" . monitor)
                  ("*Tuned Emacs*" . home)))
    ;; Do not kill these: several are the real *Messages*/*Help* buffers,
    ;; and Emacs 30 signals "Marker does not point anywhere" when one that a
    ;; window point still refers to is killed.  The batch process reclaims
    ;; them at exit.
    (let ((buffer (get-buffer-create (car case))))
      (should (eq (tuned-windows-buffer-role buffer) (cdr case))))))

(ert-deftest tuned-windows-unknown-special-buffers-keep-their-mode-role ()
  "An unrecognised special buffer is `special'; other buffers use their mode."
  (let ((special (get-buffer-create "*tuned-unknown-special*")))
    (unwind-protect
        (with-current-buffer special
          (special-mode)
          (should (eq (tuned-windows-buffer-role) 'special)))
      (kill-buffer special)))
  (with-temp-buffer
    (fundamental-mode)
    (should (eq (tuned-windows-buffer-role) 'fundamental-mode))))

(ert-deftest tuned-windows-source-buffer-needs-editing-evidence ()
  "A file buffer, scratch and prog-mode count as source; a help buffer does not."
  (let ((file (make-temp-file "tuned-windows-source-" nil ".txt")))
    (unwind-protect
        (let ((buffer (find-file-noselect file)))
          (unwind-protect
              (should (tuned-windows-source-buffer-p buffer))
            (kill-buffer buffer)))
      (delete-file file)))
  (with-temp-buffer
    (prog-mode)
    (should (tuned-windows-source-buffer-p)))
  (with-temp-buffer
    (help-mode)
    (should-not (tuned-windows-source-buffer-p))))

(ert-deftest tuned-windows-same-window-request-is-explicit-nil ()
  "Only an `inhibit-same-window' entry whose value is nil asks for this window."
  (should (tuned-windows--same-window-requested-p '((inhibit-same-window))))
  (should (tuned-windows--same-window-requested-p
           '((inhibit-same-window . nil))))
  (should-not (tuned-windows--same-window-requested-p
               '((inhibit-same-window . t))))
  (should-not (tuned-windows--same-window-requested-p nil)))

(ert-deftest tuned-windows-coordinated-buffer-p-covers-source-and-roles ()
  "Source and every named role are coordinated; an unknown special is not."
  (let ((source (get-buffer-create "*tuned-coordinated-source*")))
    (unwind-protect
        (with-current-buffer source
          (prog-mode)
          (should (tuned-windows--coordinated-buffer-p
                   (buffer-name source))))
      (kill-buffer source)))
  (let ((help (get-buffer-create "*tuned-coordinated-help*")))
    (unwind-protect
        (with-current-buffer help
          (help-mode)
          (should (tuned-windows--coordinated-buffer-p (buffer-name help))))
      (kill-buffer help)))
  (let ((home (get-buffer-create "*Tuned Emacs*")))
    (unwind-protect
        (with-current-buffer home
          (special-mode)
          (should (tuned-windows--coordinated-buffer-p (buffer-name home))))
      (kill-buffer home)))
  (let ((other (get-buffer-create "*tuned-coordinated-other*")))
    (unwind-protect
        (with-current-buffer other
          (special-mode)
          (should-not (tuned-windows--coordinated-buffer-p
                       (buffer-name other))))
      (kill-buffer other)))
  (should-not (tuned-windows--coordinated-buffer-p "no such buffer")))

(provide 'tuned-windows-tests)
;;; tuned-windows-tests.el ends here
