;;; tuned-completion-tests.el --- ERT tests for tuned-completion -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-completion-tests.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'tuned-completion)
(require 'evil)
(require 'markdown-mode nil t)
(require 'posframe nil t)

;; The mode owns the auto-preview hook and the Evil C-n/C-p swap.
(tuned-completion-mode 1)

;;; Vim-like completion menu (configs/tuned-completion.el)
;;; ============================================================

(ert-deftest tuned-completion-scan-is-nearest-first-and-bounded ()
  "The scan returns the closest expansions first and stops at the limit."
  (with-temp-buffer
    (insert "alpha beta alphabet alpine gamma\n")
    (goto-char (point-max))
    (insert "alp")
    (should (equal (tuned-completion--scan "alp" 2 100000)
                   '("alpine" "alphabet")))
    (should (equal (tuned-completion--scan "alp" 10 100000)
                   '("alpine" "alphabet" "alpha")))))

(ert-deftest tuned-completion-scan-looks-forward-too ()
  "When nothing precedes point, words after it complete."
  (with-temp-buffer
    (insert "alp alpine\n")
    (goto-char 4)                       ; just after the typed "alp"
    (should (equal (tuned-completion--scan "alp" 10 100000)
                   '("alpine")))))

(ert-deftest tuned-completion-scan-respects-the-window ()
  "The bounded window hides matches farther away than its size."
  (with-temp-buffer
    (insert "alphabet\n")
    (insert (make-string 5000 ?x))
    (insert "\nalp")
    (should-not (tuned-completion--scan "alp" 10 1000))
    (should (equal (tuned-completion--scan "alp" 10 10000)
                   '("alphabet")))))

(ert-deftest tuned-completion-scan-other-windows ()
  "Words visible in another window join the candidate list."
  (let ((other (get-buffer-create " *tuned-completion-other*"))
        (tuned-completion-time-limit 1.0))
    (unwind-protect
        (progn
          (with-current-buffer other
            (erase-buffer)
            (insert "alphabet_soup\n"))
          (delete-other-windows)
          (let ((window (split-window-below)))
            (set-window-buffer window other)
            (window-end window t)
            (with-temp-buffer
              (insert "alpha alpine\n")
              (goto-char (point-max))
              (insert "al")
              (let ((candidates (tuned-completion--scan "al" 5 100000)))
                (should (member "alpine" candidates))
                (should (member "alphabet_soup" candidates)))
              (let ((tuned-completion-other-windows nil))
                (should-not (member "alphabet_soup"
                                    (tuned-completion--scan "al" 5 100000)))))))
      (delete-other-windows)
      (kill-buffer other))))

(ert-deftest tuned-completion-underscore-belongs-to-the-word ()
  "Underscores complete with the word, even where `_' is punctuation."
  (with-temp-buffer
    (markdown-mode)
    (insert "ARM_All_Applications ARM_All_Applicants _private _protected\n")
    (goto-char (point-max))
    (insert "ARM_All_App")
    (let ((bounds (tuned-completion--prefix-bounds)))
      (should (equal (buffer-substring-no-properties (car bounds) (point))
                     "ARM_All_App")))
    (should (equal (tuned-completion--scan "ARM_All_App" 10 100000)
                   '("ARM_All_Applicants" "ARM_All_Applications")))
    (delete-region (line-beginning-position) (point))
    (insert "_pri")
    (let ((bounds (tuned-completion--prefix-bounds)))
      (should (equal (buffer-substring-no-properties (car bounds) (point))
                     "_pri")))
    (should (equal (tuned-completion--scan "_pri" 10 100000)
                   '("_private")))))

(ert-deftest tuned-completion-underscore-triggers-the-timer ()
  "Typing `_' schedules the automatic menu in a punctuation syntax mode."
  (with-temp-buffer
    (markdown-mode)
    (insert "ARM_All")
    (tuned-completion--quit)
    (insert "_")
    (tuned-completion--post-self-insert)
    (should (timerp tuned-completion--timer))
    (tuned-completion--quit)))

(ert-deftest tuned-completion-preview-does-not-insert ()
  "Opening the automatic preview leaves the buffer untouched."
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (should (tuned-completion--start 'next t))
          (should (equal (buffer-string) "alpha alpine\nal"))
          (let* ((session tuned-completion--session)
                 (overlay (plist-get session :overlay)))
            (should (plist-get session :preview))
            (should (overlayp overlay))
            (should (overlay-buffer overlay))
            (should (string-match-p "alpine"
                                    (overlay-get overlay 'after-string)))
            ;; The cursor belongs at the typed text, not after the menu.
            (should (eq (get-text-property
                         0 'cursor (overlay-get overlay 'after-string))
                        t)))
          (should (memq #'tuned-completion--post-command post-command-hook)))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-posframe-path-draws-without-an-overlay ()
  "The posframe renderer hands the menu to `posframe-show' and hides it.
The frame is anchored at the first character of the word, so typing more
does not shift the menu."
  (require 'posframe)
  (let ((tuned-completion-renderer 'posframe)
        shown hidden position)
    (cl-letf (((symbol-function 'posframe-show)
               (lambda (_buffer &rest args)
                 (setq shown (plist-get args :string)
                       position (plist-get args :position))))
              ((symbol-function 'posframe-hide)
               (lambda (&rest _) (setq hidden t))))
      (with-temp-buffer
        (insert "alpha alpine\n")
        (goto-char (point-max))
        (insert "al")
        (tuned-completion--start 'next t)
        (should (string-match-p "alpine" shown))
        (should (= position (marker-position
                             (plist-get tuned-completion--session :start))))
        (should-not (plist-get tuned-completion--session :overlay))
        (tuned-completion--quit)
        (should hidden)))))

(ert-deftest tuned-completion-menu-keeps-the-editing-window ()
  "Showing the posframe reselects the editing window.
A child frame that becomes selected would make the next posframe position
itself relative to the menu instead of the buffer."
  (require 'posframe)
  (let ((tuned-completion-renderer 'posframe))
    (cl-letf (((symbol-function 'posframe-show) (lambda (&rest _) nil))
              ((symbol-function 'posframe-hide) (lambda (&rest _) nil)))
      (with-temp-buffer
        (insert "alpha alpine\n")
        (goto-char (point-max))
        (insert "al")
        (let ((editing (selected-window)))
          (unwind-protect
              (progn
                (tuned-completion--start 'next t)
                (should (eq (plist-get tuned-completion--session :window)
                            editing))
                (select-window (split-window-below))
                (tuned-completion--show)
                (should (eq (selected-window) editing)))
            (when (window-live-p editing)
              (select-window editing))
            (delete-other-windows)
            (tuned-completion--quit)))))))

(ert-deftest tuned-completion-next-inserts-and-cycles ()
  "C-n inserts the first candidate, then replaces it with the next."
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion-next)
          (should (equal (buffer-string) "alpha alpine\nalpine"))
          (tuned-completion-next)
          (should (equal (buffer-string) "alpha alpine\nalpha"))
          (tuned-completion-previous)
          (should (equal (buffer-string) "alpha alpine\nalpine")))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-tab-cycles-like-c-n ()
  "TAB runs the fallback when closed and cycles when the menu is open."
  (let ((tuned-completion-tab-fallback
         (lambda () (interactive) (insert "  "))))
    (with-temp-buffer
      (tuned-completion-tab)
      (should (equal (buffer-string) "  "))))
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next t)
          (tuned-completion-tab)
          (should (equal (buffer-string) "alpha alpine\nalpine"))
          ;; The command hook must keep the menu open after TAB.
          (let ((this-command 'tuned-completion-tab))
            (tuned-completion--post-command))
          (should tuned-completion--session)
          (tuned-completion-tab)
          (should (equal (buffer-string) "alpha alpine\nalpha")))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-tab-before-wins ()
  "`tuned-completion-tab-before' handles TAB before the menu cycles."
  (let ((tuned-completion-tab-before
         (lambda () (insert "TEMPLATE") t)))
    (with-temp-buffer
      (insert "alpha alpine\nal")
      (goto-char (point-max))
      (unwind-protect
          (progn
            (tuned-completion--start 'next t)
            (tuned-completion-tab)
            (should (equal (buffer-string) "alpha alpine\nalTEMPLATE"))
            (should-not tuned-completion--session))
        (tuned-completion--quit)))))

(ert-deftest tuned-completion-arrow-keys-cycle ()
  "Up and Down move the selection like C-p and C-n while the menu is open."
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next t)
          (should (eq (key-binding (kbd "<down>"))
                      #'tuned-completion-next))
          (should (eq (key-binding (kbd "<up>"))
                      #'tuned-completion-previous))
          (call-interactively (key-binding (kbd "<down>")))
          (should (equal (buffer-string) "alpha alpine\nalpine"))
          (call-interactively (key-binding (kbd "<down>")))
          (should (equal (buffer-string) "alpha alpine\nalpha"))
          (call-interactively (key-binding (kbd "<up>")))
          (should (equal (buffer-string) "alpha alpine\nalpine")))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-ret-accepts-without-newline ()
  "RET accepts the highlighted candidate and does not break the line."
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next t)
          (should tuned-completion-active-mode)
          (should (eq (keymap-lookup tuned-completion-active-map "RET")
                      #'tuned-completion-return))
          (should (eq (key-binding (kbd "RET")) #'tuned-completion-return))
          (tuned-completion-return)
          (should (equal (buffer-string) "alpha alpine\nalpine"))
          (should-not tuned-completion--session)
          (should-not tuned-completion-active-mode)
          (should-not (eq (key-binding (kbd "RET"))
                          #'tuned-completion-return)))
      (tuned-completion--quit)))
  ;; Manual mode already inserted the candidate; RET only closes the menu.
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next nil)
          (should (equal (buffer-string) "alpha alpine\nalpine"))
          (tuned-completion-return)
          (should (equal (buffer-string) "alpha alpine\nalpine"))
          (should-not tuned-completion--session))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-preview-then-next-inserts-selected ()
  "The first C-n accepts the highlighted preview; C-p steps back from it."
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next t)
          (tuned-completion-next)
          (should (equal (buffer-string) "alpha alpine\nalpine"))
          (should (= (plist-get tuned-completion--session :index) 0))
          (should-not (plist-get tuned-completion--session :preview))
          (tuned-completion-previous)
          (should (equal (buffer-string) "alpha alpine\nalpha")))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-refilters-while-typing ()
  "Typing more of the word narrows the cached preview without a rescan."
  (with-temp-buffer
    (insert "alpha alpine album\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next t)
          (insert "p")
          (tuned-completion--refilter)
          (let ((session tuned-completion--session))
            (should (equal (plist-get session :prefix) "alp"))
            (should (equal (plist-get session :candidates)
                           '("alpine" "alpha")))
            ;; Typing must not leave the overlay behind the new text: the
            ;; menu belongs at the end of the line.
            (should (= (overlay-start (plist-get session :overlay))
                       (line-end-position)))))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-typing-commands-keep-the-menu ()
  "A remapped self-insert command keeps the menu open.
Org binds `org-self-insert-command' to printable keys; treating it as an
unrelated command closed the menu on every typed character."
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next t)
          (let ((this-command 'self-insert-command)
                (this-original-command 'self-insert-command))
            (tuned-completion--post-command))
          (should tuned-completion--session)
          (let ((this-command 'org-self-insert-command)
                (this-original-command 'self-insert-command))
            (tuned-completion--post-command))
          (should tuned-completion--session)
          (let ((this-command 'next-line)
                (this-original-command 'next-line))
            (tuned-completion--post-command))
          (should-not tuned-completion--session))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-punctuation-closes-the-menu ()
  "Typing a space or punctuation closes a preview that no longer applies."
  (with-temp-buffer
    (insert "alpha alpine\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--start 'next t)
          (insert " ")
          (tuned-completion--post-self-insert)
          (should-not tuned-completion--session))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-quit-cleans-up ()
  "Quitting the menu removes the overlay and the command hook."
  (with-temp-buffer
    (insert "alpha\n")
    (goto-char (point-max))
    (insert "al")
    (tuned-completion--start 'next t)
    (let ((overlay (plist-get tuned-completion--session :overlay)))
      (should (overlay-buffer overlay))
      (tuned-completion--quit)
      (should-not tuned-completion--session)
      (should-not (overlay-buffer overlay))
      (should-not (memq #'tuned-completion--post-command post-command-hook)))))

(ert-deftest tuned-completion-auto-preview-does-not-insert ()
  "The idle preview path opens the menu without editing the buffer."
  (with-temp-buffer
    (insert "alpha\n")
    (goto-char (point-max))
    (insert "al")
    (unwind-protect
        (progn
          (tuned-completion--schedule)
          (tuned-completion--auto-show)
          (should tuned-completion--session)
          (should (plist-get tuned-completion--session :preview))
          (should (equal (buffer-string) "alpha\nal")))
      (tuned-completion--quit))))

(ert-deftest tuned-completion-auto-skips-chinese-and-short-prefixes ()
  "The timer obeys the prefix threshold and never fires after Chinese text."
  (with-temp-buffer
    (let ((tuned-completion-auto-prefix 2))
      (insert "a")
      (tuned-completion--post-self-insert)
      (should-not tuned-completion--timer)
      (insert "b")
      (tuned-completion--post-self-insert)
      (should (timerp tuned-completion--timer))
      (tuned-completion--quit))
    (insert "中")
    (tuned-completion--post-self-insert)
    (should-not tuned-completion--timer)))

(ert-deftest tuned-completion-mode-and-evil-keys ()
  "The mode is on and Evil's keys use the completion menu."
  (should tuned-completion-mode)
  (should (memq #'tuned-completion--post-self-insert post-self-insert-hook))
  (should (eq evil-complete-next-func #'tuned-completion-next))
  (should (eq evil-complete-previous-func #'tuned-completion-previous)))
