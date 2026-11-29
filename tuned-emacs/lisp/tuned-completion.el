;;; tuned-completion.el --- Vim-like completion with a floating menu -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: convenience

;; Commentary:
;; C-n / C-p in Evil insert state complete the word at point like Vim: the
;; first press picks a candidate and later presses cycle through the rest.
;; A small menu shows the candidates around the selection.  Candidates come
;; from a bounded region of the current buffer and, when
;; `tuned-completion-other-windows' is on, from the visible regions of the
;; other visible windows, so a word you can see in another split
;; is available without reading that whole file.
;;
;; On a graphical display the menu is a posframe child frame, so it floats
;; over the text and the lines below the cursor do not move.  A terminal uses
;; an inline overlay instead; see `tuned-completion-renderer'.
;;
;; While typing, an idle timer opens the menu in preview mode after
;; `tuned-completion-auto-delay' seconds without a keypress.  Preview mode
;; never changes the buffer; C-n or C-p inserts the highlighted candidate.
;; Any other key closes the menu.  In manual mode the inserted candidate
;; stays when the menu closes, as in Vim.
;;
;; This deliberately does not use a CAPF popup or
;; completion-at-point: a candidate scan is bounded to
;; `tuned-completion-auto-window' characters and
;; `tuned-completion-auto-limit' candidates, so a pause costs about a
;; millisecond instead of scanning the whole buffer on every character.
;; Fast typing runs no completion at all, because the timer keeps moving.
;;
;; `tuned-perf-probes' records the scan, menu draw, typing hook, refilter and
;; insertion on the completion track during a perfetto recording.  The module
;; itself never loads the recorder.

;;; Code:

(declare-function posframe-show "posframe")
(declare-function posframe-hide "posframe")
(declare-function posframe-poshandler-point-bottom-left-corner "posframe")
(declare-function posframe-poshandler-absolute-x-y "posframe")
;; Defined below by `define-minor-mode', and by Evil; read before then.
(defvar tuned-completion-mode)
(defvar evil-complete-next-func)
(defvar evil-complete-previous-func)

(defgroup tuned-completion nil
  "Vim-like in-buffer completion with a menu."
  :group 'convenience
  :prefix "tuned-completion-")

(defcustom tuned-completion-auto t
  "Open the completion menu automatically after a typing pause.
Preview only: the buffer is not changed until `C-n' or `C-p'."
  :type 'boolean)

(defcustom tuned-completion-auto-delay 0.10
  "Seconds of idle time before the automatic menu opens."
  :type 'number)

(defcustom tuned-completion-auto-prefix 1
  "Minimum prefix length for the automatic menu.
One character means the menu can open after the first letter of a word;
set it to 2 for a quieter menu."
  :type 'integer)

(defcustom tuned-completion-auto-window 200000
  "Characters before point the automatic scan may search.
The scan stops at this distance from point; completion still works in
buffers of any size, it just sees nearby words rather than the whole file."
  :type 'integer)

(defcustom tuned-completion-auto-limit 50
  "Maximum candidates the automatic scan collects from this buffer."
  :type 'integer)

(defcustom tuned-completion-manual-window nil
  "Characters before point a manual C-n/C-p scan may search.
nil searches the whole accessible buffer, which is fine for an explicit
keypress; set it to a number to bound manual completion too."
  :type '(choice (const :tag "Whole buffer" nil) integer))

(defcustom tuned-completion-manual-limit 200
  "Maximum candidates a manual C-n/C-p scan collects from this buffer."
  :type 'integer)

(defcustom tuned-completion-other-windows t
  "Also complete from words visible in other windows.
Each other visible window contributes its visible region, not its whole
buffer, so a word you can see in another split is available without
reading that file."
  :type 'boolean)

(defcustom tuned-completion-other-windows-limit 20
  "Maximum candidates added from other windows.
They come on top of `tuned-completion-auto-limit' or
`tuned-completion-manual-limit'."
  :type 'integer)

(defcustom tuned-completion-time-limit 0.02
  "Hard time budget for one candidate scan, in seconds."
  :type 'number)

(defcustom tuned-completion-menu-height 8
  "Maximum number of candidates shown in the menu."
  :type 'integer)

(defcustom tuned-completion-max-width 60
  "Maximum display width of one candidate in the menu."
  :type 'integer)

(defcustom tuned-completion-renderer 'auto
  "How to draw the completion menu.
`auto' uses a posframe child frame on a graphical display, so the menu
floats over the text without moving lines, and an overlay in a terminal.
`posframe' and `overlay' force one of them."
  :type '(choice (const :tag "Automatic" auto)
                 (const :tag "Posframe child frame" posframe)
                 (const :tag "Overlay" overlay)))

(defcustom tuned-completion-tab-fallback #'indent-for-tab-command
  "Command run by `tuned-completion-tab' when the menu is closed.
Set it to the command TAB should normally run in your editing style."
  :type 'function)

(defcustom tuned-completion-tab-before nil
  "Function tried before `tuned-completion-tab' cycles the menu.
It is called with no arguments and should return non-nil when it handled
TAB itself, for example by expanding an Org structure template."
  :type '(choice (const :tag "None" nil) function))

(defcustom tuned-completion-excluded-modes
  '(eshell-mode comint-mode inferior-emacs-lisp-mode shell-mode
    term-mode dired-mode)
  "Modes where the automatic menu never opens."
  :type '(repeat symbol))

(defface tuned-completion-menu
  '((t :inherit tooltip))
  "Face for the completion menu."
  :group 'tuned-completion)

(defface tuned-completion-selected
  '((t :inherit highlight))
  "Face for the selected completion candidate."
  :group 'tuned-completion)

(defvar tuned-completion--session nil
  "Active completion session, a plist, or nil.
Keys: :buffer, :window, :start (marker), :prefix, :all, :candidates,
:index, :preview and :overlay.")

(defvar tuned-completion--timer nil
  "Pending idle timer that opens the automatic menu.")

(defvar tuned-completion--pending nil
  "Buffer and point captured when the idle timer was scheduled.")

(defconst tuned-completion--posframe-buffer " *tuned-completion*"
  "Buffer shown in the posframe, hidden from the buffer list.")

(defun tuned-completion--posframe-p ()
  "Non-nil when the menu should use a posframe child frame."
  (pcase tuned-completion-renderer
    ('overlay nil)
    ('posframe (require 'posframe nil t))
    (_ (and (display-graphic-p) (require 'posframe nil t)))))

;; ============================================================
;; Prefix and candidate scan
;; ============================================================
(defun tuned-completion--word-char-p (char)
  "Non-nil when CHAR belongs to the word being completed.
`_' counts even in modes such as Markdown, where it is punctuation,
so `ARM_All_Applications' is one token."
  (or (eq char ?_)
      (memq (char-syntax char) '(?w ?_))))

(defun tuned-completion--cjk-word-char-p (char)
  "Non-nil when CHAR is a word character of a CJK script."
  (and char
       (memq (char-syntax char) '(?w ?_))
       (memq (aref char-script-table char)
             '(han kana bopomofo hangul cjk-misc))))

(defun tuned-completion--prefix-bounds ()
  "Return (BEG . POINT) for the word before point, or nil.
Uses the syntax table, so hyphens complete in Emacs Lisp and stop at
punctuation in text modes, like dabbrev.  An underscore always belongs to
the word, even where the syntax table calls it punctuation."
  (let ((end (point)))
    (save-excursion
      (skip-syntax-backward "w_")
      (while (and (> (point) (point-min)) (eq (char-before) ?_))
        (backward-char 1)
        (skip-syntax-backward "w_"))
      (when (< (point) end)
        (cons (point) end)))))

(defun tuned-completion--scan (prefix limit window)
  "Return up to LIMIT expansions of PREFIX, nearest first.
Search backward from the word being typed, then forward.  WINDOW limits
the search to that many characters around point; nil searches the whole
accessible buffer.  Other visible windows then add up to
`tuned-completion-other-windows-limit' words from their visible regions.
The scan stops at `tuned-completion-time-limit'."
  (let* ((case-fold-search t)
         (re (concat "\\(?:^\\|[^[:alnum:]_]\\)"
                     "\\(" (regexp-quote prefix)
                     "\\(?:\\w\\|\\s_\\|_\\)*\\)"))
         (origin (point))
         (start (max (point-min) (- origin (length prefix))))
         (stop (if window (max (point-min) (- origin window)) (point-min)))
         (fstop (if window (min (point-max) (+ origin window)) (point-max)))
         (deadline (+ (float-time) tuned-completion-time-limit))
         (seen (make-hash-table :test #'equal))
         found)
    (save-match-data
      (save-excursion
        ;; Preceding words, nearest first.
        (goto-char (max (point-min) (1- start)))
        (while (and (< (hash-table-count seen) limit)
                    (> (point) stop)
                    (< (float-time) deadline)
                    (re-search-backward re stop t))
          (let ((word (match-string-no-properties 1)))
            (unless (or (equal word prefix)
                        (gethash word seen))
              (puthash word t seen)
              (push word found))))
        ;; Following words only fill the remaining space.
        (goto-char origin)
        (while (and (< (hash-table-count seen) limit)
                    (< (point) fstop)
                    (< (float-time) deadline)
                    (re-search-forward re fstop t))
          (let ((word (match-string-no-properties 1)))
            (unless (or (equal word prefix)
                        (gethash word seen))
              (puthash word t seen)
              (push word found))))))
    (setq found (nreverse found))
    (when (and tuned-completion-other-windows
               (> tuned-completion-other-windows-limit 0)
               (< (float-time) deadline))
      (setq found
            (append found
                    (tuned-completion--scan-other-windows
                     prefix re tuned-completion-other-windows-limit
                     seen deadline))))
    found))

(defun tuned-completion--scan-other-windows (prefix re limit seen deadline)
  "Return up to LIMIT words starting with PREFIX visible in other windows.
RE is the scan regexp.  SEEN deduplicates candidates and is shared with
the current buffer.  DEADLINE bounds the whole scan."
  (let ((visited (make-hash-table :test #'equal))
        (count 0)
        found)
    (dolist (frame (frame-list))
      (when (and (eq (frame-visible-p frame) t)
                 (not (frame-parameter frame 'parent-frame)))
        (dolist (window (window-list frame 'no-minibuffer))
          (unless (eq window (selected-window))
            (let* ((buffer (window-buffer window))
                   (start (window-start window))
                   (end (or (window-end window) (window-end window t)))
                   (key (and buffer start (cons buffer start))))
              (when (and key
                         (not (gethash key visited))
                         (buffer-live-p buffer)
                         end
                         (> end start))
                (puthash key t visited)
                (with-current-buffer buffer
                  (save-match-data
                    (save-excursion
                      (goto-char (max (point-min) (1- start)))
                      (while (and (< count limit)
                                  (< (float-time) deadline)
                                  (re-search-forward re end t))
                        (let ((word (match-string-no-properties 1)))
                          (unless (or (equal word prefix)
                                      (gethash word seen))
                            (puthash word t seen)
                            (push word found)
                            (setq count (1+ count))))))))))))))
    (nreverse found)))

;; ============================================================
;; Session
;; ============================================================
(defun tuned-completion--set (key value)
  "Set KEY to VALUE in the current session."
  (setq tuned-completion--session
        (plist-put tuned-completion--session key value)))

(defun tuned-completion--live-p (session)
  "Non-nil when SESSION still belongs to the current buffer and point."
  (and session
       (buffer-live-p (plist-get session :buffer))
       (eq (plist-get session :buffer) (current-buffer))
       (let ((start (plist-get session :start)))
         (and (markerp start)
              (marker-position start)
              (<= (marker-position start) (point))))))

(defun tuned-completion--quit ()
  "Close the menu, cancel the timer and forget the session."
  (when tuned-completion--timer
    (cancel-timer tuned-completion--timer)
    (setq tuned-completion--timer nil))
  (setq tuned-completion--pending nil)
  (let ((session tuned-completion--session))
    (when session
      (let ((overlay (plist-get session :overlay)))
        (when (and (overlayp overlay) (overlay-buffer overlay))
          (delete-overlay overlay)))
      (let ((start (plist-get session :start)))
        (when (markerp start)
          (set-marker start nil)))
      (let ((buffer (plist-get session :buffer)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (tuned-completion-active-mode -1))))))
  (setq tuned-completion--session nil)
  (when (fboundp 'posframe-hide)
    (posframe-hide tuned-completion--posframe-buffer))
  (remove-hook 'post-command-hook #'tuned-completion--post-command))

(defun tuned-completion--insert-current ()
  "Replace the text being completed with the selected candidate."
  (let* ((session tuned-completion--session)
         (start (plist-get session :start))
         (candidate (nth (plist-get session :index)
                         (plist-get session :candidates))))
    (when (and (markerp start) (marker-position start))
      (delete-region start (point))
      (insert candidate))))

(defun tuned-completion--move (delta)
  "Move DELTA candidates, wrapping around, and insert the result."
  (let* ((session tuned-completion--session)
         (count (length (plist-get session :candidates)))
         (index (mod (+ (plist-get session :index) delta) count)))
    (tuned-completion--set :index index)
    (tuned-completion--insert-current)
    (tuned-completion--show)))

(defun tuned-completion--pad-right (string width)
  "Return STRING padded with spaces to display WIDTH."
  (concat string (make-string (max 0 (- width (string-width string))) ?\s)))

(defun tuned-completion--face-color (face attribute fallback)
  "Return FACE's ATTRIBUTE as a color, or FALLBACK when unspecified."
  (let ((value (face-attribute face attribute nil 'default)))
    (if (or (null value)
            (eq value 'unspecified)
            (eq value 'unspecified-bg)
            (eq value 'unspecified-fg))
        fallback
      value)))

(defun tuned-completion--posframe-position (position window)
  "Return frame pixel (X . Y) for buffer POSITION in WINDOW, or nil.
The position is computed from WINDOW directly, so a child frame that
became the selected window cannot make posframe measure the menu itself."
  (let* ((posn (ignore-errors (posn-at-point position window)))
         (x-y (and posn (posn-x-y posn)))
         (object-x-y (and posn (posn-object-x-y posn)))
         (frame (window-frame window)))
    (when x-y
      (cons (+ (car (window-inside-pixel-edges window))
               (- (car x-y) (or (and object-x-y (car object-x-y)) 0)))
            (+ (cadr (window-pixel-edges window))
               (if (fboundp 'window-tab-line-height)
                   (window-tab-line-height window)
                 0)
               (window-header-line-height window)
               (- (cdr x-y) (or (and object-x-y (cdr object-x-y)) 0))
               (frame-char-height frame))))))

(defun tuned-completion--show-posframe (body position window)
  "Show BODY in a posframe at buffer POSITION.
POSITION is the first character of the word, not point, so the menu stays
in place while more characters are typed.  WINDOW is the editing window;
select it first, because a child frame can otherwise become the selected
window and the next posframe would be positioned relative to itself.  A
child frame floats over the text, so the lines below the cursor do not
move: an inline overlay would push them down and leave a gap."
  (let* ((window (if (window-live-p window) window (selected-window)))
         (absolute (tuned-completion--posframe-position position window)))
    (select-frame (window-frame window))
    (select-window window)
    (posframe-show tuned-completion--posframe-buffer
                   :string body
                   :position (or absolute position)
                   :poshandler (if absolute
                                   #'posframe-poshandler-absolute-x-y
                                 #'posframe-poshandler-point-bottom-left-corner)
                   :background-color (tuned-completion--face-color
                                      'tooltip :background
                                      (face-attribute 'default :background nil 'default))
                   :foreground-color (tuned-completion--face-color
                                      'tooltip :foreground
                                      (face-attribute 'default :foreground nil 'default))
                   :border-width 1
                   :border-color (tuned-completion--face-color
                                  'vertical-border :foreground
                                  (face-attribute 'default :foreground nil 'default))
                   :x-pixel-offset 0
                   :y-pixel-offset 1
                   :accept-focus nil)))

(defun tuned-completion--show ()
  "Draw or refresh the completion menu in the selected window."
  (let* ((session tuned-completion--session)
         (candidates (plist-get session :candidates))
         (count (length candidates)))
    (when (> count 0)
      (let* ((index (plist-get session :index))
             (height (min tuned-completion-menu-height count))
             (first (max 0 (min (- index (/ height 2)) (- count height))))
             (start (plist-get session :start))
             (use-posframe (tuned-completion--posframe-p))
             (max-width (min tuned-completion-max-width
                             (max 10 (- (window-width) 4))))
             (lines nil))
        (dotimes (offset height)
          (let* ((i (+ first offset))
                 (selected (= i index))
                 (text (concat (if selected "> " "  ")
                               (truncate-string-to-width
                                (string-replace "\t" " " (nth i candidates))
                                max-width nil nil "…"))))
            (push (cons selected text) lines)))
        (setq lines (nreverse lines))
        (let* ((width (apply #'max
                             (mapcar (lambda (line) (string-width (cdr line)))
                                     lines)))
               ;; A posframe is positioned at point itself; only the overlay
               ;; needs to indent to the word's column.
               (indent (if use-posframe
                           0
                         (max 0 (min (if (marker-position start)
                                         (save-excursion
                                           (goto-char start)
                                           (current-column))
                                       0)
                                     (max 0 (- (window-width) width 2))))))
               (pad (make-string indent ?\s))
               (body (mapconcat
                      (lambda (line)
                        ;; The indent stays outside the face, so the menu
                        ;; starts at the word instead of painting the margin.
                        (concat pad
                                (propertize
                                 (concat (tuned-completion--pad-right
                                          (cdr line) width)
                                         " ")
                                 'face (if (car line)
                                           'tuned-completion-selected
                                         'tuned-completion-menu))))
                      lines "\n")))
          (if use-posframe
              (tuned-completion--show-posframe
               body
               (if (marker-position start)
                   (marker-position start)
                 (point))
               (plist-get session :window))
            (let ((overlay (plist-get session :overlay)))
              (unless (and (overlayp overlay) (overlay-buffer overlay))
                (setq overlay (make-overlay (line-end-position)
                                            (line-end-position)))
                (overlay-put overlay 'priority 100)
                (overlay-put overlay 'window (selected-window))
                (tuned-completion--set :overlay overlay))
              ;; Typing at point leaves a zero-width overlay behind the new
              ;; text, so put it back at the end of the line before drawing.
              (move-overlay overlay (line-end-position) (line-end-position)
                            (current-buffer))
              (let ((string (concat "\n" body)))
                ;; Keep the cursor at the typed text.  Without this, an
                ;; after-string at point puts the cursor after the whole menu.
                (put-text-property 0 1 'cursor t string)
                (overlay-put overlay 'after-string string)))))))))

;; ============================================================
;; Starting and stepping
;; ============================================================
(defun tuned-completion--auto-p ()
  "Non-nil when point is after a prefix long enough to complete."
  (let ((bounds (tuned-completion--prefix-bounds)))
    (when bounds
      (let* ((beg (car bounds))
             (prefix (buffer-substring-no-properties beg (point))))
        (and (>= (length prefix) tuned-completion-auto-prefix)
             (string-match-p "[[:alnum:]]" prefix)
             (not (string-match-p "\\cc" prefix)))))))

(defun tuned-completion--excluded-mode-p ()
  "Non-nil in a mode where the automatic menu must stay closed."
  (or (minibufferp)
      (seq-some #'derived-mode-p tuned-completion-excluded-modes)))

(defun tuned-completion--start (direction preview)
  "Start a completion session.
DIRECTION is `next' or `previous'.  PREVIEW non-nil only highlights the
first candidate; nil inserts it at once."
  (tuned-completion--quit)
  (let* ((bounds (tuned-completion--prefix-bounds))
         (beg (car bounds))
         (prefix (and beg (buffer-substring-no-properties beg (point)))))
    (when (and beg
               prefix
               (not buffer-read-only)
               (not (tuned-completion--excluded-mode-p))
               (>= (length prefix) (if preview tuned-completion-auto-prefix 1))
               (string-match-p "[[:alnum:]]" prefix)
               (not (string-match-p "\\cc" prefix)))
      (let* ((candidates
              (tuned-completion--scan
               prefix
               (if preview tuned-completion-auto-limit
                 tuned-completion-manual-limit)
               (if preview tuned-completion-auto-window
                 tuned-completion-manual-window)))
             (count (length candidates)))
        (when (> count 0)
          (setq tuned-completion--session
                (list :buffer (current-buffer)
                      :window (selected-window)
                      :start (copy-marker beg)
                      :prefix prefix
                      :all candidates
                      :candidates candidates
                      :index (if (eq direction 'previous) (1- count) 0)
                      :preview preview
                      :overlay nil))
          (unless preview
            (tuned-completion--insert-current))
          (tuned-completion--show)
          (tuned-completion-active-mode 1)
          (add-hook 'post-command-hook #'tuned-completion--post-command)
          t)))))

(defun tuned-completion--step (direction)
  "Complete in DIRECTION, `next' or `previous'."
  (let ((session tuned-completion--session))
    (cond
     ((and session (tuned-completion--live-p session))
      (if (plist-get session :preview)
          (progn
            (tuned-completion--set :preview nil)
            (when (eq direction 'previous)
              (tuned-completion--set
               :index (1- (length (plist-get session :candidates)))))
            (tuned-completion--insert-current)
            (tuned-completion--show))
        (tuned-completion--move (if (eq direction 'next) 1 -1))))
     (t
      (tuned-completion--quit)
      (tuned-completion--start direction nil)))))

(defun tuned-completion-next (&optional _arg)
  "Complete to the next candidate, like Vim's C-n."
  (interactive "P")
  (tuned-completion--step 'next))

(defun tuned-completion-previous (&optional _arg)
  "Complete to the previous candidate, like Vim's C-p."
  (interactive "P")
  (tuned-completion--step 'previous))

(defun tuned-completion-tab ()
  "Cycle the completion menu, like C-n, or run `tuned-completion-tab-fallback'.
`tuned-completion-tab-before' gets the first chance, so an Org structure
template can expand even while the menu is open."
  (interactive)
  (cond
   ((and tuned-completion-tab-before (funcall tuned-completion-tab-before))
    (tuned-completion--quit))
   ((and tuned-completion--session
         (tuned-completion--live-p tuned-completion--session))
    (tuned-completion--step 'next))
   (t
    (call-interactively tuned-completion-tab-fallback))))

(defun tuned-completion-return ()
  "Accept the completion menu without inserting a newline.
With the menu open, insert the selected candidate if it is only a preview,
then close the menu.  RET outside the menu keeps its normal meaning; this
command is only bound while the menu is open."
  (interactive)
  (if (and tuned-completion--session
           (tuned-completion--live-p tuned-completion--session))
      (progn
        (when (plist-get tuned-completion--session :preview)
          (tuned-completion--insert-current))
        (tuned-completion--quit))
    (call-interactively #'newline)))

(defvar-keymap tuned-completion-active-map
  :doc "Keys captured while the completion menu is open."
  "RET" #'tuned-completion-return
  "<return>" #'tuned-completion-return
  "<up>" #'tuned-completion-previous
  "<down>" #'tuned-completion-next)

(define-minor-mode tuned-completion-active-mode
  "Buffer-local keymap while the completion menu is open.
It captures RET (accept without a newline) and Up/Down (previous and next
candidate, like C-p and C-n).  Any other key keeps its normal binding."
  :lighter nil
  :group 'tuned-completion
  :keymap tuned-completion-active-map)

(defun tuned-completion ()
  "Start manual completion in the current buffer."
  (interactive)
  (tuned-completion--start 'next nil))

;; ============================================================
;; Automatic preview
;; ============================================================
(defun tuned-completion--refilter ()
  "Narrow the open preview to the text typed since it opened."
  (let* ((session tuned-completion--session)
         (start (plist-get session :start))
         (prefix (and (marker-position start)
                      (buffer-substring-no-properties start (point))))
         (matches (and prefix
                       (seq-filter (lambda (candidate)
                                     (string-prefix-p prefix candidate t))
                                   (plist-get session :all)))))
    (if matches
        (progn
          (tuned-completion--set :prefix prefix)
          (tuned-completion--set :candidates matches)
          (tuned-completion--set :index 0)
          (tuned-completion--show))
      (tuned-completion--quit)
      (when tuned-completion-auto
        (tuned-completion--schedule)))))

(defun tuned-completion--schedule ()
  "Open the preview after a short idle pause."
  (when tuned-completion--timer
    (cancel-timer tuned-completion--timer))
  (setq tuned-completion--pending (list (current-buffer) (point)))
  (setq tuned-completion--timer
        (run-with-idle-timer tuned-completion-auto-delay nil
                             #'tuned-completion--auto-show)))

(defun tuned-completion--auto-show ()
  "Open the preview if the buffer and point are unchanged."
  (when tuned-completion--timer
    ;; Harmless when the idle timer itself is calling us; it keeps a direct
    ;; call (tests, M-x) from leaving a second timer behind.
    (cancel-timer tuned-completion--timer))
  (setq tuned-completion--timer nil)
  (let ((pending tuned-completion--pending))
    (setq tuned-completion--pending nil)
    (when (and pending
               (buffer-live-p (car pending))
               (eq (car pending) (current-buffer))
               (= (cadr pending) (point))
               tuned-completion-mode
               tuned-completion-auto
               (not tuned-completion--session)
               (not buffer-read-only)
               (not (tuned-completion--excluded-mode-p))
               (tuned-completion--word-char-p (char-before))
               (not (tuned-completion--cjk-word-char-p (char-before)))
               (tuned-completion--auto-p))
      (tuned-completion--start 'next t))))

(defun tuned-completion--post-self-insert ()
  "Update the menu after a typed character, or schedule a preview."
  (let ((session tuned-completion--session))
    (cond
     ((not tuned-completion-mode) nil)
     ((tuned-completion--excluded-mode-p)
      (when (or session tuned-completion--timer)
        (tuned-completion--quit)))
     ((not (tuned-completion--word-char-p (char-before)))
      ;; A space or punctuation ends the word: close a stale menu.
      (when (or session tuned-completion--timer)
        (tuned-completion--quit)))
     ((tuned-completion--cjk-word-char-p (char-before))
      (when (or session tuned-completion--timer)
        (tuned-completion--quit)))
     ((and session (plist-get session :preview))
      (tuned-completion--refilter))
     (session
      (tuned-completion--quit)
      (when (and tuned-completion-auto (tuned-completion--auto-p))
        (tuned-completion--schedule)))
     ((and tuned-completion-auto (tuned-completion--auto-p))
      (tuned-completion--schedule)))))

(defun tuned-completion--typing-p ()
  "Non-nil when the last command inserted text.
Modes such as Org remap `self-insert-command' to a command of their own
(`org-self-insert-command'), so the command before remapping counts as
typing too.  Otherwise every typed character would close the menu and the
next one would only reopen it after the idle delay."
  (or (eq this-command 'self-insert-command)
      (eq this-original-command 'self-insert-command)))

(defun tuned-completion--post-command ()
  "Close the menu when a command other than completion or typing runs."
  (cond
   ((null tuned-completion--session)
    (remove-hook 'post-command-hook #'tuned-completion--post-command))
   ((or (tuned-completion--typing-p)
        (memq this-command
              '(evil-complete-next evil-complete-previous
                tuned-completion-tab
                tuned-completion-next tuned-completion-previous)))
    nil)
   (t
    (tuned-completion--quit))))

;; ============================================================
;; Mode and Evil integration
;; ============================================================
(defvar tuned-completion--evil-next-original nil
  "Evil's `evil-complete-next-func' before this mode replaced it.")

(defvar tuned-completion--evil-previous-original nil
  "Evil's `evil-complete-previous-func' before this mode replaced it.")

(defun tuned-completion--set-evil-funcs (enable)
  "Point Evil's C-n/C-p at this completion when ENABLE is non-nil."
  (when (boundp 'evil-complete-next-func)
    (if enable
        (progn
          (unless (eq evil-complete-next-func #'tuned-completion-next)
            (setq tuned-completion--evil-next-original evil-complete-next-func))
          (unless (eq evil-complete-previous-func #'tuned-completion-previous)
            (setq tuned-completion--evil-previous-original
                  evil-complete-previous-func))
          (setq evil-complete-next-func #'tuned-completion-next
                evil-complete-previous-func #'tuned-completion-previous))
      (when (eq evil-complete-next-func #'tuned-completion-next)
        (setq evil-complete-next-func tuned-completion--evil-next-original))
      (when (eq evil-complete-previous-func #'tuned-completion-previous)
        (setq evil-complete-previous-func
              tuned-completion--evil-previous-original)))))

;;;###autoload
(define-minor-mode tuned-completion-mode
  "Vim-like in-buffer completion with a small menu.
The manual commands are `tuned-completion-next' and
`tuned-completion-previous'; in Evil they are already on C-n and C-p.
The mode controls the automatic preview and the Evil keys."
  :global t
  :lighter nil
  :group 'tuned-completion
  (if tuned-completion-mode
      (progn
        (add-hook 'post-self-insert-hook #'tuned-completion--post-self-insert)
        (tuned-completion--set-evil-funcs t))
    (remove-hook 'post-self-insert-hook #'tuned-completion--post-self-insert)
    (tuned-completion--quit)
    (tuned-completion--set-evil-funcs nil)))

;; If the mode was enabled before Evil loaded, install the keys now.  Keep
;; Evil's own commands, their `:repeat change' and the minibuffer variants;
;; only the in-buffer completion function changes.
(with-eval-after-load 'evil
  (when tuned-completion-mode
    (tuned-completion--set-evil-funcs t)))

(provide 'tuned-completion)
;;; tuned-completion.el ends here
