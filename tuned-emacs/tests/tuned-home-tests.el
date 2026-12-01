;;; tuned-home-tests.el --- ERT tests for tuned-home.el -*- lexical-binding: t; -*-
;;
;; Run without the profile:
;;   emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-home-tests.el \
;;         -f ert-run-tests-batch-and-exit

(require 'ert)
;; tuned-home turns recentf on, which reads and, at exit, writes its save
;; file.  Point it at a temporary file so the tests never touch the real list.
(defvar recentf-save-file)
(let ((file (make-temp-file "tuned-home-recentf-" nil ".eld")))
  (setq recentf-save-file file)
  (add-hook 'kill-emacs-hook (lambda () (ignore-errors (delete-file file)))))
(require 'tuned-home)

(defvar tuned-dotfiles "/tmp/")

(defmacro tuned-home-test--with-recent (files &rest body)
  "Run BODY with `recentf-list' set to FILES and the home buffer killed after."
  (declare (indent 1))
  `(let ((recentf-list ,files))
     (unwind-protect (progn ,@body)
       (when (get-buffer tuned-home-buffer-name)
         (kill-buffer tuned-home-buffer-name)))))

(ert-deftest tuned-home-draws-the-tuned-brand ()
  "The screen greets with the distribution's name and never says Crafted."
  (tuned-home-test--with-recent '("/tmp/a.txt")
    (with-current-buffer (tuned-home)
      (should (derived-mode-p 'tuned-home-mode))
      (should (string-match-p "Welcome to Tuned Emacs" (buffer-string)))
      (should-not (string-match-p "Crafted" (buffer-string)))
      (should buffer-read-only))))

(ert-deftest tuned-home-starts-with-the-greeting ()
  "The screen opens with the greeting, without a logo above it."
  (tuned-home-test--with-recent nil
    (with-current-buffer (tuned-home)
      (goto-char (point-min))
      (should (looking-at-p "[ \t]*Welcome to Tuned Emacs")))))

(ert-deftest tuned-home-lists-recent-files-with-digit-keys ()
  "At most nine distinct files, numbered, and digit N opens the Nth."
  (let ((files (append (mapcar (lambda (i) (format "/tmp/tuned-home-%02d.txt" i))
                               (number-sequence 1 11))
                       '("/tmp/tuned-home-01.txt")))
        opened)
    (tuned-home-test--with-recent files
      (with-current-buffer (tuned-home)
        (should (= (length tuned-home--files) 9))
        (should (equal tuned-home--files (delete-dups (copy-sequence tuned-home--files))))
        (should (string-match-p "\\[9\\]  /tmp/tuned-home-09.txt" (buffer-string)))
        (should-not (string-match-p "tuned-home-10.txt" (buffer-string)))
        (cl-letf (((symbol-function 'find-file) (lambda (f) (setq opened f))))
          (call-interactively (local-key-binding (kbd "3"))))
        (should (equal opened "/tmp/tuned-home-03.txt"))))))

(ert-deftest tuned-home-ends-with-the-startup-time ()
  "The last section says how long startup took."
  (tuned-home-test--with-recent nil
    (let ((after-init-time (time-add before-init-time 1.234)))
      (with-current-buffer (tuned-home)
        (should (string-match-p "Startup Time:\nEmacs started in 1\\.23 seconds[ \t\n]*\\'"
                                (buffer-string)))))))

(ert-deftest tuned-home-revert-redraws ()
  "`g' (revert) draws the screen again from the current recent files."
  (tuned-home-test--with-recent '("/tmp/first.txt")
    (with-current-buffer (tuned-home)
      (setq recentf-list '("/tmp/second.txt"))
      (revert-buffer)
      (should (string-match-p "second.txt" (buffer-string)))
      (should-not (string-match-p "first.txt" (buffer-string))))))

(ert-deftest tuned-home-shows-the-job-link-without-counts ()
  "The link is the name alone, so the screen never redraws for a task."
  (should (equal "Async Jobs" (tuned-home--jobs-label))))

(ert-deftest tuned-home-links-to-the-task-list ()
  "The home screen has an `Async Jobs' link that opens the list."
  (tuned-home-test--with-recent nil
    (with-current-buffer (tuned-home)
      (should (string-match-p
               (concat "To start:\nOpen a File     Open Home Directory"
                       "     Open Tuned-Emacs Folder\n")
               (buffer-string)))
      (should (string-match-p "Quick Links:\n\\[A\\] Async" (buffer-string)))
      (should (string-match-p "\\[A\\] Async           Async Jobs\\([ \t]*\\)$"
                              (buffer-string)))
      (goto-char (point-min))
      (search-forward "Async Jobs")
      (let ((button (button-at (match-beginning 0)))
            called)
        (should button)
        (cl-letf (((symbol-function 'tuned-jobs)
                   (lambda (&rest _) (setq called t))))
          (button-activate button))
        (should called)))))

(ert-deftest tuned-home-links-to-the-perfetto-trace-folder ()
  "The `Perfetto Trace Folder' link opens the trace folder."
  (tuned-home-test--with-recent nil
    (with-current-buffer (tuned-home)
      (should (string-match-p "\\[P\\] Profiling       Perfetto Trace Folder\\([ \t]*\\)$"
                              (buffer-string)))
      (goto-char (point-min))
      (search-forward "Perfetto Trace Folder")
      (let ((button (button-at (match-beginning 0)))
            called)
        (should button)
        (cl-letf (((symbol-function 'tuned-perf-trace-open-directory)
                   (lambda () (setq called t))))
          (button-activate button))
        (should called)))))

(ert-deftest tuned-home-links-to-the-eln-opt-report ()
  "The `Eln-opt Report' link opens the report buffer."
  (tuned-home-test--with-recent nil
    (with-current-buffer (tuned-home)
      (should (string-match-p "\\[E\\] Eln-opt         Eln-opt Native Compilation Report\\([ \t]*\\)$"
                              (buffer-string)))
      (goto-char (point-min))
      (search-forward "Eln-opt Native Compilation Report")
      (let ((button (button-at (match-beginning 0)))
            called)
        (should button)
        (cl-letf (((symbol-function 'tuned-eln-opt-report)
                   (lambda () (setq called t))))
          (button-activate button))
        (should called)))))

(ert-deftest tuned-home-links-to-the-tuned-emacs-folder ()
  "The `Open Tuned-Emacs Folder' link opens the distribution in Dired."
  (tuned-home-test--with-recent nil
    (with-current-buffer (tuned-home)
      (should (string-match-p "Open Tuned-Emacs Folder\\([ \t]*\\)$"
                              (buffer-string)))
      (goto-char (point-min))
      (search-forward "Open Tuned-Emacs Folder")
      (let ((button (button-at (match-beginning 0)))
            opened)
        (should button)
        (cl-letf (((symbol-function 'dired)
                   (lambda (directory &rest _) (setq opened directory))))
          (button-activate button))
        (should (equal opened (expand-file-name "tuned-emacs" tuned-dotfiles)))))))

(ert-deftest tuned-home-links-to-the-doctor ()
  "The `Tuned Doctor Report' link runs the health checks."
  (tuned-home-test--with-recent nil
    (with-current-buffer (tuned-home)
      (should (string-match-p "\\[D\\] Doctor          Tuned Doctor Report\\([ \t]*\\)$"
                              (buffer-string)))
      (goto-char (point-min))
      (search-forward "Tuned Doctor Report")
      (let ((button (button-at (match-beginning 0)))
            called)
        (should button)
        (cl-letf (((symbol-function 'tuned-doctor)
                   (lambda (&rest _) (interactive) (setq called t))))
          (button-activate button))
        (should called)))))

(ert-deftest tuned-home-binds-letter-keys-to-the-links ()
  "The bracketed letters run the links, as the digits open recent files."
  (tuned-home-test--with-recent nil
    (with-current-buffer (tuned-home)
      (let (calls)
        (cl-letf (((symbol-function 'tuned-jobs)
                   (lambda (&rest _) (interactive) (push 'jobs calls)))
                  ((symbol-function 'tuned-eln-opt-report)
                   (lambda (&rest _) (interactive) (push 'eln-opt calls)))
                  ((symbol-function 'tuned-perf-trace-open-directory)
                   (lambda (&rest _) (interactive) (push 'traces calls)))
                  ((symbol-function 'tuned-doctor)
                   (lambda (&rest _) (interactive) (push 'doctor calls))))
          (dolist (key '("A" "D" "E" "P"))
            (call-interactively (local-key-binding (kbd key)))))
        (should (equal (nreverse calls) '(jobs doctor eln-opt traces)))))))

(ert-deftest tuned-home-digit-keys-run-named-commands ()
  "Each digit opens a named command, so a trace shows which recent file."
  (dotimes (n 9)
    (let ((command (intern (format "tuned-home-open-recent-%d" (1+ n)))))
      (should (commandp command))
      (should (equal (symbol-name command)
                     (format "tuned-home-open-recent-%d" (1+ n)))))))

;;; tuned-home-tests.el ends here
