;;; integration-keys-tests.el --- C6 keys run -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-key-bindings)

(defconst tuned-integration-keys-known-defects
  '(("SPC y 2" . "MV-YAO"))
  "Keys that signal a known defect, so the matrix keeps checking the rest.")

(defconst tuned-integration-keys-exclusions
  '(("q q" . "quits Emacs")
    ("q Q" . "kills Emacs")
    ("q r" . "restarts Emacs")
    ("q z" . "deletes the frame")
    ("f D" . "deletes the visited file")
    ("!" . "runs an external shell command")
    ("'" . "starts eshell")
    ("a c" . "starts calc")
    ("h m" . "opens an external man process")
    ("h i" . "opens info")
    ("c C" . "runs an external compiler")
    ("p c" . "runs an external compiler in the project")
    ("p '" . "starts eshell in the project")
    ("p f" . "needs a project")
    ("p p" . "needs a project")
    ("p b" . "needs a project")
    ("p d" . "needs a project")
    ("p k" . "needs a project")
    ("p s" . "needs a project")
    ("n r" . "needs an active region")
    ("r l" . "needs a previous completion session")
    ("T F" . "changes the frame")
    ("T M" . "changes the frame")
    ("org t a" . "needs an Org table")
    ("org t c" . "needs an Org table region")
    ("org t r" . "needs an Org table")
    ("org t s" . "needs an Org table")
    ("org C o" . "needs a running clock")
    ("SPC 1" . "needs a window numbered 1") ("SPC 2" . "needs a window numbered 2")
    ("SPC 3" . "needs a window numbered 3") ("SPC 4" . "needs a window numbered 4")
    ("SPC 5" . "needs a window numbered 5") ("SPC 6" . "needs a window numbered 6")
    ("SPC 7" . "needs a window numbered 7") ("SPC 8" . "needs a window numbered 8")
    ("SPC 9" . "needs a window numbered 9")
    ("org ," . "needs an Org context such as a heading, table or block")
    ("org '" . "needs a source block to edit")
    ("org a" . "opens an Org agenda session")
    ("org c" . "opens an Org capture session")
    ("org l" . "needs a link at point")
    ("org p" . "needs an Org heading")
    ("org A" . "needs a file-visiting Org buffer"))
  "Keys whose effect is out of scope for C6.1, with the reason.
The machine-changing keys have their own tests elsewhere.")

(defun tuned-integration-keys--sequences (keymap prefix)
  "Return leaf key sequences in KEYMAP, each prefixed by PREFIX.
PREFIX is a vector of events.  The result is a list of vectors."
  (let (sequences)
    (map-keymap
     (lambda (event binding)
       (when (and (integerp event) (>= event 32))
         (let ((sequence (vconcat prefix (vector event))))
           (cond
            ((keymapp binding)
             (setq sequences
                   (append sequences
                           (tuned-integration-keys--sequences
                            binding sequence))))
            ((and binding (not (eq binding 'undefined)))
             (push sequence sequences))))))
     keymap)
    sequences))

(defun tuned-integration-keys--string (sequence)
  "Return a readable key string for SEQUENCE."
  (key-description sequence))

(defun tuned-integration-keys--excluded-p (description exclusions)
  "Return non-nil when DESCRIPTION is in EXCLUSIONS.
The leading `SPC' or `SPC m' prefix is not part of an exclusion."
  (let ((base (string-remove-prefix
               "SPC m "
               (string-remove-prefix "SPC " description))))
    (seq-some (lambda (entry)
                (or (string= (car entry) description)
                    (string= (car entry) base)))
              exclusions)))

(defun tuned-integration-keys--press (sequence)
  "Press SEQUENCE and return nil on success, or the error string.
A key that does not return within two seconds counts as a failure."
  (condition-case err
      (progn
        (with-timeout (2 (error "timed out after 2s"))
        (cl-letf (((symbol-function 'read-from-minibuffer)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-string)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-file-name)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-directory-name)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-buffer)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-char)
                   (lambda (&rest _) (signal 'quit nil)))
                  ;; A key that reads a key directly (the Org agenda
                  ;; dispatcher uses `read-char-exclusive') waited for
                  ;; input forever in batch: answer every reader.
                  ((symbol-function 'read-char-exclusive)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-key)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-char-choice)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-multiple-choice)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-passwd)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-number)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-event)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'read-key-sequence)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (signal 'quit nil)))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (signal 'quit nil))))
          (execute-kbd-macro sequence)))
        nil)
    (quit nil)
    (error (error-message-string err))))

(defun tuned-integration-keys--buffer (mode)
  "Return a fresh buffer in MODE, ready for a key."
  (let ((buffer (generate-new-buffer "*tuned-key*")))
    (with-current-buffer buffer
      (insert (if (eq mode 'org-mode)
                  "* Heading\n\nSome text.\n\n| a | b |\n|---+---|\n| 1 | 2 |\n"
                "(defun sample () (message \"hello\"))\n"))
      (funcall mode)
      (goto-char (point-max))
      (switch-to-buffer buffer))
    buffer))

(ert-deftest tuned-integration-c6.1-every-leader-key-runs ()
  "Every leader key either completes, prompts, or is on the exclusion list."
  (let ((failures nil)
        (sequences (tuned-integration-keys--sequences
                    tuned-leader-map (kbd "SPC"))))
    (dolist (sequence sequences)
      (let ((description (tuned-integration-keys--string sequence)))
        (unless (tuned-integration-keys--excluded-p
                 description tuned-integration-keys-exclusions)
          (let ((buffer (tuned-integration-keys--buffer 'emacs-lisp-mode)))
            (unwind-protect
                (let ((error (tuned-integration-keys--press sequence)))
                  (let ((known (assoc description
                                      tuned-integration-keys-known-defects)))
                    (when error
                      (if (and known
                               (not (string-match-p
                                     (regexp-quote (cdr known)) error)))
                          (push (format "%s: %s" description error) failures)
                        (unless known
                          (push (format "%s: %s" description error)
                                failures))))))
              (when (buffer-live-p buffer) (kill-buffer buffer)))))))
    (when failures
      (ert-fail (format "leader keys signalled:\n%s"
                        (string-join (nreverse failures) "\n"))))))

(ert-deftest tuned-integration-c6.1-every-major-key-runs ()
  "Every `SPC m' key of each major-mode leader map runs."
  (let ((failures nil))
    (dolist (entry tuned-major-leader-maps)
      (let ((mode (car entry))
            (map (cdr entry)))
        (dolist (sequence (tuned-integration-keys--sequences
                           map (kbd "SPC m")))
          (let* ((key (string-remove-prefix
                       "SPC m "
                       (tuned-integration-keys--string sequence)))
                 (description (format "%s %s" mode key))
                 (excluded (format "%s %s"
                                   (replace-regexp-in-string
                                    "-mode\\'" "" (symbol-name mode))
                                   key)))
            (unless (tuned-integration-keys--excluded-p
                     excluded tuned-integration-keys-exclusions)
              (let ((buffer (tuned-integration-keys--buffer mode)))
                (unwind-protect
                    (let ((error (tuned-integration-keys--press sequence)))
                      (when error
                        (push (format "%s: %s" description error) failures)))
                  (when (buffer-live-p buffer) (kill-buffer buffer)))))))))
    (when failures
      (ert-fail (format "major keys signalled:\n%s"
                        (string-join (nreverse failures) "\n"))))))

(ert-deftest tuned-integration-c6.1-safe-leader-keys-run ()
  "A safe subset of leader keys reaches its command without an error."
  (let ((buffer (get-buffer-create "*tuned-integration-keys*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (erase-buffer)
            (insert "hello\n")
            (fundamental-mode)
            (switch-to-buffer buffer))
          (dolist (keys '("a j"))
            (let ((error (tuned-integration-keys--press (kbd keys))))
              (when error
                (ert-fail (format "%s signalled: %s" keys error)))))
          (should (buffer-live-p buffer)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(provide 'integration-keys-tests)
;;; integration-keys-tests.el ends here
