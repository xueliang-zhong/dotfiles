;;; tuned-consult-spell-tests.el --- tests for tuned-consult-spell -*- lexical-binding: t; -*-

;; Run: emacs --batch -Q -L tuned-emacs/lisp -L tuned-emacs/tests \
;;        -l tuned-emacs/tests/tuned-consult-spell-tests.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'tuned-consult-spell)

;;; Output and candidates

(ert-deftest tuned-consult-spell-lines-remove-windows-carriage-returns ()
  "CRLF output from a Windows checker does not keep the CR in a word."
  (should (equal '("recieve" "teh")
                 (tuned-consult-spell--lines "recieve\r\nteh\r\n"))))

(ert-deftest tuned-consult-spell-candidate-has-entry-and-group-properties ()
  "A candidate keeps its entry and carries the consult group property."
  (let* ((entry (list :buffer (current-buffer)
                      :pos 1
                      :line 3
                      :word "recieve"
                      :display "notes.org"))
         (candidate (tuned-consult-spell--entry-candidate entry)))
    (should (equal "notes.org:3: recieve"
                   (substring-no-properties candidate)))
    (should (equal entry
                   (get-text-property 0 'tuned-consult-spell-entry candidate)))
    (should (equal "notes.org"
                   (get-text-property 0 'consult--group candidate)))))

(ert-deftest tuned-consult-spell-lookup-finds-the-propertized-candidate ()
  "Consult strips properties from the selected string; lookup restores them."
  (let* ((entry (list :buffer (current-buffer)
                      :pos 1
                      :line 1
                      :word "teh"
                      :display "notes.org"))
         (candidate (tuned-consult-spell--entry-candidate entry))
         (selected (substring-no-properties candidate)))
    (should (equal entry
                   (tuned-consult-spell--lookup selected (list candidate))))
    (should-not (tuned-consult-spell--lookup "missing" (list candidate)))))

(ert-deftest tuned-consult-spell-entry-position-ignores-empty-candidates ()
  "Consult's preview exit passes an empty string; it must be harmless."
  (should-not (tuned-consult-spell--entry-position ""))
  (should-not (tuned-consult-spell--entry-position nil)))

(ert-deftest tuned-consult-spell-entry-position-is-a-marker ()
  "The position stored in an entry becomes a marker in its buffer."
  (with-temp-buffer
    (insert "one recieve two\n")
    (let* ((pos (progn (goto-char (point-min))
                       (search-forward "recieve")
                       (match-beginning 0)))
           (candidate (tuned-consult-spell--entry-candidate
                       (list :buffer (current-buffer)
                             :pos pos
                             :line 1
                             :word "recieve"
                             :display (buffer-name))))
           (marker (tuned-consult-spell--entry-position candidate)))
      (should marker)
      (should (= pos (marker-position marker))))))

;;; Word positions

(ert-deftest tuned-consult-spell-locates-repeated-words-in-order ()
  "Repeated misspellings are matched in the checker's order."
  (with-temp-buffer
    (insert "teh one\nteh two\ncorrect\n")
    (let ((entries (tuned-consult-spell--locate-words
                    '("teh" "teh") (current-buffer)
                    (point-min) (point-max))))
      (should (= 2 (length entries)))
      (should (= 1 (plist-get (nth 0 entries) :line)))
      (should (= 2 (plist-get (nth 1 entries) :line)))
      (should (equal "teh" (plist-get (nth 0 entries) :word))))))

(ert-deftest tuned-consult-spell-locate-uses-word-boundaries ()
  "A misspelled `teh' does not match the `teh' inside `tehran'."
  (with-temp-buffer
    (insert "tehran teh\n")
    (let ((entries (tuned-consult-spell--locate-words
                    '("teh") (current-buffer)
                    (point-min) (point-max))))
      (should (= 1 (length entries)))
      (should (= 8 (plist-get (car entries) :pos))))))

(ert-deftest tuned-consult-spell-locate-handles-apostrophes ()
  "A word with an apostrophe is still found with word boundaries."
  (with-temp-buffer
    (insert "don't recieve\n")
    (let ((entries (tuned-consult-spell--locate-words
                    '("don't") (current-buffer)
                    (point-min) (point-max))))
      (should (= 1 (length entries)))
      (should (= 1 (plist-get (car entries) :pos))))))

(ert-deftest tuned-consult-spell-whole-lines-widens-a-region ()
  "A region in the middle of a line becomes whole lines."
  (with-temp-buffer
    (insert "first line\nsecond line\nthird line\n")
    (let ((lines (tuned-consult-spell--whole-lines 3 16)))
      (should (= (point-min) (car lines)))
      (should (= (save-excursion
                   (goto-char 16)
                   (line-end-position))
                 (cadr lines))))))

;;; Checker programs

(ert-deftest tuned-consult-spell-command-per-program ()
  "Each ispell-compatible program gets its own list-mode arguments."
  (cl-letf (((symbol-function 'tuned-consult-spell--program)
             (lambda () "/opt/homebrew/bin/aspell")))
    (should (equal '("/opt/homebrew/bin/aspell" "list" "--encoding=utf-8")
                   (tuned-consult-spell--command))))
  (cl-letf (((symbol-function 'tuned-consult-spell--program)
             (lambda () "C:/tools/hunspell.exe")))
    (should (equal '("C:/tools/hunspell.exe" "-l" "-i" "utf-8")
                   (tuned-consult-spell--command))))
  (cl-letf (((symbol-function 'tuned-consult-spell--program)
             (lambda () "/usr/local/bin/ispell")))
    (should (equal '("/usr/local/bin/ispell" "-l")
                   (tuned-consult-spell--command)))))

(ert-deftest tuned-consult-spell-finds-aspell ()
  "The first executable program wins."
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program) (and (equal program "aspell") "/bin/aspell"))))
    (should (equal "/bin/aspell" (tuned-consult-spell--program)))))

(ert-deftest tuned-consult-spell-signals-a-helpful-error-without-a-checker ()
  "No checker is a user-error that names the available install paths."
  (cl-letf (((symbol-function 'tuned-consult-spell--program) (lambda () nil)))
    (let ((error (should-error (tuned-consult-spell--missing)
                               :type 'user-error)))
      (should (string-match-p "aspell" (error-message-string error)))
      (should (string-match-p "hunspell" (error-message-string error))))))

;;; Doctor

(ert-deftest tuned-consult-spell-doctor-line-reports-missing-program ()
  "The doctor reports a missing program without signalling."
  (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
    (should (string-match-p "not found"
                            (tuned-consult-spell--doctor-line
                             "ispell" "aspell" "--version")))))

(ert-deftest tuned-consult-spell-doctor-line-reports-a-version ()
  "The doctor passes its remaining arguments to the version command."
  (cl-letf (((symbol-function 'executable-find)
             (lambda (_) "/bin/aspell"))
            ((symbol-function 'tuned-consult-spell--version)
             (lambda (_program &rest args)
               (should (equal '("--version") args))
               "Aspell 0.60.8")))
    (should (string-match-p "Aspell 0.60.8"
                            (tuned-consult-spell--doctor-line
                             "ispell" "aspell" "--version")))))

(ert-deftest tuned-consult-spell-prefers-ispell-program-name ()
  "`ispell-program-name' is tried first, then the configured programs once each."
  (let ((saved (and (boundp 'ispell-program-name) ispell-program-name))
        (tuned-consult-spell-programs '("aspell" "hunspell" "aspell"))
        tried)
    (unwind-protect
        (progn
          (setq ispell-program-name "/custom/aspell")
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (program)
                       (push program tried)
                       (and (equal program "/custom/aspell") program))))
            (should (equal "/custom/aspell" (tuned-consult-spell--program)))
            (should (equal '("/custom/aspell") tried)))
          (setq tried nil)
          (setq ispell-program-name nil)
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (program)
                       (push program tried)
                       (and (equal program "hunspell") "/bin/hunspell"))))
            (should (equal "/bin/hunspell" (tuned-consult-spell--program)))
            (should (equal '("aspell" "hunspell") (nreverse tried)))))
      (setq ispell-program-name saved))))

(ert-deftest tuned-consult-spell-unknown-program-falls-back-to-list-mode ()
  "A checker with another name still gets the generic `-l' arguments."
  (cl-letf (((symbol-function 'tuned-consult-spell--program)
             (lambda () "/opt/bin/myspell")))
    (should (equal '("/opt/bin/myspell" "-l")
                   (tuned-consult-spell--command)))))

(ert-deftest tuned-consult-spell-locate-quotes-regexp-special-words ()
  "A word full of regexp syntax is matched literally, not as a pattern."
  (with-temp-buffer
    (insert "a+b[c] and a+b[c]\n")
    (let ((entries (tuned-consult-spell--locate-words
                    '("a+b[c]") (current-buffer) (point-min) (point-max))))
      (should (= 1 (length entries)))
      (should (= 1 (plist-get (car entries) :pos))))))

(ert-deftest tuned-consult-spell-locate-falls-back-for-punctuation-words ()
  "A word with no word boundaries is still found by a plain search."
  (with-temp-buffer
    (insert "... --- ...\n")
    (let ((entries (tuned-consult-spell--locate-words
                    '("---") (current-buffer) (point-min) (point-max))))
      (should (= 1 (length entries)))
      (should (= 5 (plist-get (car entries) :pos))))))

(ert-deftest tuned-consult-spell-locate-skips-a-word-that-is-gone ()
  "A word the checker reported but the buffer no longer holds is skipped."
  (with-temp-buffer
    (insert "teh\n")
    (let ((entries (tuned-consult-spell--locate-words
                    '("missing" "teh") (current-buffer)
                    (point-min) (point-max))))
      (should (= 1 (length entries)))
      (should (equal "teh" (plist-get (car entries) :word))))))

(ert-deftest tuned-consult-spell-whole-lines-handles-the-buffer-edges ()
  "Regions at the first and last character still widen to whole lines."
  (with-temp-buffer
    (insert "one\ntwo\n")
    (should (equal (list (point-min) (point-max))
                   (tuned-consult-spell--whole-lines (point-min) (point-max))))))

(ert-deftest tuned-consult-spell-entry-position-rejects-dead-and-invalid-data ()
  "A dead buffer, an empty marker or a non-entry gives no position."
  (let ((buffer (generate-new-buffer " *spell-dead*")))
    (let ((entry (list :buffer buffer :pos 1)))
      (kill-buffer buffer)
      (should-not (tuned-consult-spell--entry-position entry))))
  (with-temp-buffer
    (should-not (tuned-consult-spell--entry-position
                 (list :buffer (current-buffer) :pos nil)))
    (should-not (tuned-consult-spell--entry-position 42))))

(ert-deftest tuned-consult-spell-scan-runs-the-checker-on-the-region ()
  "The scan hands the selected text to the checker and parses its output."
  (with-temp-buffer
    (insert "teh cat\n")
    (let (args entries error)
      (cl-letf (((symbol-function 'tuned-consult-spell--program)
                 (lambda () "/bin/aspell"))
                ((symbol-function 'tuned-async-run)
                 (lambda (&rest value) (setq args value) :process)))
        (tuned-consult-spell--scan
         (current-buffer) (point-min) (point-max)
         (lambda (value) (setq entries value))
         (lambda (value) (setq error value))))
      (should (equal '("/bin/aspell" "list" "--encoding=utf-8")
                     (plist-get args :command)))
      (should (equal "teh cat\n" (plist-get args :stdin)))
      (should (eq 'spell (plist-get args :slot)))
      (should (equal (current-buffer) (plist-get args :owner)))
      (funcall (plist-get args :on-done) "teh\n" 0)
      (should (= 1 (length entries)))
      (should (equal "teh" (plist-get (car entries) :word)))
      (should-not error))))

(ert-deftest tuned-consult-spell-scan-reports-a-failing-checker ()
  "A non-zero checker exit gives the caller one message with its output."
  (with-temp-buffer
    (insert "text\n")
    (let (error)
      (cl-letf (((symbol-function 'tuned-consult-spell--program)
                 (lambda () "/bin/hunspell"))
                ((symbol-function 'tuned-async-run)
                 (lambda (&rest value) value)))
        (let ((args (tuned-consult-spell--scan
                     (current-buffer) (point-min) (point-max)
                     (lambda (_entries) (ert-fail "done should not run"))
                     (lambda (value) (setq error value)))))
          (funcall (plist-get args :on-done) "bad dictionary\n" 2)))
      (should (string-match-p "hunspell exited 2" error))
      (should (string-match-p "bad dictionary" error)))))

(ert-deftest tuned-consult-spell-start-without-a-checker-does-not-start-a-loader ()
  "No checker fails before the spinner is shown."
  (let ((started nil))
    (cl-letf (((symbol-function 'tuned-consult-spell--program) (lambda () nil))
              ((symbol-function 'tuned-spinner-mode-line-start)
               (lambda (&rest _) (setq started t))))
      (should-error (tuned-consult-spell--start (point-min) (point-max))
                    :type 'user-error)
      (should-not started))))

(ert-deftest tuned-consult-spell-start-stops-the-loader-and-reads-entries ()
  "A finished scan stops the loader and opens the consult list."
  (with-temp-buffer
    (insert "teh\n")
    (let ((stopped 0) (read nil) (beg-end nil))
      (cl-letf (((symbol-function 'tuned-consult-spell--program)
                 (lambda () "/bin/aspell"))
                ((symbol-function 'tuned-spinner-mode-line-start) #'ignore)
                ((symbol-function 'tuned-spinner-mode-line-stop)
                 (lambda (&rest _) (cl-incf stopped)))
                ((symbol-function 'tuned-consult-spell--scan)
                 (lambda (_buffer beg end on-done _on-error)
                   (setq beg-end (list beg end))
                   (funcall on-done '((:word "teh")))))
                ((symbol-function 'tuned-consult-spell--read-entries)
                 (lambda (entries _prompt) (setq read entries))))
        (tuned-consult-spell--start (point-min) (point-max)))
      (should (equal (list (point-min) (point-max)) beg-end))
      (should (equal read '((:word "teh"))))
      (should (= stopped 1)))))

(ert-deftest tuned-consult-spell-start-reports-a-checker-error ()
  "The error path stops the loader and messages the checker's reason."
  (with-temp-buffer
    (insert "text\n")
    (let ((stopped 0) messages)
      (cl-letf (((symbol-function 'tuned-consult-spell--program)
                 (lambda () "/bin/aspell"))
                ((symbol-function 'tuned-spinner-mode-line-start) #'ignore)
                ((symbol-function 'tuned-spinner-mode-line-stop)
                 (lambda (&rest _) (cl-incf stopped)))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages)))
                ((symbol-function 'tuned-consult-spell--scan)
                 (lambda (_buffer _beg _end _on-done on-error)
                   (funcall on-error "checker broke"))))
        (tuned-consult-spell--start (point-min) (point-max)))
      (should (= stopped 1))
      (should (equal messages '("checker broke"))))))

(ert-deftest tuned-consult-spell-doctor-shows-the-backend-and-scope ()
  "The doctor buffer names the chosen backend, the scope and the install hint."
  (let ((buffer-name "*tuned-consult-spell-doctor*"))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-consult-spell--program)
                     (lambda () "/opt/homebrew/bin/aspell"))
                    ((symbol-function 'tuned-consult-spell--doctor-line)
                     (lambda (&rest _) "ispell     /opt/homebrew/bin/aspell"))
                    ((symbol-function 'display-buffer) #'ignore))
            (tuned-consult-spell-doctor))
          (with-current-buffer buffer-name
            (should (string-match-p "tuned-consult-spell doctor" (buffer-string)))
            (should (string-match-p "backend    aspell" (buffer-string)))
            (should (string-match-p "scope      buffer, region" (buffer-string)))
            (should (string-match-p "brew install aspell" (buffer-string)))
            (should (eq major-mode 'special-mode))))
      (when (get-buffer buffer-name) (kill-buffer buffer-name)))))

(provide 'tuned-consult-spell-tests)

;;; tuned-consult-spell-tests.el ends here
