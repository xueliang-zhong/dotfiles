;;; tuned-lookup-tests.el --- tests for tuned-lookup -*- lexical-binding: t; -*-

;; Run: emacs --batch -Q -L tuned-emacs/lisp -L tuned-emacs/tests \
;;        -l tuned-emacs/tests/tuned-lookup-tests.el \
;;        -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'tuned-lookup)

(defconst tuned-lookup-tests-man-loaded-at-start (featurep 'man)
  "Whether `man' was loaded before the first test ran.
It must be nil: the module loads the library only when a page arrives.")

;;; The topic

(ert-deftest tuned-lookup-word-keeps-a-lisp-name ()
  "A hyphenated name is one topic, not two words."
  (with-temp-buffer
    (insert "See tuned-consult-spell for the list.\n")
    (goto-char (point-min))
    (search-forward "consult")
    (should (equal "tuned-consult-spell" (tuned-lookup-word-at-point)))))

(ert-deftest tuned-lookup-word-trims-surrounding-punctuation ()
  "Quotes, parentheses, commas and sentence dots are not the topic."
  (with-temp-buffer
    (insert "Use (printf(3), or \"git\", or evil-lookup.\n")
    (dolist (spec '(("printf" . "printf")
                    ("git" . "git")
                    ("evil-lookup" . "evil-lookup")))
      (goto-char (point-min))
      (search-forward (car spec))
      (should (equal (cdr spec) (tuned-lookup-word-at-point))))))

(ert-deftest tuned-lookup-word-keeps-a-path ()
  "A path with dots and slashes stays together, minus the comma."
  (with-temp-buffer
    (insert "Read doc/tuned-async.md, then edit init.el\n")
    (goto-char (point-min))
    (search-forward "tuned-async")
    (should (equal "doc/tuned-async.md"
                   (tuned-lookup-word-at-point)))))

(ert-deftest tuned-lookup-word-is-empty-on-whitespace ()
  "K on whitespace has no topic."
  (with-temp-buffer
    (insert "one  two\n")
    (goto-char 5)
    (should (equal "" (tuned-lookup-word-at-point)))))

(ert-deftest tuned-lookup-clean-removes-only-the-edges ()
  "Trimming does not touch the inside of a topic."
  (should (equal "foo-bar.el" (tuned-lookup--clean " (foo-bar.el), ")))
  (should (equal "" (tuned-lookup--clean "... --- ..."))))

(ert-deftest tuned-lookup-region-is-the-topic ()
  "An active region wins over the word at point."
  (with-temp-buffer
    (insert "  foo-bar  \n")
    (goto-char (point-min))
    (search-forward "foo-bar")
    (transient-mark-mode 1)
    (set-mark (match-beginning 0))
    (activate-mark)
    (should (equal "foo-bar" (tuned-lookup-topic)))))

;;; Emacs Lisp symbols

(defun tuned-lookup-test-function ()
  "A test function with a docstring."
  nil)

(defvar tuned-lookup-test-variable nil
  "A test variable with a docstring.")

(defun tuned-lookup-test-stub ()
  "A stub whose only body form is this docstring.")

(defmacro tuned-lookup-test-macro ()
  "A macro whose only body form is this docstring.")

(ert-deftest tuned-lookup-documented-symbol-finds-a-function ()
  "A function with a docstring is a documented symbol."
  (should (eq 'tuned-lookup-test-function
              (tuned-lookup-documented-symbol "tuned-lookup-test-function"))))

(ert-deftest tuned-lookup-documented-symbol-finds-a-doc-only-stub ()
  "A function whose body is only the docstring still has documentation."
  (should (eq 'tuned-lookup-test-stub
              (tuned-lookup-documented-symbol "tuned-lookup-test-stub"))))

(ert-deftest tuned-lookup-documented-symbol-finds-a-doc-only-macro ()
  "A macro whose body is only the docstring still has documentation."
  (should (eq 'tuned-lookup-test-macro
              (tuned-lookup-documented-symbol "tuned-lookup-test-macro"))))

(ert-deftest tuned-lookup-documented-symbol-finds-a-variable ()
  "A variable with a docstring is a documented symbol."
  (should (eq 'tuned-lookup-test-variable
              (tuned-lookup-documented-symbol "tuned-lookup-test-variable"))))

(ert-deftest tuned-lookup-documented-symbol-rejects-the-unknown ()
  "An uninterned or undocumented name is not a symbol lookup."
  (should-not (tuned-lookup-documented-symbol "tuned-lookup-no-such-name"))
  (should-not (tuned-lookup-documented-symbol "t"))
  (let ((undocumented (make-symbol "tuned-lookup-undocumented")))
    (unintern undocumented obarray)
    (should-not (tuned-lookup-documented-symbol
                 (symbol-name undocumented)))))

;;; Dispatch

(ert-deftest tuned-lookup-dispatches-a-symbol-to-help ()
  "A documented symbol opens help and starts no process."
  (let (described man)
    (cl-letf (((symbol-function 'tuned-lookup-topic)
               (lambda () "tuned-lookup-test-function"))
              ((symbol-function 'describe-symbol)
               (lambda (symbol) (setq described symbol)))
              ((symbol-function 'tuned-lookup-man)
               (lambda (topic) (setq man topic))))
      (tuned-lookup))
    (should (eq 'tuned-lookup-test-function described))
    (should-not man)))

(ert-deftest tuned-lookup-dispatches-a-stranger-to-man ()
  "A word that is not a documented symbol becomes a man topic."
  (let (man)
    (cl-letf (((symbol-function 'tuned-lookup-topic)
               (lambda () "no-such-man-page"))
              ((symbol-function 'tuned-lookup-man)
               (lambda (topic) (setq man topic))))
      (tuned-lookup))
    (should (equal "no-such-man-page" man))))

(ert-deftest tuned-lookup-prefix-arg-forces-the-man-page ()
  "FORCE-MAN skips the symbol branch."
  (let (man described)
    (cl-letf (((symbol-function 'tuned-lookup-topic)
               (lambda () "tuned-lookup-test-function"))
              ((symbol-function 'describe-symbol)
               (lambda (symbol) (setq described symbol)))
              ((symbol-function 'tuned-lookup-man)
               (lambda (topic) (setq man topic))))
      (tuned-lookup t))
    (should (equal "tuned-lookup-test-function" man))
    (should-not described)))

(ert-deftest tuned-lookup-selected-symbol-opens-help ()
  "A region that names a documented symbol is still a symbol lookup."
  (with-temp-buffer
    (insert "tuned-lookup-test-function\n")
    (goto-char (point-min))
    (search-forward "tuned-lookup-test-function")
    (transient-mark-mode 1)
    (set-mark (point-min))
    (activate-mark)
    (let (described action)
      (cl-letf (((symbol-function 'describe-symbol)
                 (lambda (symbol)
                   (setq described symbol
                         action display-buffer-overriding-action)))
                ((symbol-function 'tuned-lookup-man)
                 (lambda (&rest _) (ert-fail "no man page expected"))))
        (tuned-lookup))
      (should (eq 'tuned-lookup-test-function described))
      (should (equal tuned-lookup--window-action action)))))

(ert-deftest tuned-lookup-signals-with-no-word ()
  "K on nothing is a user-error, not an empty man lookup."
  (cl-letf (((symbol-function 'tuned-lookup-topic) (lambda () "")))
    (should-error (tuned-lookup) :type 'user-error)))

;;; The asynchronous man lookup

(ert-deftest tuned-lookup-man-asks-for-a-program ()
  "Without a man program the command explains itself and starts nothing."
  (cl-letf (((symbol-function 'tuned-lookup-program-path) (lambda () nil))
            ((symbol-function 'tuned-async-run)
             (lambda (&rest _) (ert-fail "no process expected"))))
    (let ((error (should-error (tuned-lookup-man "git") :type 'user-error)))
      (should (string-match-p "man" (error-message-string error))))))

(ert-deftest tuned-lookup-man-runs-the-program-asynchronously ()
  "The command, owner, slot and timeout are handed to `tuned-async-run'."
  (let (args)
    (cl-letf (((symbol-function 'tuned-lookup-program-path)
               (lambda () "/usr/bin/man"))
              ((symbol-function 'tuned-spinner-mode-line-start) #'ignore)
              ((symbol-function 'tuned-async-run)
               (lambda (&rest value) (setq args value))))
      (tuned-lookup-man "git"))
    (should (equal '("/usr/bin/man" "--" "git") (plist-get args :command)))
    (should (eq (current-buffer) (plist-get args :owner)))
    (should (eq 'lookup (plist-get args :slot)))
    (should (= tuned-lookup-timeout (plist-get args :timeout)))
    (should (functionp (plist-get args :on-done)))))

(ert-deftest tuned-lookup-finish-shows-a-page ()
  "A successful, non-empty answer opens the page buffer."
  (let (shown)
    (cl-letf (((symbol-function 'tuned-spinner-mode-line-stop) #'ignore)
              ((symbol-function 'tuned-lookup--show)
               (lambda (topic output) (setq shown (list topic output)))))
      (tuned-lookup--finish "git" "GIT(1)\n" 0))
    (should (equal '("git" "GIT(1)\n") shown))))

(ert-deftest tuned-lookup-finish-messages-a-missing-page ()
  "A failed lookup opens no buffer and reports the program's own words."
  (let (messages shown)
    (cl-letf (((symbol-function 'tuned-spinner-mode-line-stop) #'ignore)
              ((symbol-function 'tuned-lookup--show)
               (lambda (&rest _) (setq shown t)))
              ((symbol-function 'message)
               (lambda (format &rest args) (push (apply #'format format args)
                                                 messages))))
      (tuned-lookup--finish "nope" "No manual entry for nope\n" 1)
      (tuned-lookup--finish "empty" "" 0))
    (should-not shown)
    (should (member "No manual entry for nope" messages))
    (should (member "No manual entry for empty" messages))))

(ert-deftest tuned-lookup-finish-reports-a-timeout ()
  "A timeout names the topic and the limit."
  (let (messages)
    (cl-letf (((symbol-function 'tuned-spinner-mode-line-stop) #'ignore)
              ((symbol-function 'message)
               (lambda (format &rest args) (push (apply #'format format args)
                                                 messages))))
      (tuned-lookup--finish "git" "" tuned-async-timeout-code))
    (should (string-match-p "timed out" (car messages)))))

;;; Loading man.el

(ert-deftest tuned-lookup-does-not-probe-man-k-at-load ()
  "`man.el' must not run `man -k apropos' while it loads.
That probe rebuilds the whatis database on macOS and took seconds here;
it would run inside the first lookup's completion callback."
  (skip-unless (not (featurep 'man)))
  (let (calls)
    (cl-letf (((symbol-function 'call-process)
               (lambda (program &optional _infile _destination _display &rest args)
                 (push (cons program args) calls)
                 0))
              ((symbol-function 'process-file) (lambda (&rest _) 0)))
      (require 'man))
    (should (equal '("-k") Man-man-k-flags))
    (should-not (cl-some (lambda (call) (member "apropos" (cdr call))) calls))))

(ert-deftest tuned-lookup-keeps-man-unloaded-until-a-page-arrives ()
  "The module does not pay `man.el''s load cost at startup."
  (should-not tuned-lookup-tests-man-loaded-at-start))

;;; The page buffer

(ert-deftest tuned-lookup-show-inserts-a-read-only-page ()
  "Overstrikes are removed, the mode is set, and the page is read-only.
The page asks the window coordinator for its window."
  (let ((buffer nil)
        (action nil))
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (value &optional action-arg)
                 (setq buffer value
                       action action-arg))))
      (tuned-lookup--show "git" "N\bNA\bAM\bME\bE\n    git - manual\n"))
    (should (equal tuned-lookup--window-action action))
    (unwind-protect
        (with-current-buffer buffer
          (should (eq major-mode 'tuned-lookup-mode))
          (should buffer-read-only)
          (should (equal "git" tuned-lookup--topic))
          (should (equal "NAME\n    git - manual\n" (buffer-string)))
          (should (eq 'Man-overstrike
                      (get-text-property (point-min) 'face))))
      (kill-buffer buffer))))

(ert-deftest tuned-lookup-apply-faces-copies-font-lock-face ()
  "A buffer without Font Lock still shows the man page's faces."
  (with-temp-buffer
    (insert "bold\n")
    (put-text-property (point-min) (1- (point-max)) 'font-lock-face 'bold)
    (tuned-lookup--apply-faces)
    (should (eq 'bold (get-text-property (point-min) 'face)))))

;;; Evil

(ert-deftest tuned-lookup-is-what-evil-looks-up ()
  "Loading Evil after this module installs the lookup function."
  (require 'evil)
  (should (eq evil-lookup-func #'tuned-lookup)))

(ert-deftest tuned-lookup-man-keeps-a-leading-hyphen-a-topic ()
  "A topic such as --help is passed after `--', never as a man option."
  (let (args)
    (cl-letf (((symbol-function 'tuned-lookup-program-path)
               (lambda () "/usr/bin/man"))
              ((symbol-function 'tuned-spinner-mode-line-start) #'ignore)
              ((symbol-function 'tuned-async-run)
               (lambda (&rest value) (setq args value))))
      (tuned-lookup-man "--help"))
    (should (equal '("/usr/bin/man" "--" "--help")
                   (plist-get args :command)))))

(ert-deftest tuned-lookup-man-rejects-whitespace-only-topics ()
  "A topic of spaces is no topic at all."
  (cl-letf (((symbol-function 'tuned-lookup-program-path)
             (lambda () "/usr/bin/man"))
            ((symbol-function 'tuned-async-run)
             (lambda (&rest _) (ert-fail "no process expected"))))
    (should-error (tuned-lookup-man "   ") :type 'user-error)))

(ert-deftest tuned-lookup-prefers-man-when-doc-first-is-off ()
  "With `tuned-lookup-doc-first' nil, even a documented symbol goes to man."
  (with-temp-buffer
    (insert "car")
    (goto-char (point-min))
    (let ((tuned-lookup-doc-first nil)
          (topic nil))
      (cl-letf (((symbol-function 'describe-symbol)
                 (lambda (&rest _) (ert-fail "help was not expected")))
                ((symbol-function 'tuned-lookup-man)
                 (lambda (value) (setq topic value))))
        (tuned-lookup))
      (should (equal topic "car")))))

(ert-deftest tuned-lookup-program-path-ignores-empty-settings ()
  "An empty or whitespace program name resolves to no program."
  (dolist (value '("" "   " nil))
    (let ((tuned-lookup-program nil))
      (setq tuned-lookup-program value)
      (should-not (tuned-lookup-program-path)))))

(ert-deftest tuned-lookup-finish-reports-a-nonzero-page-output ()
  "A failing man command shows what it printed instead of opening a page."
  (let ((messages nil))
    (cl-letf (((symbol-function 'tuned-spinner-mode-line-stop) #'ignore)
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages)))
              ((symbol-function 'tuned-lookup--show)
               (lambda (&rest _) (ert-fail "no page expected"))))
      (tuned-lookup--finish "git" "man: no such page\n" 16))
    (should (equal messages '("man: no such page")))))

(ert-deftest tuned-lookup-revert-requires-a-topic ()
  "`g' in a buffer that is not a lookup page explains itself."
  (with-temp-buffer
    (let ((tuned-lookup--topic nil))
      (should-error (tuned-lookup-revert) :type 'user-error))))

(provide 'tuned-lookup-tests)

;;; tuned-lookup-tests.el ends here
