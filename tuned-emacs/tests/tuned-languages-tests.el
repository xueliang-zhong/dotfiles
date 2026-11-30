;;; tuned-languages-tests.el --- Tests for tuned-languages -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-languages-tests.el \
;;        -f ert-run-tests-batch-and-exit

(require 'cl-lib)
(require 'ert)
(require 'imenu)
(require 'tuned-async)
(require 'tuned-async-evaluate)
(require 'tuned-languages)

(defconst tuned-languages-tests--mainstream
  '((python-mode . python-ts-mode)
    (c-mode . c-ts-mode)
    (c++-mode . c++-ts-mode)
    (java-mode . java-ts-mode)
    (javascript-mode . js-ts-mode)
    (sh-mode . bash-ts-mode)
    (conf-toml-mode . toml-ts-mode)
    (mhtml-mode . mhtml-ts-mode))
  "Classic mode to tree-sitter mode pairs this profile expects.")

(defmacro tuned-languages-tests--with-state (&rest body)
  "Run BODY, then restore every setting it changed."
  (declare (indent 0))
  `(let ((saved-remap (copy-sequence major-mode-remap-alist))
         (saved-added (copy-sequence tuned-languages--added))
         (saved-enabled tuned-languages--enabled)
         (saved-modes tuned-languages-enabled-modes)
         (saved-process tuned-languages--install-process)
         (saved-auto (and (boundp 'treesit-auto-install-grammar)
                          treesit-auto-install-grammar))
         (saved-treesit-modes (and (boundp 'treesit-enabled-modes)
                                   treesit-enabled-modes)))
     (unwind-protect
         (progn ,@body)
       (setq major-mode-remap-alist saved-remap
             tuned-languages--added saved-added
             tuned-languages--enabled saved-enabled
             tuned-languages-enabled-modes saved-modes
             tuned-languages--install-process saved-process)
       (when (boundp 'treesit-auto-install-grammar)
         (set-default 'treesit-auto-install-grammar saved-auto))
       (when (boundp 'treesit-enabled-modes)
         (set-default 'treesit-enabled-modes saved-treesit-modes)))))

(defun tuned-languages-tests--all-grammars (&rest _)
  "Pretend every grammar is installed."
  t)

(defun tuned-languages-tests--no-grammars (&rest _)
  "Pretend no grammar is installed."
  nil)

(ert-deftest tuned-languages-loads-without-enabling ()
  "Loading the module leaves the editor's major modes alone."
  (should-not tuned-languages--enabled))

(ert-deftest tuned-languages-availability-matches-emacs ()
  "The availability check is the one built into Emacs."
  (should (eq (and (tuned-languages-available-p) t)
              (and (fboundp 'treesit-available-p)
                   (treesit-available-p)
                   t))))

(ert-deftest tuned-languages-catalog-is-well-formed ()
  "Every catalog entry has a mode, a ts-mode, a feature and languages."
  (should (> (length tuned-languages--catalog) 20))
  (dolist (entry tuned-languages--catalog)
    (should (= (length entry) 4))
    (should (symbolp (nth 0 entry)))
    (should (symbolp (nth 1 entry)))
    (should (symbolp (nth 2 entry)))
    (should (consp (nth 3 entry)))
    (should (seq-every-p #'symbolp (nth 3 entry)))))

(ert-deftest tuned-languages-no-grammar-means-no-remap ()
  "With no grammar installed, the classic modes stay in place."
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist nil)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--no-grammars))
      (should-not (tuned-languages--wanted-remaps))
      (tuned-languages-enable)
      (should-not (assq 'python-mode major-mode-remap-alist))
      (should-not tuned-languages--added))))

(ert-deftest tuned-languages-maps-only-installed-grammars ()
  "Python is mapped when its grammar is installed, C is not."
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist nil)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (language &rest _) (eq language 'python))))
      (should (equal (tuned-languages--wanted-remaps)
                     '((python-mode . python-ts-mode))))
      (tuned-languages-enable)
      (should (equal (alist-get 'python-mode major-mode-remap-alist)
                     'python-ts-mode))
      (should-not (assq 'c-mode major-mode-remap-alist)))))

(ert-deftest tuned-languages-maps-mainstream-modes ()
  "With every grammar installed, the mainstream modes are mapped."
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist nil)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--all-grammars))
      (tuned-languages-enable)
      (dolist (pair tuned-languages-tests--mainstream)
        ;; A mode is mapped only when its tree-sitter mode exists in this
        ;; Emacs (the rule in `tuned-languages--apply-remaps').  mhtml-ts-mode
        ;; is Emacs 31 only, so on Emacs 30.1 it is correctly not mapped.
        (when (fboundp (cdr pair))
          (should (equal (alist-get (car pair) major-mode-remap-alist)
                         (cdr pair))))))))

(ert-deftest tuned-languages-enable-pins-the-prompt-off ()
  "Enabling turns Emacs's synchronous lazy install off."
  (skip-unless (boundp 'treesit-auto-install-grammar))
  (tuned-languages-tests--with-state
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--all-grammars))
      (customize-set-variable 'treesit-auto-install-grammar 'ask)
      (customize-set-variable 'treesit-enabled-modes t)
      (tuned-languages-enable)
      (should (eq treesit-auto-install-grammar 'never))
      (should-not treesit-enabled-modes))))

(ert-deftest tuned-languages-enable-never-installs-synchronously ()
  "Enabling must never build a grammar on the main thread."
  (tuned-languages-tests--with-state
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--all-grammars)
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (&rest _)
                 (ert-fail "a grammar was installed synchronously"))))
      (tuned-languages-enable))))

(ert-deftest tuned-languages-mode-list-restricts-remaps ()
  "A list of ts-modes enables only those modes."
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist nil)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--all-grammars))
      (let ((tuned-languages-enabled-modes '(python-ts-mode)))
        (tuned-languages-enable)
        (should (eq (alist-get 'python-mode major-mode-remap-alist)
                    'python-ts-mode))
        (should-not (assq 'c-mode major-mode-remap-alist))))))

(ert-deftest tuned-languages-disable-removes-only-its-remaps ()
  "A mapping the user made before enabling survives disabling."
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist '((user-mode . user-ts-mode)))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--all-grammars))
      (tuned-languages-enable)
      (should (equal (alist-get 'c-mode major-mode-remap-alist)
                     'c-ts-mode))
      (tuned-languages-disable)
      (should-not (assq 'c-mode major-mode-remap-alist))
      (should (equal (alist-get 'user-mode major-mode-remap-alist)
                     'user-ts-mode))
      (should-not tuned-languages--enabled))))

(ert-deftest tuned-languages-toggle-round-trips ()
  "The toggle enables and disables the same mappings."
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist nil)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--all-grammars))
      (tuned-languages-toggle)
      (should tuned-languages--enabled)
      (should (assq 'python-mode major-mode-remap-alist))
      (tuned-languages-toggle)
      (should-not tuned-languages--enabled)
      (should-not (assq 'python-mode major-mode-remap-alist)))))

(ert-deftest tuned-languages-missing-languages ()
  "Only grammars that are not installed are reported missing."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (language &rest _) (eq language 'python))))
    (let ((missing (tuned-languages--missing-languages)))
      (should-not (memq 'python missing))
      (should (memq 'c missing))
      (should (memq 'bash missing)))))

(ert-deftest tuned-languages-features-follow-the-catalog ()
  "A language uses its mode's library, including embedded ones."
  (should (equal (tuned-languages--features '(python)) '(python)))
  (should (equal (tuned-languages--features '(c)) '(c-ts-mode)))
  (should (equal (tuned-languages--features '(bash)) '(sh-script)))
  (should (memq 'mhtml-ts-mode
                (tuned-languages--features '(html)))))

(ert-deftest tuned-languages-install-form-is-a-child-form ()
  "The child form names the grammars and their recipe libraries."
  (let ((form (format "%S" (tuned-languages--install-form '(python c)))))
    (should (string-match-p "treesit-install-language-grammar" form))
    (should (string-match-p "python" form))
    (should (string-match-p "c-ts-mode" form))
    (should-not (string-match-p "shell-command" form))))

(ert-deftest tuned-languages-install-grammars-starts-a-child ()
  "The installation command starts an unowned child, not a blocking call."
  (tuned-languages-tests--with-state
    (let (captured)
      (cl-letf (((symbol-function 'tuned-async-live-p) (lambda (_) nil))
                ((symbol-function 'tuned-async-run)
                 (lambda (&rest args)
                   (setq captured args)
                   'fake-process)))
        (should (eq (tuned-languages-install-grammars 'python) 'fake-process))
        (should (eq (plist-get captured :owner) nil))
        (should (equal (plist-get captured :name) "tuned-languages-install"))
        (should (string-match-p "--batch"
                                (mapconcat #'identity
                                           (plist-get captured :command) " ")))
        (should (eq tuned-languages--install-process 'fake-process))))))

(ert-deftest tuned-languages-install-finished-applies-new-grammars ()
  "A successful child run maps grammars installed meanwhile."
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist nil
          tuned-languages--enabled t
          tuned-languages--install-process 'fake-process)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--all-grammars)
              ((symbol-function 'message) (lambda (&rest _) nil)))
      (tuned-languages--install-finished '(python) "" 0)
      (should (assq 'python-mode major-mode-remap-alist))
      (should-not tuned-languages--install-process))))

(ert-deftest tuned-languages-install-failure-keeps-the-log ()
  "A failed child run shows its output and records the failure."
  (tuned-languages-tests--with-state
    (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil))
              ((symbol-function 'message) (lambda (&rest _) nil)))
      (tuned-languages--install-finished '(python) "no compiler\n" 1)
      (with-current-buffer "*tuned-languages-install*"
        (should (string-match-p "no compiler" (buffer-string)))))))

(ert-deftest tuned-languages-unsupported-format-stays-quiet ()
  "A .yml without its grammar uses a safe mode and the tagbar is quiet.
This is the reported case: `*Tuned Emacs*' and `.appveyor.yml' made
consult print \"Cannot create Imenu\" on every refresh."
  (require 'tuned-tagbar)
  (tuned-languages-tests--with-state
    (setq major-mode-remap-alist nil)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               #'tuned-languages-tests--no-grammars))
      (tuned-languages-enable)
      (let ((file (make-temp-file "tuned-check-" nil ".yml")))
        (unwind-protect
            (progn
              (with-temp-file file (insert "image: test\n"))
              (let ((buffer (find-file-noselect file)))
                (unwind-protect
                    (with-current-buffer buffer
                      (should-not (derived-mode-p 'yaml-ts-mode))
                      (let (messages)
                        (cl-letf (((symbol-function 'message)
                                   (lambda (format-string &rest args)
                                     (push (apply #'format format-string args)
                                           messages))))
                          (tuned-tagbar--items))
                        (should-not
                         (seq-some (lambda (message)
                                     (string-match-p "Cannot create Imenu"
                                                     message))
                                   messages))))
                  (kill-buffer buffer))))
          (delete-file file))))))

(ert-deftest tuned-languages-yaml-uses-ts-mode-when-installed ()
  "A .yml uses yaml-ts-mode and imenu when the grammar is installed.
The YAML grammar is optional; this test skips on a machine without it."
  (skip-unless (treesit-language-available-p 'yaml))
  (let ((file (make-temp-file "tuned-check-" nil ".yml")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "image: test\nbuild_script:\n  - echo hi\n"))
          (let ((buffer (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buffer
                  (should (derived-mode-p 'yaml-ts-mode))
                  (should (eq imenu-create-index-function
                              #'treesit-simple-imenu))
                  (should (member "image"
                                  (mapcar #'car (imenu--make-index-alist)))))
              (kill-buffer buffer))))
      (delete-file file))))

(ert-deftest tuned-languages-ts-modes-have-imenu ()
  "Tree-sitter modes provide the imenu index the tagbar reads."
  (skip-unless (tuned-languages-available-p))
  (with-temp-buffer
    (setq-local treesit-simple-imenu-settings
                '(("Function" "function_definition" nil nil)))
    (treesit-major-mode-setup)
    (should (eq imenu-create-index-function #'treesit-simple-imenu)))
  (require 'python)
  (should (fboundp 'python-imenu-treesit-create-index))
  (require 'ruby-ts-mode)
  (should (fboundp 'ruby-ts--imenu)))

(ert-deftest tuned-languages-loads-no-ide ()
  "Syntax highlighting does not pull in a language server or popup."
  (should-not (featurep 'eglot))
  (should-not (featurep 'lsp-mode))
  (should-not (featurep 'company))
  (should-not (featurep 'corfu)))

;;; tuned-languages-tests.el ends here
