;;; tuned-core-tests.el --- ERT tests for tuned-core -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-core-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'cl-lib)
(require 'ert)
;; package.el must be loaded before a lexical `let' binds one of its
;; variables; otherwise its `defcustom' fails as "already lexical".
(require 'package)
(require 'tuned-core)

(ert-deftest tuned-user-folder-follows-the-lookup-order ()
  "Stub, environment, XDG and home folders win in that order."
  (let* ((root (make-temp-file "tuned-user-test-" t))
         (stub (expand-file-name "stub/" root))
         (environment (expand-file-name "environment/" root))
         (xdg (expand-file-name "xdg/" root))
         (home (expand-file-name "home/" root))
         (xdg-config (expand-file-name "tuned-emacs/" xdg))
         (home-config (expand-file-name ".tuned-emacs.d/" home)))
    (unwind-protect
        (progn
          (dolist (dir (list stub environment xdg-config home-config))
            (make-directory dir t))
          (let ((tuned-user-dir stub)
                (process-environment
                 (append (list (concat "TUNED_EMACS_USER_DIR=" environment)
                               (concat "XDG_CONFIG_HOME=" xdg)
                               (concat "HOME=" home))
                         process-environment)))
            (should (eq (car (tuned-user-folder)) 'stub))
            (delete-directory stub t)
            (should (eq (car (tuned-user-folder)) 'environment))
            (delete-directory environment t)
            (should (eq (car (tuned-user-folder)) 'xdg))
            (delete-directory xdg-config t)
            (should (eq (car (tuned-user-folder)) 'home))
            (delete-directory home-config t)
            (should-not (tuned-user-folder))))
      (delete-directory root t))))

(ert-deftest tuned-author-config-stands-in-for-the-user-folder ()
  "With `tuned-load-author-config', configs/ stands in for the user folder."
  (let ((tuned-load-author-config t)
        (tuned-user-dir (make-temp-file "tuned-user-test-" t)))
    (unwind-protect
        (progn
          (should (equal (tuned-user-folder)
                         (cons 'author (expand-file-name "configs/" tuned-root))))
          (should (equal (tuned-user-file "config.el")
                         (expand-file-name "configs/xueliang-config.el" tuned-root)))
          (should (equal (tuned-user-file "packages.el")
                         (expand-file-name "configs/xueliang-packages.el" tuned-root)))
          (should-not (tuned-user-file "local.el"))
          (dolist (file '("xueliang-config.el" "xueliang-packages.el" "xueliang-utils.el"
                          "config.el" "packages.el"))
            (should (file-exists-p (expand-file-name file (cdr (tuned-user-folder)))))))
      (delete-directory tuned-user-dir t))))

(ert-deftest tuned-configs-pair-each-starting-file-with-the-authors ()
  "Every blank starting file in configs/ has the author's file beside it.
config.el and packages.el are what `tuned install' copies; xueliang-config.el
and xueliang-packages.el are the same files filled in, so the two stay in step."
  (let* ((dir (expand-file-name "configs/" tuned-root))
         (starts (seq-remove (lambda (f) (string-prefix-p tuned-author-prefix f))
                             (directory-files dir nil "\\.el\\'"))))
    (should (equal (sort starts #'string<) '("config.el" "packages.el")))
    (dolist (file starts)
      (should (file-exists-p (expand-file-name (concat tuned-author-prefix file) dir))))))

(ert-deftest tuned-user-folder-ignores-an-empty-variable ()
  "TUNED_EMACS_USER_DIR set to \"\" is unset, not the current directory."
  (let ((tuned-load-author-config nil)
        (tuned-user-dir nil)
        (process-environment
         (append (list "TUNED_EMACS_USER_DIR="
                       "XDG_CONFIG_HOME=/nonexistent-tuned-test"
                       "HOME=/nonexistent-tuned-test")
                 process-environment)))
    (should-not (tuned-user-folder))))

(ert-deftest tuned-user-file-resolves-inside-the-folder ()
  "`tuned-user-file' returns the file under the chosen folder."
  (let* ((root (make-temp-file "tuned-user-test-" t))
         (tuned-user-dir root))
    (unwind-protect
        (should (equal (tuned-user-file "config.el")
                       (expand-file-name "config.el" root)))
      (delete-directory root t))))

(ert-deftest tuned-init-loads-user-files-in-order ()
  "local.el, packages.el and config.el appear in the load order."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "init.el" tuned-root))
    (cl-labels ((at (text)
                  (goto-char (point-min))
                  (search-forward text nil t)))
      (let ((local (at "local.el"))
            (packages (at "packages.el"))
            (select (at "tuned-crafted-select-packages"))
            (bootstrap (at "package bootstrap"))
            (config (at "(tuned-load-file config")))
        (should local)
        (should packages)
        (should select)
        (should bootstrap)
        (should config)
        (should (< local packages))
        (should (< packages select))
        (should (< select bootstrap))
        (should (< bootstrap config))))))

;;; ============================================================
;;; Fault isolation
;;; ============================================================

(ert-deftest tuned-load-module-records-a-failure ()
  "A missing module is recorded, not signalled, so init can continue."
  (let ((tuned-load-failures nil))
    (should-not (tuned-load-module 'tuned-no-such-feature-for-this-test))
    (should (= (length tuned-load-failures) 1))
    (should (equal (plist-get (car tuned-load-failures) :label)
                   "tuned-no-such-feature-for-this-test"))
    (should (string-match-p "Cannot open load file"
                            (plist-get (car tuned-load-failures) :error)))))

(ert-deftest tuned-load-module-keeps-a-successful-load-out-of-the-report ()
  "A module that loads leaves `tuned-load-failures' alone."
  (let ((tuned-load-failures nil))
    (should (tuned-load-module 'seq))
    (should-not tuned-load-failures)))

(ert-deftest tuned-protect-records-and-continues ()
  "A failing call is recorded, and the next protected step still runs."
  (let ((tuned-load-failures nil)
        (next nil))
    (should-not (tuned-protect "a test step" (lambda () (error "boom"))))
    (should (equal (plist-get (car tuned-load-failures) :label) "a test step"))
    (should (string-match-p "boom" (plist-get (car tuned-load-failures) :error)))
    (should (tuned-protect "the next step" (lambda () (setq next t))))
    (should next)
    (should (= (length tuned-load-failures) 1))))

(ert-deftest tuned-load-file-records-an-error-inside-the-file ()
  "An error in a user file does not escape `tuned-load-file'."
  (let* ((file (make-temp-file "tuned-broken-" nil ".el"))
         (tuned-load-failures nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(error \"broken user config\")"))
          (should-not (tuned-load-file file "config.el"))
          (should (equal (plist-get (car tuned-load-failures) :label) "config.el"))
          (should (string-match-p "broken user config"
                                  (plist-get (car tuned-load-failures) :error))))
      (delete-file file))))

(ert-deftest tuned-load-failures-summary-names-the-steps ()
  "The summary says how many steps failed and how to inspect them."
  (let ((tuned-load-failures
         (list (list :label "tuned-windows" :error "boom" :time 0)
               (list :label "config.el" :error "bang" :time 0))))
    (let ((summary (tuned-load-failures-summary)))
      (should (string-match-p "2 load step" summary))
      (should (string-match-p "config.el, tuned-windows" summary))
      (should (string-match-p "tuned-doctor" summary)))))

;;; ============================================================
;;; packages.lock
;;; ============================================================

(ert-deftest tuned-read-packages-lock-parses-name-and-version ()
  "Two fields per line are read; blank and malformed lines are ignored."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "magit 4.0\nevil 1.15.0\n\nnot-a-pair\n"))
          (should (equal (tuned-read-packages-lock file)
                         '((magit . "4.0") (evil . "1.15.0")))))
      (delete-file file))))

(ert-deftest tuned-packages-drift-shows-changed-and-missing-packages ()
  "Drift carries the locked and installed versions."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock"))
        (package-selected-packages '(magit evil avy)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "magit 4.0\nevil 1.15.0\navy 0.5\n"))
          (cl-letf (((symbol-function 'tuned-package-installed-version)
                     (lambda (pkg)
                       (pcase pkg
                         ('magit "4.0")
                         ('evil "1.14")
                         (_ nil)))))
            (should (equal
                     (tuned-packages-drift file)
                     (list (list :package 'evil :locked "1.15.0" :installed "1.14")
                           (list :package 'avy :locked "0.5" :installed nil))))))
      (delete-file file))))

(ert-deftest tuned-packages-drift-finds-a-selected-package-not-in-the-lock ()
  "A package installed but missing from the lock must be relocked."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock"))
        (package-selected-packages '(magit new-package)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "magit 4.0\n"))
          (cl-letf (((symbol-function 'tuned-package-installed-version)
                     (lambda (pkg)
                       (pcase pkg
                         ('magit "4.0")
                         ('new-package "1.0")
                         (_ nil)))))
            (should (equal
                     (tuned-packages-drift file)
                     (list (list :package 'new-package
                                 :locked nil :installed "1.0"))))))
      (delete-file file))))

(ert-deftest tuned-packages-lock-file-prefers-the-distribution-lock ()
  "The checkout's lock wins over an old profile copy."
  (let* ((root (make-temp-file "tuned-root-" t))
         (profile (make-temp-file "tuned-profile-" t))
         (tuned-root root)
         (user-emacs-directory (file-name-as-directory profile)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "packages.lock" root)
            (insert "magit 4.0\n"))
          (with-temp-file (expand-file-name "packages.lock" profile)
            (insert "magit 3.9\n"))
          (should (equal (tuned-packages-lock-file)
                         (expand-file-name "packages.lock" root)))
          (delete-file (expand-file-name "packages.lock" root))
          (should (equal (tuned-packages-lock-file)
                         (expand-file-name "packages.lock" profile))))
      (delete-directory root t)
      (delete-directory profile t))))

(ert-deftest tuned-write-packages-lock-writes-the-requested-file ()
  "The installed versions are written in sorted name order."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock"))
        (package-selected-packages '(evil magit avy)))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-package-installed-version)
                   (lambda (pkg) (format "%s-version" pkg))))
          (tuned-write-packages-lock file)
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (buffer-string)
                           "avy avy-version\nevil evil-version\nmagit magit-version\n"))))
      (delete-file file))))

(provide 'tuned-core-tests)
;;; tuned-core-tests.el ends here
