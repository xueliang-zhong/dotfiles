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
         (process-environment
          (cons "TUNED_AUTHOR_CONFIG=" (cons "TUNED_EXAMPLE=" process-environment)))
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

(ert-deftest tuned-author-config-environment-is-a-fallback ()
  "TUNED_AUTHOR_CONFIG=1 still selects configs/ when the stub lost the setting."
  (let ((tuned-load-author-config nil)
        (process-environment
         (append (list "TUNED_AUTHOR_CONFIG=1" "TUNED_EXAMPLE=0")
                 process-environment)))
    (should (tuned-author-config-enabled-p))
    (should (eq (car (tuned-user-folder)) 'author)))
  (let ((tuned-load-author-config nil)
        (process-environment
         (append (list "TUNED_AUTHOR_CONFIG=0" "TUNED_EXAMPLE=1")
                 process-environment)))
    (should (tuned-author-config-enabled-p)))
  (let ((tuned-load-author-config nil)
        (process-environment
         (append (list "TUNED_AUTHOR_CONFIG=0" "TUNED_EXAMPLE=0")
                 process-environment)))
    (should-not (tuned-author-config-enabled-p))))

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
          (dolist (file '("xueliang-config.el" "xueliang-packages.el"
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
         (append (list "TUNED_EMACS_USER_DIR=" "TUNED_AUTHOR_CONFIG=" "TUNED_EXAMPLE="
                       "XDG_CONFIG_HOME=/nonexistent-tuned-test"
                       "HOME=/nonexistent-tuned-test")
                 process-environment)))
    (should-not (tuned-user-folder))))

(ert-deftest tuned-user-file-resolves-inside-the-folder ()
  "`tuned-user-file' returns the file under the chosen folder."
  (let* ((root (make-temp-file "tuned-user-test-" t))
         (process-environment
          (cons "TUNED_AUTHOR_CONFIG=" (cons "TUNED_EXAMPLE=" process-environment)))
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
                     (list (list :package 'evil :locked "1.15.0" :installed "1.14" :kind 'version)
                           (list :package 'avy :locked "0.5" :installed nil :kind 'absent))))))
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
                                 :locked nil :installed "1.0" :kind 'unlocked))))))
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
                           (format (concat "avy avy-version %d\n"
                                           "evil evil-version %d\n"
                                           "magit magit-version %d\n")
                                   emacs-major-version emacs-major-version
                                   emacs-major-version)))))
      (delete-file file))))

(ert-deftest tuned-read-packages-lock-accepts-crlf ()
  "A lock file checked out with CRLF gives versions without the \\r."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert "magit 4.0\r\nevil 1.15.0\r\n"))
          (should (equal (tuned-read-packages-lock file)
                         '((magit . "4.0") (evil . "1.15.0")))))
      (delete-file file))))

(ert-deftest tuned-read-packages-lock-ignores-a-directory ()
  "A folder named packages.lock is not a lock file and must not signal."
  (let ((dir (make-temp-file "tuned-lock-dir-" t)))
    (unwind-protect
        (should-not (tuned-read-packages-lock dir))
      (delete-directory dir t))))

(ert-deftest tuned-packages-lock-file-ignores-a-directory ()
  "The distribution and profile locks are files, never folders."
  (let* ((root (make-temp-file "tuned-root-" t))
         (profile (make-temp-file "tuned-profile-" t))
         (tuned-root (file-name-as-directory root))
         (user-emacs-directory (file-name-as-directory profile)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "packages.lock" root))
          (make-directory (expand-file-name "packages.lock" profile))
          (should-not (tuned-packages-lock-file)))
      (delete-directory root t)
      (delete-directory profile t))))

(ert-deftest tuned-packages-lock-contents-sorts-and-skips-missing ()
  "Only installed selected packages are written, sorted by name."
  (let ((package-selected-packages '(zeta alpha missing beta)))
    (cl-letf (((symbol-function 'tuned-package-installed-version)
               (lambda (pkg) (pcase pkg ('missing nil) (_ (format "%s-1" pkg))))))
      (should (equal (tuned-packages-lock-contents)
                     (format "alpha alpha-1 %d\nbeta beta-1 %d\nzeta zeta-1 %d\n"
                             emacs-major-version emacs-major-version
                             emacs-major-version))))))

(ert-deftest tuned-write-packages-lock-reports-an-unwritable-target ()
  "A target in a missing folder is reported, and writing still fails clearly."
  (let* ((root (make-temp-file "tuned-lock-root-" t))
         (file (expand-file-name "no/such/folder/packages.lock" root))
         (package-selected-packages '(magit)))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-package-installed-version)
                   (lambda (_pkg) "4.0")))
          (let ((messages nil))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) messages))))
              (should-error (tuned-write-packages-lock file) :type 'error)
              (should (seq-some (lambda (m) (string-match-p "Could not write" m))
                                messages)))))
      (delete-directory root t))))

(ert-deftest tuned-report-load-failures-messages-only-when-some-failed ()
  "The end-of-start summary is silent on a clean start."
  (let ((tuned-load-failures nil)
        (tuned-progress nil)
        (messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (tuned-report-load-failures)
      (should-not messages)
      (setq tuned-load-failures
            (list (list :label "config.el" :error "boom" :time 0)))
      (tuned-report-load-failures)
      (should (= (length messages) 1))
      (should (string-match-p "1 load step" (car messages)))
      (should (string-match-p "tuned-doctor" (car messages))))))

(ert-deftest tuned-report-writes-only-when-progress-is-on ()
  "Progress lines go to stderr only when the CLI asked for them."
  (let ((written nil)
        (tuned-progress nil))
    (cl-letf (((symbol-function 'external-debugging-output)
               (lambda (char) (push char written))))
      (tuned-report "hidden %s" "line")
      (should-not written)
      (setq tuned-progress t)
      (tuned-report "shown %s" "line")
      (should (equal (apply #'string (nreverse written)) "shown line\n")))))

(ert-deftest tuned-check-packages-lock-signals-only-when-strict ()
  "Strict mode turns drift into an error; the normal check only reports."
  (cl-letf (((symbol-function 'tuned-packages-drift-summary)
             (lambda (&optional _drift) "1 package differs"))
            ((symbol-function 'message) #'ignore))
    (should-not (condition-case nil
                    (progn (tuned-check-packages-lock) nil)
                  (error t)))
    (should-error (tuned-check-packages-lock t) :type 'error)))

(ert-deftest tuned-load-failures-summary-is-nil-when-clean ()
  "No failures means no summary line."
  (let ((tuned-load-failures nil))
    (should-not (tuned-load-failures-summary))))

(ert-deftest tuned-user-folder-ignores-a-file ()
  "A regular file is not a user folder, even when the stub names it."
  (let* ((root (make-temp-file "tuned-user-file-" t))
         (file (expand-file-name "not-a-folder" root))
         (tuned-user-dir file)
         (tuned-load-author-config nil)
         (process-environment
          (append (list "TUNED_EMACS_USER_DIR=" "TUNED_AUTHOR_CONFIG=" "TUNED_EXAMPLE="
                        "XDG_CONFIG_HOME=/nonexistent-tuned-test"
                        "HOME=/nonexistent-tuned-test")
                  process-environment)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "x"))
          (should-not (tuned-user-folder)))
      (delete-directory root t))))


(ert-deftest tuned-read-packages-lock-scopes-lines-to-the-emacs-major ()
  "A third field limits a line to that Emacs major version; unscoped lines apply to all."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock"))
        (other (1+ emacs-major-version)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (format "magit 4.0\nlua-mode 20221027 %d\nasync 2.0 %d\nasync 1.9 %d\n"
                            other emacs-major-version other)))
          (should (equal (tuned-read-packages-lock file)
                         '((magit . "4.0") (async . "2.0")))))
      (delete-file file))))

(ert-deftest tuned-packages-drift-skips-a-package-built-into-this-emacs ()
  "A locked package that this Emacs builds in is not drift: no archive installs it."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock"))
        (package-selected-packages '(lua-mode)))
    (unwind-protect
        (progn
          (with-temp-file file (insert (format "lua-mode 20221027 %d\n" emacs-major-version)))
          (cl-letf (((symbol-function 'tuned-package-builtin-p) (lambda (_) t))
                    ((symbol-function 'tuned-package-installed-version) (lambda (_) nil)))
            (should-not (tuned-packages-drift file))))
      (delete-file file))))

(ert-deftest tuned-packages-lock-contents-keeps-other-major-lines ()
  "Relocking on one Emacs keeps the lines another Emacs major version recorded."
  (let ((file (make-temp-file "tuned-lock-" nil ".lock"))
        (other (1+ emacs-major-version))
        (package-selected-packages '(evil)))
    (unwind-protect
        (progn
          (with-temp-file file (insert (format "evil 1.0 %d\nold 9.9 %d\n" other other)))
          (cl-letf (((symbol-function 'tuned-package-installed-version) (lambda (_) "1.1")))
            ;; The other version's evil line stays beside this version's.
            (should (equal (tuned-packages-lock-contents file)
                           (format "evil 1.0 %d\nevil 1.1 %d\nold 9.9 %d\n"
                                   other emacs-major-version other)))))
      (delete-file file))))

(provide 'tuned-core-tests)
;;; tuned-core-tests.el ends here
