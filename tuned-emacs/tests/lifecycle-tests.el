;;; lifecycle-tests.el --- install, upgrade and rollback -*- lexical-binding: t; -*-

;; P6 of doc/integration-test-plan.md.  Each case builds a temporary home,
;; a local upstream of this checkout and a pre-seeded package folder, then
;; runs `bin/tuned' against them.  Run with `tuned test --lifecycle'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tuned-system-kit)

(defvar tuned-lifecycle--dotfiles
  (expand-file-name "../.."
                    (file-name-directory (or load-file-name buffer-file-name)))
  "This dotfiles checkout.")

(defvar tuned-lifecycle--real-profile
  (or (getenv "TUNED_REAL_PROFILE")
      (expand-file-name "~/.emacs-profiles/tuned-emacs"))
  "The profile whose packages seed every case.")

(defvar tuned-lifecycle--real-crafted
  (or (getenv "TUNED_REAL_CRAFTED")
      (expand-file-name "~/.emacs-profiles/src/crafted-emacs"))
  "The Crafted checkout the install step reuses instead of cloning.")

(defun tuned-lifecycle--run (directory program &rest args)
  "Run PROGRAM with ARGS in DIRECTORY and return (CODE . OUTPUT)."
  (let ((default-directory (file-name-as-directory directory)))
    (with-temp-buffer
      (let ((code (apply #'call-process program nil t nil args)))
        (cons code (buffer-string))))))

(defun tuned-lifecycle--sandboxed-p (directory)
  "Non-nil when git in DIRECTORY works on a repository other than this checkout.
A fixture's git commands once landed in the real dotfiles repository: they
set user.name, committed and pushed a fixture commit, and detached HEAD."
  (cl-flet ((git-dir (dir)
              ;; The repository git would use in DIR, bare or not, or nil.
              (with-temp-buffer
                (let ((default-directory (file-name-as-directory dir))
                      (process-environment
                       (seq-remove (lambda (entry)
                                     (string-match-p
                                      "\\`GIT_\\(DIR\\|WORK_TREE\\|INDEX_FILE\\)=" entry))
                                   process-environment)))
                  (when (zerop (call-process "git" nil t nil
                                             "rev-parse" "--absolute-git-dir"))
                    (file-truename (string-trim (buffer-string))))))))
    (let ((fixture (git-dir directory))
          (real (git-dir tuned-lifecycle--dotfiles)))
      (and fixture (not (equal fixture real))))))

(defun tuned-lifecycle--git (directory &rest args)
  "Run git ARGS in DIRECTORY and return (CODE . OUTPUT).
Refuses, instead of running, when DIRECTORY resolves to this checkout:
`clone' is the only command that may start from a non-repository folder."
  (unless (or (member "clone" args)
              (tuned-lifecycle--sandboxed-p directory))
    (error "Refusing to run git %s in %s: it is not a fixture repository"
           (string-join args " ") directory))
  (let ((process-environment
         (seq-remove (lambda (entry)
                       (string-match-p
                        "\\`GIT_\\(DIR\\|WORK_TREE\\|INDEX_FILE\\)=" entry))
                     process-environment)))
    (apply #'tuned-lifecycle--run directory "git" args)))

(defun tuned-lifecycle--git-ok (directory &rest args)
  "Run git ARGS in DIRECTORY, signal on failure and return trimmed output."
  (let ((result (apply #'tuned-lifecycle--git directory args)))
    (unless (zerop (car result))
      (error "git %s failed: %s" (string-join args " ") (cdr result)))
    (string-trim (cdr result))))

(defun tuned-lifecycle--copy (from to)
  "Copy directory FROM to TO, skipping sockets such as gpg-agent."
  (let ((status (call-process "rsync" nil nil nil
                              "-a" (concat from "/") (concat to "/"))))
    (unless (zerop status)
      (copy-directory from to nil t t))))

(defun tuned-lifecycle--case ()
  "Create the temporary home, upstream and checkout; return a plist.
The caller deletes :root."
  (let* ((root (make-temp-file "tuned-lifecycle-" t))
         (home (expand-file-name "home" root))
         (upstream (expand-file-name "upstream.git" root))
         (seed (expand-file-name "seed" root))
         (checkout (expand-file-name "checkout" root))
         (profile (expand-file-name ".emacs-profiles/tuned-emacs" home))
         (crafted (expand-file-name ".emacs-profiles/src/crafted-emacs" home)))
    (make-directory home t)
    (let ((fake-bin (expand-file-name "fake-bin" root)))
      (make-directory fake-bin t)
      (with-temp-file (expand-file-name "pgrep" fake-bin)
        (insert "#!/bin/sh\nexit 1\n"))
      (set-file-modes (expand-file-name "pgrep" fake-bin) #o755))
    (tuned-lifecycle--git-ok root "clone" "-q" "--bare"
                             tuned-lifecycle--dotfiles upstream)
    ;; The checkout under test may be on a detached HEAD; give the fixture a
    ;; real branch so the seed can commit and push.
    (tuned-lifecycle--git-ok upstream "symbolic-ref" "HEAD"
                             "refs/heads/master")
    (tuned-lifecycle--git-ok root "clone" "-q" upstream seed)
    (let ((branch "master"))
      (tuned-lifecycle--git-ok seed "config" "user.name" "Lifecycle")
      (tuned-lifecycle--git-ok seed "config" "user.email"
                               "lifecycle@example.com")
      (with-temp-file (expand-file-name "tuned-emacs/VERSION" seed)
        (insert "9.9.9\n"))
      (tuned-lifecycle--git-ok seed "commit" "-qam" "next version")
      (tuned-lifecycle--git-ok seed "push" "-q" "origin" branch))
    (tuned-lifecycle--git-ok root "clone" "-q" upstream checkout)
    (tuned-lifecycle--git-ok checkout "reset" "--hard" "HEAD~1")
    (make-directory (file-name-directory profile) t)
    (make-directory profile t)
    (dolist (file '("elpa-31.1" "tree-sitter"))
      (let ((source (expand-file-name file tuned-lifecycle--real-profile)))
        (when (file-directory-p source)
          (tuned-lifecycle--copy source (expand-file-name file profile)))))
    (when (file-directory-p tuned-lifecycle--real-crafted)
      (make-directory (file-name-directory crafted) t)
      (tuned-lifecycle--copy tuned-lifecycle--real-crafted crafted))
    (list :root root :home home :upstream upstream :checkout checkout
          :profile profile :crafted crafted
          :fake-bin (expand-file-name "fake-bin" root))))

(defun tuned-lifecycle--cleanup (case)
  "Delete CASE's root."
  (ignore-errors (delete-directory (plist-get case :root) t)))

(defun tuned-lifecycle--env (case &rest extra)
  "Return `process-environment' for CASE plus EXTRA strings."
  (append extra
          (list (format "HOME=%s" (plist-get case :home))
                (format "PROFILES=%s/.emacs-profiles" (plist-get case :home))
                (format "PROFILE_DIR=%s" (plist-get case :profile))
                (format "TUNED_SYSTEM_PROFILE=%s" (plist-get case :profile))
                (format "DOTFILES=%s" (plist-get case :checkout))
                "TUNED_SKIP_DOTFILES=1"
                (format "EMACS=%s" (tuned-system--emacs))
                (format "PATH=%s:%s" (plist-get case :fake-bin)
                        (getenv "PATH")))
          process-environment))

(defun tuned-lifecycle--tuned (case &rest args)
  "Run `bin/tuned' in CASE with ARGS and return (CODE . OUTPUT)."
  (let ((process-environment (apply #'tuned-lifecycle--env case nil)))
    (apply #'tuned-lifecycle--run
           (plist-get case :checkout)
           "bash" (expand-file-name "tuned-emacs/bin/tuned"
                                    (plist-get case :checkout))
           args)))

(defun tuned-lifecycle--tuned-ok (case &rest args)
  "Run `bin/tuned' in CASE, signal on failure and return its output."
  (let ((result (apply #'tuned-lifecycle--tuned case args)))
    (unless (zerop (car result))
      (error "tuned %s failed:\n%s"
             (string-join args " ") (cdr result)))
    (cdr result)))

(defun tuned-lifecycle--tree-hash (directory)
  "Return a stable hash of DIRECTORY's names, sizes and contents."
  (let ((default-directory directory)
        (files (directory-files-recursively directory "" nil)))
    (md5 (mapconcat
          (lambda (file)
            (format "%s:%s:%s"
                    (file-relative-name file directory)
                    (file-attribute-size (file-attributes file))
                    (if (file-regular-p file)
                        (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally file)
                          (secure-hash 'md5 (current-buffer)))
                      "")))
          (sort files #'string<) "\0"))))

(defun tuned-lifecycle--elpa-hash (case)
  "Return the hash of CASE's package folders."
  (let ((folders (seq-filter
                  (lambda (file)
                    (and (string-prefix-p "elpa-" (file-name-nondirectory file))
                         (file-directory-p file)))
                  (directory-files (plist-get case :profile) t))))
    (md5 (mapconcat #'tuned-lifecycle--tree-hash folders ""))))

(defun tuned-lifecycle--snapshot (case)
  "Return the newest package snapshot directory in CASE, or nil."
  (let ((root (expand-file-name "snapshots" (plist-get case :profile))))
    (car (sort (seq-filter
                (lambda (file)
                  (and (string-prefix-p "packages-" (file-name-nondirectory file))
                       (file-directory-p file)))
                (directory-files root t))
               (lambda (a b) (file-newer-than-file-p a b))))))

(defun tuned-lifecycle--dir-hash (directory)
  "Return the hash of the elpa-* folders under DIRECTORY."
  (let ((folders (seq-filter
                  (lambda (file)
                    (and (string-prefix-p "elpa-" (file-name-nondirectory file))
                         (file-directory-p file)))
                  (directory-files directory t))))
    (md5 (mapconcat #'tuned-lifecycle--tree-hash folders ""))))

(defun tuned-lifecycle--files-hash (case)
  "Return the hash of the profile stubs and the checkout revision."
  (md5 (mapconcat
        (lambda (name)
          (let ((file (expand-file-name name (plist-get case :profile))))
            (if (file-readable-p file)
                (with-temp-buffer
                  (insert-file-contents file)
                  (buffer-string))
              "")))
        '("early-init.el" "init.el" "custom.el")
        "\0")))

(defun tuned-lifecycle--daemon (case form)
  "Start a daemon on CASE's profile and evaluate FORM in it."
  (let ((process-environment (apply #'tuned-lifecycle--env case nil)))
    (tuned-system-with-emacs (handle)
      (tuned-system-eval handle form))))

(ert-deftest tuned-lifecycle-l1-install-and-first-start ()
  "Install writes the stubs and the user folder, and the profile starts."
  :tags '(:lifecycle)
  (let ((case (tuned-lifecycle--case)))
    (unwind-protect
        (progn
          (tuned-lifecycle--tuned-ok case "install")
          (should (file-readable-p (expand-file-name "init.el"
                                                     (plist-get case :profile))))
          (should (file-readable-p (expand-file-name "early-init.el"
                                                     (plist-get case :profile))))
          (should (file-exists-p
                   (expand-file-name ".config/tuned-emacs/config.el"
                                     (plist-get case :home))))
          (should (file-exists-p
                   (expand-file-name ".config/tuned-emacs/packages.el"
                                     (plist-get case :home))))
          (let ((process-environment
                 (apply #'tuned-lifecycle--env case nil)))
            (tuned-system-with-emacs (handle)
              (should (tuned-system-eval handle '(featurep 'tuned-home)))
              (should (null (tuned-system-eval handle 'tuned-load-failures)))
              (should (equal
                       (tuned-system-eval
                        handle '(progn (tuned-home)
                                       (buffer-name (get-buffer "*Tuned Emacs*"))))
                       "*Tuned Emacs*")))))
      (tuned-lifecycle--cleanup case))))

(ert-deftest tuned-lifecycle-l3-failed-upgrade-changes-nothing ()
  "An unreachable upstream makes upgrade fail without changing the install."
  :tags '(:lifecycle)
  (let ((case (tuned-lifecycle--case)))
    (unwind-protect
        (progn
          (tuned-lifecycle--tuned-ok case "install")
          (let ((elpa (tuned-lifecycle--elpa-hash case))
                (files (tuned-lifecycle--files-hash case))
                (revision (tuned-lifecycle--git-ok
                           (plist-get case :checkout) "rev-parse" "HEAD")))
            (delete-directory (plist-get case :upstream) t)
            (let ((result (tuned-lifecycle--tuned case "upgrade")))
              (should-not (zerop (car result)))
              (should (string-match-p "failed\\|could not\\|fatal"
                                      (cdr result))))
            (should (equal elpa (tuned-lifecycle--elpa-hash case)))
            (should (equal files (tuned-lifecycle--files-hash case)))
            (should (equal revision
                           (tuned-lifecycle--git-ok
                            (plist-get case :checkout)
                            "rev-parse" "HEAD")))))
      (tuned-lifecycle--cleanup case))))

(ert-deftest tuned-lifecycle-l2-upgrade ()
  "Upgrade pulls the new commit, snapshots the packages and reports the version."
  :tags '(:lifecycle)
  (let ((case (tuned-lifecycle--case)))
    (unwind-protect
        (progn
          (tuned-lifecycle--tuned-ok case "install")
          (let ((before (tuned-lifecycle--git-ok
                         (plist-get case :checkout) "rev-parse" "HEAD")))
            (tuned-lifecycle--tuned-ok case "upgrade")
            (should-not (equal before
                               (tuned-lifecycle--git-ok
                                (plist-get case :checkout)
                                "rev-parse" "HEAD")))
            (should (equal "9.9.9"
                           (string-trim
                            (with-temp-buffer
                              (insert-file-contents
                               (expand-file-name "tuned-emacs/VERSION"
                                                 (plist-get case :checkout)))
                              (buffer-string)))))
            (should (tuned-lifecycle--snapshot case))
            (let ((process-environment
                   (apply #'tuned-lifecycle--env case nil)))
              (tuned-system-with-emacs (handle)
                (should (equal "9.9.9"
                               (tuned-system-eval handle 'tuned-version)))))))
      (tuned-lifecycle--cleanup case))))

(ert-deftest tuned-lifecycle-l4-rollback ()
  "Rollback restores the package folders byte for byte and the profile starts."
  :tags '(:lifecycle)
  (let ((case (tuned-lifecycle--case)))
    (unwind-protect
        (progn
          (tuned-lifecycle--tuned-ok case "install")
          (tuned-lifecycle--tuned-ok case "upgrade")
          (let ((snapshot (tuned-lifecycle--snapshot case)))
            (should snapshot)
            (let ((expected (tuned-lifecycle--dir-hash snapshot)))
              (tuned-lifecycle--tuned-ok case "rollback")
              (should (equal expected
                             (tuned-lifecycle--dir-hash
                              (plist-get case :profile))))))
          (let ((process-environment
                 (apply #'tuned-lifecycle--env case nil)))
            (tuned-system-with-emacs (handle)
              (should (null (tuned-system-eval handle 'tuned-load-failures))))))
      (tuned-lifecycle--cleanup case))))

(ert-deftest tuned-lifecycle-l5-doctor-after-install ()
  "The doctor exits 0 with no failure line after an install."
  :tags '(:lifecycle)
  (let ((case (tuned-lifecycle--case)))
    (unwind-protect
        (progn
          (tuned-lifecycle--tuned-ok case "install")
          (let ((result (tuned-lifecycle--tuned case "doctor")))
            (should (zerop (car result)))
            (should-not (string-match-p "^ *FAIL" (cdr result)))))
      (tuned-lifecycle--cleanup case))))

(ert-deftest tuned-lifecycle-l6-make-default-and-restore ()
  "`default' links ~/.emacs.d to the profile; restore moves Spacemacs back."
  :tags '(:lifecycle)
  (let* ((case (tuned-lifecycle--case))
         (home (plist-get case :home))
         (fake-bin (expand-file-name "fake-bin" (plist-get case :root)))
         (spacemacs (expand-file-name ".emacs.d" home)))
    (unwind-protect
        (progn
          (make-directory fake-bin t)
          (with-temp-file (expand-file-name "pgrep" fake-bin)
            (insert "#!/bin/sh\nexit 1\n"))
          (set-file-modes (expand-file-name "pgrep" fake-bin) #o755)
          (make-directory spacemacs t)
          (with-temp-file (expand-file-name "spacemacs-marker" spacemacs)
            (insert "spacemacs\n"))
          (let ((process-environment
                 (apply #'tuned-lifecycle--env
                        case (list (format "PATH=%s:%s"
                                           fake-bin (getenv "PATH"))))))
            (tuned-lifecycle--tuned-ok case "default")
            (should (file-symlink-p spacemacs))
            (should (equal (file-truename spacemacs)
                           (file-truename (plist-get case :profile))))
            (should (file-directory-p
                     (expand-file-name ".emacs-profiles/spacemacs" home)))
            (tuned-lifecycle--tuned-ok case "restore-spacemacs")
            (should (file-directory-p spacemacs))
            (should (file-readable-p
                     (expand-file-name "spacemacs-marker" spacemacs)))
            (should-not (file-exists-p
                         (expand-file-name ".emacs-profiles/spacemacs" home)))))
      (tuned-lifecycle--cleanup case))))

(provide 'lifecycle-tests)
;;; lifecycle-tests.el ends here
