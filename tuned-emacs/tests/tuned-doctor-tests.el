;;; tuned-doctor-tests.el --- ERT tests for tuned-doctor -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-doctor-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'tuned-doctor)

(defvar tuned-dotfiles)

(defmacro tuned-doctor-test--with-repo (var &rest body)
  "Bind VAR to a temporary dotfiles repository while running BODY."
  (declare (indent 1))
  `(let* ((,var (make-temp-file "tuned-doctor-test-" t))
          (tuned-emacs (file-name-as-directory
                        (expand-file-name "tuned-emacs" ,var)))
          (tuned-root tuned-emacs))
     (make-directory (expand-file-name "lisp/" tuned-emacs) t)
     (unwind-protect
         (progn ,@body)
       (delete-directory ,var t))))

(ert-deftest tuned-doctor-render-shows-failures-and-fixes ()
  "A failing check prints FAIL and its suggested command."
  (let ((text (tuned-doctor--render
               (list (tuned-doctor--result 'ok "version" "1.0")
                     (tuned-doctor--result 'fail "byte code" "1 stale" "run tuned sync")))))
    (should (string-match-p "ok    version: 1.0" text))
    (should (string-match-p "FAIL  byte code: 1 stale" text))
    (should (string-match-p "-> run tuned sync" text))))

(ert-deftest tuned-doctor-version-comes-from-the-version-file ()
  "Without the profile variable, the VERSION file is read."
  (tuned-doctor-test--with-repo dir
    (with-temp-file (expand-file-name "VERSION" tuned-emacs)
      (insert "9.9.9\n"))
    (let ((tuned-dotfiles dir)
          (tuned-version nil))
      (should (equal (tuned-doctor--version-string) "9.9.9"))
      (let ((result (tuned-doctor--check-version)))
        (should (eq (plist-get result :status) 'ok))
        (should (equal (plist-get result :detail) "9.9.9"))))))

(ert-deftest tuned-doctor-detects-orphan-byte-code ()
  "A .elc without its source is a failure."
  (tuned-doctor-test--with-repo dir
    (with-temp-file (expand-file-name "lisp/tuned-gone.elc" tuned-emacs)
      (insert ""))
    (let ((tuned-dotfiles dir))
      (let ((result (tuned-doctor--check-elc)))
        (should (eq (plist-get result :status) 'fail))
        (should (string-match-p "orphan" (plist-get result :detail)))))))

(ert-deftest tuned-doctor-detects-missing-autoloads ()
  "A missing generated autoload file is a failure."
  (tuned-doctor-test--with-repo dir
    (with-temp-file (expand-file-name "lisp/tuned-async.el" tuned-emacs)
      (insert ""))
    (let ((tuned-dotfiles dir))
      (let ((result (tuned-doctor--check-autoloads)))
        (should (eq (plist-get result :status) 'fail))
        (should (string-match-p "missing" (plist-get result :detail)))))))

(ert-deftest tuned-doctor-reports-the-user-folder-source ()
  "The doctor names the resolved folder and where it came from."
  (let ((tuned-user-dir (make-temp-file "tuned-doctor-user-" t)))
    (unwind-protect
        (let ((result (tuned-doctor--check-user-folder)))
          (should (eq (plist-get result :status) 'ok))
          (should (string-match-p "(stub)" (plist-get result :detail))))
      (delete-directory tuned-user-dir t))))

(ert-deftest tuned-doctor-warns-about-the-old-profile-symlink ()
  "The crafted symlink is reported until it is safe to delete."
  (let* ((parent (make-temp-file "tuned-doctor-profile-" t))
         (profile (expand-file-name "tuned-emacs/" parent))
         (old (expand-file-name "crafted" parent)))
    (unwind-protect
        (progn
          (make-directory profile t)
          (make-symbolic-link "tuned-emacs" old)
          (let ((user-emacs-directory (file-name-as-directory profile)))
            (let ((result (tuned-doctor--check-old-profile)))
              (should (eq (plist-get result :status) 'warn))
              (should (string-match-p "crafted" (plist-get result :detail))))))
      (delete-directory parent t))))

(ert-deftest tuned-doctor-warns-about-old-xl-names ()
  "Old xl- names in custom.el and history are counted, not rewritten."
  (let ((user-emacs-directory (make-temp-file "tuned-doctor-profile-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "custom.el" user-emacs-directory)
            (insert "(setq xl-dotfiles \"/tmp/dotfiles/\")\n"))
          (with-temp-file (expand-file-name "history" user-emacs-directory)
            (insert "(xl-git-status) (xl-eln-opt-report) xueliang\n"))
          (let ((result (tuned-doctor--check-xl-names)))
            (should (eq (plist-get result :status) 'warn))
            (should (string-match-p "3 in custom.el, history"
                                    (plist-get result :detail)))))
      (delete-directory user-emacs-directory t))))

(ert-deftest tuned-doctor-package-lock-missing-is-a-warning ()
  "A fresh profile has no packages.lock yet; sync writes it."
  (let* ((root (make-temp-file "tuned-doctor-root-" t))
         (user-emacs-directory (make-temp-file "tuned-doctor-profile-" t))
         (tuned-root (file-name-as-directory root)))
    (unwind-protect
        (let ((result (tuned-doctor--check-packages-lock)))
          (should (eq (plist-get result :status) 'warn))
          (should (string-match-p "packages.lock" (plist-get result :title))))
      (delete-directory root t)
      (delete-directory user-emacs-directory t))))

(ert-deftest tuned-doctor-reports-isolated-load-failures ()
  "A failure recorded by init is a doctor failure with the error."
  (let ((tuned-load-failures
         (list (list :label "tuned-windows" :error "simulated break" :time 0))))
    (let ((result (tuned-doctor--check-load-failures)))
      (should (eq (plist-get result :status) 'fail))
      (should (string-match-p "tuned-windows" (plist-get result :detail)))
      (should (string-match-p "simulated break" (plist-get result :detail))))))

(ert-deftest tuned-doctor-load-failures-are-ok-when-none ()
  "A clean start has no load failures."
  (let ((tuned-load-failures nil))
    (let ((result (tuned-doctor--check-load-failures)))
      (should (eq (plist-get result :status) 'ok)))))

(provide 'tuned-doctor-tests)
;;; tuned-doctor-tests.el ends here
