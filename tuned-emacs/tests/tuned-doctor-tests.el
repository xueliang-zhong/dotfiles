;;; tuned-doctor-tests.el --- ERT tests for tuned-doctor -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-doctor-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'tuned-doctor)

(defvar tuned-dotfiles)
(defvar tuned-crafted-home)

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

(ert-deftest tuned-doctor-stale-autoloads-is-a-warning ()
  "Autoloads older than a source still work: warn, do not fail."
  (tuned-doctor-test--with-repo dir
    (let ((autoloads (expand-file-name "lisp/tuned-autoloads.el" tuned-emacs))
          (source (expand-file-name "lisp/tuned-async.el" tuned-emacs)))
      (with-temp-file autoloads (insert ";; generated\n"))
      (with-temp-file source (insert ";; source\n"))
      (set-file-times autoloads (time-subtract (current-time) 10))
      (set-file-times source (current-time))
      (let ((tuned-dotfiles dir))
        (let ((result (tuned-doctor--check-autoloads)))
          (should (eq (plist-get result :status) 'warn))
          (should (string-match-p "older than tuned-async\\.el"
                                  (plist-get result :detail))))))))

(ert-deftest tuned-doctor-reports-the-user-folder-source ()
  "The doctor names the resolved folder and where it came from."
  (let ((tuned-user-dir (make-temp-file "tuned-doctor-user-" t))
        (process-environment
          (cons "TUNED_AUTHOR_CONFIG=" (cons "TUNED_EXAMPLE=" process-environment))))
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

(ert-deftest tuned-doctor-missing-version-file-is-a-failure ()
  "A checkout without VERSION is a failure with a fix."
  (tuned-doctor-test--with-repo dir
    (let ((tuned-dotfiles dir)
          (tuned-version nil))
      (let ((result (tuned-doctor--check-version)))
        (should (eq (plist-get result :status) 'fail))
        (should (string-match-p "VERSION" (plist-get result :detail)))
        (should (plist-get result :fix))))))

(ert-deftest tuned-doctor-emacs-check-reports-version-and-native ()
  "The Emacs check always has a version row and a native-compilation row."
  (let ((results (tuned-doctor--check-emacs)))
    (should (= (length results) 2))
    (should (equal (plist-get (car results) :title) "Emacs"))
    (should (member (plist-get (cadr results) :status) '(ok warn)))))

(ert-deftest tuned-doctor-missing-programs-are-a-failure ()
  "A program that is not on PATH is named in the failure."
  (let ((tuned-doctor-programs '("tuned-definitely-not-a-program")))
    (let ((result (tuned-doctor--check-programs)))
      (should (eq (plist-get result :status) 'fail))
      (should (string-match-p "tuned-definitely-not-a-program"
                              (plist-get result :detail))))))

(ert-deftest tuned-doctor-keyring-check-follows-the-directory ()
  "The ELPA keyring is a warning until `tuned sync' has created it."
  (let ((dir (make-temp-file "tuned-doctor-keyring-" t)))
    (unwind-protect
        (let ((package-gnupghome-dir (expand-file-name "absent" dir)))
          (should (eq (plist-get (tuned-doctor--check-keyring) :status) 'warn))
          (make-directory package-gnupghome-dir)
          (should (eq (plist-get (tuned-doctor--check-keyring) :status) 'ok)))
      (delete-directory dir t))))

(ert-deftest tuned-doctor-stubs-report-each-missing-piece ()
  "The stub check names the first missing piece and passes when all exist."
  (let* ((root (make-temp-file "tuned-doctor-stubs-" t))
         (dotfiles (file-name-as-directory root))
         (crafted (expand-file-name "crafted/" root))
         (profile (expand-file-name "profile/" root))
         (tuned-dotfiles dotfiles)
         (tuned-crafted-home crafted)
         (user-emacs-directory (file-name-as-directory profile)))
    (unwind-protect
        (progn
          (make-directory crafted t)
          (make-directory profile t)
          (make-directory (expand-file-name "tuned-emacs/" dotfiles) t)
          (with-temp-file (expand-file-name "tuned-emacs/init.el" dotfiles)
            (insert ";; init\n"))
          (with-temp-file (expand-file-name "init.el" profile) (insert ";; stub\n"))
          (should (eq (plist-get (tuned-doctor--check-stubs) :status) 'ok))
          ;; Each missing piece is reported, never signalled.
          (delete-file (expand-file-name "init.el" profile))
          (should (eq (plist-get (tuned-doctor--check-stubs) :status) 'fail))
          (with-temp-file (expand-file-name "init.el" profile) (insert ";; stub\n"))
          (let ((tuned-crafted-home nil))
            (should (eq (plist-get (tuned-doctor--check-stubs) :status) 'fail)))
          (let ((tuned-dotfiles nil))
            (should (eq (plist-get (tuned-doctor--check-stubs) :status) 'fail))))
      (delete-directory root t))))

(ert-deftest tuned-doctor-directory-in-place-of-a-state-file-does-not-crash ()
  "A folder named custom.el or startup-slow.log is not read as a file."
  (let ((user-emacs-directory (make-temp-file "tuned-doctor-profile-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "custom.el" user-emacs-directory))
          (make-directory (expand-file-name "startup-slow.log" user-emacs-directory))
          (let ((xl (tuned-doctor--check-xl-names))
                (slow (tuned-doctor--check-startup-log)))
            (should (eq (plist-get xl :status) 'ok))
            (should (eq (plist-get slow :status) 'ok))))
      (delete-directory user-emacs-directory t))))

(ert-deftest tuned-doctor-startup-log-is-a-warning-when-present ()
  "A recorded slow start is a warning that names the log file."
  (let ((user-emacs-directory (make-temp-file "tuned-doctor-profile-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "startup-slow.log" user-emacs-directory)
            (insert "2026-11-29  init 9.5 s, 100 files loaded\nmore\n"))
          (let ((result (tuned-doctor--check-startup-log)))
            (should (eq (plist-get result :status) 'warn))
            (should (string-match-p "9\\.5 s" (plist-get result :detail)))
            (should (string-match-p "startup-slow\\.log" (plist-get result :fix)))))
      (delete-directory user-emacs-directory t))))

(ert-deftest tuned-doctor-trampolines-without-native-compilation-are-ok ()
  "No libgccjit means no trampolines are needed, not a warning."
  (cl-letf (((symbol-function 'native-comp-available-p) (lambda () nil)))
    (let ((result (tuned-doctor--check-trampolines)))
      (should (eq (plist-get result :status) 'ok))
      (should (string-match-p "not needed" (plist-get result :detail))))))

(ert-deftest tuned-doctor-guard-turns-one-broken-check-into-a-fail-row ()
  "A check that signals becomes a FAIL row; a list of results stays flat."
  (let ((result (tuned-doctor--guard "foo" (lambda () (error "boom")))))
    (should (= (length result) 1))
    (should (eq (plist-get (car result) :status) 'fail))
    (should (string-match-p "boom" (plist-get (car result) :detail))))
  (let ((result (tuned-doctor--guard
                 "foo" (lambda ()
                         (list (tuned-doctor--result 'ok "a" "a")
                               (tuned-doctor--result 'ok "b" "b"))))))
    (should (= (length result) 2))
    (should (equal (mapcar (lambda (r) (plist-get r :title)) result)
                   '("a" "b")))))

(ert-deftest tuned-doctor-run-keeps-going-after-a-broken-check ()
  "One check that signals does not hide the checks after it."
  (let ((stub (lambda () (tuned-doctor--result 'ok "stub" "ok"))))
    (cl-letf (((symbol-function 'tuned-doctor--check-version)
               (lambda () (error "simulated")))
              ((symbol-function 'tuned-doctor--check-emacs) stub)
              ((symbol-function 'tuned-doctor--check-load-failures) stub)
              ((symbol-function 'tuned-doctor--check-programs) stub)
              ((symbol-function 'tuned-doctor--check-keyring) stub)
              ((symbol-function 'tuned-doctor--check-stubs) stub)
              ((symbol-function 'tuned-doctor--check-user-folder) stub)
              ((symbol-function 'tuned-doctor--check-old-profile) stub)
              ((symbol-function 'tuned-doctor--check-xl-names) stub)
              ((symbol-function 'tuned-doctor--check-elc) stub)
              ((symbol-function 'tuned-doctor--check-autoloads) stub)
              ((symbol-function 'tuned-doctor--check-trampolines) stub)
              ((symbol-function 'tuned-doctor--check-packages-lock) stub)
              ((symbol-function 'tuned-doctor--check-startup-log) stub))
      (let ((results (tuned-doctor--run)))
        (should (= (length results) 14))
        (should (eq (plist-get (car results) :status) 'fail))
        (should (string-match-p "simulated" (plist-get (car results) :detail)))
        (should (eq (plist-get (car (last results)) :status) 'ok))))))

(ert-deftest tuned-doctor-render-marks-warnings-and-fixes ()
  "Warnings and failures both show their fix; ok rows do not."
  (let ((text (tuned-doctor--render
               (list (tuned-doctor--result 'warn "keyring" "none" "run tuned sync")
                     (tuned-doctor--result 'ok "version" "1.0" "ignored")))))
    (should (string-match-p "warn  keyring: none  -> run tuned sync" text))
    (should-not (string-match-p "ignored" text))))

(ert-deftest tuned-doctor-report-starts-with-the-version ()
  "The text report opens with the distribution version."
  (cl-letf (((symbol-function 'tuned-doctor--run)
             (lambda () (list (tuned-doctor--result 'ok "version" "1.2.3"))))
            ((symbol-function 'tuned-doctor--version-string)
             (lambda () "1.2.3")))
    (let ((report (tuned-doctor-report)))
      (should (string-prefix-p "tuned-emacs 1.2.3\n\n" report))
      (should (string-match-p "ok    version: 1.2.3" report)))))

(ert-deftest tuned-doctor-buffer-highlights-each-status ()
  "The `*tuned-doctor*' buffer uses its mode and colors statuses and fixes."
  (cl-letf (((symbol-function 'tuned-doctor--run)
             (lambda ()
               (list (tuned-doctor--result 'ok "version" "1.0")
                     (tuned-doctor--result 'warn "keyring" "none" "run tuned sync")
                     (tuned-doctor--result 'fail "programs" "missing git"
                                           "install git"))))
            ((symbol-function 'tuned-doctor--version-string)
             (lambda () "1.0")))
    (unwind-protect
        (with-current-buffer (tuned-doctor)
          (should (derived-mode-p 'tuned-doctor-mode))
          (should buffer-read-only)
          (font-lock-ensure)
          (let ((check (lambda (text face)
                         (goto-char (point-min))
                         (should (search-forward text))
                         (should (eq (get-text-property (match-beginning 0) 'face)
                                     face)))))
            (funcall check "ok" 'tuned-doctor-ok)
            (funcall check "warn" 'tuned-doctor-warn)
            (funcall check "FAIL" 'tuned-doctor-fail)
            (funcall check "tuned-emacs 1.0" 'tuned-doctor-version)
            (funcall check "run tuned sync" 'tuned-doctor-fix)))
      (when (get-buffer "*tuned-doctor*")
        (kill-buffer "*tuned-doctor*")))))

(ert-deftest tuned-doctor-revert-runs-the-checks-again ()
  "`g' (revert) replaces the report with a fresh one."
  (let ((version "1.0"))
    (cl-letf (((symbol-function 'tuned-doctor--run)
               (lambda ()
                 (list (tuned-doctor--result 'ok "version" version))))
              ((symbol-function 'tuned-doctor--version-string)
               (lambda () version)))
      (unwind-protect
          (with-current-buffer (tuned-doctor)
            (setq version "2.0")
            (revert-buffer)
            (should (string-match-p "version: 2\\.0" (buffer-string))))
        (when (get-buffer "*tuned-doctor*")
          (kill-buffer "*tuned-doctor*"))))))

(ert-deftest tuned-doctor-batch-exits-by-the-worst-check ()
  "Batch exits 1 for a failure and 0 when every check is ok."
  (let (code output)
    (cl-letf (((symbol-function 'tuned-doctor--run)
               (lambda () (list (tuned-doctor--result 'fail "x" "bad"))))
              ((symbol-function 'tuned-doctor--version-string) (lambda () "1"))
              ((symbol-function 'princ) (lambda (s &optional _) (push s output)))
              ((symbol-function 'kill-emacs)
               (lambda (c &optional _restart) (setq code c))))
      (tuned-doctor-batch)
      (should (= code 1))
      (should (string-match-p "FAIL  x: bad" (apply #'concat (nreverse output)))))
    (setq code nil output nil)
    (cl-letf (((symbol-function 'tuned-doctor--run)
               (lambda () (list (tuned-doctor--result 'ok "x" "good"))))
              ((symbol-function 'tuned-doctor--version-string) (lambda () "1"))
              ((symbol-function 'princ) (lambda (s &optional _) (push s output)))
              ((symbol-function 'kill-emacs)
               (lambda (c &optional _restart) (setq code c))))
      (tuned-doctor-batch)
      (should (= code 0)))))


(ert-deftest tuned-doctor-packages-drift-in-version-is-a-warning ()
  "Newer archive versions than the lock warn; the profile still works."
  (cl-letf (((symbol-function 'tuned-packages-lock-file) (lambda () "/x/packages.lock"))
            ((symbol-function 'tuned-packages-drift)
             (lambda (&rest _) '((:package evil :locked "1" :installed "2" :kind version)))))
    (should (eq 'warn (plist-get (tuned-doctor--check-packages-lock) :status)))))

(ert-deftest tuned-doctor-packages-unlocked-package-is-a-failure ()
  "A selected package with no lock line for this Emacs was not reviewed: it fails."
  (cl-letf (((symbol-function 'tuned-packages-lock-file) (lambda () "/x/packages.lock"))
            ((symbol-function 'tuned-packages-drift)
             (lambda (&rest _) '((:package new :locked nil :installed "1" :kind unlocked)))))
    (should (eq 'fail (plist-get (tuned-doctor--check-packages-lock) :status)))))

(provide 'tuned-doctor-tests)
;;; tuned-doctor-tests.el ends here
