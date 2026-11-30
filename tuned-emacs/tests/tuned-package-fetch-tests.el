;;; tuned-package-fetch-tests.el --- ERT tests for tuned-package-fetch -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-package-fetch-tests.el \
;;        -f ert-run-tests-batch-and-exit
;; No network: the archive is a fake `package-archive-contents', and the gpg
;; test uses a throwaway key in a temporary GNUPGHOME.

(require 'ert)
(require 'cl-lib)
(require 'package)
(require 'tuned-package-fetch)

(defun tuned-fetch-test--desc (name version reqs &optional archive)
  "A fake available package NAME at VERSION (a string) needing REQS."
  (package-desc-create :name (intern name) :version (version-to-list version)
                       :summary name :reqs reqs :kind 'single
                       :archive (or archive "gnu")))

(ert-deftest tuned-fetch-run-returns-results-in-command-order ()
  "Each command's exit code and output come back in the order given."
  (let ((results (tuned-fetch--run
                  (list (list "sh" "-c" "echo one; exit 0")
                        (list "sh" "-c" "echo two; exit 3")
                        (list "sh" "-c" "sleep 0.2; echo three; exit 0")))))
    (should (= (length results) 3))
    (should (= (car (nth 0 results)) 0))
    (should (string-match-p "one" (cdr (nth 0 results))))
    (should (= (car (nth 1 results)) 3))
    (should (string-match-p "two" (cdr (nth 1 results))))
    (should (string-match-p "three" (cdr (nth 2 results))))))

(ert-deftest tuned-fetch-run-with-no-commands-returns-nil ()
  "An empty list of commands returns at once, with no results."
  (should-not (tuned-fetch--run nil)))

(ert-deftest tuned-fetch-run-stops-a-hung-command-at-the-timeout ()
  "A command that never exits becomes a 124 result, not a stuck install."
  (let* ((tuned-fetch-timeout 0.2)
         (start (float-time))
         (results (tuned-fetch--run (list (list "sleep" "30"))))
         (elapsed (- (float-time) start)))
    (should (= (car (car results)) tuned-async-timeout-code))
    (should (< elapsed 5.0))))

(ert-deftest tuned-fetch-run-never-exceeds-the-job-limit ()
  "With a limit of 2, four sleeping jobs take at least two rounds."
  (let* ((tuned-fetch-max-jobs 2)
         (start (float-time))
         (_ (tuned-fetch--run (make-list 4 (list "sleep" "0.4"))))
         (elapsed (- (float-time) start)))
    ;; All four at once would take about 0.4 s; two rounds take about 0.8 s.
    (should (>= elapsed 0.7))))

(ert-deftest tuned-fetch-wanted-lists-dependencies-first-once ()
  "A package's requirements come before it, and each appears only once."
  (let* ((base (tuned-fetch-test--desc "base" "1.0" nil))
         (mid (tuned-fetch-test--desc "mid" "1.0" '((base (1 0)))))
         (top (tuned-fetch-test--desc "top" "2.0" '((mid (1 0)) (base (1 0)))))
         (package-alist nil)
         (package-archive-contents
          (list (list 'top top) (list 'mid mid) (list 'base base))))
    (let ((names (mapcar #'package-desc-name
                         (tuned-fetch--wanted '(top mid)))))
      (should (equal (seq-uniq names) names))
      (should (equal (car (last names)) 'top))
      (should (< (seq-position names 'base) (seq-position names 'mid))))))

(ert-deftest tuned-fetch-wanted-skips-installed-packages ()
  "A package already installed at a good version is not in the plan."
  (let* ((base (tuned-fetch-test--desc "base" "1.0" nil))
         (package-alist (list (list 'base base)))
         (package-archive-contents (list (list 'base base))))
    (should-not (tuned-fetch--wanted '(base)))))

(ert-deftest tuned-fetch-allow-unsigned-follows-package-check-signature ()
  "Unsigned archives are accepted only when package.el would accept them."
  (let ((package-unsigned-archives nil))
    (let ((package-check-signature t))
      (should-not (tuned-fetch--allow-unsigned-p "gnu")))
    (let ((package-check-signature 'allow-unsigned))
      (should (tuned-fetch--allow-unsigned-p "melpa")))
    (let ((package-check-signature nil))
      (should (tuned-fetch--allow-unsigned-p "gnu")))
    (let ((package-check-signature t)
          (package-unsigned-archives '("melpa")))
      (should (tuned-fetch--allow-unsigned-p "melpa")))))

(ert-deftest tuned-fetch-gpg-accepts-good-and-rejects-tampered-archives ()
  "The gpg check the parallel path runs: a good signature passes, and any
change to the archive file makes it fail."
  (skip-unless (executable-find "gpg"))
  (let* ((dir (let ((temporary-file-directory
                     ;; gpg-agent puts its socket in the home folder, and a
                     ;; Unix socket path must stay under 104 bytes on macOS.
                     ;; The test runner's private TMPDIR is too deep for it.
                     (if (> (length temporary-file-directory) 40)
                         "/tmp/"
                       temporary-file-directory)))
                (make-temp-file "tuned-fetch-gpg-" t)))
         (home (expand-file-name "gnupg" dir))
         (file (expand-file-name "pkg-1.0.el" dir))
         (sig (concat file ".sig")))
    (unwind-protect
        (progn
          (make-directory home t)
          (set-file-modes home #o700)
          (with-temp-file file (insert ";;; pkg.el --- test -*- lexical-binding: t; -*-\n"))
          (should (zerop (call-process "gpg" nil nil nil
                                       "--batch" "--quiet" "--homedir" home
                                       "--passphrase" ""
                                       "--quick-gen-key" "tuned-fetch-test <t@example.invalid>"
                                       "ed25519" "sign" "never")))
          (should (zerop (call-process "gpg" nil nil nil
                                       "--batch" "--quiet" "--homedir" home
                                       "--pinentry-mode" "loopback" "--passphrase" ""
                                       "--detach-sign" "--output" sig file)))
          (let ((verify (lambda ()
                          (call-process "gpg" nil nil nil
                                        "--batch" "--quiet" "--homedir" home
                                        "--verify" sig file))))
            (should (zerop (funcall verify)))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file)
              (goto-char (point-max))
              (insert "X")
              (let ((coding-system-for-write 'binary))
                (write-region (point-min) (point-max) file nil 'silent)))
            (should-not (zerop (funcall verify)))))
      (ignore-errors (delete-directory dir t)))))

(ert-deftest tuned-fetch-packages-with-nothing-wanted-needs-no-tools ()
  "An empty plan returns 0 even when curl and gpg are absent."
  (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil))
            ((symbol-function 'tuned-fetch--wanted) (lambda (_names) nil)))
    (should (= 0 (tuned-fetch-packages '(anything))))))

(ert-deftest tuned-fetch-packages-without-curl-fails-before-a-temp-dir ()
  "A missing downloader is a clear error, not a leaked temporary folder."
  (let* ((desc (tuned-fetch-test--desc "tuned-fake" "1.0" nil))
         (before (directory-files temporary-file-directory nil "\\`tuned-fetch-")))
    (cl-letf (((symbol-function 'tuned-fetch--wanted) (lambda (_names) (list desc)))
              ((symbol-function 'executable-find)
               (lambda (program)
                 (unless (equal program "curl") "/bin/true"))))
      (should-error (tuned-fetch-packages '(tuned-fake)) :type 'error))
    (should (equal before
                   (directory-files temporary-file-directory nil
                                    "\\`tuned-fetch-")))))

(ert-deftest tuned-fetch-run-turns-a-command-that-cannot-start-into-a-result ()
  "A missing program is one failed job, so the wait loop still finishes."
  (let ((results (tuned-fetch--run
                  (list (list "tuned-definitely-not-a-command")
                        (list "sh" "-c" "printf still-runs")))))
    (should (= (length results) 2))
    (should (= (car (nth 0 results)) 127))
    (should (string-match-p "tuned-definitely-not-a-command"
                            (cdr (nth 0 results))))
    (should (= (car (nth 1 results)) 0))
    (should (equal (cdr (nth 1 results)) "still-runs"))))

(ert-deftest tuned-fetch-run-survives-a-broken-progress-callback ()
  "An ON-DONE that signals does not stop the other jobs."
  (let ((seen 0))
    (let ((inhibit-message t))
      (let ((results
             (tuned-fetch--run
              (list (list "true") (list "true"))
              (lambda (_index _result)
                (cl-incf seen)
                (error "callback blew up")))))
        (should (= (length results) 2))
        (should (= seen 2))))))

(defun tuned-fetch-test--fake-run (signed succeed-gpg)
  "A `tuned-fetch--run' replacement for one package.
SIGNED nil gives a 404 signature; SUCCEED-GPG nil makes gpg fail."
  (lambda (commands &optional on-done)
    (let ((results
           (mapcar (lambda (command)
                     (cond
                      ((member "-w" command)
                       (cons 0 (if signed "200" "404")))
                      ((member "-sSf" command) '(0 . ""))
                      ((member "--verify" command)
                       (cons (if succeed-gpg 0 1) ""))
                      (t '(0 . ""))))
                   commands)))
      (when on-done
        (dotimes (i (length results))
          (funcall on-done i (nth i results))))
      results)))

(ert-deftest tuned-fetch-packages-installs-a-verified-package ()
  "A signed archive is checked, installed, and marked signed."
  (let* ((desc (tuned-fetch-test--desc "tuned-fake" "1.0" nil "gnu"))
         (dir (make-temp-file "tuned-fetch-home-" t))
         (installed nil)
         (package-user-dir dir)
         (package-check-signature t)
         (package-unsigned-archives nil)
         (package-archive-contents (list (list 'tuned-fake desc))))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-fetch--wanted)
                   (lambda (_names) (list desc)))
                  ((symbol-function 'tuned-fetch--run)
                   (tuned-fetch-test--fake-run t t))
                  ((symbol-function 'package-install-file)
                   (lambda (file) (push file installed)))
                  ((symbol-function 'package-installed-p)
                   (lambda (&rest _) nil))
                  ((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/true")))
          (should (= 1 (tuned-fetch-packages '(tuned-fake))))
          (should (= 1 (length installed)))
          (should (file-exists-p
                   (expand-file-name "tuned-fake-1.0.signed" dir))))
      (delete-directory dir t))))

(ert-deftest tuned-fetch-packages-skips-a-404-signature-by-policy ()
  "An unsigned archive is installed only when package.el would allow it."
  (let* ((desc (tuned-fetch-test--desc "tuned-fake" "1.0" nil "gnu"))
         (dir (make-temp-file "tuned-fetch-home-" t))
         (installed 0)
         (package-user-dir dir)
         (package-check-signature t)
         (package-unsigned-archives nil)
         (package-archive-contents (list (list 'tuned-fake desc))))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-fetch--wanted)
                   (lambda (_names) (list desc)))
                  ((symbol-function 'tuned-fetch--run)
                   (tuned-fetch-test--fake-run nil t))
                  ((symbol-function 'package-install-file)
                   (lambda (_file) (cl-incf installed)))
                  ((symbol-function 'package-installed-p)
                   (lambda (&rest _) nil))
                  ((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/true")))
          (should (= 0 (tuned-fetch-packages '(tuned-fake))))
          (should (= installed 0))
          ;; The same archive, explicitly unsigned, is accepted.
          (let ((package-unsigned-archives '("gnu")))
            (should (= 1 (tuned-fetch-packages '(tuned-fake))))
            (should (= installed 1))))
      (delete-directory dir t))))

(ert-deftest tuned-fetch-packages-skips-a-bad-signature ()
  "A signature that gpg rejects is never installed, even with a 200 response."
  (let* ((desc (tuned-fetch-test--desc "tuned-fake" "1.0" nil "gnu"))
         (dir (make-temp-file "tuned-fetch-home-" t))
         (installed 0)
         (package-user-dir dir)
         (package-check-signature t)
         (package-archive-contents (list (list 'tuned-fake desc))))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-fetch--wanted)
                   (lambda (_names) (list desc)))
                  ((symbol-function 'tuned-fetch--run)
                   (tuned-fetch-test--fake-run t nil))
                  ((symbol-function 'package-install-file)
                   (lambda (_file) (cl-incf installed)))
                  ((symbol-function 'package-installed-p)
                   (lambda (&rest _) nil))
                  ((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/true")))
          (should (= 0 (tuned-fetch-packages '(tuned-fake))))
          (should (= installed 0)))
      (delete-directory dir t))))

(ert-deftest tuned-fetch-packages-continues-after-one-install-fails ()
  "A package.el error for one package does not stop the next."
  (let* ((one (tuned-fetch-test--desc "tuned-one" "1.0" nil "gnu"))
         (two (tuned-fetch-test--desc "tuned-two" "1.0" nil "gnu"))
         (dir (make-temp-file "tuned-fetch-home-" t))
         (installed nil)
         (package-user-dir dir)
         (package-check-signature t)
         (package-archive-contents
          (list (list 'tuned-one one) (list 'tuned-two two))))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-fetch--wanted)
                   (lambda (_names) (list one two)))
                  ((symbol-function 'tuned-fetch--run)
                   (tuned-fetch-test--fake-run t t))
                  ((symbol-function 'package-install-file)
                   (lambda (file)
                     (push (file-name-nondirectory file) installed)
                     (when (string-match-p "tuned-one" file)
                       (error "package.el refused it"))))
                  ((symbol-function 'package-installed-p)
                   (lambda (&rest _) nil))
                  ((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/true")))
          (let ((inhibit-message t))
            (should (= 1 (tuned-fetch-packages '(tuned-one tuned-two)))))
          (should (= 2 (length installed))))
      (delete-directory dir t))))

(provide 'tuned-package-fetch-tests)
;;; tuned-package-fetch-tests.el ends here
