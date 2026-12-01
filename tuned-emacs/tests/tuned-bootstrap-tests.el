;;; tuned-bootstrap-tests.el --- ERT tests for tuned-bootstrap -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-bootstrap-tests.el -f ert-run-tests-batch-and-exit
;;
;; No network and no package installation: package.el's install, refresh and
;; VC functions are replaced with recorders.  The tests check the order of the
;; steps, that one failure does not stop the next package, and that the last
;; resort is the only place signature checks are turned off.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)
;; Load the fetch module now: `tuned-install-missing-packages' requires it,
;; and a `cl-letf' stub installed before that `require' would be overwritten.
(require 'tuned-package-fetch)
;; tuned-core declares the user package lists as special variables, so a
;; `let' binding of `tuned-user-vc-packages' is seen by tuned-bootstrap.
(require 'tuned-core)
;; `tuned-install-vc-packages' requires package-vc on its first use; load it
;; before the tests so their `cl-letf' stubs are not replaced by the real one.
(require 'package-vc)
(require 'tuned-bootstrap)

(defmacro tuned-bootstrap-test--silent (&rest body)
  "Run BODY without progress or message output."
  (declare (indent 0))
  `(let ((inhibit-message t)
         (tuned-progress nil))
     (cl-letf (((symbol-function 'message) #'ignore)
               ((symbol-function 'tuned-report) #'ignore)
               ((symbol-function 'external-debugging-output) #'ignore))
       ,@body)))

(ert-deftest tuned-bootstrap-present-p-asks-package-el-when-it-is-loaded ()
  "With package.el loaded, its own predicate decides what is present."
  (cl-letf (((symbol-function 'package-installed-p)
             (lambda (pkg &optional _min) (eq pkg 'magit))))
    (should (tuned-package-present-p 'magit))
    (should-not (tuned-package-present-p 'evil))))

(ert-deftest tuned-bootstrap-present-p-uses-locate-library-without-package-el ()
  "On the fast path, an installed package is found without loading package.el."
  (cl-letf (((symbol-function 'featurep)
             (lambda (feature &rest _) (and (not (eq feature 'package)) t)))
            ((symbol-function 'locate-library)
             (lambda (name) (and (equal name "evil") "/tmp/evil.el"))))
    (let ((package-alist '((magit))))
      (should (tuned-package-present-p 'magit))
      (should (tuned-package-present-p 'evil))
      (should-not (tuned-package-present-p 'consult)))))

(ert-deftest tuned-bootstrap-install-packages-keeps-going-after-a-failure ()
  "A package.el error for one package does not stop the packages after it."
  (let ((done nil))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'package-installed-p) #'ignore)
                ((symbol-function 'package-install)
                 (lambda (pkg)
                   (push pkg done)
                   (when (eq pkg 'bad) (error "cannot install bad")))))
        (tuned-install-packages '(one bad two))))
    (should (equal (nreverse done) '(one bad two)))))

(ert-deftest tuned-bootstrap-install-packages-skips-installed-ones ()
  "An already installed package is not installed again."
  (let ((done nil))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'package-installed-p)
                 (lambda (pkg) (eq pkg 'already)))
                ((symbol-function 'package-install)
                 (lambda (pkg) (push pkg done))))
        (tuned-install-packages '(already missing))))
    (should (equal done '(missing)))))

(ert-deftest tuned-bootstrap-complete-profile-does-not-touch-the-network ()
  "When every selected package is present, no archive is refreshed."
  (let ((refreshed nil) (fetched nil) (installed nil)
         (package-selected-packages '(one two)))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-package-present-p) (lambda (_) t))
                ((symbol-function 'tuned-refresh-archives)
                 (lambda () (setq refreshed t)))
                ((symbol-function 'tuned-fetch-packages)
                 (lambda (names) (setq fetched names)))
                ((symbol-function 'tuned-install-packages)
                 (lambda (names) (setq installed names))))
      (tuned-install-missing-packages)))
    (should-not refreshed)
    (should-not fetched)
    (should-not installed)))

(ert-deftest tuned-bootstrap-missing-packages-refresh-fetch-and-install ()
  "The missing package list goes through refresh, parallel fetch, then install."
  (let ((refreshed 0) (fetched nil) (installed nil) (ready nil)
         (package-selected-packages '(one two)))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-package-present-p) #'ignore)
                ((symbol-function 'package-installed-p)
                 (lambda (_pkg &optional _min) ready))
                ((symbol-function 'tuned-refresh-archives)
                 (lambda () (cl-incf refreshed)))
                ((symbol-function 'tuned-fetch-packages)
                 (lambda (names) (setq fetched names)))
                ((symbol-function 'tuned-install-packages)
                 (lambda (names) (setq installed names) (setq ready t))))
      (tuned-install-missing-packages)))
    (should (= refreshed 1))
    (should (equal fetched '(one two)))
    (should (equal installed '(one two)))))

(ert-deftest tuned-bootstrap-rebuilds-the-keyring-and-retries-once ()
  "A first install that leaves packages missing rebuilds the keyring and retries."
  (let ((refreshed 0) (installs 0) (keyring 0) (ready nil)
         (package-selected-packages '(one two)))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-package-present-p) #'ignore)
                ((symbol-function 'package-installed-p)
                 (lambda (_pkg &optional _min) ready))
                ((symbol-function 'tuned-refresh-archives)
                 (lambda () (cl-incf refreshed)))
                ((symbol-function 'tuned-fetch-packages) #'ignore)
                ((symbol-function 'tuned-refresh-package-keyring)
                 (lambda () (cl-incf keyring)))
                ((symbol-function 'tuned-install-packages)
                 (lambda (_names)
                   (cl-incf installs)
                   (when (= installs 2) (setq ready t)))))
      (tuned-install-missing-packages)))
    (should (= keyring 1))
    (should (= refreshed 2))
    (should (= installs 2))))

(ert-deftest tuned-bootstrap-unsigned-retry-is-opt-in ()
  "Without TUNED_ALLOW_UNSIGNED, no unsigned retry runs."
  (let ((error nil)
        (refreshed 0)
        (installs 0)
        (package-selected-packages '(one two))
        (package-check-signature t)
        (process-environment (cons "TUNED_ALLOW_UNSIGNED=0" process-environment)))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-package-present-p) #'ignore)
                ((symbol-function 'package-installed-p)
                 (lambda (&rest _) nil))
                ((symbol-function 'tuned-refresh-archives)
                 (lambda () (cl-incf refreshed)))
                ((symbol-function 'tuned-fetch-packages) #'ignore)
                ((symbol-function 'tuned-refresh-package-keyring) #'ignore)
                ((symbol-function 'tuned-install-packages)
                 (lambda (_names) (cl-incf installs))))
        (condition-case err
            (tuned-install-missing-packages)
          (error (setq error err)))))
    (should error)
    (should (= refreshed 2))
    (should (= installs 2))
    (should (string-match-p "TUNED_ALLOW_UNSIGNED=1"
                            (error-message-string error)))))

(ert-deftest tuned-bootstrap-last-resort-turns-off-signature-checks ()
  "The explicit opt-in runs every attempt with signatures off."
  (let ((refreshed 0) (installs 0) (seen nil) (ready nil)
         (package-selected-packages '(one two))
         (package-check-signature t)
         (process-environment (cons "TUNED_ALLOW_UNSIGNED=1"
                                    process-environment)))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-package-present-p) #'ignore)
                ((symbol-function 'package-installed-p)
                 (lambda (_pkg &optional _min) ready))
                ((symbol-function 'tuned-refresh-archives)
                 (lambda () (cl-incf refreshed)))
                ((symbol-function 'tuned-fetch-packages) #'ignore)
                ((symbol-function 'tuned-refresh-package-keyring) #'ignore)
                ((symbol-function 'tuned-install-packages)
                 (lambda (_names)
                   (cl-incf installs)
                   (push package-check-signature seen)
                   (when (= installs 3) (setq ready t)))))
      (tuned-install-missing-packages)))
    (should (= refreshed 3))
    (should (= installs 3))
    ;; The first two attempts keep the user's setting; the last is nil.
    (should (equal (nreverse seen) '(nil nil nil)))))

(ert-deftest tuned-bootstrap-still-missing-is-an-error-that-names-why ()
  "After every retry, missing packages raise one error naming the unavailable ones."
  (let ((error nil)
         (package-selected-packages '(one two))
         (package-check-signature t)
         (package-archive-contents nil))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-package-present-p) #'ignore)
                ((symbol-function 'package-installed-p)
                 (lambda (&rest _) nil))
                ((symbol-function 'tuned-refresh-archives) #'ignore)
                ((symbol-function 'tuned-fetch-packages) #'ignore)
                ((symbol-function 'tuned-refresh-package-keyring) #'ignore)
                ((symbol-function 'tuned-install-packages) #'ignore))
        (condition-case err
            (tuned-install-missing-packages)
          (error (setq error err)))))
    (should error)
    (should (string-match-p "Still missing" (error-message-string error)))
    (should (string-match-p "not offered by any archive"
                            (error-message-string error)))))

(ert-deftest tuned-bootstrap-keyring-rebuild-replaces-a-stale-folder ()
  "The stale GPG home is deleted, and the shipped keyring is imported."
  (let* ((dir (make-temp-file "tuned-bootstrap-gpg-" t))
         (home (expand-file-name "gnupg/" dir))
         (imported nil)
         (package-gnupghome-dir home)
         (package-check-signature t))
    (unwind-protect
        (progn
          (make-directory home t)
          ;; A plain write: the .gpg name would otherwise make EPA try to
          ;; encrypt the test file and wait for a passphrase.
          (let ((data-directory dir)
                (file-name-handler-alist nil))
            (with-temp-file (expand-file-name "package-keyring.gpg" dir)
              (insert "keyring"))
            (cl-letf (((symbol-function 'package-import-keyring)
                       (lambda (file) (setq imported file))))
              (tuned-refresh-package-keyring)))
          (should-not (file-exists-p home))
          (should (equal imported
                         (expand-file-name "package-keyring.gpg" dir))))
      (delete-directory dir t))))

(ert-deftest tuned-bootstrap-vc-failure-does-not-stop-the-next-package ()
  "A Git package that cannot be cloned does not stop the packages after it."
  (let ((tried nil) (activated 0)
        (tuned-vc-packages nil)
        (tuned-user-vc-packages '((first :url "u1" :rev "r1")
                                  (second :url "u2" :rev "r2"))))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'package-installed-p) #'ignore)
                ((symbol-function 'package-vc-install)
                 (lambda (url rev _backend name)
                   (push name tried)
                   (when (eq name 'first) (error "clone failed"))
                   (should (equal url (if (eq name 'first) "u1" "u2")))))
                ((symbol-function 'package-activate-all)
                 (lambda () (cl-incf activated))))
      (tuned-install-vc-packages)))
    (should (equal (nreverse tried) '(first second)))
    (should (= activated 1))))

(ert-deftest tuned-bootstrap-check-lock-only-reports-it-does-not-signal ()
  "Drift is a message, not a startup failure; a clean lock says nothing."
  (let ((messages nil))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-packages-drift-summary)
                 (lambda (&optional _) "1 package differs"))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (tuned-bootstrap-check-lock)
        (should (= (length messages) 1))
        (should (string-match-p "1 package differs" (car messages)))
        (setq messages nil)
        (cl-letf (((symbol-function 'tuned-packages-drift-summary)
                   (lambda (&optional _) nil)))
          (tuned-bootstrap-check-lock))
        (should-not messages)))))

(ert-deftest tuned-bootstrap-runs-its-three-steps-in-order ()
  "Startup installs packages, then Git packages, then checks the lock."
  (let ((order nil))
    (tuned-bootstrap-test--silent
      (cl-letf (((symbol-function 'tuned-install-missing-packages)
                 (lambda () (push 'packages order)))
                ((symbol-function 'tuned-install-vc-packages)
                 (lambda () (push 'vc order)))
                ((symbol-function 'tuned-bootstrap-check-lock)
                 (lambda () (push 'lock order))))
        (tuned-bootstrap)))
    (should (equal (nreverse order) '(packages vc lock)))))

(ert-deftest tuned-bootstrap-allow-unsigned-applies-from-the-start ()
  "TUNED_ALLOW_UNSIGNED=1 turns signature checks off for the whole install."
  (let ((seen nil))
    (cl-letf (((symbol-function 'tuned-install-missing-packages--run)
               (lambda () (push package-check-signature seen))))
      (let ((package-check-signature t)
            (process-environment (cons "TUNED_ALLOW_UNSIGNED=1" process-environment)))
        (tuned-install-missing-packages))
      (let ((package-check-signature t)
            (process-environment (cons "TUNED_ALLOW_UNSIGNED=0" process-environment)))
        (tuned-install-missing-packages)))
    ;; Calls in order: the 1 run dropped the checks, the 0 run kept them.
    (should (equal (nreverse seen) '(nil t)))))

(provide 'tuned-bootstrap-tests)
;;; tuned-bootstrap-tests.el ends here
