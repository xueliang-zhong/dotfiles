;;; tuned-init-tests.el --- init survives a failed load step -*- lexical-binding: t; -*-
;;
;; Run with `bin/tuned test init' (or `just emacs-test init'): the test needs
;; the throwaway profile the test runner creates, because it starts the real
;; init.el in a child Emacs through that profile's early-init stub.
;;
;; One fixture module signals, and the package bootstrap simulates an offline
;; ELPA.  Init must still reach the user config and record both failures
;; instead of stopping at the first one.

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)

(defconst tuned-init-tests--root
  (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))
  "The tuned-emacs checkout.")

(defun tuned-init-tests--write (file contents)
  "Write CONTENTS to FILE, creating its directory."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert contents)))

(defun tuned-init-tests--fixtures (dir &optional healthy-windows)
  "Write the fixture modules into DIR.
Crafted is replaced by recording no-ops, the bootstrap fails like an
offline ELPA, and tuned-windows is a broken module unless HEALTHY-WINDOWS.
The module matrix passes HEALTHY-WINDOWS: there only the module under test
may be broken, or every module that needs tuned-windows (tuned-eln-opt,
the matrix's sentinel, among them) would fail with it."
  (tuned-init-tests--write
   (expand-file-name "tuned-crafted.el" dir)
   (concat "(defvar tuned-init-test-trace nil)\n"
           "(defun tuned-crafted-select-packages ()\n"
           "  (push 'selected tuned-init-test-trace))\n"
           "(defun tuned-crafted-load-modules ()\n"
           "  (push 'modules tuned-init-test-trace))\n"
           "(provide 'tuned-crafted)\n"))
  (tuned-init-tests--write
   (expand-file-name "tuned-bootstrap.el" dir)
   (concat "(defun tuned-bootstrap ()\n"
           "  (error \"simulated offline ELPA\"))\n"
           "(provide 'tuned-bootstrap)\n"))
  (unless healthy-windows
    (tuned-init-tests--write
     (expand-file-name "tuned-windows.el" dir)
     "(error \"simulated broken tuned-windows\")\n")))

(defun tuned-init-tests--modules ()
  "Return the symbols init.el passes to `tuned-load-module'."
  (let (modules)
    (with-temp-buffer
      (insert-file-contents (expand-file-name "init.el" tuned-init-tests--root))
      (goto-char (point-min))
      (while (re-search-forward
              "(tuned-load-module '\\([^)[:space:]]+\\)" nil t)
        (push (intern (match-string 1)) modules)))
    (nreverse modules)))

(defun tuned-init-tests--read-result (file)
  "Read the child's result plist from FILE, or nil when it is missing."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (read (current-buffer)))))

(defun tuned-init-tests--run-init (fixtures user-dir &optional offline)
  "Start the profile's init in a child Emacs with FIXTURES first on load-path.
USER-DIR holds the test config.el.  With OFFLINE, record network calls
instead of making them.  Return (STATUS . RESULT), where RESULT is the plist
the child wrote, or nil when init did not finish."
  (let* ((profile (file-name-as-directory
                   (directory-file-name user-emacs-directory)))
         (init (expand-file-name "init.el" tuned-init-tests--root))
         (emacs (expand-file-name invocation-name invocation-directory))
         (result (make-temp-file "tuned-init-result-"))
         (setup (prin1-to-string
                 `(progn
                    (setq tuned-load-author-config nil
                          tuned-user-dir ,(file-name-as-directory user-dir))
                    (add-to-list 'load-path ,(file-name-as-directory fixtures))
                    ;; The matrix includes the module guarded by
                    ;; `with-eval-after-load org'; make that hook run.
                    (require 'org)
                    ,(when offline
                       '(progn
                          (setq tuned-init-test-network nil)
                          (dolist (function '(url-retrieve
                                              url-retrieve-synchronously
                                              make-network-process))
                            (advice-add function :around
                                        (lambda (_orig &rest _args)
                                          (push t tuned-init-test-network)
                                          nil)))))
                    nil)))
         (report (prin1-to-string
                  `(with-temp-file ,result
                     (insert
                      (prin1-to-string
                       (list :config (bound-and-true-p tuned-init-test-config-loaded)
                             :config-started (bound-and-true-p tuned-init-test-config-started)
                              :trace (bound-and-true-p tuned-init-test-trace)
                             :failures (mapcar (lambda (failure)
                                                 (plist-get failure :label))
                                               tuned-load-failures)
                             :errors (mapcar (lambda (failure)
                                               (plist-get failure :error))
                                             tuned-load-failures)
                             :network (bound-and-true-p tuned-init-test-network)
                             :loaded (mapcar (lambda (module)
                                               (cons module (featurep module)))
                                             ',(tuned-init-tests--modules)))))))))
    (unwind-protect
        (with-temp-buffer
          ;; The child reads the same environment: clear the author switch, so
          ;; the user-folder lookup is the one these tests set up.
          (let* ((process-environment
                  (cons "TUNED_AUTHOR_CONFIG="
                        (cons "TUNED_EXAMPLE=" process-environment)))
                 (status (call-process emacs nil t nil
                                      "--batch" "--init-directory" profile
                                      "-l" (expand-file-name "early-init.el" profile)
                                      "--eval" "(run-hooks 'before-init-hook)"
                                      "--eval" setup
                                      "-l" init
                                      "--eval" report)))
            ;; Include the child's output in the failure message, so a
            ;; broken test shows why init did not finish.
            (cons status (or (tuned-init-tests--read-result result)
                             (list :output (buffer-string))))))
      (delete-file result))))

(defun tuned-init-tests--run-case (config)
  "Create the broken fixtures and a user config.el from CONFIG, then run init.
Return (STATUS . RESULT) as `tuned-init-tests--run-init' does."
  (let* ((dir (make-temp-file "tuned-init-test-" t))
         (fixtures (expand-file-name "fixtures/" dir))
         (user (expand-file-name "user/" dir)))
    (unwind-protect
        (progn
          (make-directory fixtures t)
          (make-directory user t)
          (tuned-init-tests--fixtures fixtures)
          (tuned-init-tests--write (expand-file-name "config.el" user) config)
          (tuned-init-tests--run-init fixtures user))
      (delete-directory dir t))))

(defun tuned-init-tests--run-module-case (module)
  "Run init with MODULE shadowed by a file that signals at load.
Return (STATUS . RESULT) as `tuned-init-tests--run-init' does."
  (let* ((dir (make-temp-file "tuned-init-module-" t))
         (fixtures (expand-file-name "fixtures/" dir))
         (user (expand-file-name "user/" dir)))
    (unwind-protect
        (progn
          (make-directory fixtures t)
          (make-directory user t)
          (tuned-init-tests--fixtures fixtures t)
          (tuned-init-tests--write
           (expand-file-name (format "%s.el" module) fixtures)
           (format "(error \"simulated broken %s\")\n" module))
          (tuned-init-tests--write
           (expand-file-name "config.el" user)
           "(setq tuned-init-test-config-loaded t)\n")
          (tuned-init-tests--run-init fixtures user))
      (delete-directory dir t))))

(defun tuned-init-tests--define-module-matrix (modules)
  "Define one `:fault' test per symbol in MODULES."
  (dolist (module modules)
     (unless (eq module 'tuned-core)       ; init requires it unguarded
       (eval
        `(ert-deftest ,(intern (format "tuned-init-module-%s-fails-safely"
                                       module)) ()
           :tags '(:fault)
           (skip-unless (file-exists-p
                         (expand-file-name "early-init.el"
                                           user-emacs-directory)))
           (let* ((result (tuned-init-tests--run-module-case ',module))
                  (value (cdr result))
                  ;; The sentinel is a late module that does not need the
                  ;; broken one.  tuned-eln-opt requires tuned-windows (its
                  ;; report follows the display policy), so a broken
                  ;; tuned-windows is checked against tuned-consult-spinner,
                  ;; which needs only tuned-async and tuned-spinner.
                  (sentinel (pcase ',module
                              ('tuned-eln-opt nil)
                              ('tuned-windows 'tuned-consult-spinner)
                              (_ 'tuned-eln-opt))))
             ;; A broken module may make a later dependent module fail too,
             ;; so the matrix checks completion and the last independent
             ;; module, not every feature after it.
             (should (eq (plist-get value :config) t))
             (should (member (symbol-name ',module)
                             (plist-get value :failures)))
             (when sentinel
               (should (cdr (assq sentinel (plist-get value :loaded)))))))))))

(tuned-init-tests--define-module-matrix (tuned-init-tests--modules))

(ert-deftest tuned-init-offline-start-makes-no-network-request ()
  "With every package installed, startup does not call the network."
  :tags '(:fault)
  (skip-unless (file-exists-p
                (expand-file-name "early-init.el" user-emacs-directory)))
  (let* ((dir (make-temp-file "tuned-init-offline-" t))
         (fixtures (expand-file-name "fixtures/" dir))
         (user (expand-file-name "user/" dir)))
    (unwind-protect
        (progn
          (make-directory fixtures t)
          (make-directory user t)
          (tuned-init-tests--fixtures fixtures)
          (tuned-init-tests--write
           (expand-file-name "config.el" user)
           "(setq tuned-init-test-config-loaded t)\n")
          (let* ((result (tuned-init-tests--run-init fixtures user t))
                 (value (cdr result)))
            (should (eq (plist-get value :config) t))
            (should-not (plist-get value :network))))
      (delete-directory dir t))))

(ert-deftest tuned-init-finishes-after-a-broken-module-and-offline-bootstrap ()
  "The real init.el reaches config.el after a module and bootstrap fail."
  (skip-unless (file-exists-p
                (expand-file-name "early-init.el" user-emacs-directory)))
  (let* ((result (tuned-init-tests--run-case
                  "(setq tuned-init-test-config-loaded t)\n"))
         (status (car result))
         (value (cdr result))
         (failures (plist-get value :failures))
         (errors (plist-get value :errors)))
    (should (equal status 0))
    ;; The fixture no-ops prove Crafted's two phases still ran.
    (should (equal (plist-get value :trace) '(modules selected)))
    ;; config.el is last: reaching it means init walked the whole file.
    (should (eq (plist-get value :config) t))
    (should (member "tuned-windows" failures))
    (should (member "package bootstrap" failures))
    (should (seq-some (lambda (error)
                        (string-match-p "simulated offline ELPA" error))
                      errors))))

(ert-deftest tuned-init-records-a-broken-user-config ()
  "An error in config.el is recorded and the rest of init still finishes."
  (skip-unless (file-exists-p
                (expand-file-name "early-init.el" user-emacs-directory)))
  (let* ((result (tuned-init-tests--run-case
                  (concat "(setq tuned-init-test-config-started t)\n"
                          "(error \"simulated broken config\")\n")))
         (value (cdr result))
         (failures (plist-get value :failures))
         (errors (plist-get value :errors)))
    (should (equal (car result) 0))
    (should (eq (plist-get value :config-started) t))
    (should (member "config.el" failures))
    (should (seq-some (lambda (error)
                        (string-match-p "simulated broken config" error))
                      errors))))

(provide 'tuned-init-tests)
;;; tuned-init-tests.el ends here
