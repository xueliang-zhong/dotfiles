;;; tuned-core-tests.el --- ERT tests for tuned-core -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-core-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'cl-lib)
(require 'ert)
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
            (bootstrap (at "(tuned-bootstrap)"))
            (config (at "\"config.el\"")))
        (should local)
        (should packages)
        (should select)
        (should bootstrap)
        (should config)
        (should (< local packages))
        (should (< packages select))
        (should (< select bootstrap))
        (should (< bootstrap config))))))

(provide 'tuned-core-tests)
;;; tuned-core-tests.el ends here
