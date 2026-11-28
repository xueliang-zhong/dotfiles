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
