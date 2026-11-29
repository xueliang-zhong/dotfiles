;;; tuned-package-install-tests.el --- ERT tests for tuned-package-install -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-package-install-tests.el \
;;        -f ert-run-tests-batch-and-exit
;;
;; No child Emacs is started and no package is installed: the command line,
;; the monitor buffer and the ending are tested directly.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)
(require 'tuned-package-install)

(ert-deftest tuned-package-install-archive-contents-works-on-both-emacs-versions ()
  "Emacs 31's function and Emacs 30's variable both provide the archive list."
  ;; The function exists (Emacs 31): use it, not the variable.
  (let ((package-archive-contents '((variable . ignored))))
    (cl-letf (((symbol-function 'package--archive-contents)
               (lambda () '((function . used)))))
      (should (equal (tuned-package-install--archive-contents)
                     '((function . used))))))
  ;; The function is absent (Emacs 30): fall back to the variable.
  (let ((package-archive-contents '((variable . used))))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (symbol)
                 (not (eq symbol 'package--archive-contents)))))
      (should (equal (tuned-package-install--archive-contents)
                     '((variable . used)))))))

(ert-deftest tuned-package-install-child-command-loads-the-profile ()
  "The child uses this profile and asks for the parallel fetch, then install."
  (let ((user-emacs-directory (file-name-as-directory
                               (make-temp-file "tuned-pkg-install-" t))))
    (unwind-protect
        (let ((command (tuned-package-install--child-command 'magit)))
          (should (member "--batch" command))
          (should (member "--init-directory" command))
          (should (member (expand-file-name "early-init.el" user-emacs-directory)
                          command))
          (should (seq-some (lambda (arg)
                              (and (stringp arg)
                                   (string-match-p "tuned-fetch-packages" arg)
                                   (string-match-p "magit" arg)))
                            command)))
      (delete-directory user-emacs-directory t))))

(ert-deftest tuned-package-install-append-follows-the-end ()
  "Output follows the end only while point was at the end."
  (let ((buffer (generate-new-buffer " *tuned-pkg-append*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "one")
            (goto-char (point-max))
            (tuned-package-install--append buffer "two")
            (should (equal (buffer-string) "onetwo"))
            (should (= (point) (point-max)))
            (goto-char (point-min))
            (tuned-package-install--append buffer "three")
            (should (equal (buffer-string) "onetwothree"))
            (should (= (point) (point-min)))))
      (kill-buffer buffer))))

(ert-deftest tuned-package-install-finish-reports-success ()
  "A zero exit activates the new package and says it was installed."
  (let ((buffer (generate-new-buffer " *tuned-pkg-finish*"))
        (activated 0)
        (stopped nil)
        (process (point-marker)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-async-exit-code) (lambda (_p) 0))
                    ((symbol-function 'package-activate-all)
                     (lambda () (cl-incf activated)))
                    ((symbol-function 'tuned-spinner-mode-line-stop)
                     (lambda (text) (setq stopped text))))
            (tuned-package-install--finish buffer "magit" process))
          (should (= activated 1))
          (should (string-match-p "installed magit" stopped)))
      (kill-buffer buffer))))

(ert-deftest tuned-package-install-finish-reports-a-failure ()
  "A non-zero exit names the code, messages the monitor and does not activate."
  (let ((buffer (generate-new-buffer " *tuned-pkg-finish*"))
        (messages nil)
        (stopped nil)
        (process (point-marker)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-async-exit-code) (lambda (_p) 3))
                    ((symbol-function 'package-activate-all)
                     (lambda () (ert-fail "must not activate")))
                    ((symbol-function 'tuned-spinner-mode-line-stop)
                     (lambda (text) (setq stopped text)))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (tuned-package-install--finish buffer "magit" process))
          (should (string-match-p "failed (exit 3)" stopped))
          (should (string-match-p "Installing magit failed" (car messages))))
      (kill-buffer buffer))))

(ert-deftest tuned-package-install-refuses-an-installed-package ()
  "An installed package is a user-error before any child starts."
  (cl-letf (((symbol-function 'package-installed-p) (lambda (_pkg) t))
            ((symbol-function 'tuned-async-start)
             (lambda (&rest _) (ert-fail "no child expected"))))
    (should-error (tuned-package-install 'magit) :type 'user-error)))

(provide 'tuned-package-install-tests)
;;; tuned-package-install-tests.el ends here
