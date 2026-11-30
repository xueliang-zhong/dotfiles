;;; tuned-upgrade-tests.el --- ERT tests for tuned-upgrade -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-upgrade-tests.el \
;;        -f ert-run-tests-batch-and-exit
;;
;; No update is run: the child command, the environment, bash discovery, the
;; monitor buffer and the ending are tested directly.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-upgrade)

(ert-deftest tuned-upgrade-paths-point-into-this-checkout ()
  "The updater and the dotfiles root come from `tuned-root'."
  (should (file-in-directory-p tuned-root (tuned-upgrade--dotfiles)))
  (should (equal (tuned-upgrade--script)
                 (expand-file-name "bin/tuned" tuned-root)))
  (should (file-readable-p (tuned-upgrade--script))))

(ert-deftest tuned-upgrade-command-runs-upgrade-with-bash ()
  "The child is bash plus the CLI and the `upgrade' subcommand."
  (should (equal (tuned-upgrade--command "/bin/bash")
                 (list "/bin/bash" (tuned-upgrade--script) "upgrade"))))

(ert-deftest tuned-upgrade-bash-is-found-beside-git ()
  "On Windows the bash in the Git installation is used when PATH lacks it."
  (let* ((root (make-temp-file "tuned-git-" t))
         (bash (expand-file-name "bin/bash.exe" root))
         (git (expand-file-name "cmd/git.exe" root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory bash) t)
          (write-region "" nil bash)
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (name)
                       (and (equal name "git") git)))
                    ((symbol-function 'file-executable-p)
                     (lambda (file) (equal file bash))))
            (should (equal (tuned-upgrade--bash) bash))))
      (delete-directory root t))))

(ert-deftest tuned-upgrade-bash-reports-a-missing-git-bash ()
  "Without bash the command says what to install."
  (cl-letf (((symbol-function 'executable-find) (lambda (_name) nil))
            ((symbol-function 'file-executable-p) (lambda (_file) nil)))
    (should-error (tuned-upgrade--bash) :type 'user-error)))

(ert-deftest tuned-upgrade-extra-path-prepends-git-tools ()
  "On Windows the Git `bin' and `usr/bin' folders join PATH."
  (let* ((root (make-temp-file "tuned-git-" t))
         (bin (expand-file-name "bin" root))
         (usrbin (expand-file-name "usr/bin" root)))
    (unwind-protect
        (progn
          (make-directory bin t)
          (make-directory usrbin t)
          (should (equal (let ((system-type 'windows-nt))
                           (tuned-upgrade--extra-path
                            (expand-file-name "bash.exe" bin)))
                         (list bin usrbin)))
          (should-not (let ((system-type 'gnu/linux))
                        (tuned-upgrade--extra-path
                         (expand-file-name "bash" bin)))))
      (delete-directory root t))))

(ert-deftest tuned-upgrade-environment-pins-this-profile ()
  "The child updates this Emacs's profile and keeps unrelated variables."
  (let ((user-emacs-directory "/fake/profile/")
        (process-environment (cons "PROFILE_DIR=/other/" process-environment)))
    (cl-letf (((symbol-function 'tuned-upgrade--emacs)
               (lambda () "/fake/emacs"))
              ((symbol-function 'tuned-upgrade--dotfiles)
               (lambda () "/fake/dotfiles"))
              ((symbol-function 'tuned-upgrade--extra-path)
               (lambda (_bash) nil)))
      (let ((env (tuned-upgrade--environment "/bin/bash")))
        (should (member "EMACS=/fake/emacs" env))
        (should (member "DOTFILES=/fake/dotfiles" env))
        (should (member "PROFILE_DIR=/fake/profile" env))
        (should (= 1 (seq-count (lambda (entry)
                                  (string-prefix-p "PROFILE_DIR=" entry))
                                env)))))))

(ert-deftest tuned-upgrade-environment-prepends-path-on-windows ()
  "A GUI Emacs sees Git's tools only when the child PATH says where they are."
  (let ((user-emacs-directory "/fake/profile/")
        (path-separator ";")
        (process-environment (cons "PATH=C:/Windows" process-environment)))
    (cl-letf (((symbol-function 'tuned-upgrade--emacs)
               (lambda () "C:/Emacs/emacs.exe"))
              ((symbol-function 'tuned-upgrade--dotfiles)
               (lambda () "C:/dotfiles"))
              ((symbol-function 'tuned-upgrade--extra-path)
               (lambda (_bash) '("C:/Git/bin" "C:/Git/usr/bin"))))
      (let ((env (tuned-upgrade--environment "C:/Git/bin/bash.exe")))
        (should (member "PATH=C:/Git/bin;C:/Git/usr/bin;C:/Windows" env))
        (should-not (member "PATH=C:/Windows" env))))))

(ert-deftest tuned-upgrade-finish-reports-success ()
  "A zero exit names the new version and asks for a restart."
  (let ((buffer (generate-new-buffer " *tuned-upgrade-finish*"))
        (tuned-upgrade--process 'running)
        (stopped nil)
        (messages nil)
        (process (point-marker)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-async-exit-code)
                     (lambda (_process) 0))
                    ((symbol-function 'tuned-upgrade--installed-version)
                     (lambda () "1.2.3"))
                    ((symbol-function 'tuned-spinner-mode-line-stop)
                     (lambda (text) (setq stopped text)))
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (tuned-upgrade--finish buffer process))
          (should-not tuned-upgrade--process)
          (should (equal stopped "upgraded to 1.2.3"))
          (should (string-match-p "restart Emacs" (car messages))))
      (kill-buffer buffer))))

(ert-deftest tuned-upgrade-finish-reports-a-failure ()
  "A non-zero exit keeps the reason, messages the monitor and names rollback."
  (let ((buffer (generate-new-buffer " *tuned-upgrade-finish*"))
        (stopped nil)
        (messages nil)
        (process (point-marker)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-async-exit-code)
                     (lambda (_process) 3))
                    ((symbol-function 'tuned-spinner-mode-line-stop)
                     (lambda (text) (setq stopped text)))
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (tuned-upgrade--finish buffer process))
          (should (string-match-p "failed (exit 3)" stopped))
          (should (string-match-p "tuned rollback" (car messages))))
      (kill-buffer buffer))))

(ert-deftest tuned-upgrade-refuses-a-second-run ()
  "A live child means the first update is still running."
  (let ((tuned-upgrade--process 'running))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tuned-async-start)
               (lambda (&rest _args) (ert-fail "no second child expected"))))
      (should-error (tuned-upgrade) :type 'user-error))))

(ert-deftest tuned-upgrade-starts-the-updater-with-this-profile ()
  "The monitor, the child command and the job carry the pinned environment."
  (let ((buffer (get-buffer-create tuned-upgrade-buffer-name))
        (process (point-marker))
        (started nil)
        (child-environment nil)
        (registered nil)
        (spinner nil)
        (displayed nil))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-upgrade--bash) (lambda () "/bin/bash"))
                  ((symbol-function 'tuned-upgrade--dotfiles)
                   (lambda () "/fake/dotfiles"))
                  ((symbol-function 'tuned-upgrade--environment)
                   (lambda (_bash) '("PINNED=1")))
                  ((symbol-function 'tuned-windows-display-buffer)
                   (lambda (value) (setq displayed value)))
                  ((symbol-function 'tuned-spinner-mode-line-start)
                   (lambda (text) (setq spinner text)))
                  ((symbol-function 'tuned-async-own) (lambda (proc _buffer) proc))
                  ((symbol-function 'tuned-async-on-output)
                   (lambda (proc _function) proc))
                  ((symbol-function 'tuned-async-on-exit)
                   (lambda (proc _function) proc))
                  ((symbol-function 'tuned-async-start)
                   (lambda (command &rest args)
                     (setq started (cons command args)
                           child-environment process-environment)
                     process))
                  ((symbol-function 'tuned-jobs-register)
                   (lambda (&rest plist) (setq registered plist))))
          (should (eq (tuned-upgrade) process)))
      (kill-buffer buffer))
    (should (equal (car started)
                   (list "/bin/bash" (tuned-upgrade--script) "upgrade")))
    (should (equal child-environment '("PINNED=1")))
    (should (eq displayed buffer))
    (should (equal spinner "upgrading tuned-emacs"))
    (should (eq (plist-get registered :process) process))
    (should (eq (plist-get registered :resource) 'tuned-upgrade))))

(provide 'tuned-upgrade-tests)
;;; tuned-upgrade-tests.el ends here
