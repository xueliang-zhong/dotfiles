;;; tuned-upgrade.el --- update tuned-emacs without leaving Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; `tuned-upgrade' runs the distribution's own updater, `bin/tuned upgrade',
;; in a child process: it snapshots the installed packages, pulls the
;; dotfiles, moves Crafted to the commit in crafted.lock, syncs (packages,
;; autoloads, byte code, trampolines) and relocks.  The editor keeps running;
;; its output goes to a monitor buffer with a spinner in the mode line.
;;
;; The running Emacs still holds the old Lisp and packages.  Restart it after
;; a successful upgrade (`SPC q r'); a failed one can be undone with
;; `tuned rollback'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tuned-async)
(require 'tuned-core)
(require 'tuned-spinner)
(require 'tuned-windows)

;; `tuned-jobs' loads on the first task, not at startup.
(autoload 'tuned-jobs-register "tuned-jobs" nil nil)

(defvar tuned-upgrade-buffer-name "*tuned-upgrade*"
  "Name of the buffer that shows the progress of `tuned-upgrade'.")

(defvar tuned-upgrade--process nil
  "The `tuned-upgrade' child process while it runs, else nil.")

(define-derived-mode tuned-upgrade-mode special-mode "Tuned-Upgrade"
  "Monitor of the update started by `tuned-upgrade'."
  (tuned-spinner-mode-line-install))

(defun tuned-upgrade--dotfiles ()
  "Return the dotfiles checkout that holds `tuned-root'."
  (directory-file-name
   (file-name-directory (directory-file-name tuned-root))))

(defun tuned-upgrade--script ()
  "Return the path of the CLI inside this checkout."
  (expand-file-name "bin/tuned" tuned-root))

(defun tuned-upgrade--emacs ()
  "Return the executable of the Emacs that runs this command."
  (expand-file-name invocation-name invocation-directory))

(defun tuned-upgrade--bash ()
  "Return a bash that can run `bin/tuned'.
On Windows a GUI-started Emacs usually has Git's `cmd' folder on PATH but
not its `bin' or `usr/bin', so also look beside the git that is on PATH."
  (let* ((git (executable-find "git"))
         (bindir (and git (file-name-directory git)))
         (root (and bindir
                    (file-name-directory (directory-file-name bindir))))
         (candidates
          (delq nil
                (list (executable-find "bash")
                      (and root (expand-file-name "bin/bash.exe" root))
                      (and root (expand-file-name "usr/bin/bash.exe" root))))))
    (or (seq-find #'file-executable-p candidates)
        (user-error
         "bash not found; install Git Bash (Windows) or bash and put it on PATH"))))

(defun tuned-upgrade--extra-path (bash)
  "Return directories that hold the Unix tools `bin/tuned' needs.
Git for Windows keeps them outside the PATH a GUI Emacs usually sees."
  (when (memq system-type '(windows-nt cygwin))
    (let* ((bindir (directory-file-name (file-name-directory bash)))
           (root (file-name-directory bindir)))
      (seq-filter #'file-directory-p
                  (list bindir (expand-file-name "usr/bin" root))))))

(defun tuned-upgrade--environment (bash)
  "Return `process-environment' for the updater, run by BASH.
The running profile, this Emacs and the checkout are pinned, so the child
updates what this Emacs will load after a restart, not another profile."
  (let* ((extra (tuned-upgrade--extra-path bash))
         (path (and extra
                    (concat (mapconcat #'identity extra path-separator)
                            path-separator
                            (or (getenv "PATH") ""))))
         (keys (if path
                   '("EMACS" "DOTFILES" "PROFILE_DIR" "PATH")
                 '("EMACS" "DOTFILES" "PROFILE_DIR")))
         (clean (seq-remove
                 (lambda (entry)
                   (seq-some (lambda (key)
                               (string-prefix-p (concat key "=") entry))
                             keys))
                 process-environment)))
    (append
     (list (concat "EMACS=" (tuned-upgrade--emacs))
           (concat "DOTFILES=" (tuned-upgrade--dotfiles))
           (concat "PROFILE_DIR=" (directory-file-name user-emacs-directory)))
     (when path (list (concat "PATH=" path)))
     clean)))

(defun tuned-upgrade--command (bash)
  "Return the child command that BASH runs."
  (list bash (tuned-upgrade--script) "upgrade"))

(defun tuned-upgrade--installed-version ()
  "Return the VERSION in the checkout, or nil when it cannot be read."
  (let ((file (expand-file-name "VERSION" tuned-root)))
    (when (file-readable-p file)
      (string-trim
       (with-temp-buffer
         (insert-file-contents file)
         (buffer-string))))))

(defun tuned-upgrade--append (buffer text)
  "Append TEXT to BUFFER, keeping the end of the buffer in view."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (at-end (= (point) (point-max))))
        (save-excursion
          (goto-char (point-max))
          (insert text))
        (when at-end (goto-char (point-max)))))))

(defun tuned-upgrade--finish (buffer process)
  "Stop the spinner in BUFFER and report how the updater of PROCESS ended."
  (setq tuned-upgrade--process nil)
  (let ((code (tuned-async-exit-code process)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (if (eql code 0)
            (let ((version (tuned-upgrade--installed-version)))
              (tuned-spinner-mode-line-stop
               (if version (format "upgraded to %s" version) "upgraded"))
              (message "tuned-emacs%s upgraded; restart Emacs (SPC q r) to load it"
                       (if version (concat " " version) "")))
          (tuned-spinner-mode-line-stop
           (format "upgrade failed (exit %s)" code))
          (message "Upgrade failed; see %s. If packages changed, `tuned rollback' restores them"
                   tuned-upgrade-buffer-name))))))

;;;###autoload
(defun tuned-upgrade ()
  "Update tuned-emacs from its dotfiles checkout, without blocking Emacs.
The child runs `bin/tuned upgrade': it snapshots the installed packages,
pulls the dotfiles, moves Crafted to the commit in crafted.lock, syncs
(packages, autoloads, byte code, trampolines) and relocks.  Progress is
shown in `tuned-upgrade-buffer-name' and in `tuned-jobs'.

The running Emacs keeps the old code and packages; restart it afterwards
with `SPC q r'.  On Windows this needs Git Bash, which the command looks for
beside the git on PATH.  A failed upgrade can be undone with `tuned rollback'."
  (interactive)
  (when (process-live-p tuned-upgrade--process)
    (user-error "An upgrade is already running; see %s"
                tuned-upgrade-buffer-name))
  (let* ((bash (tuned-upgrade--bash))
         (script (tuned-upgrade--script)))
    (unless (file-readable-p script)
      (user-error "No updater at %s" script))
    (let ((buffer (get-buffer-create tuned-upgrade-buffer-name))
          (command (tuned-upgrade--command bash))
          (process-environment (tuned-upgrade--environment bash)))
      (with-current-buffer buffer
        (tuned-upgrade-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "Upgrading tuned-emacs from %s\n\n"
                          (tuned-upgrade--dotfiles)))))
      ;; The monitor is not a respected role, so it reuses a free window but
      ;; never the Git status, Dired, tagbar or eshell window.
      (tuned-windows-display-buffer buffer)
      (let ((process (tuned-async-start
                      command
                      :name "tuned-upgrade"
                      :directory (tuned-upgrade--dotfiles)
                      :keep-input nil)))
        (setq tuned-upgrade--process process)
        (with-current-buffer buffer
          (tuned-spinner-mode-line-start "upgrading tuned-emacs"))
        (thread-first
          process
          (tuned-async-own buffer)
          (tuned-async-on-output
           (lambda (_process chunk)
             (tuned-upgrade--append buffer chunk)))
          (tuned-async-on-exit
           (lambda (proc)
             (tuned-upgrade--finish buffer proc))))
        (tuned-jobs-register
         :kind 'operation
         :resource 'tuned-upgrade
         :label "Upgrade tuned-emacs"
         :process process
         :log buffer
         :command command
         :cancel (lambda () (tuned-async-interrupt process)))
        process))))

(provide 'tuned-upgrade)
;;; tuned-upgrade.el ends here
