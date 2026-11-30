;;; tuned-system-kit.el --- drive a private Emacs daemon -*- lexical-binding: t; -*-

;; P1 of doc/integration-test-plan.md.  The kit runs in the batch test
;; runner and controls the daemon through Emacs's server protocol.  It never
;; adds a hook or advice to `lisp/`.

;;; Code:

(require 'ert)
(require 'server)
(require 'seq)
(require 'subr-x)
(require 'tuned-async-test-kit)

(defvar tuned-system--counter 0)

(defvar tuned-system--tests-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The tests folder, for loading kits into the daemon.")

(defun tuned-system--emacs ()
  (expand-file-name invocation-name invocation-directory))

(defun tuned-system--profile ()
  (or (getenv "TUNED_SYSTEM_PROFILE")
      (error "TUNED_SYSTEM_PROFILE is not set; run through tuned test --system")))

(defun tuned-system--server-dir (handle)
  (expand-file-name "server/" (plist-get handle :dir)))

(defun tuned-system-eval (handle form)
  "Evaluate FORM in HANDLE's daemon and return its value."
  (let ((server-socket-dir (tuned-system--server-dir handle)))
    (condition-case err
        (server-eval-at (plist-get handle :name) form)
      (error (ert-fail (format "daemon eval failed: %s\n%s"
                               (error-message-string err) form))))))

(defun tuned-system-wait-until (handle form &optional seconds)
  "Poll FORM in HANDLE until non-nil, or fail after SECONDS."
  (let ((deadline (+ (float-time) (or seconds 10)))
        value)
    (while (and (not (setq value (ignore-errors
                                   (tuned-system-eval handle form))))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless value
      (ert-fail (format "daemon wait timed out: %S" form)))
    value))

(defun tuned-system-start (&rest args)
  "Start a private daemon on the test profile and return its handle.
ARGS may give :timeout; the profile is TUNED_SYSTEM_PROFILE."
  (let* ((name (format "t%04d" (cl-incf tuned-system--counter)))
         ;; Unix socket paths are short on macOS; keep this outside the
         ;; long private TMPDIR but delete it in `tuned-system-stop'.
         (dir (let ((temporary-file-directory "/tmp/"))
                (make-temp-file "ts-" t)))
         (socket (expand-file-name "server/" dir))
         (log (expand-file-name "daemon.log" dir))
         (process (let ((default-directory temporary-file-directory))
                    (make-process
                     :name name
                     :buffer (get-buffer-create log)
                     :command
                     (append
                      (list (tuned-system--emacs)
                            "--init-directory" (tuned-system--profile)
                            "--eval" (format "(setq server-socket-dir %S)" socket))
                      (mapcan (lambda (form)
                                (list "--eval" (prin1-to-string form)))
                              (plist-get args :before-init))
                      (list (format "--fg-daemon=%s" name)))
                     :noquery t)))
         (handle (list :name name :dir dir :process process :socket socket)))
    (let ((deadline (+ (float-time) (or (plist-get args :timeout) 30))))
      (while (and (not (file-exists-p (expand-file-name name socket)))
                  (< (float-time) deadline)
                  (process-live-p process))
        (accept-process-output nil 0.05))
      (unless (and (file-exists-p (expand-file-name name socket))
                   (process-live-p process))
        (ert-fail (format "daemon did not start:\n%s"
                          (with-current-buffer (process-buffer process)
                            (buffer-string))))))
    (tuned-system-wait-until handle '(boundp 'after-init-time) 30)
    (tuned-system-eval
     handle
     `(progn
        (setq debug-on-event 'sigusr2
              debugger
              (lambda (&rest _)
                (with-temp-file ,(expand-file-name "hang-backtrace.txt" dir)
                  (insert (format "%S\n" (backtrace-frames))))))
        nil))
    (when (plist-get args :strict)
      (tuned-system-eval
       handle
       `(progn
          (add-to-list 'load-path ,tuned-system--tests-directory)
          (require 'tuned-strict-kit)
          (tuned-strict-install)
          nil)))
    handle))

(defun tuned-system-stop (handle)
  "Stop HANDLE's daemon and delete its folder."
  (ignore-errors (tuned-system-eval handle '(kill-emacs 0)))
  (let ((process (plist-get handle :process))
        (deadline (+ (float-time) 10)))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (when (process-live-p process) (delete-process process)))
  (ignore-errors (delete-directory (plist-get handle :dir) t)))

(defmacro tuned-system-with-emacs (spec &rest body)
  "Start a daemon for SPEC, bind its handle and run BODY."
  (declare (indent 1))
  `(let ((,(car spec) (tuned-system-start ,@(cdr spec))))
     (unwind-protect
         (progn ,@body)
       (tuned-system-stop ,(car spec)))))

(defun tuned-system-keys (handle keys &optional buffer)
  "Press KEYS in HANDLE; optionally select BUFFER first."
  (tuned-system-eval
   handle
   (if buffer
       `(progn (pop-to-buffer ,buffer) (execute-kbd-macro (kbd ,keys)))
     `(execute-kbd-macro (kbd ,keys)))))

(defun tuned-system-messages (handle)
  "Return the daemon's *Messages* text."
  (tuned-system-eval handle
                     '(with-current-buffer "*Messages*" (buffer-string))))

(defun tuned-system-problems (handle)
  "Return suspicious *Messages* and *Warnings* lines."
  (tuned-system-eval
   handle
   '(let (lines)
      (dolist (name '("*Messages*" "*Warnings*"))
        (when (get-buffer name)
          (with-current-buffer name
            (dolist (line (split-string (buffer-string) "\n"))
              (when (string-match-p
                     "\\`\\(?:Error\\|error\\|Warning\\|warning\\|tuned-async:.*failed\\|failed:\\)"
                     line)
                (push line lines))))))
      (nreverse lines))))


(defun tuned-system-restart (handle)
  "Stop HANDLE's daemon and start a new one on the same profile.
The profile, its files and its saved state stay in place."
  (tuned-system-stop handle)
  (tuned-system-start))

(defun tuned-system-blank-profile (user-dir &optional source)
  "Make a blank-configuration profile for USER-DIR.
SOURCE defaults to the profile in TUNED_SYSTEM_PROFILE.  The copy
symlinks the package folders and rewrites init.el to load USER-DIR
instead of the author's configuration.  Return the new directory."
  (let* ((source (or source (tuned-system--profile)))
         (directory (make-temp-file "tuned-blank-profile-" t)))
    (dolist (name '("early-init.el" "init.el" "custom.el"))
      (let ((file (expand-file-name name source)))
        (when (file-readable-p file)
          (copy-file file (expand-file-name name directory) t))))
    (dolist (entry (directory-files source t "\\`\\(?:elpa-\\|eln-cache\\|tree-sitter\\)"))
      (make-symbolic-link entry
                          (expand-file-name (file-name-nondirectory entry)
                                            directory)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "init.el" directory))
      (goto-char (point-min))
      (when (re-search-forward "^(setq tuned-load-author-config t)" nil t)
        (replace-match "(setq tuned-load-author-config nil)"))
      ;; A stub may already name a user folder; replace it.
      (goto-char (point-min))
      (when (re-search-forward "^(defvar tuned-user-dir [^\n]*)\n" nil t)
        (replace-match ""))
      (goto-char (point-max))
      (insert (format "\n(defvar tuned-user-dir \"%s/\")\n"
                      (directory-file-name user-dir)))
      (write-region (point-min) (point-max)
                    (expand-file-name "init.el" directory)))
    directory))

(provide 'tuned-system-kit)
;;; tuned-system-kit.el ends here
