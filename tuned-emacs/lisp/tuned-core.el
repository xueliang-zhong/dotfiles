;;; tuned-core.el --- what tuned-emacs knows about itself -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools

;;; Commentary:
;; Version, paths and progress reporting.  init.el loads this before any
;; other module, so later files do not build the distribution paths by hand.

;;; Code:

(require 'seq)
(require 'subr-x)

(defconst tuned-root
  (file-name-as-directory
   (if (and (boundp 'tuned-dotfiles) tuned-dotfiles)
       (expand-file-name "tuned-emacs" tuned-dotfiles)
     ;; Loaded on its own (tests, byte-compiling): the file is in lisp/.
     (expand-file-name ".." (file-name-directory
                             (or load-file-name buffer-file-name)))))
  "The tuned-emacs directory.")

(defconst tuned-lisp-dir (expand-file-name "lisp/" tuned-root)
  "The directory holding the distribution's Lisp files.")

(defconst tuned-version
  (string-trim
   (with-temp-buffer
     (insert-file-contents (expand-file-name "VERSION" tuned-root))
     (buffer-string)))
  "Version of this tuned-emacs distribution.")

(defun tuned-version ()
  "Show the version of this tuned-emacs distribution."
  (interactive)
  (message "tuned-emacs %s" tuned-version))

(defvar tuned-user-dir nil
  "User folder from the profile stub, or nil when it is not set.")

(defvar tuned-user-packages nil
  "Extra packages from the user folder's packages.el.")

(defvar tuned-user-vc-packages nil
  "Git packages from the user folder's packages.el.")

(defun tuned-user-folder ()
  "Return (SOURCE . DIR) for the first user folder that exists, or nil.
SOURCE is `stub', `environment', `xdg' or `home'."
  (let* ((xdg (or (getenv "XDG_CONFIG_HOME")
                  (expand-file-name "~/.config")))
         (environment (getenv "TUNED_EMACS_USER_DIR"))
         (candidates
          (list (cons 'stub tuned-user-dir)
                (cons 'environment environment)
                (cons 'xdg (expand-file-name "tuned-emacs/" xdg))
                (cons 'home (expand-file-name "~/.tuned-emacs.d/")))))
    (when-let* ((candidate
                 (seq-find (lambda (candidate)
                             (let ((dir (cdr candidate)))
                               (and dir
                                    (file-directory-p (expand-file-name dir)))))
                           candidates)))
      (cons (car candidate)
            (file-name-as-directory
             (expand-file-name (cdr candidate)))))))

(defun tuned-user-file (name)
  "Return the absolute path of NAME in the user folder, or nil."
  (when-let* ((user (tuned-user-folder)))
    (expand-file-name name (cdr user))))

(defvar tuned-progress (equal (getenv "TUNED_PROGRESS") "1")
  "Non-nil when the tuned CLI asked for step-by-step progress output.")

(defun tuned-report (format-string &rest args)
  "Print a progress line when `tuned-progress' is set.
Written to stderr one character at a time: batch stdout is buffered, so
progress written to it appears only at exit.  stderr is unbuffered, so
every character appears as soon as it is written."
  (when tuned-progress
    (mapc #'external-debugging-output
          (concat (apply #'format format-string args) "\n"))))

(provide 'tuned-core)
;;; tuned-core.el ends here
