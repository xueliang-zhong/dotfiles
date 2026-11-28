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

(defvar tuned-load-author-config
  ;; A profile stub written before the rename sets `tuned-load-example'.
  (and (boundp 'tuned-load-example) (symbol-value 'tuned-load-example))
  "Non-nil uses the author's configuration in configs/ instead of a user folder.
The profile stub sets it when the profile was installed with
TUNED_AUTHOR_CONFIG=1.  `tuned install' rewrites an old stub.")

;; configs/ holds the blank starting point (config.el, packages.el), which
;; `tuned install' copies into a new user folder, and the author's files with
;; the same names behind a prefix (xueliang-config.el, xueliang-packages.el).
;; local.el has no stand-in: the author's machine paths are set in
;; configs/xueliang-config.el.
(defconst tuned-author-prefix "xueliang-"
  "Prefix of the author's files in configs/.
With `tuned-load-author-config', NAME in the user folder is
configs/PREFIXNAME.")

(defun tuned-user-folder ()
  "Return (SOURCE . DIR) for the user folder in use, or nil.
SOURCE is `author' when `tuned-load-author-config' is set, else the first
of `stub', `environment', `xdg' or `home' whose folder exists."
  (if tuned-load-author-config
      (cons 'author (expand-file-name "configs/" tuned-root))
    (tuned-user-folder--lookup)))

(defun tuned-user-folder--lookup ()
  "Return (SOURCE . DIR) for the first user folder that exists, or nil."
  (let* ((xdg (or (getenv "XDG_CONFIG_HOME")
                  (expand-file-name "~/.config")))
         ;; An empty variable means unset; "" would expand to the current
         ;; directory and pick up whatever config.el lies there.
         (environment (let ((dir (getenv "TUNED_EMACS_USER_DIR")))
                        (and dir (not (string-empty-p dir)) dir)))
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
  "Return the absolute path of NAME in the user folder, or nil.
In configs/, NAME is the author's file `tuned-author-prefix'NAME, or nil
when there is no such file."
  (when-let* ((user (tuned-user-folder)))
    (if (eq (car user) 'author)
        (let ((file (expand-file-name (concat tuned-author-prefix name)
                                      (cdr user))))
          (and (file-exists-p file) file))
      (expand-file-name name (cdr user)))))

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
