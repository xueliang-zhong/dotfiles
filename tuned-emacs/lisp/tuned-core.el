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

;; package.el is not loaded on a normal start until a package is missing.
;; These declarations let the helpers below read its data without loading it.
(defvar package-alist)
(defvar package-selected-packages)
(declare-function package-desc-version "package" (desc))
(declare-function package-version-join "package" (version))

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

(defun tuned-author-config-enabled-p ()
  "Non-nil when configs/xueliang-*.el should stand in for a user folder.
The profile stub is authoritative.  The environment is a fallback for
`just emacs-try' and the other just recipes, which set
TUNED_AUTHOR_CONFIG=1: a profile stub rewritten without the author setting
must not silently fall back to the blank user-folder defaults (and lose the
author's font and theme)."
  (or tuned-load-author-config
      (member (getenv "TUNED_AUTHOR_CONFIG") '("1" "true" "yes"))
      (member (getenv "TUNED_EXAMPLE") '("1" "true" "yes"))))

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
  (if (tuned-author-config-enabled-p)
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

;; ============================================================
;; Fault isolation
;; ============================================================
;; init.el loads the distribution one step at a time.  A broken module or a
;; user file must not stop the rest of the profile from loading: `init.el'
;; wraps each step in one of the functions below, which record the error and
;; let startup continue.  `tuned-doctor' reports what failed.

(defvar tuned-load-failures nil
  "Load steps that failed during this session, newest first.
Each entry is a plist with :label (a string), :error (the message) and
:time (a float).  See `tuned-load-module', `tuned-load-file' and
`tuned-protect'.")

(defun tuned--record-load-failure (label err)
  "Record that LABEL failed with ERR, message it, and return nil."
  (let ((entry (list :label (if (stringp label) label (format "%s" label))
                     :error (error-message-string err)
                     :time (float-time))))
    (push entry tuned-load-failures)
    (message "tuned-emacs: %s failed: %s"
             (plist-get entry :label) (plist-get entry :error))
    nil))

(defun tuned-load-module (feature &optional label)
  "Require FEATURE, recording an error instead of signalling it.
LABEL names the step in the report; it defaults to FEATURE's name.  This is
`require' with `condition-case' around it, so a broken module leaves the
rest of `init.el' working.  Return non-nil when FEATURE is available."
  (condition-case err
      (progn (require feature) t)
    (error (tuned--record-load-failure (or label (symbol-name feature)) err))))

(defun tuned-load-file (file &optional label)
  "Load FILE, recording an error instead of signalling it.
LABEL names the step in the report; it defaults to FILE's name.  A missing
FILE is not an error, as with `load' and NOERROR.  Return non-nil when FILE
loaded."
  (condition-case err
      ;; Prefer the newer of FILE and its .elc: an edited source must never
      ;; lose to a stale byte-compiled copy.
      (let ((load-prefer-newer t))
        (load file nil t)
        t)
    (error (tuned--record-load-failure
            (or label (file-name-nondirectory file)) err))))

(defun tuned-protect (label function)
  "Call FUNCTION with no arguments, recording an error instead of signalling.
LABEL names the step in the report.  Return non-nil when FUNCTION returned
normally.  Use it for init steps that are calls rather than loads, such as
package installation or enabling a mode."
  (condition-case err
      (progn (funcall function) t)
    (error (tuned--record-load-failure label err))))

(defun tuned-load-failures-summary ()
  "Return a one-line summary of `tuned-load-failures', or nil when none."
  (when tuned-load-failures
    (format "%d load step(s) failed (%s); run M-x tuned-doctor"
            (length tuned-load-failures)
            (mapconcat (lambda (failure) (plist-get failure :label))
                       (reverse tuned-load-failures) ", "))))

(defun tuned-report-load-failures ()
  "Message a summary of the load steps that failed, if any."
  (when-let* ((summary (tuned-load-failures-summary)))
    (message "tuned-emacs: %s" summary)
    (tuned-report "tuned-emacs: %s" summary)))

;; ============================================================
;; packages.lock
;; ============================================================
;; The lock file lives in the distribution (tuned-emacs/packages.lock) and is
;; the versions the setup expects.  A profile copy is still read when the
;; checkout has no lock, so an older profile keeps working.  package.el
;; cannot install a version an archive no longer serves, so the lock is a
;; drift check rather than a pin: `tuned relock' accepts the installed
;; versions, and `tuned rollback' restores a snapshot of the packages.

(defun tuned-packages-lock-file ()
  "Return the packages.lock in use, or nil when there is none.
The distribution's lock wins; the profile's copy is the fallback."
  (let ((repo (expand-file-name "packages.lock" tuned-root))
        (profile (and (boundp 'user-emacs-directory)
                      (expand-file-name "packages.lock" user-emacs-directory))))
    (cond ((file-regular-p repo) repo)
          ((and profile (file-regular-p profile)) profile))))

;; A line is `NAME VERSION' or `NAME VERSION EMACS-MAJOR'.  The third field
;; scopes the line to one Emacs major version: lua-mode is built into Emacs
;; 31 and comes from the archive on Emacs 30, and dependencies differ between
;; the two.  A line without it applies to every version.

(defun tuned-packages-lock--parse (file)
  "Return every line of FILE as (PACKAGE VERSION MAJOR), MAJOR nil if unscoped.
Blank lines and lines that do not hold two or three fields are ignored."
  (when (and file (file-regular-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let (lines)
        ;; Accept a CRLF checkout: the \r belongs to the line ending, not
        ;; to the version, or every package would look drifted on Windows.
        (while (re-search-forward
                "^\\([^ \t\r\n]+\\)[ \t]+\\([^ \t\r\n]+\\)\\(?:[ \t]+\\([0-9]+\\)\\)?\r?$"
                nil t)
          (push (list (match-string 1) (match-string 2)
                      (and (match-string 3) (string-to-number (match-string 3))))
                lines))
        (nreverse lines)))))

(defun tuned-read-packages-lock (&optional file)
  "Return FILE as an alist of (PACKAGE . VERSION) for this Emacs, or nil.
FILE defaults to `tuned-packages-lock-file'.  Only the lines that apply to
the running Emacs major version are returned: unscoped lines and lines whose
third field is this version."
  (let ((file (or file (tuned-packages-lock-file))))
    (delq nil
          (mapcar (lambda (line)
                    (when (or (null (nth 2 line))
                              (eql (nth 2 line) emacs-major-version))
                      (cons (intern (nth 0 line)) (nth 1 line))))
                  (tuned-packages-lock--parse file)))))

(defun tuned-package-builtin-p (pkg)
  "Non-nil when PKG is built into this Emacs, so no archive installs it.
Such a package has no entry in `package-alist' and its library is not in the
user's package folder."
  (and (not (assq pkg package-alist))
       (let ((library (locate-library (symbol-name pkg)))
             (user (bound-and-true-p package-user-dir)))
         (and library
              (not (and user
                        (string-prefix-p (expand-file-name user)
                                         (expand-file-name library))))))))

(defun tuned-package-installed-version (pkg)
  "Return the installed version of PKG as a string, or nil.
Reads `package-alist' without loading package.el."
  (when (and (boundp 'package-alist) package-alist
             (fboundp 'package-desc-version)
             (fboundp 'package-version-join))
    (let ((desc (cadr (assq pkg package-alist))))
      (when desc
        (package-version-join (package-desc-version desc))))))

(defun tuned-packages-drift (&optional lock)
  "Return the ways the installed packages differ from LOCK for this Emacs.
LOCK defaults to `tuned-packages-lock-file'.  Each entry is a plist with
:package, :locked, :installed and :kind:
  `unlocked'  a selected package the archive installed, with no lock line
              for this Emacs: a new package, not reviewed; a failure;
  `version'   installed at a version other than the one locked: the archive
              has moved on; a warning;
  `absent'    locked, but not installed here; a warning.
A package built into this Emacs is skipped: no archive installs it."
  (let* ((entries (tuned-read-packages-lock lock))
         (locked (mapcar #'car entries))
         (drift nil))
    (dolist (entry entries)
      (let ((pkg (car entry))
            (want (cdr entry)))
        (unless (tuned-package-builtin-p pkg)
          (let ((installed (tuned-package-installed-version pkg)))
            (unless (equal want installed)
              (push (list :package pkg :locked want :installed installed
                          :kind (if installed 'version 'absent))
                    drift))))))
    (when entries
      (dolist (pkg (bound-and-true-p package-selected-packages))
        (unless (or (memq pkg locked) (tuned-package-builtin-p pkg))
          (when-let* ((installed (tuned-package-installed-version pkg)))
            (push (list :package pkg :locked nil :installed installed
                        :kind 'unlocked)
                  drift)))))
    (nreverse drift)))

(defun tuned-packages-drift-summary (&optional drift)
  "Return one line describing DRIFT, or nil when there is none.
DRIFT defaults to `tuned-packages-drift'."
  (let ((drift (or drift (tuned-packages-drift))))
    (when drift
      (format "%d package(s) differ from packages.lock (%s); run M-x tuned-doctor or `tuned relock'"
              (length drift)
              (mapconcat (lambda (item)
                           (format "%s %s -> %s"
                                   (plist-get item :package)
                                   (or (plist-get item :locked) "unlocked")
                                   (or (plist-get item :installed) "missing")))
                         (seq-take drift 3) ", ")))))

(defun tuned-packages-lock-contents (&optional existing)
  "Return the packages.lock text for the installed selected packages.
Each line is scoped to this Emacs major version.  The lines of EXISTING, a
lock file, that belong to other major versions are kept, so relocking on one
Emacs does not erase what another Emacs recorded.  Unscoped lines of
EXISTING are replaced by the scoped ones written here."
  (let ((mine (format "%d" emacs-major-version))
        (kept (delq nil
                    (mapcar (lambda (line)
                              (when (and (nth 2 line)
                                         (not (eql (nth 2 line)
                                                   emacs-major-version)))
                                (format "%s %s %d" (nth 0 line) (nth 1 line)
                                        (nth 2 line))))
                            (tuned-packages-lock--parse existing))))
        (lines nil))
    (dolist (pkg (sort (copy-sequence package-selected-packages) #'string<))
      (when-let* ((version (tuned-package-installed-version pkg)))
        (push (format "%s %s %s" pkg version mine) lines)))
    (concat (mapconcat #'identity
                       (sort (append lines kept) #'string<)
                       "\n")
            "\n")))

(defun tuned-write-packages-lock (&optional file)
  "Write the installed package versions to FILE.
Without FILE, write the profile's packages.lock and the distribution's
packages.lock, so a fresh checkout records what it installed.  Return the
files written.  A file that cannot be written is reported, not fatal, as a
read-only checkout can still use the profile copy."
  (require 'package)
  (let* ((profile (and (boundp 'user-emacs-directory)
                       (expand-file-name "packages.lock" user-emacs-directory)))
         (repo (expand-file-name "packages.lock" tuned-root))
         (files (if file (list file) (delete-dups (list profile repo))))
         written)
    (dolist (target files)
      (when target
        (condition-case err
            (progn
              (with-temp-file target
                (insert (tuned-packages-lock-contents target)))
              (push target written))
          (error (message "Could not write %s: %s"
                          target (error-message-string err))))))
    (unless written
      (error "Could not write packages.lock"))
    (dolist (target (nreverse written))
      (message "Wrote %s" target))
    (nreverse written)))

(defun tuned-check-packages-lock (&optional strict)
  "Report drift against packages.lock, and signal when STRICT.
The message names `tuned relock' to accept the installed versions.  This is
the check `tuned sync' runs after installing packages."
  (if-let* ((summary (tuned-packages-drift-summary)))
      (progn
        (message "tuned-emacs: %s" summary)
        (when strict
          (error "%s" summary)))
    (message "packages.lock matches the installed packages")))

(provide 'tuned-core)
;;; tuned-core.el ends here
