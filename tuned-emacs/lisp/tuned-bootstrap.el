;;; tuned-bootstrap.el --- install the packages the profile needs -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, packages

;;; Commentary:
;; The install path of the profile: read the archives, fetch and check the
;; packages in parallel, install whatever is left, and fetch the few packages
;; that live only in Git.  It runs before the Crafted modules load, and only
;; does network work when a selected package is missing.
;;
;; `init.el' keeps the manifest (which Crafted modules and which packages)
;; and calls `tuned-bootstrap'; this file keeps the machinery.

;;; Code:

(require 'cl-lib)
(require 'seq)

;; package.el loads only on the install path, so tell the byte compiler which
;; of its variables are special.  Without this, the `let' that turns off
;; signature checks for the last retry binds a lexical variable that
;; package.el never sees, and the retry checks signatures again.
(defvar package-alist)
(defvar package-archives)
(defvar package-archive-contents)
(defvar package-check-signature)
(defvar package-gnupghome-dir)
(defvar package-selected-packages)
(defvar package--downloads-in-progress)
(defvar package-user-dir)
(defvar tuned-progress)
(declare-function package-check-signature "package" ())
(declare-function package-import-keyring "package" (&optional file))
(declare-function package-install "package" (pkg &optional dont-select))
(declare-function package-installed-p "package" (package &optional min-version))
(declare-function package-refresh-contents "package" (&optional async))
(declare-function package-vc-install "package-vc"
                  (package &optional rev backend name))
(declare-function tuned-fetch-packages "tuned-package-fetch" (packages))
(declare-function tuned-report "tuned-core" (format-string &rest args))
(declare-function tuned-packages-drift-summary "tuned-core" (&optional drift))

(defun tuned-package-present-p (pkg)
  "Non-nil when PKG is activated or built-in.
Checks `package-alist' and `locate-library' first so a normal start
where every package is already installed never needs to load
`package.el' and its 37 dependencies."
  (if (or (featurep 'package) (null package-alist))
      (package-installed-p pkg)
    (or (assq pkg package-alist)
        (locate-library (symbol-name pkg)))))

(defun tuned-refresh-package-keyring ()
  "Rebuild package.el's GPG home from the keyring shipped with Emacs.
A stale or corrupt `package-gnupghome-dir' makes GNU ELPA fail signature
verification, which hides GNU packages (denote, for example) from
`package-archive-contents' even after a refresh."
  (require 'package)
  (when (and package-gnupghome-dir (file-directory-p package-gnupghome-dir))
    (ignore-errors (delete-directory package-gnupghome-dir t)))
  (let ((keyring (expand-file-name "package-keyring.gpg" data-directory)))
    (when (and (package-check-signature) (file-exists-p keyring))
      (ignore-errors (package-import-keyring keyring)))))

(defun tuned-install-packages (packages)
  "Install PACKAGES one at a time, reporting each when `tuned-progress' is set.
Each package is installed the normal way, byte-compiled by `package.el'."
  (require 'package)
  (let ((total (length packages))
        (index 0))
    (when packages
      (tuned-report "installing %d package(s)" total))
    (dolist (pkg packages)
      (setq index (1+ index))
      (tuned-report "package %d/%d: %s" index total pkg)
      (condition-case err
          (unless (package-installed-p pkg)
            (package-install pkg))
        (error
         (tuned-report "package %d/%d failed: %s (%s)"
                    index total pkg (error-message-string err)))))))

(defun tuned-refresh-archives ()
  "Refresh the package archives, downloading them in parallel.
`package-refresh-contents' with ASYNC starts every archive at once.  This
waits for them and prints one dot per archive as it finishes, so progress is
visible.  An archive has finished when it is no longer in
`package--downloads-in-progress', which package.el keeps.
With TUNED_OFFLINE=1, use the cached indexes and make no request."
  (if (equal (getenv "TUNED_OFFLINE") "1")
      (message "Offline: using the cached package index")
  (let ((total (length package-archives))
        (printed 0)
        (start (float-time)))
    (cl-flet ((print-finished ()
                (let ((finished (- total (length package--downloads-in-progress))))
                  (when (and tuned-progress (> finished printed))
                    (dotimes (_ (- finished printed))
                      (external-debugging-output ?.)))
                  (setq printed (max printed finished)))))
      (package-refresh-contents t)
      (print-finished)
      (while package--downloads-in-progress
        (accept-process-output nil 0.05)
        (print-finished)))
    (when tuned-progress (external-debugging-output ?\n))
    ;; A failed download is reported by package.el in the echo area; say
    ;; which archive it was, and that the install goes on with what is cached.
    (dolist (archive package-archives)
      (let ((file (expand-file-name
                   "archive-contents"
                   (expand-file-name (concat "archives/" (car archive))
                                     package-user-dir))))
        (unless (and (file-exists-p file)
                     (time-less-p (float-time start)
                                  (float-time (file-attribute-modification-time
                                               (file-attributes file)))))
          (message "Could not refresh archive %s (%s); using its cached index, if any"
                   (car archive) (cdr archive))))))))

(defun tuned-install-missing-packages ()
  "Install the missing packages, once, with signature checks as configured.
With TUNED_ALLOW_UNSIGNED=1 the whole install runs without ELPA signature
checks, from the first refresh on, not only in the retry after a failure.
The refresh itself signals when gpg cannot verify an archive, so a retry that
starts later would never run.  Use it only where gpg is unusable, such as a
throwaway CI runner."
  (require 'package)
  (let ((package-check-signature
         (if (equal (getenv "TUNED_ALLOW_UNSIGNED") "1")
             nil
           package-check-signature)))
    (tuned-install-missing-packages--run)))

(defun tuned-install-missing-packages--run ()
  "Refresh the archives, then install what `package-selected-packages' lists.
`package-install-selected-packages' only refreshes when the archive cache is
empty.  An old cache makes package.el report a dependency as unavailable
even though the archive offers it: transient asked for compat 31.1 on a
machine whose cached index predated it.  So refresh whenever this path runs;
that is only when a package is actually missing.

When a refresh leaves packages missing, rebuild package.el's keyring and
try once more: a stale keyring makes the GNU ELPA signature check fail, so
GNU packages such as denote never enter `package-archive-contents'.  If
gpg is unusable even then, retry once without signature checks for this
session."
  (when-let* ((missing (seq-remove #'tuned-package-present-p package-selected-packages)))
    (require 'package)
    ;; Installing byte-compiles; load bytecomp now, not from inside some lexical
    ;; binding of its variables (that fails on Windows and some Linux builds).
    (require 'bytecomp)
    (tuned-report "refreshing package archives ...")
    (tuned-refresh-archives)
    ;; Parallel download and gpg check; whatever it cannot finish is left to
    ;; `tuned-install-packages' below.
    (require 'tuned-package-fetch)
    (tuned-fetch-packages (seq-remove #'package-installed-p package-selected-packages))
    (tuned-install-packages (seq-remove #'package-installed-p package-selected-packages))
    (when-let* ((still (seq-remove #'package-installed-p package-selected-packages)))
      (message "Package install incomplete (%S); rebuilding the ELPA keyring"
               still)
      (tuned-report "rebuilding the ELPA keyring")
      (tuned-refresh-package-keyring)
      (tuned-report "refreshing package archives again")
      (tuned-refresh-archives)
      (tuned-install-packages (seq-remove #'package-installed-p package-selected-packages))
      (when-let* ((still (seq-remove #'package-installed-p package-selected-packages)))
        (if (equal (getenv "TUNED_ALLOW_UNSIGNED") "1")
            ;; Explicit opt-in for machines without a usable gpg: download
            ;; over HTTPS without checking the archive signatures for this
            ;; session.
            (progn
              (message "Still missing %S; retrying without ELPA signature verification"
                       still)
              (tuned-report "retrying without signature verification")
              (let ((package-check-signature nil))
                (tuned-refresh-archives)
                (tuned-install-packages
                 (seq-remove #'package-installed-p package-selected-packages)))
              (when-let* ((still (seq-remove #'package-installed-p
                                             package-selected-packages)))
                (tuned-bootstrap--still-missing still)))
          (tuned-bootstrap--still-missing still))))))

(defun tuned-bootstrap--still-missing (still)
  "Signal the final install error for STILL, with the gpg guidance."
  (let ((unavailable (seq-remove
                      (lambda (pkg) (assoc pkg package-archive-contents))
                      still)))
    (error "Still missing after refreshing (and rebuilding the ELPA keyring): %S%s.  Check `package-archives' and gpg (`package-check-signature'); a broken GNU ELPA keyring hides its packages.  Fix gpg, or set TUNED_ALLOW_UNSIGNED=1 for one run to retry without signature checks."
           still
           (if unavailable
               (format " (not offered by any archive: %S)" unavailable)
             ""))))

(defconst tuned-vc-packages nil
  "Git packages the distribution itself needs, pinned by URL and commit.
The user folder adds its own in `tuned-user-vc-packages'.")

(defun tuned-install-vc-packages ()
  "Install the missing Git packages from the distribution and the user folder.
When that fails (no network or no git on the first run), the next start
retries; the rest of the profile still works."
  (let ((packages (append tuned-vc-packages
                          (bound-and-true-p tuned-user-vc-packages))))
    (when (seq-remove #'package-installed-p (mapcar #'car packages))
      (require 'package-vc)
      (dolist (spec packages)
        (unless (package-installed-p (car spec))
          (condition-case err
              (progn
                (package-vc-install (plist-get (cdr spec) :url)
                                    (plist-get (cdr spec) :rev)
                                    nil (car spec))
                ;; This session activated packages before the install, so put
                ;; the new one on `load-path' now.
                (package-activate-all))
            (error (message "Could not install %s: %s"
                            (car spec) (error-message-string err)))))))))

(defun tuned-bootstrap-check-lock ()
  "Report packages that differ from packages.lock, without failing startup.
package.el cannot install a version an archive no longer serves, so the
lock is checked after installation rather than enforced against the
archive.  `tuned relock' accepts the installed versions; `tuned rollback'
restores a snapshot taken before an upgrade."
  (when-let* ((summary (tuned-packages-drift-summary)))
    (message "tuned-emacs: %s" summary)
    (tuned-report "tuned-emacs: %s" summary)))

(defun tuned-bootstrap ()
  "Install the packages the profile selects, before any module needs them."
  (tuned-install-missing-packages)
  (tuned-install-vc-packages)
  (tuned-bootstrap-check-lock))

(provide 'tuned-bootstrap)
;;; tuned-bootstrap.el ends here
