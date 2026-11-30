;;; tuned-git-test-kit.el --- shared Git fixtures for the ERT suites -*- lexical-binding: t; -*-

;; WP1a of doc/quality-test-plan.md.  Every Git suite uses these helpers so
;; a repository, a remote pair and the porcelain parser exist once.  The
;; helpers run git with a neutral environment: the user's configuration,
;; hooks and signing settings cannot change a test.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)

(defun tuned-git-test--environment ()
  "Return `process-environment' with Git's user configuration disabled."
  (append '("GIT_CONFIG_GLOBAL=/dev/null"
            "GIT_CONFIG_NOSYSTEM=1"
            "GIT_TERMINAL_PROMPT=0")
          process-environment))

(defun tuned-git-test--git ()
  "Return the git executable, or signal a clear error."
  (or (executable-find "git")
      (error "git is not installed")))

(defun tuned-git-test--run (directory &rest args)
  "Run git ARGS in DIRECTORY with the test environment; return its exit code."
  (let ((process-environment (tuned-git-test--environment)))
    (apply #'call-process (tuned-git-test--git) nil nil nil
           "-C" directory
           "-c" "user.email=test@example.com"
           "-c" "user.name=Test"
           args)))

(defun tuned-git-test--run-ok (directory &rest args)
  "Run git ARGS in DIRECTORY and require a zero exit code."
  (let ((code (apply #'tuned-git-test--run directory args)))
    (unless (zerop code)
      (error "git %s failed in %s with %d" args directory code))
    code))

(cl-defun tuned-git-test-repo (&key (files 8) (modified 3) (untracked t))
  "Create a temporary Git repository and return its directory.
FILES is the number of committed files, MODIFIED how many of them are
edited in the working tree, and UNTRACKED whether to add untracked.txt."
  (let ((directory (make-temp-file "tuned-git-test-" t)))
    (tuned-git-test--run-ok directory "init" "-q")
    (dotimes (index files)
      (with-temp-file (expand-file-name (format "file-%d.txt" index) directory)
        (insert (format "line %d\n" index))))
    (tuned-git-test--run-ok directory "add" ".")
    (tuned-git-test--run-ok directory "commit" "-qm" "initial")
    (dotimes (index (min modified files))
      (with-temp-file (expand-file-name (format "file-%d.txt" index) directory)
        (insert "changed\n")))
    (when untracked
      (with-temp-file (expand-file-name "untracked.txt" directory)
        (insert "new\n")))
    directory))

(defun tuned-git-test-repo-hunks ()
  "Create a repository whose file.txt has two separate unstaged hunks."
  (let ((directory (make-temp-file "tuned-git-test-hunks-" t)))
    (tuned-git-test--run-ok directory "init" "-q")
    (with-temp-file (expand-file-name "file.txt" directory)
      (dotimes (index 20)
        (insert (format "line %d\n" index))))
    (tuned-git-test--run-ok directory "add" "file.txt")
    (tuned-git-test--run-ok directory "commit" "-qm" "initial")
    ;; Lines 1 and 18 are far enough apart to stay in separate hunks.
    (with-temp-file (expand-file-name "file.txt" directory)
      (dotimes (index 20)
        (insert (if (memq index '(1 18))
                    (format "changed %d\n" index)
                  (format "line %d\n" index)))))
    directory))

(defun tuned-git-test-repo-blame ()
  "Create a repository where file.txt spans two commits plus one edit."
  (let ((directory (make-temp-file "tuned-git-test-blame-" t)))
    (tuned-git-test--run-ok directory "init" "-q")
    (with-temp-file (expand-file-name "file.txt" directory)
      (insert "one\ntwo\nthree\nfour\n"))
    (tuned-git-test--run-ok directory "add" "file.txt")
    (tuned-git-test--run-ok directory "commit" "-qm" "initial")
    ;; A second commit owns the last two lines.
    (with-temp-file (expand-file-name "file.txt" directory)
      (insert "one\ntwo\nTHREE\nFOUR\n"))
    (tuned-git-test--run-ok directory "commit" "-qam" "second")
    ;; The first line is then edited but not committed.
    (with-temp-file (expand-file-name "file.txt" directory)
      (insert "ONE\ntwo\nTHREE\nFOUR\n"))
    directory))

(defun tuned-git-test-output (directory &rest args)
  "Run git ARGS in DIRECTORY and return its trimmed output."
  (with-temp-buffer
    (let ((code (let ((process-environment (tuned-git-test--environment)))
                  (apply #'call-process (tuned-git-test--git) nil t nil
                         "-C" directory
                         "-c" "user.email=test@example.com"
                         "-c" "user.name=Test"
                         args))))
      (should (zerop code))
      (string-trim (buffer-string)))))

(defun tuned-git-test-wait-for-status (buffer)
  "Wait until the Git status BUFFER has rendered and its queue is empty.
A file-watch refresh waits `tuned-git-status-refresh-delay' after the last
event, so a pending one counts as work: otherwise the test looks before it
has moved the buffer."
  (with-current-buffer buffer
    (let ((key (tuned-git-core-queue-key))
          (end (+ (float-time) 10)))
      (while (and (or (not buffer-read-only)
                      (tuned-async-queue-busy-p key)
                      (tuned-async-busy-p nil buffer)
                      (timerp (bound-and-true-p tuned-git-status--watch-timer)))
                  (< (float-time) end))
        (accept-process-output nil 0.05))
      (should buffer-read-only)
      (should-not (tuned-async-queue-busy-p key))
      (should-not (tuned-async-busy-p nil buffer)))))

(defun tuned-git-test-remote-with-peer ()
  "Return a plist (:repo :peer :remote); REPO tracks the bare REMOTE.
PEER commits `peer.txt' and pushes it, so REPO is one commit behind.
The caller deletes all three directories."
  (let* ((remote (make-temp-file "tuned-git-test-remote-" t))
         (repo (tuned-git-test-repo))
         (peer (make-temp-file "tuned-git-test-peer-" t))
         (branch (tuned-git-test-output repo "rev-parse" "--abbrev-ref" "HEAD")))
    (tuned-git-test--run-ok remote "init" "--bare" "-q")
    (tuned-git-test--run-ok repo "remote" "add" "origin" remote)
    (tuned-git-test--run-ok repo "push" "-q" "-u" "origin" branch)
    ;; The peer clones the remote and pushes one more commit.
    (tuned-git-test--run-ok peer "clone" "-q" remote ".")
    (with-temp-file (expand-file-name "peer.txt" peer) (insert "peer\n"))
    (tuned-git-test--run-ok peer "add" "peer.txt")
    (tuned-git-test--run-ok peer "commit" "-qm" "from the peer")
    (tuned-git-test--run-ok peer "push" "-q" "origin" branch)
    (list :repo repo :peer peer :remote remote)))

(defun tuned-git-test-porcelain (directory)
  "Return DIRECTORY's status as a list of (PATH XY) from porcelain v2.
A rename or copy entry uses its new path."
  (let* ((output (tuned-git-test-output directory "status" "--porcelain=v2" "-z"))
         (fields (split-string output "\0" t))
         entries)
    (while fields
      (let ((field (pop fields)))
        (cond
         ((string-prefix-p "1 " field)
          (let* ((parts (split-string field " " t))
                 (xy (nth 1 parts))
                 (path (mapconcat #'identity (nthcdr 8 parts) " ")))
            (push (list path xy) entries)))
         ((string-prefix-p "2 " field)
          (let* ((parts (split-string field " " t))
                 (xy (nth 1 parts))
                 (path (mapconcat #'identity (nthcdr 9 parts) " ")))
            (pop fields)                ; the original path
            (push (list path xy) entries)))
         ((string-prefix-p "u " field)
          (let* ((parts (split-string field " " t))
                 (xy (nth 1 parts))
                 (path (mapconcat #'identity (nthcdr 10 parts) " ")))
            (push (list path xy) entries)))
         ((string-prefix-p "? " field)
          (push (list (substring field 2) "??") entries))
         ((string-prefix-p "! " field)
          (push (list (substring field 2) "!!") entries)))))
    (nreverse entries)))

(defmacro tuned-git-test-with-repo (variable &rest body)
  "Bind VARIABLE to a fresh repository and delete it after BODY."
  (declare (indent 1) (debug t))
  `(let ((,variable (tuned-git-test-repo)))
     (unwind-protect
         (progn ,@body)
       (ignore-errors (delete-directory ,variable t)))))

(provide 'tuned-git-test-kit)
;;; tuned-git-test-kit.el ends here
