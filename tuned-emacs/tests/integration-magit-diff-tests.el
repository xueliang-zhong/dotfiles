;;; integration-magit-diff-tests.el --- C7 file-list reference -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  The hunk-level Magit comparison is
;; still open; C7.1 here compares the tuned file lists with git porcelain v2.

;;; Code:

(require 'ert)
(require 'seq)
(require 'tuned-git-core)
(require 'tuned-git-test-kit)

(ert-deftest tuned-integration-c7.1-untracked-list-matches-porcelain ()
  "The untracked paths in the tuned parser match porcelain v2."
  (let ((repo (tuned-git-test-repo)))
    (unwind-protect
        (let* ((entries (tuned-git-core-entries
                         (tuned-git-test-output repo "status" "--porcelain=v1"
                                                "--branch" "-z")))
               (untracked (sort (mapcar #'cdr (nth 2 entries)) #'string<))
               (porcelain (tuned-git-test-porcelain repo))
               (expected (sort (mapcar #'car
                                       (seq-filter
                                        (lambda (entry)
                                          (string= (cadr entry) "??"))
                                        porcelain))
                               #'string<)))
          (should (equal untracked expected)))
      (delete-directory repo t))))


(require 'magit)
(require 'tuned-git-show)

(defun tuned-integration-magit--walk (section function)
  "Call FUNCTION on SECTION and each of its children."
  (funcall function section)
  (mapc (lambda (child) (tuned-integration-magit--walk child function))
        (oref section children)))

(defun tuned-integration-magit--hunks (repo)
  "Return the hunk texts Magit draws for REPO's working tree."
  (let ((buffer (magit-status-setup-buffer repo))
        hunks)
    (unwind-protect
        (with-current-buffer buffer
          (tuned-integration-magit--walk
           magit-root-section
           (lambda (section)
             (when (eq (oref section type) 'hunk)
               (push (string-trim-right
                      (buffer-substring-no-properties
                       (oref section start) (oref section end)))
                     hunks))))
          (nreverse hunks))
      (kill-buffer buffer))))

(ert-deftest tuned-integration-c7.2-hunks-match-magit ()
  "The hunks tuned-git-show draws have Magit's headers and lines."
  (let ((repo (tuned-git-test-repo-hunks)))
    (unwind-protect
        (let* ((diff (tuned-git-test-output repo "diff" "--no-color"))
               (split (tuned-git-show--split-diff diff))
               (tuned (mapcar (lambda (lines)
                                (string-trim-right
                                 (mapconcat #'identity lines "\n")))
                              (nth 1 split)))
               (magit (tuned-integration-magit--hunks repo)))
          (should tuned)
          (should (equal tuned magit)))
      (delete-directory repo t))))


(require 'tuned-async-test-kit)
(require 'tuned-git-status)
(require 'tuned-async)

(defun tuned-integration-magit--copy (repo)
  "Return a copy of REPO, including its .git directory."
  (let ((copy (make-temp-file "tuned-git-copy-" t)))
    (copy-directory repo copy nil t)
    copy))

(defun tuned-integration-magit--tuned-status (repo)
  "Open the tuned status buffer for REPO and return it."
  (let ((default-directory repo))
    (tuned-git-status t))
  (get-buffer (format "*git-status: %s*"
                      (file-name-nondirectory (directory-file-name repo)))))

(defun tuned-integration-magit--match-p (section needle)
  "Return non-nil when SECTION's patch contains NEEDLE."
  (or (null needle)
      (string-match-p (regexp-quote needle)
                      (or (plist-get section :patch) ""))))

(defun tuned-integration-magit--tuned-hunk (repo status &optional needle)
  "Return the tuned STATUS hunk in REPO whose patch contains NEEDLE."
  (let ((buffer (tuned-integration-magit--tuned-status repo)))
    (tuned-async-test-wait-until
     (lambda ()
       (with-current-buffer buffer
         (seq-some (lambda (section)
                     (and (eq (plist-get section :kind) 'hunk)
                          (eq (plist-get section :status) status)
                          (tuned-integration-magit--match-p section needle)))
                   tuned-git-status--sections)))
     15)
    (with-current-buffer buffer
      (seq-find (lambda (section)
                  (and (eq (plist-get section :kind) 'hunk)
                       (eq (plist-get section :status) status)
                       (tuned-integration-magit--match-p section needle)))
                tuned-git-status--sections))))

(defun tuned-integration-magit--tuned-do (repo status operation &optional needle)
  "Run OPERATION on the tuned STATUS hunk in REPO matching NEEDLE."
  (let ((buffer (tuned-integration-magit--tuned-status repo))
        (section (tuned-integration-magit--tuned-hunk repo status needle)))
    (with-current-buffer buffer
      (goto-char (plist-get section :heading-start))
      (funcall operation))
    (tuned-async-test-wait-until
     (lambda () (not (tuned-async-queue-busy-p
                      (tuned-git-core-queue-key repo))))
     20)))

(defun tuned-integration-magit--status-of (section)
  "Return `staged' or `unstaged' for SECTION, from its ancestors."
  (let ((current section)
        found)
    (while (and current (not found))
      (pcase (oref current type)
        ('staged (setq found 'staged))
        ('unstaged (setq found 'unstaged)))
      (setq current (oref current parent)))
    found))

(defun tuned-integration-magit--magit-hunks (repo status &optional needle)
  "Return the STATUS hunk sections of REPO's Magit buffer matching NEEDLE."
  (let ((buffer (magit-status-setup-buffer repo))
        hunks)
    (with-current-buffer buffer
      (tuned-integration-magit--walk
       magit-root-section
       (lambda (section)
         (when (and (eq (oref section type) 'hunk)
                    (eq (tuned-integration-magit--status-of section) status)
                    (or (null needle)
                        (string-match-p
                         (regexp-quote needle)
                         (buffer-substring-no-properties
                          (oref section start) (oref section end)))))
           (push section hunks)))))
    ;; Keep the buffer alive for the operation; the caller kills it.
    (cons buffer (nreverse hunks))))

(defun tuned-integration-magit--magit-do (repo status operation &optional needle)
  "Run OPERATION on the Magit STATUS hunk in REPO matching NEEDLE."
  (let* ((data (tuned-integration-magit--magit-hunks repo status needle))
         (buffer (car data))
         (section (cadr data)))
    (unless section
      (ert-fail (format "Magit has no %s hunk in %s" status repo)))
    (with-current-buffer buffer
      (goto-char (oref section content))
      (funcall operation))
    (kill-buffer buffer)))

(defun tuned-integration-magit--diffs (repo)
  "Return (UNSTAGED . STAGED) diff text for REPO."
  (cons (tuned-git-test-output repo "diff" "--no-color")
        (tuned-git-test-output repo "diff" "--cached" "--no-color")))

(ert-deftest tuned-integration-c7.3-stage-hunk-matches-magit ()
  "Staging a hunk with tuned leaves the same diff as Magit."
  (let ((source (tuned-git-test-repo-hunks))
        (a (make-temp-file "tuned-git-a-" t))
        (b (make-temp-file "tuned-git-b-" t)))
    (unwind-protect
        (progn
          (copy-directory source a nil t)
          (copy-directory source b nil t)
          (tuned-integration-magit--tuned-do a 'unstaged
                                             #'tuned-git-status-stage
                                             '"+changed 1\n")
          (tuned-integration-magit--magit-do b 'unstaged #'magit-stage
                                             '"+changed 1\n")
          (should (equal (tuned-integration-magit--diffs a)
                         (tuned-integration-magit--diffs b))))
      (dolist (repo (list source a b))
        (dolist (buffer (buffer-list))
          (when (and (buffer-live-p buffer)
                     (or (string-prefix-p "*git-status:" (buffer-name buffer))
                         (string-prefix-p "magit:" (buffer-name buffer))))
            (kill-buffer buffer)))
        (delete-directory repo t)))))


(defmacro tuned-integration-magit--with-copies (a b &rest body)
  "Bind A and B to two copies of a hunk repository, run BODY, clean up."
  `(let ((source (tuned-git-test-repo-hunks))
         (,a (make-temp-file "tuned-git-a-" t))
         (,b (make-temp-file "tuned-git-b-" t)))
     (unwind-protect
         (progn
           (copy-directory source ,a nil t)
           (copy-directory source ,b nil t)
           ,@body)
       (dolist (repo (list source ,a ,b))
         (dolist (buffer (buffer-list))
           (when (and (buffer-live-p buffer)
                      (or (string-prefix-p "*git-status:" (buffer-name buffer))
                          (string-prefix-p "magit:" (buffer-name buffer))))
             (kill-buffer buffer)))
         (delete-directory repo t)))))

(ert-deftest tuned-integration-c7.3-unstage-hunk-matches-magit ()
  "Unstaging a hunk with tuned leaves the same diff as Magit."
  (tuned-integration-magit--with-copies a b
    (dolist (repo (list a b))
      (if (eq repo a)
          (tuned-integration-magit--tuned-do repo 'unstaged
                                             #'tuned-git-status-stage
                                             '"+changed 1\n")
        (tuned-integration-magit--magit-do repo 'unstaged #'magit-stage
                                           '"+changed 1\n")))
    (tuned-integration-magit--tuned-do a 'staged #'tuned-git-status-unstage
                                       '"+changed 1\n")
    (tuned-integration-magit--magit-do b 'staged #'magit-unstage
                                       '"+changed 1\n")
    (should (equal (tuned-integration-magit--diffs a)
                   (tuned-integration-magit--diffs b)))))

(ert-deftest tuned-integration-c7.3-discard-hunk-matches-magit ()
  "Discarding a hunk with tuned leaves the same diff as Magit."
  (tuned-integration-magit--with-copies a b
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (tuned-integration-magit--tuned-do a 'unstaged
                                         #'tuned-git-status-discard
                                         '"+changed 1\n")
      (tuned-integration-magit--magit-do b 'unstaged #'magit-discard
                                         '"+changed 1\n"))
    (should (equal (tuned-integration-magit--diffs a)
                   (tuned-integration-magit--diffs b)))))

(provide 'integration-magit-diff-tests)
;;; integration-magit-diff-tests.el ends here
