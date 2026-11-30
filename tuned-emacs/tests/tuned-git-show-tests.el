;;; tuned-git-show-tests.el --- tests for the commit and diff renderer -*- lexical-binding: t; -*-

;; WP3 of doc/quality-test-plan.md.  These are unit tests for the text and
;; face decisions; the process and slot behaviour is covered with the status
;; suite.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-git-show)

(ert-deftest tuned-git-show-splits-many-files ()
  "Each `diff --git' chunk becomes one (PATH . DIFF), spaces included."
  (let* ((text (concat
                "diff --git a/a file b/a file\n"
                "--- a/a file\n+++ b/a file\n@@ -1 +1 @@\n-old\n+new\n"
                "diff --git a/other b/other\n"
                "--- a/other\n+++ b/other\n@@ -1 +1 @@\n-x\n+y\n"))
         (files (tuned-git-show-split-files text)))
    (should (= 2 (length files)))
    (should (equal (car (nth 0 files)) "a file"))
    (should (string-prefix-p "diff --git a/a file" (cdr (nth 0 files))))
    (should (equal (car (nth 1 files)) "other"))))

(ert-deftest tuned-git-show-uses-the-rename-target ()
  "A rename chunk is keyed by the new path."
  (let* ((text (concat "diff --git a/old b/new\n"
                       "similarity index 100%\n"
                       "rename from old\n"
                       "rename to new\n"))
         (files (tuned-git-show-split-files text)))
    (should (equal (car (car files)) "new"))))

(ert-deftest tuned-git-show-inserts-a-hunk-and-returns-its-section ()
  "A hunk becomes a section with a patch and the inserted lines."
  (with-temp-buffer
    (let* ((text (concat "--- a/f\n+++ b/f\n"
                         "@@ -1 +1 @@\n-old\n+new\n"))
           (sections (tuned-git-show-insert-diff "unstaged" "f" text)))
      (should (= 1 (length sections)))
      (let ((section (car sections)))
        (should (eq (plist-get section :kind) 'hunk))
        (should (equal (plist-get section :path) "f"))
        (should (string-match-p "\\+new" (plist-get section :patch))))
      (should (string-match-p "@@ -1 \\+1 @@" (buffer-string)))
      (should (string-match-p "\\+new" (buffer-string))))))

(ert-deftest tuned-git-show-binary-diff-has-no-section ()
  "A binary diff inserts its header notes and returns no section."
  (with-temp-buffer
    (let ((sections (tuned-git-show-insert-diff
                     "staged" "img.png"
                     "diff --git a/img.png b/img.png\nBinary files differ\n")))
      (should-not sections)
      (should (string-match-p "Binary files differ" (buffer-string))))))

(ert-deftest tuned-git-show-inserts-a-commit-with-faces ()
  "A log line keeps its hash property and drops HEAD decoration."
  (with-temp-buffer
    (tuned-git-show-insert-commit
     "abc1234 (HEAD -> main, origin/main) a subject")
    (should (equal (get-text-property (point-min) 'tuned-git-status-commit)
                   "abc1234"))
    (should (string-match-p "abc1234" (buffer-string)))
    (should (string-match-p "origin/main" (buffer-string)))
    (should-not (string-match-p "HEAD ->" (buffer-string)))
    (should (string-match-p "a subject" (buffer-string)))))

(provide 'tuned-git-show-tests)
;;; tuned-git-show-tests.el ends here
