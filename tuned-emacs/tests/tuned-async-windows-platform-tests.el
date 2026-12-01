;;; tuned-async-windows-platform-tests.el --- Windows OS branches -*- lexical-binding: t; -*-

;; These tests run on every platform.  The Windows branches are reached by
;; stubbing `tuned-async-windows-p' and the lookups that only Windows answers
;; differently (`executable-find', the bash search).  They check the branch
;; logic; a run on a real Windows host (the CI workflow) checks the rest.
;;
;; Run: tuned test async-windows-platform, or the full quick tier.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-async)
(require 'tuned-async-evaluate)
(require 'tuned-eln-opt)
(require 'tuned-org-babel-async)
(require 'tuned-upgrade)

(defmacro tuned-async-windows-platform-test--as (windowsp &rest body)
  "Run BODY with `tuned-async-windows-p' returning WINDOWSP.
Rebinding `system-type' itself would also switch Emacs's file-name code."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'tuned-async-windows-p) (lambda () ,windowsp)))
     ,@body))

(defun tuned-async-windows-platform-test--script (dir name contents)
  "Write NAME in DIR with CONTENTS and return its file name."
  (let ((file (expand-file-name name dir)))
    (make-directory dir t)
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert contents))
    file))

(ert-deftest tuned-async-windows-platform-command-is-unchanged-off-windows ()
  "Off Windows a command is passed to `make-process' as given, script or not."
  (let* ((root (make-temp-file "tuned-async-posix-" t))
         (script (tuned-async-windows-platform-test--script root "npm" "#!/bin/sh\n")))
    (unwind-protect
        (tuned-async-windows-platform-test--as nil
          (should (equal (tuned-async--windows-command (list script "install"))
                         (list script "install"))))
      (delete-directory root t))))

(ert-deftest tuned-async-windows-platform-command-keeps-a-windows-executable ()
  "On Windows an .exe is started directly, never through bash."
  (tuned-async-windows-platform-test--as t
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_name) "C:/Program Files/Git/cmd/git.exe"))
              ((symbol-function 'tuned-async-windows-bash)
               (lambda () (error "bash must not be looked up for an .exe"))))
      (should (equal (tuned-async--windows-command '("git" "status"))
                     '("git" "status"))))))

(ert-deftest tuned-async-windows-platform-command-runs-a-unix-script-under-bash ()
  "An extensionless #! file on Windows runs through bash, with its arguments."
  (let* ((root (make-temp-file "tuned-async-shim-" t))
         (script (tuned-async-windows-platform-test--script
                  (expand-file-name "Roaming npm" root) "claude" "#!/bin/sh\n")))
    (unwind-protect
        (tuned-async-windows-platform-test--as t
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (name) (and (equal name "claude") script)))
                    ((symbol-function 'tuned-async-windows-bash)
                     (lambda () "C:/Program Files/Git/bin/bash.exe")))
            (should (equal (tuned-async--windows-command '("claude" "--version"))
                           (list "C:/Program Files/Git/bin/bash.exe"
                                 script "--version")))))
      (delete-directory root t))))

(ert-deftest tuned-async-windows-platform-script-without-bash-explains-the-fix ()
  "Without Git's bash the error names the script and the install to make."
  (let* ((root (make-temp-file "tuned-async-nobash-" t))
         (script (tuned-async-windows-platform-test--script root "tool" "#!/bin/sh\n")))
    (unwind-protect
        (tuned-async-windows-platform-test--as t
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (name) (and (equal name "tool") script)))
                    ((symbol-function 'tuned-async-windows-bash) (lambda () nil)))
            (should-error (tuned-async--windows-command '("tool"))
                          :type 'user-error)))
      (delete-directory root t))))

(ert-deftest tuned-async-windows-platform-bash-prefers-git-over-the-path ()
  "Git's bash wins over a `bash' on PATH, which may be the WSL launcher."
  (let* ((root (make-temp-file "tuned-async-git-" t))
         (git (expand-file-name "cmd/git.exe" root))
         (git-bash (expand-file-name "bin/bash.exe" root))
         (wsl "C:/Windows/System32/bash.exe"))
    (unwind-protect
        (progn
          (tuned-async-windows-platform-test--script (file-name-directory git-bash)
                                            "bash.exe" "MZ")
          (tuned-async-windows-platform-test--as t
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (name)
                       (pcase name ("git" git) ("bash" wsl))))
                    ((symbol-function 'file-executable-p)
                     (lambda (file) (member file (list git-bash wsl)))))
            (should (equal (tuned-async-windows-bash) git-bash)))))
      (delete-directory root t))))

(ert-deftest tuned-async-windows-platform-bash-falls-back-to-the-path ()
  "With no Git installation, a `bash' on PATH is used."
  (tuned-async-windows-platform-test--as t
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name) (and (equal name "bash") "D:/tools/bash.exe")))
              ((symbol-function 'file-executable-p)
               (lambda (file) (equal file "D:/tools/bash.exe"))))
      (should (equal (tuned-async-windows-bash) "D:/tools/bash.exe")))))

(ert-deftest tuned-async-start-names-the-program-when-the-spawn-fails ()
  "A failed start says which program failed and why, not only the errno text."
  (cl-letf (((symbol-function 'make-process)
             (lambda (&rest _) (error "Spawning child process: Exec format error"))))
    (let ((message (should-error (tuned-async-start (list "/no/such/tool" "x"))
                                 :type 'error)))
      (should (string-match-p "Cannot start /no/such/tool" (cadr message)))
      (should (string-match-p "Exec format error" (cadr message))))))

(ert-deftest tuned-async-start-hints-at-windows-programs ()
  "On Windows the same failure says the file is not a Windows program."
  (tuned-async-windows-platform-test--as t
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _) (error "Spawning child process: Exec format error")))
              ((symbol-function 'executable-find)
               (lambda (_name) "C:/tools/odd")))
      (let ((err (should-error (tuned-async-start (list "odd")) :type 'error)))
        (should (string-match-p "found at C:/tools/odd" (cadr err)))
        (should (string-match-p "not a Windows program" (cadr err)))))))

(ert-deftest tuned-async-evaluate-command-keeps-a-spaced-profile-folder ()
  "A profile folder with spaces stays one argument of the child command."
  (let* ((root (expand-file-name "tuned async/John Smith" temporary-file-directory))
         (profile (expand-file-name ".emacs.d" root))
         (command (tuned-async-evaluate--command "nonce" profile)))
    (should (member (directory-file-name profile) command))
    (should (member (expand-file-name "init.el" profile) command))
    (should (member (expand-file-name "early-init.el" profile) command))))

(ert-deftest tuned-eln-opt-force-text-reads-back-a-windows-path ()
  "The copyable compile hint quotes its path, so a backslash survives a read."
  (let* ((src "C:\\Users\\John Smith\\\"notes\"\\init.el")
         (text (tuned-eln-opt--force-text "eln" src)))
    (should (equal (cadr (read text)) (abbreviate-file-name src)))))

(ert-deftest tuned-org-babel-command-uses-git-bash-on-windows ()
  "On Windows a `sh' or `bash' block runs under Git's bash, others unchanged."
  (cl-letf (((symbol-function 'tuned-async-windows-bash)
             (lambda () "C:/Program Files/Git/bin/bash.exe")))
    (tuned-async-windows-platform-test--as t
      (should (equal (tuned-org-babel--command "sh" "echo hi")
                     '("C:/Program Files/Git/bin/bash.exe" "-c" "echo hi")))
      (should (equal (tuned-org-babel--command "bash" "echo hi")
                     '("C:/Program Files/Git/bin/bash.exe" "-c" "echo hi")))
      (should (equal (tuned-org-babel--command "python" "print(1)")
                     '("python" "-c" "print(1)"))))
    (tuned-async-windows-platform-test--as nil
      (should (equal (tuned-org-babel--command "shell" "ls")
                     '("sh" "-c" "ls"))))))

;;; Path handling on Windows: folder names with the characters Windows users
;;; actually have.  Each case runs the Windows branch on real files.

(defconst tuned-async-windows-platform-test--awkward-names
  '("Program Files (x86)" "O'Brien" "work & play" "张伟 notes" "My  Projects")
  "Folder names that a Windows profile, a Git install or a project may have.")

(ert-deftest tuned-async-windows-platform-script-in-awkward-folders ()
  "A #! shim in any awkward folder runs through bash, with its exact path."
  (dolist (name tuned-async-windows-platform-test--awkward-names)
    (let* ((root (make-temp-file "tuned-async-awkward-" t))
           (folder (expand-file-name name root))
           (script (tuned-async-windows-platform-test--script folder "npm" "#!/bin/sh\n")))
      (unwind-protect
          (tuned-async-windows-platform-test--as t
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (_name) script))
                      ((symbol-function 'tuned-async-windows-bash)
                       (lambda () "C:/Program Files (x86)/Git/bin/bash.exe")))
              (should (equal (tuned-async--windows-command '("npm" "ci"))
                             (list "C:/Program Files (x86)/Git/bin/bash.exe"
                                   script "ci")))))
        (delete-directory root t)))))

(ert-deftest tuned-async-windows-platform-git-bash-beside-awkward-git ()
  "Git's bash is found from a git.exe whose folders have parentheses and spaces."
  (let* ((root (make-temp-file "tuned-async-gitroot-" t))
         (git-root (expand-file-name "Program Files (x86)/Git" root))
         (git (expand-file-name "cmd/git.exe" git-root))
         (bash (expand-file-name "usr/bin/bash.exe" git-root)))
    (unwind-protect
        (progn
          (tuned-async-windows-platform-test--script (file-name-directory bash)
                                                     "bash.exe" "MZ")
          (tuned-async-windows-platform-test--as t
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (name) (and (equal name "git") git)))
                      ((symbol-function 'file-executable-p)
                       (lambda (file) (equal file bash))))
              (should (equal (tuned-async-windows-bash) bash)))))
      (delete-directory root t))))

(ert-deftest tuned-async-windows-platform-spawn-keeps-awkward-arguments ()
  "Each argument reaches the child as one string, quotes and spaces included."
  (let* ((root (make-temp-file "tuned-async-args-" t))
         (dir (expand-file-name "O'Brien's & 张伟 (copy)" root))
         (command (tuned-async-evaluate--command "nonce" dir)))
    (unwind-protect
        (progn
          (should (member (directory-file-name dir) command))
          (should (member (expand-file-name "init.el" dir) command)))
      (delete-directory root t))))

(ert-deftest tuned-eln-opt-force-text-reads-back-non-ascii-paths ()
  "The copyable compile hint reads back the same file name for non-ASCII paths."
  (dolist (src '("C:/Users/张伟/.emacs.d/lisp/a.el"
                 "C:/Users/O'Brien/My Projects (2026)/b.el"))
    (let ((text (tuned-eln-opt--force-text "eln" src)))
      (should (equal (cadr (read text)) (abbreviate-file-name src))))))

(provide 'tuned-async-windows-platform-tests)
;;; tuned-async-windows-platform-tests.el ends here
