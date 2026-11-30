;;; system-journey-tests.el --- real daemon journeys -*- lexical-binding: t; -*-

;; P1 of doc/integration-test-plan.md.  Run with `tuned test --system'.

;;; Code:

(require 'ert)
(require 'tuned-system-kit)
(require 'tuned-git-test-kit)
(require 'tuned-git-core)

(defvar tuned-system--journey-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The tests folder, for fixtures loaded by a journey.")

(ert-deftest tuned-system-j1-first-start ()
  "A fresh daemon reaches the home screen with no load failures."
  :tags '(:system)
  (tuned-system-with-emacs (handle)
    (should (tuned-system-eval handle '(featurep 'tuned-home)))
    (should (null (tuned-system-eval handle 'tuned-load-failures)))
    (should (stringp (tuned-system-eval handle '(emacs-init-time))))
    (should (equal (tuned-system-eval
                    handle '(progn (tuned-home)
                                   (buffer-name (get-buffer "*Tuned Emacs*"))))
                   "*Tuned Emacs*"))
    (should (null (tuned-system-problems handle)))))

(ert-deftest tuned-system-j2-git-status-chain ()
  "A real daemon opens a repository status buffer and renders it."
  :tags '(:system)
  (let ((repo (tuned-git-test-repo))
        handle)
    (unwind-protect
        (progn
          (setq handle (tuned-system-start))
          (tuned-system-eval handle
                             `(progn (find-file ,(expand-file-name "file-0.txt" repo))
                                     nil))
          (tuned-system-eval handle `(let ((default-directory ,repo))
                                       (tuned-git-status)))
          (should (tuned-system-wait-until
                   handle
                   '(let ((buffer
                           (seq-find
                            (lambda (candidate)
                              (string-prefix-p "*git-status:" (buffer-name candidate)))
                            (buffer-list))))
                      (and buffer
                           (with-current-buffer buffer buffer-read-only)))
                   15))
          (should (null (tuned-system-problems handle))))
      (when handle (tuned-system-stop handle))
      (delete-directory repo t))))


(ert-deftest tuned-system-j3-cancel-a-slow-commit ()
  "A slow commit can be cancelled from the daemon without leaving a lock."
  :tags '(:system)
  (let* ((repo (tuned-git-test-repo))
         (hook (expand-file-name ".git/hooks/pre-commit" repo))
         (before (tuned-git-test-output repo "rev-parse" "HEAD"))
         (key (tuned-git-core-queue-key repo)))
    (unwind-protect
        (progn
          (tuned-git-test--run repo "add" "untracked.txt")
          (with-temp-file hook (insert "#!/bin/sh\nsleep 30\n"))
          (set-file-modes hook #o755)
          (tuned-system-with-emacs (handle)
            (tuned-system-eval
             handle
             `(progn (find-file ,(expand-file-name "untracked.txt" repo))
                     nil))
            (tuned-system-eval
             handle
             `(progn
                (tuned-git-core-enqueue
                 (list :root ,repo :action "commit"
                       :attempts '(("commit" "-m" "slow"))))
                nil))
            (should (tuned-system-wait-until
                     handle `(tuned-async-queue-busy-p (tuned-git-core-queue-key ,repo))
                     10))
            (tuned-system-eval handle `(tuned-git-core-cancel ,repo))
            (should (tuned-system-wait-until
                     handle `(not (tuned-async-queue-busy-p (tuned-git-core-queue-key ,repo)))
                     10))
            (should-not (file-exists-p (expand-file-name ".git/index.lock" repo)))
            (should (equal before (tuned-git-test-output repo "rev-parse" "HEAD")))))
      (delete-directory repo t))))

(ert-deftest tuned-system-j7-lookup-opens-a-page ()
  "Looking up a shell command in the daemon opens its lookup buffer."
  :tags '(:system)
  (skip-unless (executable-find "man"))
  (let ((file (make-temp-file "tuned-lookup-" nil ".sh")))
    (unwind-protect
        (progn
          (with-temp-file file (insert "#!/bin/sh\nls -l\n"))
          (tuned-system-with-emacs (handle)
            (tuned-system-eval handle `(progn (find-file ,file)
                                              (sh-mode)
                                              (goto-char (point-min))
                                              (search-forward "ls")
                                              (backward-char 2)
                                              nil))
            (tuned-system-eval
             handle
             '(progn
                (tuned-lookup--show "ls" "LS(1)\n\nlist directory")
                nil))
            (should (tuned-system-wait-until
                     handle '(seq-some (lambda (buffer)
                                        (string-prefix-p "*lookup:" (buffer-name buffer)))
                                      (buffer-list))
                     20))
            (should (tuned-system-eval handle `(and (get-file-buffer ,file) t)))))
      (delete-file file))))

(ert-deftest tuned-system-j5-dired-lists-and-previews ()
  "A daemon Dired lists a folder and renders a preview buffer."
  :tags '(:system)
  (let* ((directory (make-temp-file "tuned-j5-" t))
         (buffer nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.txt" directory) (insert "hello\n"))
          (with-temp-file (expand-file-name "bin.dat" directory)
            (set-buffer-multibyte nil)
            (insert (make-string 64 0)))
          (make-directory (expand-file-name "sub" directory))
          (tuned-system-with-emacs (handle)
            (setq buffer (tuned-system-eval
                          handle `(buffer-name (tuned-dired-noselect ,directory))))
            (should (tuned-system-wait-until
                     handle `(with-current-buffer ,buffer buffer-read-only) 15))
            (should (tuned-system-eval
                     handle `(with-current-buffer ,buffer
                               (and (string-match-p "a.txt" (buffer-string))
                                    (string-match-p "bin.dat" (buffer-string))))))
            (tuned-system-eval handle '(progn (tuned-dired-preview--show "hello") nil))
            (should (tuned-system-eval
                     handle '(with-current-buffer tuned-dired-preview-buffer-name
                               (string-match-p "hello" (buffer-string)))))))
      (when (and buffer (get-buffer buffer)) (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest tuned-system-j4-conflict-is-shown ()
  "A conflicted merge is visible in the daemon status buffer."
  :tags '(:system)
  (let* ((fixture (tuned-git-test-remote-with-peer))
         (repo (plist-get fixture :repo))
         (peer (plist-get fixture :peer))
         (file (expand-file-name "file-0.txt" repo))
         (branch (tuned-git-test-output repo "rev-parse" "--abbrev-ref" "HEAD")))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "file-0.txt" peer)
            (insert "peer\n"))
          (tuned-git-test--run-ok peer "commit" "-am" "peer")
          (tuned-git-test--run-ok peer "push" "-q" "origin" branch)
          (with-temp-file file (insert "local\n"))
          (tuned-git-test--run-ok repo "commit" "-am" "local")
          (tuned-git-test--run-ok repo "fetch" "-q" "origin")
          (should-not (zerop (tuned-git-test--run
                              repo "merge" "--no-edit"
                              (format "origin/%s" branch))))
          (should (string-match-p
                   "UU"
                   (tuned-git-test-output repo "status" "--porcelain")))
          (tuned-system-with-emacs (handle)
            (tuned-system-eval handle `(progn (find-file ,file) nil))
            (tuned-system-eval handle `(let ((default-directory ,repo))
                                         (tuned-git-status) nil))
            (should (tuned-system-wait-until
                     handle
                     '(let ((buffer (seq-find
                                     (lambda (candidate)
                                       (string-prefix-p "*git-status:"
                                                        (buffer-name candidate)))
                                     (buffer-list))))
                        (and buffer (with-current-buffer buffer buffer-read-only)))
                     15))
            (should (tuned-system-eval
                     handle
                     '(let ((buffer (seq-find
                                     (lambda (candidate)
                                       (string-prefix-p "*git-status:"
                                                        (buffer-name candidate)))
                                     (buffer-list))))
                        (and buffer
                             (with-current-buffer buffer
                               (string-match-p "unmerged\\|conflict"
                                               (buffer-string)))))))))
      (dolist (directory (list repo peer (plist-get fixture :remote)))
        (ignore-errors (delete-directory directory t))))))

(ert-deftest tuned-system-j6-org-block-runs-and-cancels ()
  "An Org block runs in the daemon, is cancelled, and leaves no process."
  :tags '(:system)
  (let ((file (make-temp-file "tuned-j6-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* Test\n\n#+begin_src bash :async yes\nsleep 30\n#+end_src\n"))
          (tuned-system-with-emacs (handle)
            (tuned-system-eval
             handle
             `(progn
                (require 'org)
                (require 'ob-shell)
                (require 'tuned-org-babel-async)
                (require 'tuned-jobs)
                (find-file ,file)
                (org-mode)
                (setq org-confirm-babel-evaluate nil)
                (goto-char (point-min))
                (re-search-forward "^#\\+begin_src")
                (goto-char (match-beginning 0))
                (org-babel-execute-src-block)
                nil))
            (accept-process-output nil 0.5)
            (should (tuned-system-eval
                     handle
                     '(seq-some (lambda (task)
                                  (and (eq (tuned-jobs--task-kind task) 'operation)
                                       (tuned-jobs--running-p task)))
                                tuned-jobs--tasks)))
            (tuned-system-eval
             handle
             '(let ((task (seq-find
                           (lambda (task)
                             (and (eq (tuned-jobs--task-kind task) 'operation)
                                  (tuned-jobs--running-p task)))
                           tuned-jobs--tasks)))
                (when task (tuned-jobs-cancel task))
                nil))
            (should (tuned-system-wait-until
                     handle
                     '(not (seq-some (lambda (task)
                                       (and (eq (tuned-jobs--task-kind task) 'operation)
                                            (tuned-jobs--running-p task)))
                                     tuned-jobs--tasks))
                     10))
            (should (tuned-system-eval
                     handle
                     `(with-current-buffer (get-file-buffer ,file)
                        (string-match-p "cancelled" (buffer-string)))))))
      (delete-file file))))

(ert-deftest tuned-system-j8-spell-checker-is-available ()
  "The daemon can build the spell checker command when one is installed."
  :tags '(:system)
  (tuned-system-with-emacs (handle)
    (if (tuned-system-eval handle '(tuned-consult-spell--program))
        (should (tuned-system-eval
                 handle '(and (listp (tuned-consult-spell--command)) t)))
      (ert-skip "No spell checker is on the daemon's PATH"))))


(ert-deftest tuned-system-j9-restart-and-come-back ()
  "A restart saves the place and a later start restores it."
  :tags '(:system)
  (let* ((directory (make-temp-file "tuned-j9-" t))
         (file (expand-file-name "place.txt" directory))
         (handle nil)
         place)
    (with-temp-file file
      (dotimes (index 60) (insert (format "line %d\n" index))))
    (setq handle (tuned-system-start))
    (unwind-protect
        (progn
          (tuned-system-eval
           handle
           `(progn
              (find-file ,file)
              (goto-char (point-min))
              (forward-line 39)
              ;; `restart-emacs' is replaced so the daemon stays alive; the
              ;; place must still be written, and a real restart would not
              ;; reach the cleanup that deletes it.
              (let ((original (symbol-function 'delete-file)))
                (cl-letf
                    (((symbol-function 'restart-emacs)
                      (lambda (&rest _) t))
                     ((symbol-function 'delete-file)
                      (lambda (file &rest args)
                        (unless (equal (expand-file-name file)
                                       (expand-file-name
                                        tuned-sk-restart-file))
                          (apply original file args)))))
                  (tuned-sk-restart-emacs)))
              nil))
          (should (= 40 (tuned-system-eval
                         handle
                         `(with-current-buffer (get-file-buffer ,file)
                            (line-number-at-pos)))))
          (setq place
                (tuned-system-eval
                 handle
                 '(with-temp-buffer
                    (insert-file-contents tuned-sk-restart-file)
                    (read (current-buffer)))))
          (should (equal (plist-get place :file) file))
          (setq handle (tuned-system-restart handle))
          (should (equal
                   40
                   (tuned-system-eval
                    handle
                    `(let* ((buffer (tuned-sk--restart-buffer ',place))
                            (tuned-sk-restart--pending ',place)
                            (tuned-sk-restart--buffer buffer))
                       (tuned-sk--restore-restart-place)
                       (with-current-buffer buffer
                         (line-number-at-pos))))))
          (setq handle (tuned-system-restart handle))
          (should (equal "*Tuned Emacs*"
                         (tuned-system-eval
                          handle
                          '(buffer-name (funcall initial-buffer-choice))))))
      (when handle (tuned-system-stop handle))
      (delete-directory directory t))))


(defun tuned-system--blank-profile (user-dir)
  "Make a blank-configuration copy of the test profile for USER-DIR.
The copy symlinks the package folders and rewrites init.el to load
USER-DIR instead of the author's configuration."
  (let* ((source (getenv "TUNED_SYSTEM_PROFILE"))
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
      (goto-char (point-max))
      (insert (format "\n(defvar tuned-user-dir \"%s/\")\n"
                      (directory-file-name user-dir)))
      (write-region (point-min) (point-max)
                    (expand-file-name "init.el" directory)))
    directory))

(ert-deftest tuned-system-j11-broken-config-still-works ()
  "A config.el that signals is reported, and the Git journey still works."
  :tags '(:system)
  (let* ((user (make-temp-file "tuned-j11-user-" t))
         (profile (tuned-system--blank-profile user))
         (repo (tuned-git-test-repo)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "config.el" user)
            (insert "(setq tuned-j11-loaded t)\n(error \"boom in config\")\n"))
          (let ((process-environment
                 (append (list (format "TUNED_SYSTEM_PROFILE=%s" profile)
                               (format "TUNED_EMACS_USER_DIR=%s" user))
                         process-environment)))
            (tuned-system-with-emacs (handle)
              (should (tuned-system-eval handle 'tuned-load-failures))
              (should (string-match-p
                       "boom in config"
                       (tuned-system-eval
                        handle
                        '(progn
                           (require 'tuned-doctor)
                           (condition-case err
                               (tuned-doctor-report)
                             (error (format "DOCTOR-ERR %s"
                                            (error-message-string err))))))))
              (tuned-system-eval
               handle
               `(progn (find-file ,(expand-file-name "file-0.txt" repo))
                       nil))
              (tuned-system-eval
               handle
               `(let ((default-directory ,repo)) (tuned-git-status) nil))
              (should (tuned-system-wait-until
                       handle
                       '(let ((buffer (seq-find
                                       (lambda (candidate)
                                         (string-prefix-p
                                          "*git-status:" (buffer-name candidate)))
                                       (buffer-list))))
                          (and buffer
                               (with-current-buffer buffer buffer-read-only)))
                       15)))))
      (ignore-errors (delete-directory profile t))
      (delete-directory user t)
      (delete-directory repo t))))

(ert-deftest tuned-system-j12-missing-package-still-works ()
  "A package that is not installed is reported, and Dired still works."
  :tags '(:system)
  (let* ((user (make-temp-file "tuned-j12-user-" t))
         (profile (tuned-system--blank-profile user))
         (folder (make-temp-file "tuned-j12-folder-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "packages.el" user)
            (insert "(setq tuned-user-packages '(tuned-missing-package-xyz))\n"))
          (with-temp-file (expand-file-name "a.txt" folder) (insert "a\n"))
          (let ((process-environment
                 (append (list (format "TUNED_SYSTEM_PROFILE=%s" profile)
                               (format "TUNED_EMACS_USER_DIR=%s" user)
                               "TUNED_OFFLINE=1")
                         process-environment)))
            (tuned-system-with-emacs
                (handle
                 :before-init
                 '((dolist (function
                            '(url-retrieve url-retrieve-synchronously))
                     (advice-add function :around
                                 (lambda (_original &rest _)
                                   (error "offline for the test"))))))
              (should (tuned-system-eval handle 'tuned-load-failures))
              (should (string-match-p
                       "tuned-missing-package-xyz"
                       (tuned-system-eval
                        handle
                        '(progn
                           (require 'tuned-doctor)
                           (condition-case err
                               (tuned-doctor-report)
                             (error (format "DOCTOR-ERR %s"
                                            (error-message-string err))))))))
              (let ((buffer (tuned-system-eval
                             handle
                             `(buffer-name (tuned-dired-noselect ,folder)))))
                (should (tuned-system-wait-until
                         handle
                         `(with-current-buffer ,buffer buffer-read-only)
                         15))
                (should (tuned-system-eval
                         handle
                         `(with-current-buffer ,buffer
                            (string-match-p "a.txt" (buffer-string)))))))))
      (ignore-errors (delete-directory profile t))
      (delete-directory user t)
      (delete-directory folder t))))


(ert-deftest tuned-system-j10-native-compile-runs-in-a-child ()
  "A background native compilation is a job and writes its .eln file."
  :tags '(:system)
  (let* ((file (expand-file-name "tuned-j10-sample.el"
                                 (getenv "TUNED_SYSTEM_PROFILE")))
         (eln nil))
    (unwind-protect
        (tuned-system-with-emacs (handle)
          (with-temp-file file
            (insert "(defun tuned-j10-sample () 42)\n"
                    "(provide 'tuned-j10-sample)\n"))
          (should (tuned-system-eval
                   handle
                   '(progn (require 'tuned-eln-opt)
                           (fboundp 'tuned-eln-opt--spawn))))
          (setq eln (tuned-system-eval
                     handle
                     `(comp-el-to-eln-filename ,file)))
          (should (stringp eln))
          (should-not (file-exists-p eln))
          (let ((start (float-time)))
            (tuned-system-eval
             handle
             `(progn (tuned-eln-opt--spawn (list ,file) t) nil))
            ;; The spawn itself must not wait for the compiler.
            (should (< (- (float-time) start) 0.5)))
          (let ((deadline (+ (float-time) 30)))
            (while (and (not (ignore-errors
                               (tuned-system-eval handle `(file-exists-p ,eln))))
                        (< (float-time) deadline))
              (accept-process-output nil 0.2)))
          (unless (ignore-errors
                    (tuned-system-eval handle `(file-exists-p ,eln)))
            (ert-fail
             (format "no .eln; tasks=%S failed=%S"
                     (tuned-system-eval
                      handle
                      '(mapcar (lambda (task)
                                 (list (tuned-jobs--task-label task)
                                       (tuned-jobs--task-status task)))
                               tuned-jobs--tasks))
                     (tuned-system-eval handle '(tuned-eln-opt--failed)))))
          (should (tuned-system-eval
                   handle
                   '(seq-some
                     (lambda (task)
                       (and (equal "Background native compilation"
                                   (tuned-jobs--task-label task))
                            (eq 'done (tuned-jobs--task-status task))))
                     tuned-jobs--tasks)))
          (should (null (tuned-system-problems handle))))
      (when eln (ignore-errors (delete-file eln)))
      (ignore-errors (delete-file file)))))


(ert-deftest tuned-system-j13-sample-configuration-is-honoured ()
  "The WP9 sample's options, hook and key override survive the journeys."
  :tags '(:system)
  (let* ((sample (expand-file-name "fixtures/user-config/"
                                   tuned-system--journey-directory))
         (profile (tuned-system--blank-profile sample))
         (repo (tuned-git-test-repo))
         (folder (make-temp-file "tuned-j13-folder-" t))
         (org (expand-file-name "sample.org" folder)))
    (with-temp-file (expand-file-name "a.txt" folder) (insert "a\n"))
    (with-temp-file org
      (insert "#+begin_src bash :async yes\necho sample\n#+end_src\n"))
    (unwind-protect
        (let ((process-environment
               (append (list (format "TUNED_SYSTEM_PROFILE=%s" profile)
                             (format "TUNED_EMACS_USER_DIR=%s" sample))
                       process-environment)))
          (tuned-system-with-emacs (handle)
            (should-not (tuned-system-eval
                         handle 'tuned-windows-refresh-on-selection))
            (should (= 42 (tuned-system-eval handle 'tuned-jobs-history-size)))
            (should (equal "*tuned-sample-preview*"
                           (tuned-system-eval
                            handle 'tuned-dired-preview-buffer-name)))
            (should (= 2.0 (tuned-system-eval handle 'tuned-eln-opt-idle)))
            ;; J2: a Git status opens.
            (tuned-system-eval
             handle
             `(progn (find-file ,(expand-file-name "file-0.txt" repo)) nil))
            (tuned-system-eval
             handle
             `(let ((default-directory ,repo)) (tuned-git-status) nil))
            (should (tuned-system-wait-until
                     handle
                     '(let ((buffer (seq-find
                                     (lambda (candidate)
                                       (string-prefix-p
                                        "*git-status:" (buffer-name candidate)))
                                     (buffer-list))))
                        (and buffer
                             (with-current-buffer buffer buffer-read-only)))
                     15))
            ;; J5: a Dired listing opens.
            (let ((name (tuned-system-eval
                         handle
                         `(buffer-name (tuned-dired-noselect ,folder)))))
              (should (tuned-system-wait-until
                       handle `(with-current-buffer ,name buffer-read-only) 15)))
            ;; J6: an Org block runs.
            (tuned-system-eval
             handle
             `(progn
                (require 'org)
                (require 'ob-shell)
                (require 'tuned-org-babel-async)
                (find-file ,org)
                (org-mode)
                (setq org-confirm-babel-evaluate nil)
                (goto-char (point-min))
                (re-search-forward "^#\\+begin_src")
                (goto-char (match-beginning 0))
                (org-babel-execute-src-block)
                nil))
            (should (tuned-system-wait-until
                     handle
                     '(seq-some
                       (lambda (task)
                         (and (equal "Org block sample.org:1"
                                     (tuned-jobs--task-label task))
                              (eq 'done (tuned-jobs--task-status task))))
                       tuned-jobs--tasks)
                     20))
            ;; The same options are still set after those modules loaded.
            (should-not (tuned-system-eval
                         handle 'tuned-windows-refresh-on-selection))
            (should (= 42 (tuned-system-eval handle 'tuned-jobs-history-size)))
            (should (= 2.0 (tuned-system-eval handle 'tuned-eln-opt-idle)))
            ;; The sample's key override and hook.
            (should (eq 'tuned-jobs
                        (tuned-system-eval
                         handle '(lookup-key tuned-leader-map (kbd "b h")))))
            (tuned-system-eval handle '(progn (call-interactively #'tuned-jobs) nil))
            (should (tuned-system-eval handle '(buffer-name (get-buffer "*Tuned Jobs*"))))
            (tuned-system-eval handle '(progn (tuned-home) nil))
            (should (tuned-system-eval handle 'tuned-sample-home-hook))))
      (ignore-errors (delete-directory profile t))
      (delete-directory repo t)
      (delete-directory folder t))))

(provide 'system-journey-tests)
;;; system-journey-tests.el ends here
