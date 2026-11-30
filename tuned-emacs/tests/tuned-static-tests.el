;;; tuned-static-tests.el --- static rules for the tuned sources -*- lexical-binding: t; -*-

;; WP1b of doc/quality-test-plan.md.  These tests read the sources as data
;; and refuse the few constructs that make a promise impossible to keep:
;; shell interpolation, a raw process outside the async layer, evaluating
;; read data, and tests that sleep instead of waiting for a condition.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)

(defconst tuned-static--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The tests directory, captured while this file is loaded.")

(defconst tuned-static--root
  (expand-file-name ".." tuned-static--directory)
  "The tuned-emacs root.")

(defconst tuned-static-no-shell-in-lisp-allowlist
  '(("tuned-key-bindings.el" . "the ! key binds the user's own shell-command"))
  "Files allowed to mention a shell construct.")

(defconst tuned-static-no-raw-processes-allowlist
  '(("tuned-async.el" . "the one process starter"))
  "Files allowed to start a process themselves.")

(defconst tuned-static-no-eval-of-read-data-allowlist
  '(("tuned-async-evaluate.el" . "the child bootstrap evaluates its own form"))
  "Files allowed to evaluate read data.")

(defconst tuned-static-no-sleep-in-tests-allowlist
  '(("tuned-async-test-kit.el" . "the kit's own settle loop")
    ("tuned-async-bench.el" . "benchmarks measure wall time")
    ("tuned-git-status-tests.el" . "waits for the file-watch timer to fire")
    ("tuned-org-babel-async-tests.el" . "waits for the redraw timer to fire")
    ("tuned-perf-trace-tests.el"
     . "waits for redisplay; xlpt--slow-timer is a deliberate slow timer"))
  "Files allowed to sleep.")

(defconst tuned-static-sync-allowlist
  '("tuned-async.el" "tuned-bootstrap.el" "tuned-package-fetch.el"
    "tuned-consult-spell.el" "tuned-git-core.el" "tuned-key-bindings.el")
  "Files allowed to make a synchronous call or wait.
The install path is synchronous by design; the config lookup in
`tuned-git-core' is small; `tuned-consult-spell' runs the checker on the
user's region.")

(defconst tuned-static-global-hook-allowlist
  '("tuned-completion.el" "tuned-early.el" "tuned-eln-opt.el"
    "tuned-key-bindings.el" "tuned-perf-trace.el" "tuned-windows.el"
    "tuned-tagbar.el" "tuned-perf-probes.el")
  "Files allowed to add a global hook.
Each is a feature mechanic or one of the three monitoring exceptions.")

(defconst tuned-static-advice-allowlist
  '("tuned-consult-spinner.el" "tuned-eln-opt.el" "tuned-jobs.el"
    "tuned-org-babel-async.el" "tuned-perf-probes.el" "tuned-perf-trace.el")
  "Files allowed to add advice.")

(defconst tuned-static-repeating-timer-allowlist
  '("tuned-async.el" "tuned-jobs.el" "tuned-perf-trace.el" "tuned-spinner.el")
  "Files allowed to use a repeating timer.")

(defconst tuned-static-monitoring-exceptions
  '("tuned-jobs.el" "tuned-early.el" "tuned-eln-opt.el")
  "The only files allowed to monitor the main Emacs.
`tuned-jobs' registers and stalls tasks, `tuned-early' records slow loads
during startup, and `tuned-eln-opt' remembers advised primitives at exit.")

(defun tuned-static-sync-form-p (form)
  "Return non-nil for FORM that blocks the main thread."
  (or (and (consp form)
           (memq (car form) '(call-process call-process-region process-file
                              process-lines shell-command
                              shell-command-to-string
                              url-retrieve-synchronously)))
      (and (consp form)
           (eq (car form) 'accept-process-output)
           (let ((wait (nth 1 form)))
             (and wait (not (equal wait 0)))))))

(defun tuned-static-global-hook-form-p (form)
  "Return non-nil when FORM adds a hook without a local flag."
  (and (consp form)
       (eq (car form) 'add-hook)
       (null (nth 4 form))))

(defun tuned-static-repeating-timer-form-p (form)
  "Return non-nil when FORM repeats a timer."
  (and (consp form)
       (memq (car form) '(run-with-timer run-at-time))
       (nth 2 form)))

(defun tuned-static--files (directory pattern)
  "Return the files in DIRECTORY matching PATTERN."
  (directory-files directory t pattern))

(defun tuned-static--forms (file)
  "Read FILE and return its top-level forms, ignoring comments."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun tuned-static--walk (form function)
  "Call FUNCTION on FORM and every sub-form, but not inside quoted data."
  (let ((stack (list form)))
    (while stack
      (let ((item (pop stack)))
        (funcall function item)
        (when (consp item)
          (unless (eq (car item) 'quote)
            (push (cdr item) stack)
            (push (car item) stack)))))))

(defun tuned-static--line-of (file needle)
  "Return the first line of FILE containing NEEDLE, or 1."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (if (re-search-forward (regexp-quote needle) nil t)
        (line-number-at-pos (match-beginning 0))
      1)))

(defun tuned-static--check (file predicate description &optional needle)
  "Fail when PREDICATE accepts a form in FILE; DESCRIPTION names the rule.
NEEDLE, when given, is searched for to report a line number."
  (let ((offence nil))
    (dolist (form (tuned-static--forms file))
      (tuned-static--walk
       form
       (lambda (sub)
         (when (and (not offence) (funcall predicate sub))
           (setq offence sub)))))
    (when offence
      (ert-fail (format "%s:%d: %s: %S"
                        (file-name-nondirectory file)
                        (tuned-static--line-of
                         file (or needle (format "%s" offence)))
                        description offence)))))

(defun tuned-static--allowed-p (file allowlist)
  "Return non-nil when FILE is in ALLOWLIST."
  (assoc (file-name-nondirectory file) allowlist))

(defun tuned-static--shell-pair-p (form)
  "Return non-nil when FORM is a list with the strings \"sh\" \"-c\"."
  (and (consp form)
       (equal (car form) "sh")
       (equal (cadr form) "-c")))

(defun tuned-static--eval-read-p (form)
  "Return non-nil for (eval (read ...))."
  (and (consp form)
       (eq (car form) 'eval)
       (consp (cadr form))
       (eq (car (cadr form)) 'read)))

(ert-deftest tuned-static-no-shell-in-lisp ()
  "Lisp must pass arguments, not a shell command line."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (tuned-static--allowed-p file tuned-static-no-shell-in-lisp-allowlist)
      (tuned-static--check
       file
       (lambda (form)
         (or (and (symbolp form)
                  (memq form '(shell-command-to-string
                               call-process-shell-command
                               start-process-shell-command)))
             (tuned-static--shell-pair-p form)))
       "shell construct"))))

(ert-deftest tuned-static-no-raw-processes ()
  "Only tuned-async.el may call make-process or start-process."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (tuned-static--allowed-p file tuned-static-no-raw-processes-allowlist)
      (tuned-static--check
       file
       (lambda (form)
         (and (consp form)
              (memq (car form) '(make-process start-process start-file-process))))
       "raw process"))))

(ert-deftest tuned-static-no-eval-of-read-data ()
  "No module evaluates a form it just read, except the child bootstrap."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (tuned-static--allowed-p file tuned-static-no-eval-of-read-data-allowlist)
      (tuned-static--check
       file #'tuned-static--eval-read-p "eval of read data"))))

(ert-deftest tuned-static-no-sleep-in-tests ()
  "Tests wait for a condition; they do not sleep."
  (dolist (file (tuned-static--files tuned-static--directory "-tests\\.el\\'"))
    (unless (tuned-static--allowed-p file tuned-static-no-sleep-in-tests-allowlist)
      (tuned-static--check
       file
       (lambda (form)
         (and (consp form) (memq (car form) '(sleep-for sit-for))))
       "sleep in a test"))))

(ert-deftest tuned-static-no-sync-io-in-lisp ()
  "Lisp does not block the main thread outside the install path."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (member (file-name-nondirectory file) tuned-static-sync-allowlist)
      (tuned-static--check file #'tuned-static-sync-form-p
                           "synchronous call or wait"))))

(ert-deftest tuned-static-no-new-global-hooks ()
  "New global hooks need an explicit allowlist entry."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (member (file-name-nondirectory file)
                    tuned-static-global-hook-allowlist)
      (tuned-static--check file #'tuned-static-global-hook-form-p
                           "global hook"))))

(ert-deftest tuned-static-no-new-advice ()
  "New advice needs an explicit allowlist entry."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (member (file-name-nondirectory file) tuned-static-advice-allowlist)
      (tuned-static--check file
                           (lambda (form)
                             (and (consp form) (eq (car form) 'advice-add)))
                           "advice"))))

(ert-deftest tuned-static-no-repeating-timers ()
  "New repeating timers need an explicit allowlist entry."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (member (file-name-nondirectory file)
                    tuned-static-repeating-timer-allowlist)
      (tuned-static--check file #'tuned-static-repeating-timer-form-p
                           "repeating timer"))))

(ert-deftest tuned-static-monitoring-exceptions-are-three ()
  "Exactly the three agreed monitoring mechanisms exist."
  (should (= 3 (length tuned-static-monitoring-exceptions)))
  (should (= 3 (length (seq-uniq tuned-static-monitoring-exceptions)))))

(ert-deftest tuned-static-lisp-never-loads-test-kits ()
  "The distribution never loads a test kit."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (tuned-static--check
     file
     (lambda (form)
       (and (consp form)
            (memq (car form) '(require load))
            (string-match-p "test-kit\\|tuned-system-kit"
                            (format "%s" (cadr form)))))
     "test kit load")))

(provide 'tuned-static-tests)
;;; tuned-static-tests.el ends here

;;; Test volume: atoms, not lines

(defconst tuned-static-test-volume-debt
  '(("tuned-perf-probes" . 0)
    ("tuned-crafted" . 0)
    ("tuned-key-bindings" . 178)
    ("tuned-git-show" . 164)
    ("tuned-tagbar" . 598)
    ("tuned-spinner" . 327)
    ("tuned-early" . 175)
    ("tuned-completion" . 871)
    ("tuned-eln-opt" . 1900)
    ("tuned-git-commands" . 748)
    ("tuned-perf-trace" . 3273)
    ("tuned-jobs" . 1237)
    ("tuned-async-evaluate" . 854)
    ("tuned-native-compile" . 402)
    ("tuned-home" . 402)
    ("tuned-git-core" . 476))
  "Modules below 1:1 at the start of the ratchet, with their test atoms.
The list may only shrink.")

(defun tuned-static--atom-size (form)
  "Return the number of atoms in FORM; a quoted form is one."
  (cond
   ((and (consp form) (eq (car form) 'quote)) 1)
   ((consp form)
    (let ((sum 0))
      (while (consp form)
        (setq sum (+ sum (tuned-static--atom-size (car form))))
        (setq form (cdr form)))
      (if form (+ sum (tuned-static--atom-size form)) sum)))
   ((vectorp form) (length form))
   (t 1)))

(defun tuned-static--file-atoms (file)
  "Return the atoms of every top-level form in FILE."
  (let ((sum 0))
    (dolist (form (tuned-static--forms file))
      (setq sum (+ sum (tuned-static--atom-size form))))
    sum))

(defun tuned-static--modules ()
  "Return the measured module names."
  (seq-remove (lambda (name) (string= name "tuned-autoloads"))
              (mapcar #'file-name-base
                      (directory-files (expand-file-name "lisp" tuned-static--root)
                                       t "\\`tuned-.*\\.el\\'"))))

(defun tuned-static--test-owner (file modules)
  "Return the module that owns test FILE, or nil for a shared kit."
  (let ((base (file-name-base file)))
    (unless (string-match-p "test-kit\\|fixture\\|^smoke-tests$\\|^tuned-static"
                            base)
      (let (best)
        (dolist (module modules)
          (when (or (string= base (concat module "-tests"))
                    (string-prefix-p (concat module "-") base))
            (when (or (null best) (> (length module) (length best)))
              (setq best module))))
        best))))

(defun tuned-static--test-atoms ()
  "Return (CODE-ATOMS . TEST-ATOMS) per module and the repository total."
  (let ((modules (tuned-static--modules))
        (code (make-hash-table :test #'equal))
        (tests (make-hash-table :test #'equal))
        (repo-code 0)
        (repo-tests 0))
    (dolist (module modules)
      (let ((atoms (tuned-static--file-atoms
                    (expand-file-name (format "lisp/%s.el" module)
                                      tuned-static--root))))
        (puthash module atoms code)
        (cl-incf repo-code atoms)))
    (dolist (file (directory-files (expand-file-name "tests" tuned-static--root)
                                   t "\\.el\\'"))
      (let ((atoms (tuned-static--file-atoms file)))
        (cl-incf repo-tests atoms)
        (when-let* ((owner (tuned-static--test-owner file modules)))
          (puthash owner (+ (gethash owner tests 0) atoms) tests))))
    (list code tests repo-code repo-tests)))

(ert-deftest tuned-static-test-volume ()
  "Every module not in the debt list has at least as many test atoms."
  (let* ((data (tuned-static--test-atoms))
         (code (nth 0 data))
         (tests (nth 1 data))
         (repo-code (nth 2 data))
         (repo-tests (nth 3 data)))
    (should (>= repo-tests repo-code))
    (maphash
     (lambda (module atoms)
       (let* ((test-atoms (gethash module tests 0))
              (debt (assoc module tuned-static-test-volume-debt)))
         (if debt
             (progn
               (should (>= test-atoms (cdr debt)))
               (should (< test-atoms atoms))) ; meeting 1:1 means remove it
           (should (>= test-atoms atoms)))))
     code)))

;;; Guards against gaming

(defconst tuned-static-line-length-allowlist
  '("tuned-bootstrap.el" "tuned-eln-opt.el" "tuned-git-show.el"
    "tuned-git-status.el" "tuned-key-bindings.el" "tuned-lookup.el"
    "tuned-org-babel-async.el" "tuned-package-install.el"
    "tuned-perf-probes.el" "tuned-perf-trace.el" "tuned-windows.el"
    "tuned-async-compat-tests.el" "tuned-async-evaluate-tests.el"
    "tuned-async-interleaving-tests.el" "tuned-async-model-tests.el"
    "tuned-async-tests.el" "tuned-compile-tests.el"
    "tuned-consult-spinner-tests.el" "tuned-eln-opt-tests.el"
    "tuned-git-core-tests.el" "tuned-git-status-tests.el"
    "tuned-home-tests.el" "tuned-org-babel-async-tests.el"
    "tuned-package-install-tests.el")
  "Files with one or more existing lines over 100 columns.
They are long messages and URLs; a new file may not join this list.")

(ert-deftest tuned-static-line-length ()
  "Code lines stay within 100 columns."
  (dolist (file (append (tuned-static--files
                         (expand-file-name "lisp" tuned-static--root)
                         "\\.el\\'")
                        (tuned-static--files tuned-static--directory
                                             "\\.el\\'")))
    (unless (member (file-name-nondirectory file)
                    tuned-static-line-length-allowlist)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (when (> (- (line-end-position) (line-beginning-position)) 100)
            (ert-fail (format "%s:%d: line over 100 columns"
                              (file-name-nondirectory file)
                              (line-number-at-pos))))
          (forward-line 1))))))

(ert-deftest tuned-static-form-density ()
  "A code file averages no more than five atoms per code line."
  (dolist (file (append (tuned-static--files
                         (expand-file-name "lisp" tuned-static--root)
                         "\\.el\\'")
                        (tuned-static--files tuned-static--directory
                                             "\\.el\\'")))
    (let* ((atoms (tuned-static--file-atoms file))
           (lines (with-temp-buffer
                    (insert-file-contents file)
                    (count-lines (point-min) (point-max))))
           (density (if (zerop lines) 0 (/ (float atoms) lines))))
      (when (> density 5.0)
        (ert-fail (format "%s: %.2f atoms per line"
                          (file-name-nondirectory file) density))))))

(ert-deftest tuned-static-tests-assert-something ()
  "Every ERT test has at least one real assertion."
  (dolist (file (tuned-static--files tuned-static--directory "-tests\\.el\\'"))
    (dolist (form (tuned-static--forms file))
      (when (and (consp form) (eq (car form) 'ert-deftest))
        (let ((body (nthcdr 3 form))
              found)
          (tuned-static--walk
           body
           (lambda (sub)
             (when (and (consp sub)
                        (or (memq (car sub) '(should should-not should-error
                                          ert-fail))
                            (and (symbolp (car sub))
                                 (string-match-p "check\\|assert"
                                                 (symbol-name (car sub))))))
               (setq found t))))
          (unless found
            (ert-fail (format "%s: %s has no assertion"
                              (file-name-nondirectory file)
                              (nth 1 form)))))))))

(ert-deftest tuned-static-no-duplicate-tests ()
  "No two ERT tests have the same body."
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (file (tuned-static--files tuned-static--directory "-tests\\.el\\'"))
      (dolist (form (tuned-static--forms file))
        (when (and (consp form) (eq (car form) 'ert-deftest))
          (let ((body (format "%S" (nthcdr 3 form))))
            (when-let* ((other (gethash body seen)))
              (ert-fail (format "%s duplicates %s"
                                (nth 1 form) other)))
            (puthash body (nth 1 form) seen)))))))

(ert-deftest tuned-static-test-data-in-fixtures ()
  "Large literal test data belongs in tests/fixtures/."
  (dolist (file (tuned-static--files tuned-static--directory "-tests\\.el\\'"))
    (tuned-static--check
     file
     (lambda (form)
       (cond
        ((and (stringp form) (> (length form) 2000)) t)
        ((and (consp form) (eq (car form) 'quote)
              (> (length (format "%S" form)) 2000)) t)
        (t nil)))
     "literal test data over 2000 characters")))

(ert-deftest tuned-static-distro-code-stays-in-lisp ()
  "Distribution code does not move into configs/."
  (dolist (file (tuned-static--files (expand-file-name "lisp" tuned-static--root)
                                     "\\.el\\'"))
    (unless (member (file-name-nondirectory file)
                    '("tuned-core.el" "tuned-key-bindings.el"))
      (tuned-static--check
       file
       (lambda (form)
         (and (stringp form) (string-match-p "configs/" form)))
       "reference to configs/"))))
