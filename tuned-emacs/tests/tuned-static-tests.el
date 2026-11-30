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
  '(("tuned-async.el" . "the one process starter")
    ("tuned-package-fetch.el" . "removed by WP4"))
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

(provide 'tuned-static-tests)
;;; tuned-static-tests.el ends here
