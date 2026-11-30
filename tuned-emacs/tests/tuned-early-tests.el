;;; tuned-early-tests.el --- tests for the early startup recorder -*- lexical-binding: t; -*-

;; WP5e of doc/quality-test-plan.md.  The module is loaded by early-init.el,
;; so these tests require it directly and drive the recorder with bound
;; times; they never start a child Emacs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-early)

;; The real profile stub gives this a value, which makes it special;
;; `tuned-early' only declares it, so a let binding here needs the value form.
(defvar tuned-dotfiles "")

(defconst tuned-early-test--root
  (file-name-as-directory
   (expand-file-name "../.." (file-name-directory
                              (or load-file-name buffer-file-name))))
  "The dotfiles root, captured while this file is loaded.")

(defun tuned-early-test--times (seconds)
  "Return (BEFORE . AFTER) around a start that took SECONDS."
  (let ((before (float-time)))
    (cons before (time-add before (seconds-to-time seconds)))))

(ert-deftest tuned-early-slow-start-writes-the-longest-stretches ()
  "A slow start writes the log, the gaps and our source files."
  (let* ((directory (make-temp-file "tuned-early-test-" t))
         (log (expand-file-name "startup-slow.log" directory))
         (times (tuned-early-test--times 5.0))
         (before-init-time (car times))
         (after-init-time (cdr times))
         (user-emacs-directory directory)
         (tuned-dotfiles tuned-early-test--root)
         ;; Keep the report to the log path: the native-comp caches of this
         ;; batch Emacs need not have files behind their hash entries.
         (comp-loaded-comp-units-h (make-hash-table :test #'equal))
         (native-comp-eln-load-path nil)
         (comp-native-version-dir nil)
         (tuned-slow-start-seconds 3)
         (tuned--start-loads
          (list (cons (+ (car times) 1.0)
                      (expand-file-name "lisp/tuned-core.el" tuned-dotfiles))
                (cons (+ (car times) 2.0)
                      (expand-file-name "lisp/tuned-early.el" tuned-dotfiles)))))
    (unwind-protect
        (progn
          (should (equal (tuned--slow-start-report log) log))
          (should (file-exists-p log))
          (should-not (memq #'tuned--note-load after-load-functions))
          (with-temp-buffer
            (insert-file-contents log)
            (let ((text (buffer-string)))
              (should (string-match-p "init 5.00 s" text))
              (should (string-match-p "Longest stretches" text))
              (should (string-match-p "Our files loaded from source" text))
              (should (string-match-p "tuned-core.el" text)))))
      (delete-directory directory t))))

(ert-deftest tuned-early-fast-start-drops-the-record ()
  "A start under the threshold writes nothing and still removes the hook."
  (let* ((directory (make-temp-file "tuned-early-test-" t))
         (log (expand-file-name "startup-slow.log" directory))
         (times (tuned-early-test--times 0.2))
         (before-init-time (car times))
         (after-init-time (cdr times))
         (user-emacs-directory directory)
         (tuned-slow-start-seconds 3)
         (tuned--start-loads nil))
    (unwind-protect
        (progn
          (should-not (tuned--slow-start-report log))
          (should-not (file-exists-p log))
          (should-not (memq #'tuned--note-load after-load-functions)))
      (delete-directory directory t))))

(provide 'tuned-early-tests)
;;; tuned-early-tests.el ends here
