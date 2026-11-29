;;; tuned-compile-tests.el --- every module byte-compiles without warnings -*- lexical-binding: t; -*-
;;
;; Run without the profile (bin/tuned test compile):
;;   emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-compile-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; Each module is compiled in a fresh Emacs with only the installed packages
;; activated and lisp/ on load-path, the way someone installing it alone
;; would.  A warning fails the test.  Warnings here have hidden real bugs: a
;; `let' around a package.el variable that the byte compiler did not know to
;; be special turned into a lexical binding with no effect, so the "retry
;; without signature checks" path of tuned-bootstrap.el checked signatures
;; anyway whenever the file was compiled outside a loaded profile.
;;
;; Compiling in this process instead would be weaker: each module loaded for
;; one compile would hide missing declarations in the next.

(require 'ert)
(require 'seq)

(defconst tuned-compile-tests--lisp-dir
  (expand-file-name "../lisp/" (file-name-directory (or load-file-name buffer-file-name)))
  "The distribution's lisp/ folder.")

(defun tuned-compile-tests--modules ()
  "The module files to compile: every lisp/tuned-*.el but the generated one."
  (seq-remove (lambda (f) (string= (file-name-nondirectory f) "tuned-autoloads.el"))
              (directory-files tuned-compile-tests--lisp-dir t "\\`tuned-.*\\.el\\'")))

(defun tuned-compile-tests--warnings (file out-dir)
  "Byte-compile FILE in a child Emacs, writing the .elc to OUT-DIR.
Return the warning and error lines the compile printed, or nil."
  (let ((program (expand-file-name invocation-name invocation-directory))
        (form
         `(progn
            ;; A stale .elc in lisp/ must not stand in for newer source.
            (setq load-prefer-newer t)
            (setq package-user-dir ,package-user-dir)
            (package-activate-all)
            (add-to-list 'load-path ,tuned-compile-tests--lisp-dir)
            (setq byte-compile-dest-file-function
                  (lambda (src)
                    (expand-file-name (concat (file-name-nondirectory src) "c")
                                      ,out-dir)))
            (byte-compile-file ,file))))
    (with-temp-buffer
      (call-process program nil t nil "--batch" "-Q" "--eval" (prin1-to-string form))
      (seq-filter (lambda (line) (string-match-p "\\(Warning\\|Error\\):" line))
                  (split-string (buffer-string) "\n" t)))))

(ert-deftest tuned-compile-every-module-without-warnings ()
  "No module in lisp/ prints a byte-compile warning when compiled on its own."
  (let ((out-dir (make-temp-file "tuned-compile-" t))
        (failures nil))
    (unwind-protect
        (dolist (file (tuned-compile-tests--modules))
          (when-let* ((warnings (tuned-compile-tests--warnings file out-dir)))
            (push (cons (file-name-nondirectory file) warnings) failures)))
      (delete-directory out-dir t))
    ;; One assertion listing every file, so a failure shows them all at once.
    (should (equal (nreverse failures) nil))))

(ert-deftest tuned-compile-finds-the-modules ()
  "The module list is the real one, so the test above cannot pass vacuously."
  (let ((names (mapcar #'file-name-nondirectory (tuned-compile-tests--modules))))
    (should (member "tuned-core.el" names))
    (should (member "tuned-bootstrap.el" names))
    (should-not (member "tuned-autoloads.el" names))
    (should (> (length names) 20))))

;;; tuned-compile-tests.el ends here
