;;; tuned-mutate.el --- mutation report for one module -*- lexical-binding: t; -*-

;; P5b of doc/integration-test-plan.md: `tuned mutate NAME' mutates one
;; module, runs its test suite once per mutant and writes the score into
;; reports/test-volume.json.  This file is a test tool; it spawns a child
;; Emacs per mutant on purpose.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defvar tuned-mutate-dir
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(defun tuned-mutate--module-name (name)
  "Return the module symbol for NAME."
  (intern (if (string-prefix-p "tuned-" name) name (concat "tuned-" name))))

(defun tuned-mutate--sites (buffer)
  "Return mutation sites in BUFFER as (START END REPLACEMENT)."
  (let (sites)
    (with-current-buffer buffer
      (dolist (rule '(("\\_<nil\\_>" "t")
                      ("\\_<t\\_>" "nil")
                      ("\\_<and\\_>" "or")
                      ("\\_<or\\_>" "and")
                      ("\\_<not\\_>" "identity")))
        (goto-char (point-min))
        (while (re-search-forward (car rule) nil t)
          (let ((state (syntax-ppss)))
            (unless (or (nth 3 state) (nth 4 state))
              (push (list (match-beginning 0) (match-end 0)
                          (cadr rule))
                    sites)))))
      ;; Integer literals: n becomes n+1.
      (goto-char (point-min))
      (while (re-search-forward "\\_<[0-9]+\\_>" nil t)
        (let ((state (syntax-ppss)))
          (unless (or (nth 3 state) (nth 4 state))
            (push (list (match-beginning 0) (match-end 0)
                        (number-to-string
                         (1+ (string-to-number (match-string 0)))))
                  sites)))))
    (sort sites (lambda (a b) (< (car a) (car b))))))

(defun tuned-mutate--write (source sites index directory)
  "Write SOURCE with site INDEX applied into DIRECTORY."
  (make-directory directory t)
  (with-temp-buffer
    (insert-file-contents source)
    (let* ((site (nth index sites))
           (start (nth 0 site))
           (end (nth 1 site))
           (replacement (nth 2 site)))
      (delete-region start end)
      (goto-char start)
      (insert replacement))
    (let ((target (expand-file-name (file-name-nondirectory source)
                                    directory)))
      (write-region (point-min) (point-max) target nil 'silent)
      target)))

(defun tuned-mutate--run-tests (directory module out)
  "Run MODULE's tests with DIRECTORY first on load-path."
  (let* ((profile (getenv "TUNED_MUTATE_PROFILE"))
         (emacs (getenv "TUNED_MUTATE_EMACS"))
         (suite (expand-file-name (format "tests/%s-tests.el" module)
                                  tuned-mutate-dir))
         (log (expand-file-name "mutant.log" out)))
    (unless (file-readable-p suite)
      (error "no test suite for %s: %s" module suite))
    (let* ((arguments
            (append
             (list "--batch" "--init-directory" profile
                   "--eval" "(setq load-prefer-newer t)"
                   "-L" directory
                   "-L" (expand-file-name "lisp" tuned-mutate-dir)
                   "-L" (expand-file-name "tests" tuned-mutate-dir)
                   "-l" suite
                   "--eval" "(ert-run-tests-batch-and-exit t)")
             nil))
           (code nil))
      (with-temp-file log
        (setq code
              (let* ((process (make-process
                               :name "tuned-mutant"
                               :buffer (current-buffer)
                               :command (cons emacs arguments)
                               :noquery t))
                     (deadline (+ (float-time) 60)))
                (while (and (process-live-p process)
                            (< (float-time) deadline))
                  (accept-process-output process 0.1))
                ;; A mutant that hangs did not pass its tests.
                (when (process-live-p process)
                  (ignore-errors (delete-process process)))
                (let ((status (ignore-errors
                                (process-exit-status process))))
                  (if (integerp status) status 124)))))
      code)))

(defun tuned-mutate--update-volume (module killed total)
  "Record MODULE's mutation score in reports/test-volume.json."
  (let* ((path (expand-file-name "reports/test-volume.json" tuned-mutate-dir))
         (data (with-temp-buffer
                 (insert-file-contents path)
                 (json-read)))
         (modules (alist-get 'modules data))
         (entry (alist-get module modules)))
    (unless entry
      (error "no test-volume entry for %s" module))
    (let ((updated
           (cons (cons 'mutation
                       (list (cons 'killed killed)
                             (cons 'total total)
                             (cons 'score (/ (float killed) total))))
                 (assq-delete-all 'mutation entry))))
      ;; `json-read' gives an alist; replace this module's entry, keeping
      ;; every other module as it was.
      (setcdr (assq 'modules data)
              (cons (cons module updated)
                    (assq-delete-all module modules))))
    (with-temp-file path
      (insert (json-encode data) "\n"))
    path))

(defun tuned-mutate-run ()
  "Mutate one module and write its score; exit non-zero below 80%."
  (let* ((module (tuned-mutate--module-name
                  (or (getenv "TUNED_MUTATE_MODULE")
                      (error "TUNED_MUTATE_MODULE is not set"))))
         (source (expand-file-name (format "lisp/%s.el" module) tuned-mutate-dir))
         (limit (string-to-number (or (getenv "TUNED_MUTATE_MAX") "15")))
         (work (make-temp-file "tuned-mutate-" t))
         sites (killed 0) (total 0))
    (unless (file-readable-p source)
      (error "no module source: %s" source))
    (with-temp-buffer
      (insert-file-contents source)
      (emacs-lisp-mode)
      (setq sites (tuned-mutate--sites (current-buffer))))
    (setq sites (seq-take sites limit))
    (unwind-protect
        (dolist (index (number-sequence 0 (1- (length sites))))
          (let ((directory (expand-file-name (format "mutant-%d" index) work)))
            (tuned-mutate--write source sites index directory)
            (setq total (1+ total))
            (unless (zerop (tuned-mutate--run-tests
                            directory module work))
              (setq killed (1+ killed))))
          (message "mutate: %s %d/%d killed" module killed total))
      (ignore-errors (delete-directory work t)))
    (when (zerop total)
      (error "no mutation site in %s" module))
    (tuned-mutate--update-volume module killed total)
    (princ (format "mutate: %s mutation score %.2f (%d/%d)\n"
                   module (/ (float killed) total) killed total))
    (kill-emacs (if (< (/ (float killed) total) 0.8) 1 0))))

(provide 'tuned-mutate)
;;; tuned-mutate.el ends here
