;;; tuned-test-volume.el --- write reports/test-volume.json -*- lexical-binding: t; -*-

;; P0 of doc/integration-test-plan.md.  The static ratchet owns the rule;
;; this runner records the same numbers for the coverage report.

;;; Code:

(require 'json)
(require 'tuned-static-tests)

(let* ((data (tuned-static--test-atoms))
       (code (nth 0 data))
       (tests (nth 1 data))
       (modules nil)
       (output (expand-file-name "../reports/test-volume.json"
                                 tuned-static--directory)))
  (maphash
   (lambda (module atoms)
     (push (cons module
                 (list (cons "code" atoms)
                       (cons "tests" (gethash module tests 0))
                       (cons "lines"
                             (with-temp-buffer
                               (insert-file-contents
                                (expand-file-name
                                 (format "lisp/%s.el" module)
                                 tuned-static--root))
                               (count-lines (point-min) (point-max))))))
           modules))
   code)
  (make-directory (file-name-directory output) t)
  (with-temp-file output
    (insert
     (json-encode
      (list (cons "emacs" emacs-version)
            (cons "repository"
                  (list (cons "code" (nth 2 data))
                        (cons "tests" (nth 3 data))))
            (cons "modules" (nreverse modules))))
     "\n"))
  (princ (format "test volume: %s\n" output)))

;;; tuned-test-volume.el ends here
