;;; integration-keys-tests.el --- C6 keys run -*- lexical-binding: t; -*-

;; P2 of doc/integration-test-plan.md.  Run with `tuned test --integration'.
;; This is the safe-key subset; the full C6.1 matrix still needs the
;; exclusion list of machine-changing keys.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-key-bindings)

(ert-deftest tuned-integration-c6.1-safe-leader-keys-run ()
  "A safe subset of leader keys reaches its command without an error."
  (let ((buffer (get-buffer-create "*tuned-integration-keys*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (erase-buffer)
            (insert "hello\n")
            (fundamental-mode)
            (switch-to-buffer buffer))
          (cl-letf (((symbol-function 'read-from-minibuffer)
                     (lambda (&rest _) (signal 'quit nil)))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _) (signal 'quit nil)))
                    ((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (signal 'quit nil)))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (signal 'quit nil))))
            (dolist (keys '("a j"))
              (condition-case err
                  (execute-kbd-macro (kbd keys))
                (quit nil)
                (error (ert-fail (format "%s signalled: %s"
                                         keys (error-message-string err)))))))
          (should (buffer-live-p buffer)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(provide 'integration-keys-tests)
;;; integration-keys-tests.el ends here
