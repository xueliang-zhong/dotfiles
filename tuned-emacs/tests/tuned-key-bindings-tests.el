;;; tuned-key-bindings-tests.el --- keys point at defined commands -*- lexical-binding: t; -*-

;; WP5d of doc/quality-test-plan.md.  Run with the profile's packages
;; activated (`tuned test key-bindings'), because the tables use Evil and
;; Which-Key.  Every command reachable from a leader table must be defined
;; after startup; a stale command name is a dead key.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-key-bindings)

(defun tuned-key-bindings-test--maps ()
  "Return the leader keymaps and their names."
  (append
   (list (cons "SPC" tuned-leader-map)
         (cons "org" tuned-org-leader-map)
         (cons "elisp" tuned-elisp-leader-map))
   (mapcar (lambda (entry)
             (cons (format "major %s" (car entry)) (cdr entry)))
           tuned-major-leader-maps)))

(defun tuned-key-bindings-test--command (definition)
  "Return the command in DEFINITION, or nil for a prefix or label."
  (cond
   ((keymapp definition) nil)
   ((and (consp definition) (eq (car definition) 'menu-item))
    (let ((command (nth 2 definition)))
      (and (or (functionp command) (symbolp command)) command)))
   ((and (consp definition) (functionp (cdr definition)))
    (cdr definition))
   ((or (functionp definition) (symbolp definition)) definition)
   (t nil)))

(defun tuned-key-bindings-test--walk (name map path)
  "Collect dead commands in MAP, named NAME, under PATH."
  (let (dead)
    (map-keymap
     (lambda (event definition)
       (let ((key (format "%s %s" path
                          (if (characterp event)
                              (key-description (vector event))
                            (format "%S" event)))))
         (cond
          ((keymapp definition)
           (setq dead (append dead
                              (tuned-key-bindings-test--walk
                               name definition key))))
          (t
           (let ((command (tuned-key-bindings-test--command definition)))
             (when (and command
                        (not (functionp command)))
               (push (format "%s: %s -> %S" name key command)
                     dead)))))))
     map)
    dead))

(ert-deftest tuned-key-bindings-commands-are-defined ()
  "Every leader key points at a function or an autoload."
  (let ((dead nil))
    (dolist (entry (tuned-key-bindings-test--maps))
      (setq dead (append dead
                         (tuned-key-bindings-test--walk
                          (car entry) (cdr entry) ""))))
    (when dead
      (ert-fail (format "dead leader keys:\n%s"
                        (mapconcat #'identity (nreverse dead) "\n"))))))

(ert-deftest tuned-key-bindings-major-maps-are-keymaps ()
  "Every entry in `tuned-major-leader-maps' is a keymap."
  (dolist (entry tuned-major-leader-maps)
    (should (keymapp (cdr entry)))))

(provide 'tuned-key-bindings-tests)
;;; tuned-key-bindings-tests.el ends here
