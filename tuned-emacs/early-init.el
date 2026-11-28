;;; early-init.el --- Crafted Emacs profile -*- lexical-binding: t; -*-
;; Loaded by the stub in ~/.emacs-profiles/tuned-emacs/early-init.el, which
;; defines `tuned-dotfiles' and `tuned-crafted-home'.
;;
;; The body lives in lisp/tuned-early.el.  Only the path is set up here:
;; load-path is not populated yet, so the file is loaded by its full path.
;; The slow-start recorder at the top of tuned-early.el must still run before
;; everything else, so this file stays as small as possible.

(add-to-list 'load-path (expand-file-name "tuned-emacs/lisp" tuned-dotfiles))
(load (expand-file-name "tuned-emacs/lisp/tuned-early" tuned-dotfiles) nil t)
