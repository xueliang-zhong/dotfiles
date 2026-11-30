;;; config.el --- your own Emacs settings -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; This is the starting point for a user folder.  The distribution loads it
;; last, after its own modules, so anything you set here wins over the
;; defaults.  It starts empty on purpose: the defaults come from Crafted and
;; from tuned-emacs/lisp/, and you add your own choices here.
;;
;; The user folder is looked up in this order:
;;   1. the profile stub's `tuned-user-dir';
;;   2. $TUNED_EMACS_USER_DIR;
;;   3. $XDG_CONFIG_HOME/tuned-emacs/ (usually ~/.config/tuned-emacs/);
;;   4. ~/.tuned-emacs.d/.
;;
;; It holds three optional files:
;;   local.el     machine-specific paths, loaded first;
;;   packages.el  extra packages, loaded before selection;
;;   config.el    this file, loaded last.
;;
;; Where to start:
;; - `SPC f e d` opens this file, or a copy of it when no user folder exists.
;; - Put machine-specific paths in local.el, not here.
;; - Put extra packages in packages.el as `tuned-user-packages'.
;; - Language modes use installed tree-sitter grammars only.  Build missing
;;   grammars with `M-x tuned-languages-install-grammars'; it runs in the
;;   background and never prompts while you open a file.
;;
;; Rules that keep this file safe to edit:
;; - Use only plain Emacs APIs and the modules in tuned-emacs/lisp/.
;;   Crafted functions and variables exist only when Crafted has loaded,
;;   which is before this file, but they can change between releases.
;; - Keep the no-byte-compile cookie on the first line.  This file is loaded
;;   from source, so a stale .elc can never be used.
;; - Keep the file small; move anything that grows into its own file in the
;;   user folder and require it from here.

;;; Code:

;;; config.el ends here
