;;; init.el --- tuned-emacs manifest -*- lexical-binding: t; -*-

;; Target Emacs 31; 30 is the floor (built-in which-key, `restart-emacs').
(when (< emacs-major-version 30)
  (error "This profile needs Emacs 30+, this is %s" emacs-version))

(require 'tuned-core)
(require 'cl-lib)

;; A user folder, when one exists, is on load-path and its machine-local file
;; loads before anything else.  Until the user folder is the only config
;; route, a missing one still falls back to personal.el below.
(let ((user (tuned-user-folder)))
  (when user
    (add-to-list 'load-path (cdr user))
    (let ((local (tuned-user-file "local.el")))
      (when (and local (file-exists-p local))
        (load local nil t)))))

;; Customize writes into its own file, never into this one.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file) (load custom-file nil :nomessage))

;; User packages load before selection.  Crafted's base and package sets,
;; then our own packages, are all selected before tuned-bootstrap installs.
(let ((packages (tuned-user-file "packages.el")))
  (when (and packages (file-exists-p packages))
    (load packages nil t)))

(require 'tuned-crafted)
(tuned-crafted-select-packages)

(defconst tuned-packages
  '(evil-escape evil-surround winum avy yasnippet yasnippet-snippets
    magit evil-org org-superstar golden-ratio spacemacs-theme doom-themes
    just-mode lua-mode graphviz-dot-mode markdown-mode diff-hl
    persistent-scratch
    pyim pyim-basedict posframe))       ; Chinese input inside Emacs
(dolist (pkg (append tuned-packages tuned-user-packages))
  (add-to-list 'package-selected-packages pkg))

(package-activate-all)

;; Our modules and the example's helpers go before the install path.
(add-to-list 'load-path tuned-lisp-dir)
(add-to-list 'load-path (expand-file-name "example" tuned-root))

;; The install path: refresh, fetch, check and install missing packages.
(require 'tuned-bootstrap)
(tuned-bootstrap)

;; Generated from the `;;;###autoload' cookies by `bin/tuned sync'.
(load (expand-file-name "tuned-autoloads" tuned-lisp-dir) nil t)

;; Crafted's modules load after the packages they need.
(tuned-crafted-load-modules)

;; ============================================================
;; The distribution's modules
;; ============================================================
(require 'tuned-key-bindings)
(require 'tuned-home)             ; recentf must record files from the start
(require 'tuned-git-status)
(require 'tuned-git-commands)
(with-eval-after-load 'org
  (require 'tuned-org-babel-async))
(require 'tuned-consult-spinner)
(require 'tuned-eln-opt)
(tuned-eln-opt-arm)

;; ============================================================
;; The user's configuration
;; ============================================================
;; The user folder's config.el loads last.  Until 4.2 removes the old route,
;; no user folder falls back to personal.el or the author's example.
(let ((config (tuned-user-file "config.el")))
  (if config
      (load config nil t)
    (defvar tuned-load-example nil
      "Non-nil loads example/xueliang.el instead of personal.el.")
    (load (expand-file-name (if tuned-load-example
                                "example/xueliang"
                              "personal")
                            tuned-root))))

;; ============================================================
;; Keep the package list complete
;; ============================================================
(defun tuned-refresh-selected-packages (&rest _)
  "Add every package in `tuned-packages' to `package-selected-packages'."
  (dolist (pkg (append tuned-packages tuned-user-packages))
    (add-to-list 'package-selected-packages pkg))
  (customize-set-variable 'package-selected-packages package-selected-packages))

(tuned-refresh-selected-packages)
(add-hook 'enable-theme-functions #'tuned-refresh-selected-packages)
