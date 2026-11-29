;;; init.el --- tuned-emacs manifest -*- lexical-binding: t; -*-

;; Target Emacs 31; 30 is the floor (built-in which-key, `restart-emacs').
(when (< emacs-major-version 30)
  (error "This profile needs Emacs 30+, this is %s" emacs-version))

(require 'tuned-core)
(require 'cl-lib)

;; A user folder, when one exists, is on load-path and its machine-local file
;; loads before anything else.  No user folder is not an error.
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
    magit evil-org diff-hl golden-ratio))
(dolist (pkg (append tuned-packages tuned-user-packages))
  (add-to-list 'package-selected-packages pkg))

(package-activate-all)

;; Our modules go before the install path.
(add-to-list 'load-path tuned-lisp-dir)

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
(require 'tuned-windows)          ; source and special buffers keep their windows
(tuned-windows-mode 1)
(require 'tuned-completion)       ; the C-n/C-p word completion menu
(require 'tuned-home)             ; recentf must record files from the start
(require 'tuned-git-status)
(require 'tuned-git-commands)
(with-eval-after-load 'org
  (require 'tuned-org-babel-async))
(require 'tuned-consult-spinner)
(require 'tuned-lookup)          ; K, without WoMan's synchronous formatting
;; tuned-eln-opt is not loaded here: background native compilation is opt-in.
;; Enable it with (tuned-eln-opt-arm) in your config.el.

;; ============================================================
;; The user's configuration
;; ============================================================
;; No user folder, or one without config.el, is not an error: the
;; distribution defaults still work.
(let ((config (tuned-user-file "config.el")))
  (when (and config (file-exists-p config))
    (load config nil t)))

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
