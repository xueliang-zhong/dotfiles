;;; init.el --- tuned-emacs manifest -*- lexical-binding: t; -*-

;; Target Emacs 31; 30 is the floor (built-in which-key, `restart-emacs').
(when (< emacs-major-version 30)
  (error "This profile needs Emacs 30+, this is %s" emacs-version))

(require 'tuned-core)
(require 'cl-lib)

;; Every load below goes through `tuned-load-module', `tuned-load-file' or
;; `tuned-protect': a broken module or user file is recorded and startup
;; continues.  The end of this file repeats the failures and points at
;; M-x tuned-doctor.  Only `tuned-core' itself is unguarded: without it no
;; later step has paths or version information to work with.

;; A user folder, when one exists, is on load-path and its machine-local file
;; loads before anything else.  No user folder is not an error.
(let ((user (tuned-user-folder)))
  (when user
    ;; Append: distribution modules still win if a helper has the same name.
    (add-to-list 'load-path (cdr user) t)
    (let ((local (tuned-user-file "local.el")))
      (when (and local (file-exists-p local))
        (tuned-load-file local "local.el")))))

;; Customize writes into its own file, never into this one.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (tuned-load-file custom-file "custom.el"))

;; User packages load before selection.  Crafted's base and package sets,
;; then our own packages, are all selected before tuned-bootstrap installs.
(let ((packages (tuned-user-file "packages.el")))
  (when (and packages (file-exists-p packages))
    (tuned-load-file packages "packages.el")))

(tuned-load-module 'tuned-crafted)
(when (fboundp 'tuned-crafted-select-packages)
  (tuned-protect "Crafted package selection"
                 #'tuned-crafted-select-packages))

(defconst tuned-packages
  '(evil-escape evil-surround winum avy yasnippet yasnippet-snippets
    magit evil-org diff-hl golden-ratio))
(dolist (pkg (append tuned-packages tuned-user-packages))
  (add-to-list 'package-selected-packages pkg))

(tuned-protect "package activation" #'package-activate-all)

;; early-init already put lisp/ on load-path, without a trailing slash.  Add
;; it here only when init.el is loaded on its own (tests, another profile),
;; and do not reorder an existing entry: init.el must not move lisp/ ahead of
;; a fixture or another deliberately prepended directory.
(unless (seq-some (lambda (dir)
                    (equal (file-name-as-directory dir)
                           (file-name-as-directory tuned-lisp-dir)))
                  load-path)
  (add-to-list 'load-path tuned-lisp-dir))

;; The install path: refresh, fetch, check and install missing packages.
;; `tuned-install-missing-packages' still signals when packages stay missing
;; (offline, a broken ELPA keyring); the wrapper records that and lets the
;; rest of the profile start with whatever is installed.
(tuned-load-module 'tuned-bootstrap)
(when (fboundp 'tuned-bootstrap)
  (tuned-protect "package bootstrap" #'tuned-bootstrap))

;; Generated from the `;;;###autoload' cookies by `bin/tuned sync'.
(tuned-load-file (expand-file-name "tuned-autoloads" tuned-lisp-dir)
                 "tuned-autoloads")

;; Crafted's modules load after the packages they need.
(when (fboundp 'tuned-crafted-load-modules)
  (tuned-protect "Crafted modules" #'tuned-crafted-load-modules))

;; Crafted's modules set `load-prefer-newer' to t with
;; `customize-set-variable', so a plain `setq' is undone when a theme is
;; enabled (`custom-theme-recalc-variable' re-applies the customized value).
;; Set it the same way.  A comment-only edit then does not reload the file as
;; source on the next start, re-run its advice, and force a trampoline compile
;; on the main thread.  Normal starts prefer the compiled files; TUNED_DEV=1
;; keeps Crafted's behaviour while developing.  A change is active at the next
;; start after `bin/tuned sync' (or after the idle child has compiled it).
(customize-set-variable 'load-prefer-newer (equal (getenv "TUNED_DEV") "1"))

;; ============================================================
;; The distribution's modules
;; ============================================================
(tuned-load-module 'tuned-key-bindings)
(tuned-load-module 'tuned-languages)  ; tree-sitter modes, no language server
(tuned-load-module 'tuned-windows) ; source and special buffers keep their windows
(when (featurep 'tuned-windows)
  (tuned-protect "tuned-windows-mode" (lambda () (tuned-windows-mode 1))))
(tuned-load-module 'tuned-completion) ; the C-n/C-p word completion menu
(tuned-load-module 'tuned-home)       ; recentf must record files from the start
(tuned-load-module 'tuned-git-status)
(tuned-load-module 'tuned-git-commands)
(with-eval-after-load 'org
  (tuned-load-module 'tuned-org-babel-async))
(tuned-load-module 'tuned-consult-spinner)
(tuned-load-module 'tuned-lookup)     ; K, without WoMan's synchronous formatting
(tuned-load-module 'tuned-eln-opt)    ; background native compilation, in a child
(when (featurep 'tuned-eln-opt)
  (tuned-protect "tuned-eln-opt-arm" #'tuned-eln-opt-arm))

;; ============================================================
;; The user's configuration
;; ============================================================
;; No user folder, or one without config.el, is not an error: the
;; distribution defaults still work.  A broken config.el is recorded like a
;; broken module, so the profile still starts and doctor names the error.
(let ((config (tuned-user-file "config.el")))
  (when (and config (file-exists-p config))
    (tuned-load-file config "config.el")))

;; Language modes start last, so the user's `config.el' can set
;; `tuned-languages-enabled-modes' and `tuned-languages-auto-install' with
;; plain `setq' before the tree-sitter mappings are built.
(when (fboundp 'tuned-languages-enable)
  (tuned-protect "tuned-languages-enable" #'tuned-languages-enable))

;; ============================================================
;; Keep the package list complete
;; ============================================================
(defun tuned-refresh-selected-packages (&rest _)
  "Add every package in `tuned-packages' to `package-selected-packages'."
  (dolist (pkg (append tuned-packages tuned-user-packages))
    (add-to-list 'package-selected-packages pkg))
  (customize-set-variable 'package-selected-packages package-selected-packages))

(tuned-protect "package selection refresh" #'tuned-refresh-selected-packages)
(add-hook 'enable-theme-functions #'tuned-refresh-selected-packages)

;; One line when something above was broken, with the next step.  The doctor
;; shows the same failures with their full errors.
(tuned-report-load-failures)
