;;; tuned-crafted.el --- the only file that names Crafted -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools

;;; Commentary:
;; Crafted's base, package sets and modules.  init.el calls the two functions
;; in the order the profile needs: select packages before tuned-bootstrap,
;; load modules after the packages exist.

;;; Code:

;; Crafted's and Evil's variables are set here before their packages load;
;; declaring them keeps the byte compiler from treating them as free.
(defvar tuned-crafted-home)
(defvar crafted-init-auto-save-customized)
(defvar crafted-init-auto-save-selected-packages)
(defvar evil-collection-key-blacklist)
(defvar package-selected-packages)
(declare-function consult-preview-at-point-mode "consult" (&optional arg))
(declare-function crafted-completion-corfu-eshell "crafted-completion-config" ())

;; Set before `crafted-init-config' loads, so Crafted skips its root lookup.
(defvar crafted-emacs-home tuned-crafted-home)

(defun tuned-crafted-select-packages ()
  "Load Crafted's base and package sets, before any package is installed."
  ;; Crafted writes custom.el and the selected-package list back on every
  ;; start.  I set my options explicitly, so nothing needs saving at startup.
  (setq crafted-init-auto-save-customized nil
        crafted-init-auto-save-selected-packages nil)
  (load (expand-file-name "modules/crafted-init-config" tuned-crafted-home))
  (require 'crafted-completion-packages) ; vertico, consult, orderless, cape
  ;; This profile has its own completion menu (`tuned-completion').  Crafted
  ;; still selects corfu and corfu-terminal; drop them here so the install
  ;; path does not put them back and `package-autoremove' can remove them.
  (setq package-selected-packages
        (delq 'corfu (delq 'corfu-terminal package-selected-packages)))
  (require 'crafted-evil-packages)
  (require 'crafted-org-packages))

(defun tuned-crafted-load-modules ()
  "Load the Crafted modules and apply the overrides this profile needs."
  ;; evil-collection binds keys in many modes; keep SPC and `,' out of them
  ;; so both leaders work everywhere.  Must be set before the evil module.
  (setq evil-collection-key-blacklist '("SPC" ","))
  (require 'crafted-defaults-config)   ; sane built-in defaults
  (require 'crafted-completion-config) ; vertico, consult, cape
  ;; Crafted's Cape block puts this on `eshell-mode-hook' even when corfu is
  ;; absent; it calls `corfu-mode', which would be a void function here.
  (remove-hook 'eshell-mode-hook #'crafted-completion-corfu-eshell)
  (require 'crafted-evil-config)       ; evil + evil-collection
  (require 'crafted-org-config)        ; Org basics

  (customize-set-variable 'evil-want-C-h-delete nil) ; C-h stays the help prefix
  (with-eval-after-load 'ispell                      ; no spell checking everywhere
    (remove-hook 'text-mode-hook #'flyspell-mode)
    (remove-hook 'prog-mode-hook #'flyspell-prog-mode))

  ;; Consult 3.4 removed `consult-preview-at-point-mode', but Crafted still
  ;; puts it on `embark-collect-mode-hook'.  That hook then breaks every
  ;; Embark Collect buffer, including the collect fallback `embark-export'
  ;; uses for types without a dedicated exporter (e.g. imenu).  Embark-Consult
  ;; already adds the replacement, `consult--default-completion-list-preview-setup'.
  (remove-hook 'embark-collect-mode-hook #'consult-preview-at-point-mode))

(provide 'tuned-crafted)
;;; tuned-crafted.el ends here
