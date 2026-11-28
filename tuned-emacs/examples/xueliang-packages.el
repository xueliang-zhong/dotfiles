;;; xueliang-packages.el --- the author's extra packages -*- lexical-binding: t; -*-

;;; Commentary:

;; The author's packages, added to the distribution's own selection.  Themes,
;; file modes and the Chinese input stack are taste, not dependencies of
;; tuned-emacs/lisp/.

;;; Code:

(setq tuned-user-packages
      '(spacemacs-theme doom-themes lua-mode just-mode graphviz-dot-mode
        markdown-mode org-superstar pyim pyim-basedict posframe
        persistent-scratch))

(setq tuned-user-vc-packages
      '((pyim-tsinghua-dict
         :url "https://github.com/redguardtoo/pyim-tsinghua-dict"
         :rev "9f4a665db629b20a04d4ee6b93582b0abe73e977")))

;;; xueliang-packages.el ends here
