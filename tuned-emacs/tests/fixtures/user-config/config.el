;;; config.el --- the WP9 sample user -*- lexical-binding: t; -*-

;; A user who sets every documented kind of option: a window-policy flag,
;; a registry size, a buffer name and an idle delay, plus one hook and one
;; key override.  J13 checks that each value survives the lazy module loads.

;;; Code:

(setq tuned-windows-refresh-on-selection nil)
(setq tuned-jobs-history-size 42)
(setq tuned-dired-preview-buffer-name "*tuned-sample-preview*")
(setq tuned-eln-opt-idle 2.0)

(defvar tuned-sample-home-hook nil
  "Set when the sample's `tuned-home-mode-hook' function runs.")
(add-hook 'tuned-home-mode-hook
          (lambda () (setq tuned-sample-home-hook t)))

(with-eval-after-load 'tuned-key-bindings
  (define-key tuned-leader-map (kbd "b h") #'tuned-jobs))

(provide 'tuned-sample-config)
;;; config.el ends here
