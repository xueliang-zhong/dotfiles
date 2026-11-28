;;; packages.el --- extra packages for this user -*- lexical-binding: t; -*-

;;; Commentary:

;; Packages listed here are added to the distribution's selection.  They are
;; installed by the normal start, and `package-autoremove' keeps them.
;;
;; Git packages use the format of `tuned-vc-packages': a URL and a revision.
;; Leave both lists empty until you need them.

;;; Code:

(defvar tuned-user-packages
  '()
  "Packages this user adds to the distribution's selection.")

(defvar tuned-user-vc-packages
  '()
  "Git packages this user adds, as (NAME :url URL :rev REVISION).")

;;; packages.el ends here
