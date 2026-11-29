;;; tuned-early.el --- early startup settings for tuned-emacs -*- lexical-binding: t; -*-
;; Loaded by early-init.el after it puts lisp/ on load-path.  The slow-start
;; recorder is the first thing here, so it measures every load after it.

;; Slow-start recorder: the time each file finishes loading.  When init takes
;; more than `tuned-slow-start-seconds', the longest stretches, the fresh .eln
;; files and our files loaded from source go to startup-slow.log, so a slow
;; start that cannot be reproduced on demand still leaves evidence.  Otherwise
;; the list is dropped.  Cost: one cons per loaded file.
;; Set by the profile stub, or by package.el and comp.el later; declared so
;; the byte compiler knows they are special.
(defvar tuned-dotfiles)
(defvar package-native-compile)
(defvar package-pinned-packages)
(defvar native-comp-async-report-warnings-errors)
(defvar warning-suppress-log-types)

(defvar tuned-slow-start-seconds 3)
(defvar tuned--start-loads nil "(TIME . FILE) for each finished load, newest first.")
(defun tuned--note-load (file) (push (cons (float-time) file) tuned--start-loads))
(add-hook 'after-load-functions #'tuned--note-load)

(defun tuned--slow-start-report (&optional log)
  "Write the startup record to LOG (startup-slow.log) if init was slow.
Returns the file written, or nil."
  (remove-hook 'after-load-functions #'tuned--note-load)
  (let* ((init (float-time (time-subtract after-init-time before-init-time)))
         (log (or log (expand-file-name "startup-slow.log" user-emacs-directory)))
         (events (reverse tuned--start-loads))
         (prev (float-time before-init-time))
         gaps)
    (setq tuned--start-loads nil)
    (when (> init tuned-slow-start-seconds)
      (ignore-errors
        (dolist (e events)
          (push (list (- (car e) prev) (- (car e) (float-time before-init-time)) (cdr e)) gaps)
          (setq prev (car e)))
        (with-temp-file log
          (insert (format "%s  init %.2f s, %d files loaded\n\n"
                          (format-time-string "%F %T") init (length events)))
          (insert "Longest stretches before a load finished (stretch, at, file):\n")
          (dolist (g (seq-take (sort gaps (lambda (a b) (> (car a) (car b)))) 15))
            (insert (format "  %6.3f s  %6.3f s  %s\n" (nth 0 g) (nth 1 g) (nth 2 g))))
          (when (boundp 'comp-loaded-comp-units-h)
            (insert "\nUser .eln files loaded, built in the last day (age):\n")
            (maphash (lambda (f _)
                       (when (string-match-p "eln-cache" f)
                         (let ((age (float-time (time-subtract
                                                 nil (file-attribute-modification-time
                                                      (file-attributes f))))))
                           (when (< age 86400)
                             (insert (format "  %7.0f s  %s\n" age (file-name-nondirectory f)))))))
                     comp-loaded-comp-units-h))
          ;; A trampoline compiled on the main thread is the block this log
          ;; exists to find: list the ones written after this start began.
          (let ((version (and (boundp 'comp-native-version-dir)
                              comp-native-version-dir))
                built)
            (when (and version (boundp 'native-comp-eln-load-path))
              (dolist (dir native-comp-eln-load-path)
                (let ((d (expand-file-name version
                                           (file-name-as-directory
                                            (expand-file-name dir)))))
                  (when (file-directory-p d)
                    (dolist (f (directory-files d t "\\`subr--trampoline-.*\\.eln\\'"))
                      (let ((mtime (float-time
                                    (file-attribute-modification-time
                                     (file-attributes f)))))
                        (when (>= mtime (float-time before-init-time))
                          (push (cons (file-name-nondirectory f) mtime) built))))))))
            (when built
              (insert "\nTrampolines built during this start (age):\n")
              (dolist (b (sort built (lambda (a b) (< (cdr a) (cdr b)))))
                (insert (format "  %7.0f s  %s\n"
                                (float-time (time-subtract nil (cdr b)))
                                (car b))))))
          (insert "\nOur files loaded from source:\n")
          (dolist (e events)
            (when (and (string-prefix-p (expand-file-name "tuned-emacs/" tuned-dotfiles) (cdr e))
                       (string-suffix-p ".el" (cdr e)))
              (insert "  " (cdr e) "\n")))
          (insert "\nEvery load (at, file):\n")
          (dolist (e events)
            (insert (format "  %7.3f  %s\n" (- (car e) (float-time before-init-time)) (cdr e)))))
        (message "Slow start: %.1f s; details in %s" init log)
        log))))
(add-hook 'emacs-startup-hook #'tuned--slow-start-report)

;; ffap works out its C and C++ include folders when it loads, by running
;; gcc, clang and g++ (`ffap--c-path').  Embark loads ffap during init, and on
;; macOS those commands are xcrun shims that sometimes hang: the slow-start
;; log showed 12.1 of 13.3 s spent there.  With the variables already set,
;; ffap's `defvar' skips that work; the folders matter only for following an
;; #include with ffap.
(defvar ffap-c-path '("/usr/include" "/usr/local/include"))
(defvar ffap-c++-path ffap-c-path)

;; Startup speed: no GC during init, back to a moderate threshold afterwards.
;; (Not also clearing `file-name-handler-alist': batch child Emacs loads would
;; then read `.el.gz' files raw, since the .gz handler is missing.)
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 128 1024 1024))))

;; Disable window chrome before the first frame is drawn.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)

;; Start maximized: the first frame is created with this size, so it never
;; shows as a normal window first.  (Setting it in init.el came too late.)
(push '(fullscreen . maximized) default-frame-alist)

;; Packages run as byte code: no JIT (it compiles in the background on first
;; use and slows the whole machine) and no native compile on install.  Emacs's
;; own Lisp stays native (it ships compiled).  Advising a C primitive still
;; needs a "trampoline", compiled once on the main thread and cached in
;; eln-cache; `just emacs-check' builds them in batch, before a GUI start.
;; Crafted sets `load-prefer-newer' to t while its modules load, so an edited
;; .el wins over an older .elc.  The effective setting is made in init.el,
;; after Crafted: normal starts prefer compiled files, and TUNED_DEV=1 keeps
;; the source-preferring behaviour while developing.
(setq native-comp-jit-compilation nil  ; no on-the-fly compiles: they block the main thread
      package-native-compile nil          ; do not pre-compile packages nobody uses
      native-comp-async-report-warnings-errors 'silent)

;; Compiled packages are not portable across Emacs versions.
(setq package-user-dir
      (expand-file-name (format "elpa-%d.%d" emacs-major-version emacs-minor-version)
                        user-emacs-directory))

;; Defer package archive reads: `package-initialize' reads every archive
;; cache from disk on each start.  With this nil, Crafted skips it, and
;; init.el activates installed packages with `package-activate-all' and
;; reads the archives only when a selected package is missing.
(setq package-enable-at-startup nil)

;; Emacs 31 warns about every third-party file without a lexical-binding
;; cookie (e.g. spacemacs-theme); not actionable here.
(setq warning-suppress-log-types '((files missing-lexbind-cookie)))

;; The tagged evil release (1.15.0 on NonGNU ELPA) breaks on Emacs 30+
;; (void-variable evil-mode-buffers); take the evil family from MELPA.
;; Set the archives and priorities directly instead of loading
;; `crafted-early-init-config', whose `(require 'package)' pulls in 37
;; files (url, auth-source, json, eieio, cus-edit, ...) on every start.
(defvar package-archives
  '(("gnu"    . "https://elpa.gnu.org/packages/")
    ("nongnu" . "https://elpa.nongnu.org/nongnu/")
    ("stable" . "https://stable.melpa.org/packages/")
    ("melpa"  . "https://melpa.org/packages/")))
(defvar package-archive-priorities
  '(("gnu"    . 99)
    ("nongnu" . 80)
    ("stable" . 70)
    ("melpa"  . 0)))
(defvar package-selected-packages nil)
(setq package-pinned-packages '((evil . "melpa")
                                (evil-collection . "melpa")
                                (evil-org . "melpa")))

(provide 'tuned-early)
;;; tuned-early.el ends here
