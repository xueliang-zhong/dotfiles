;;; tuned-eln-opt.el --- Native-compile what you used, in a child Emacs -*- lexical-binding: t; -*-

;; Author: Xueliang Zhong
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (tuned-async "0.1.0"))
;; Keywords: lisp, compile, performance

;;; Commentary:
;;
;;   M-x tuned-eln-opt-start    compile the files of your history, in a
;;                              child Emacs
;;
;; `init.el' loads this module and arms the once-per-session idle run.  The
;; child also builds the cached trampolines of advised C primitives, including
;; primitives that were advised in an earlier session but are not loaded yet
;; (see `tuned-eln-opt/advised.eld').
;;
;; The child reads savehist and recentf (as data, never evaluated), turns the
;; commands and modes into their source files, and native-compiles each one
;; with `native-compile'.  Files that fail are recorded and skipped until their
;; source changes.  Advice added while the child loads the profile makes Emacs
;; build the trampolines of advised C primitives, so those are ready too.
;; The main Emacs does no compiling; the .eln files are loaded at the next start.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'tuned-async)
(require 'tuned-spinner)
(require 'tuned-windows)

;; The evaluator is only needed to build a child's command line, so it loads
;; on first use instead of with the profile.
(declare-function tuned-async-child-command "tuned-async-evaluate" (&rest args))
;; A background compile is a maintenance task; the registry loads on the
;; first one, not at startup.
(autoload 'tuned-jobs-register "tuned-jobs" nil nil)

;; The trace macro and the follower are used in the child run; the child loads
;; the profile, which autoloads them too.  Byte-compiling needs them defined.
(eval-when-compile (require 'tuned-perf-trace))
(declare-function tuned-perf-follow-marker "tuned-perf-trace" (prefix))
;; Called by the expansion of `tuned-perf-with-span', which this file uses.
(declare-function tuned-perf--record "tuned-perf-trace")
(declare-function tuned-perf--elapsed "tuned-perf-trace" ())
(declare-function tuned-perf--main-push "tuned-perf-trace" (name &optional args))
(declare-function tuned-perf--main-close "tuned-perf-trace" (slice &optional name args))
(defvar savehist-additional-variables)
(declare-function tuned-perf-follow-finish "tuned-perf-trace" ())
(declare-function comp-trampoline-filename "comp-common" (subr-name))
(declare-function comp-eln-load-path-eff "comp-common" ())
(declare-function comp-trampoline-compile "comp" (subr-name))

(defgroup tuned-eln-opt nil
  "Native-compile the files of your history in a child Emacs."
  :group 'lisp)

(defvar tuned-eln-opt-state-dir (expand-file-name "tuned-eln-opt/" user-emacs-directory)
  "Folder holding the failed list and the pid of the running child.")

(defun tuned-eln-opt--state (name)
  (expand-file-name name tuned-eln-opt-state-dir))

(defcustom tuned-eln-opt-state-max-bytes (* 8 1024 1024)
  "Largest history or recentf file `tuned-eln-opt--read-setq' will read.
A bigger file is ignored with one message, so a corrupt or runaway state
file cannot make startup spend unbounded time and memory."
  :type 'natnum
  :group 'tuned-eln-opt)

(defun tuned-eln-opt--read-setq (file var)
  "The value of VAR in FILE, a file of `setq' forms written by savehist or
recentf.  Read, never evaluated; nil when absent or too large."
  (when (file-regular-p file)
    (let ((size (file-attribute-size (file-attributes file))))
      (if (> size tuned-eln-opt-state-max-bytes)
          (progn
            (message "tuned-eln-opt: ignoring %s: %d bytes, limit is %d"
                     file size tuned-eln-opt-state-max-bytes)
            nil)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (let ((found nil))
          (condition-case nil
              (while (not found)
                (let ((form (read (current-buffer))))
                  (when (and (consp form) (eq (car form) 'setq)
                             ;; A circular or dotted pair list would make the
                             ;; walk below loop or signal; it is not history.
                             (proper-list-p (cdr form)))
                    (let ((pairs (cdr form)))
                      (while pairs
                        (when (eq (car pairs) var)
                          (let* ((v (cadr pairs))
                                 ;; savehist and recentf write 'VALUE: unquote it.
                                 (value (if (eq (car-safe v) 'quote) (cadr v) v)))
                            ;; Only proper lists are usable by the callers, which
                            ;; map over the value.  A circular list is corrupt.
                            (when (or (not (listp value)) (proper-list-p value))
                              (setq found (list value)))))
                        (setq pairs (cddr pairs)))))))
            (error nil))
          (car found)))))))

(defun tuned-eln-opt--roots ()
  "Folders whose sources may be compiled: Emacs's library folder, the package
folder, the profile folder, and the whole distro (tuned-emacs/)."
  (delq nil
        (list (and (boundp 'lisp-directory)
                   (file-name-as-directory (expand-file-name lisp-directory)))
              (and (boundp 'package-user-dir)
                   (file-name-as-directory (expand-file-name package-user-dir)))
              (and (boundp 'user-emacs-directory)
                   (file-name-as-directory (expand-file-name user-emacs-directory)))
              (and (fboundp 'tuned-user-folder)
                   (cdr (tuned-user-folder)))
              (and (boundp 'tuned-root) tuned-root))))

(defun tuned-eln-opt--trusted-p (file)
  "FILE is a regular, readable .el under one of the roots, not a link."
  ;; Compare real paths: ~/.emacs.d may be a link to the profile folder.
  (let* ((raw (expand-file-name file))
         (f (or (ignore-errors (file-truename raw)) raw)))
    (and (or (string-suffix-p ".el" f) (string-suffix-p ".el.gz" f))
         (file-regular-p f) (not (file-symlink-p raw))
         (seq-some (lambda (r)
                     (string-prefix-p (or (ignore-errors (file-truename r)) r) f))
                   (tuned-eln-opt--roots)))))

(defun tuned-eln-opt--source-of-symbol (sym)
  "The .el file that defines the Lisp function SYM, or nil."
  ;; A C primitive has no Lisp source; a native Lisp function is a subr too,
  ;; so ask `native-comp-function-p' to tell the two apart.
  (when (and (symbolp sym) (fboundp sym)
             (let ((fn (indirect-function sym)))
               (or (not (subrp fn)) (native-comp-function-p fn))))
    (let* ((file (symbol-file sym 'defun))
           (el (and file (replace-regexp-in-string "\\.elc\\'" ".el" file)))
           (src (and el (cond ((file-exists-p el) el)
                              ((file-exists-p (concat el ".gz")) (concat el ".gz"))))))
      (and src (tuned-eln-opt--trusted-p src) src))))

(defun tuned-eln-opt--commands (raw)
  "The command names in RAW, savehist's list of strings, as symbols."
  (mapcar (lambda (c) (if (stringp c) (intern c) c)) (and (listp raw) raw)))

(defvar tuned-eln-opt-minor-modes nil
  "Minor modes that were enabled when savehist last saved, as strings.
Saved by savehist (see `tuned-eln-opt--remember-minor-modes'), so that the
child can find their source files the same way it finds commands.")

(defun tuned-eln-opt--remember-minor-modes ()
  "Record the minor modes enabled now, globally or in some buffer.
Runs in `savehist-save-hook', so the list is written with the history."
  (let ((modes (append global-minor-modes
                       (cl-loop for buf in (buffer-list)
                                append (buffer-local-value 'local-minor-modes buf)))))
    (dolist (mode (delete-dups (delq nil modes)))
      (when (and (symbolp mode) (fboundp mode))
        (add-to-history 'tuned-eln-opt-minor-modes (symbol-name mode) 200)))))

(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'tuned-eln-opt-minor-modes)
  (add-hook 'savehist-save-hook #'tuned-eln-opt--remember-minor-modes))

(defun tuned-eln-opt--minor-modes (raw)
  "The minor mode names in RAW, savehist's list of strings, as symbols."
  (mapcar (lambda (m) (if (stringp m) (intern m) m)) (and (listp raw) raw)))

(defcustom tuned-eln-opt-scope '(savehist minor-modes recentf packages distro)
  "Which sources tuned-eln-opt compiles by itself.
Where a source comes from: `savehist' (the commands you ran),
`minor-modes' (the minor modes that were enabled), `recentf' (the major
modes of your recent files and the recent Emacs Lisp files).  Where a
file lies: `packages' (Emacs's own libraries, installed packages and the
profile folder) or `distro' (tuned-emacs/).  The explicit commands
`tuned-eln-opt-compile' and `tuned-eln-opt-compile-file' ignore this
option."
  :type '(set (const :tag "Commands in savehist" savehist)
              (const :tag "Minor modes that were enabled" minor-modes)
              (const :tag "Major modes and Lisp files in recentf" recentf)
              (const :tag "Emacs's libraries, installed packages, profile folder" packages)
              (const :tag "tuned-emacs/ distro" distro))
  :group 'tuned-eln-opt)

(defun tuned-eln-opt--distro-file-p (src)
  "Non-nil when SRC lies under the distro folder tuned-emacs/."
  (let ((root (and (boundp 'tuned-root) tuned-root)))
    (and root
         (ignore-errors
           (string-prefix-p (file-truename root) (file-truename src))))))

(defun tuned-eln-opt--distro-test-p (src)
  "Non-nil when SRC is a test file of the distribution.
Its kit is only on the test `load-path', which the compile child does not
have, so native-compiling one can only fail.  A forced compile still tries."
  (let ((root (and (boundp 'tuned-root) tuned-root)))
    (and root
         (ignore-errors
           (string-prefix-p
            (file-truename (file-name-as-directory
                            (expand-file-name "tests" root)))
            (file-truename src))))))

(defun tuned-eln-opt--scoped (label src why)
  "The row (LABEL SOURCE WHY).  A source outside `tuned-eln-opt-scope' is dropped
from the row, and WHY says which scope it is outside."
  (cond ((null src) (list label nil why))
        ((memq (if (tuned-eln-opt--distro-file-p src) 'distro 'packages) tuned-eln-opt-scope)
         (list label src nil))
        (t (list label nil (format "outside tuned-eln-opt-scope (%s)"
                                   (if (tuned-eln-opt--distro-file-p src) "distro" "packages"))))))

(defun tuned-eln-opt--recent-rows (recent)
  "Rows for the recentf files: (LABEL SOURCE WHY).  A file is a source when it is
Emacs Lisp in a trusted root."
  (mapcar (lambda (file)
            (let* ((f (expand-file-name file))
                   (src (and (tuned-eln-opt--trusted-p f) f)))
              (tuned-eln-opt--scoped "recentf" src
                                  (cond (src nil)
                                        (t "outside the trusted roots")))))
          (seq-filter (lambda (f)
                        (and (stringp f)
                             (or (string-suffix-p ".el" f) (string-suffix-p ".el.gz" f))))
                      (and (listp recent) recent))))

(defun tuned-eln-opt--symbol-row (label sym)
  "The row for the function or mode SYM, labelled LABEL."
  (let ((src (tuned-eln-opt--source-of-symbol sym)))
    (tuned-eln-opt--scoped label src (and (null src) (tuned-eln-opt--why-no-source sym)))))

(defun tuned-eln-opt--distro-rows ()
  "A row for every Emacs Lisp file of the distro (tuned-emacs/*.el and
lisp/*.el), whether or not the history mentions it."
  (let* ((dir (and (boundp 'tuned-root) tuned-root))
         (files (and dir (file-directory-p dir)
                     (append (directory-files dir t "\\.el\\'")
                             (let ((lisp (expand-file-name "lisp" dir)))
                               (and (file-directory-p lisp)
                                    (directory-files lisp t "\\.el\\'")))))))
    (mapcar (lambda (f)
              (let ((src (and (tuned-eln-opt--trusted-p f) f)))
                (tuned-eln-opt--scoped "distro" src
                                    (if src nil "outside the trusted roots"))))
            files)))

(defun tuned-eln-opt--rows ()
  "Every history entry in `tuned-eln-opt-scope' as a row (LABEL SOURCE WHY).
SOURCE is nil when the entry has no source; WHY then says why."
  (let* ((savehist-path (or (and (boundp 'savehist-file) savehist-file)
                            (expand-file-name "history" user-emacs-directory)))
         (recentf-path (or (and (boundp 'recentf-save-file) recentf-save-file)
                           (expand-file-name "recentf.eld" user-emacs-directory)))
         (commands (and (memq 'savehist tuned-eln-opt-scope)
                        (tuned-eln-opt--read-setq savehist-path 'extended-command-history)))
         (minors (and (memq 'minor-modes tuned-eln-opt-scope)
                      (tuned-eln-opt--read-setq savehist-path 'tuned-eln-opt-minor-modes)))
         (recent (and (memq 'recentf tuned-eln-opt-scope)
                      (tuned-eln-opt--read-setq recentf-path 'recentf-list)))
         (modes (delete-dups
                 (delq nil
                       (mapcar (lambda (file)
                                 (cl-loop for (re . mode) in auto-mode-alist
                                          when (and (stringp file) (string-match-p re file))
                                          return mode))
                               recent)))))
    (append
     (when (memq 'savehist tuned-eln-opt-scope)
       (mapcar (lambda (sym) (tuned-eln-opt--symbol-row (format "command %s" sym) sym))
               (tuned-eln-opt--commands commands)))
     (when (memq 'minor-modes tuned-eln-opt-scope)
       (mapcar (lambda (sym) (tuned-eln-opt--symbol-row (format "mode %s" sym) sym))
               (tuned-eln-opt--minor-modes minors)))
     (when (memq 'recentf tuned-eln-opt-scope)
       (append (mapcar (lambda (sym) (tuned-eln-opt--symbol-row (format "mode %s" sym) sym))
                       modes)
               (tuned-eln-opt--recent-rows recent)))
     (when (memq 'distro tuned-eln-opt-scope)
       (tuned-eln-opt--distro-rows)))))

(defun tuned-eln-opt--history-sources ()
  "The source files of the history entries in scope, each once."
  (delete-dups (delq nil (mapcar #'cadr (tuned-eln-opt--rows)))))

(defun tuned-eln-opt--without-failure (failed src)
  "Return the FAILED list without SRC's record.
A source that compiles again must not stay listed as failed."
  (seq-remove (lambda (row) (equal (car row) src)) failed))

(defun tuned-eln-opt--failed ()
  "The failed list: an alist (SOURCE . MTIME-IT-FAILED-AT).
A corrupt or circular state file gives nil instead of breaking the report."
  (let ((raw (tuned-eln-opt--read-setq
              (tuned-eln-opt--state "failed.eld")
              'tuned-eln-opt-failed-list)))
    (and (proper-list-p raw)
         (seq-filter (lambda (row) (and (consp row) (stringp (car row))))
                     raw))))

(defun tuned-eln-opt--failed-row-current-p (row)
  "Non-nil when ROW can still decide a verdict: its source is gone or unchanged.
A source that is gone keeps its record; there is no mtime to compare."
  (let ((mtime (if (numberp (cdr row)) (cdr row) (nth 1 row)))
        (attrs (ignore-errors (file-attributes (car row)))))
    (or (null attrs)
        (not (numberp mtime))
        (equal (float-time (file-attribute-modification-time attrs)) mtime))))

(defun tuned-eln-opt--save-failed (list)
  "Write LIST with one record per source, newest first.
An edited source can no longer match a verdict, so its record is dropped.
Two children can record the same file when the pid lock race lets both work,
so only the first (newest) record of a source is kept."
  (let (rows)
    (dolist (row list)
      (when (and (consp row) (stringp (car row))
                 (not (assoc (car row) rows))
                 (tuned-eln-opt--failed-row-current-p row))
        (push row rows)))
    (make-directory tuned-eln-opt-state-dir t)
    (with-temp-file (tuned-eln-opt--state "failed.eld")
      (prin1 `(setq tuned-eln-opt-failed-list ',(nreverse rows))
             (current-buffer)))))

(defun tuned-eln-opt--mtime (file)
  (float-time (file-attribute-modification-time (file-attributes file))))

(defcustom tuned-eln-opt-max-source-bytes (* 1024 1024)
  "Largest source, uncompressed, that tuned-eln-opt compiles.  Bigger
ones are skipped and the report says so; a very large file takes long
and may not pay off."
  :type 'natnum
  :group 'tuned-eln-opt)

(defun tuned-eln-opt--source-bytes-compute (src)
  "SRC's size in bytes, uncompressed when SRC is an .el.gz."
  (if (string-suffix-p ".gz" src)
      (or (ignore-errors
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (let ((coding-system-for-read 'no-conversion))
                (insert-file-contents src))
              (buffer-size)))
          0)
    (or (ignore-errors (file-attribute-size (file-attributes src))) 0)))

(defun tuned-eln-opt--opted-out-compute (src)
  "The cookie that opts SRC out, as a string (`no-native-compile' or
`no-byte-compile'), or nil.  The cookie is either on the -*- first line or a
line of the local variables.  A file that says so is never compiled."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents src)
      (goto-char (point-min))
      (let ((first (buffer-substring (line-beginning-position) (line-end-position))))
        (or (and (string-match "-\\*-.*\\(no-native-compile\\|no-byte-compile\\):[ \t]*t" first)
                 (match-string 1 first))
            (progn
              (goto-char (point-min))
              (and (re-search-forward
                    "^[ \t;]*\\(no-native-compile\\|no-byte-compile\\):[ \t]*t" nil t)
                   (match-string 1))))))))

(defvar tuned-eln-opt--facts-table nil
  "Per-source facts read this session: SRC -> (MTIME SIZE OPTOUT BYTES).")
(defvar tuned-eln-opt--facts-used nil
  "The sources whose facts were asked for in this process; only these are saved.")

(defun tuned-eln-opt--facts-file ()
  (tuned-eln-opt--state "facts.eld"))

(defun tuned-eln-opt--facts-load ()
  "The table of saved facts, read once per process."
  (unless tuned-eln-opt--facts-table
    (setq tuned-eln-opt--facts-table (make-hash-table :test 'equal))
    (dolist (row (tuned-eln-opt--read-setq (tuned-eln-opt--facts-file) 'tuned-eln-opt-facts))
      (when (and (consp row) (stringp (car row)))
        (puthash (car row) (cdr row) tuned-eln-opt--facts-table))))
  (unless tuned-eln-opt--facts-used
    (setq tuned-eln-opt--facts-used (make-hash-table :test 'equal)))
  tuned-eln-opt--facts-table)

(defun tuned-eln-opt--facts (src)
  "The opt-out cookie and the uncompressed size of SRC, as (OPTOUT . BYTES).
Read from the file only when its modification time or size has changed, so a
source that has not changed is not opened again."
  (let* ((attrs (file-attributes src))
         (table (tuned-eln-opt--facts-load)))
    (if (not attrs)
        (cons nil 0)
      (let* ((mtime (float-time (file-attribute-modification-time attrs)))
             (size (file-attribute-size attrs))
             (hit (gethash src table)))
        (puthash src t tuned-eln-opt--facts-used)
        (if (and hit (equal (car hit) mtime) (equal (cadr hit) size))
            (cons (nth 2 hit) (nth 3 hit))
          (let* ((optout (tuned-eln-opt--opted-out-compute src))
                 (bytes (tuned-eln-opt--source-bytes-compute src)))
            (puthash src (list mtime size optout bytes) table)
            (cons optout bytes)))))))

(defun tuned-eln-opt--facts-save ()
  "Write the facts of the sources asked for in this process, and no others."
  (when tuned-eln-opt--facts-table
    (let (rows)
      (maphash (lambda (src _)
                 (let ((v (gethash src tuned-eln-opt--facts-table)))
                   (when (and v (gethash src tuned-eln-opt--facts-used))
                     (push (cons src v) rows))))
               tuned-eln-opt--facts-table)
      (make-directory tuned-eln-opt-state-dir t)
      (with-temp-file (tuned-eln-opt--facts-file)
        (prin1 `(setq tuned-eln-opt-facts ',rows) (current-buffer))))))

(defun tuned-eln-opt--opted-out-p (src)
  "The cookie that opts SRC out, or nil.  Cached; see `tuned-eln-opt--facts'."
  (car (tuned-eln-opt--facts src)))

(defun tuned-eln-opt--source-bytes (src)
  "SRC's uncompressed size in bytes.  Cached; see `tuned-eln-opt--facts'."
  (cdr (tuned-eln-opt--facts src)))

(defun tuned-eln-opt--failed-entry (src)
  "The failed record of SRC as (MTIME REASON TIME), or nil."
  (let ((e (cdr (assoc src (tuned-eln-opt--failed)))))
    (cond ((numberp e) (list e "earlier run" "?"))
          (e e))))

(defun tuned-eln-opt--native-available-p ()
  "Non-nil when this Emacs can native-compile.
Some builds have `native-comp-available-p' but no `comp' helpers; the
individual call sites still check the helper they use."
  (and (fboundp 'native-comp-available-p)
       (native-comp-available-p)))

(defun tuned-eln-opt--eln-filename (src)
  "The .eln file name for SRC, or nil when this Emacs has no such helper."
  (and (fboundp 'comp-el-to-eln-filename)
       (comp-el-to-eln-filename src)))

(defun tuned-eln-opt--existing-eln (src)
  "The .eln Emacs would load for SRC, or nil.  Looks in the user's eln folder
and in every folder of `native-comp-eln-load-path', where Emacs keeps its own
preloaded elns under <version>/preloaded/."
  (let ((name (tuned-eln-opt--eln-filename src)))
    (when name
      (let* ((base (file-name-nondirectory name))
             (version comp-native-version-dir))
        (seq-some (lambda (dir)
                    (seq-find #'file-exists-p
                              (list (expand-file-name base (expand-file-name version dir))
                                    (expand-file-name base
                                                      (expand-file-name
                                                       (concat version "/preloaded") dir)))))
                  native-comp-eln-load-path)))))

(defun tuned-eln-opt--ensure-elc (src)
  "Byte-compile SRC to its .elc when that is missing or older than SRC.
Emacs loads an .eln only beside a .elc older than it (as it does for the
system's own libraries); a bare .el never picks the .eln up.  So the .elc is
made first, and the .eln after it."
  (when (string-suffix-p ".el" src)
    (let ((elc (concat src "c")))
      (when (or (not (file-exists-p elc)) (file-newer-than-file-p src elc))
        (require 'bytecomp)
        (let ((byte-compile-verbose nil))
          (byte-compile-file src))))))

(defun tuned-eln-opt--remove-stale (src)
  "Delete the .eln files of SRC made from earlier contents of SRC.  The name is
a hash of the path plus a hash of the content, so an edited file leaves its old
.eln behind under another name."
  (when-let* ((new (tuned-eln-opt--eln-filename src)))
    (let ((prefix (replace-regexp-in-string "-[0-9a-f]+\\.eln\\'" "-"
                                            (file-name-nondirectory new))))
      (dolist (f (directory-files (file-name-directory new) t
                                  (concat "\\`" (regexp-quote prefix) "[0-9a-f]+\\.eln\\'")))
        (unless (equal f new)
          (ignore-errors (delete-file f)))))))

(defun tuned-eln-opt--native-current-p (src)
  "Non-nil when SRC is native and Emacs will use it: an .eln not older than
SRC and, for a .el, a .elc not older than SRC with the .eln newer than the
.elc (the order `load' needs; see `tuned-eln-opt--ensure-elc')."
  (let ((eln (tuned-eln-opt--existing-eln src)))
    (and eln
         (not (file-newer-than-file-p src eln))
         (or (not (string-suffix-p ".el" src))
             (let ((elc (concat src "c")))
               (and (file-exists-p elc)
                    (not (file-newer-than-file-p src elc))
                    (not (file-newer-than-file-p elc eln))))))))

(defun tuned-eln-opt--verdict (src)
  "What happens to SRC, as (STATUS . WHY).  STATUS is `todo', `native',
`failed' or `skip'; WHY says why, with the numbers that decided it.  The file
is checked first, so a missing file is skipped and never signals an error."
  (require 'comp nil t)
  (cond
   ((not (tuned-eln-opt--trusted-p src)) (cons 'skip "outside the trusted roots"))
   ((tuned-eln-opt--opted-out-p src)
    (cons 'skip (format "opts out with %s" (tuned-eln-opt--opted-out-p src))))
   ((tuned-eln-opt--distro-test-p src)
    (cons 'skip "test file of the distribution"))
   ((> (tuned-eln-opt--source-bytes src) tuned-eln-opt-max-source-bytes)
    (cons 'skip (format "source is %d KB, over the %d KB limit"
                        (/ (tuned-eln-opt--source-bytes src) 1024)
                        (/ tuned-eln-opt-max-source-bytes 1024))))
   ((not (and (tuned-eln-opt--native-available-p)
              (fboundp 'comp-el-to-eln-filename)))
    (cons 'skip "native compilation is not available"))
   ((tuned-eln-opt--native-current-p src)
    (cons 'native "eln already"))
   ((let ((e (tuned-eln-opt--failed-entry src)))
      (and e (= (car e) (tuned-eln-opt--mtime src))))
    (let ((e (tuned-eln-opt--failed-entry src)))
      (cons 'failed (format "failed at %s: %s" (nth 2 e) (nth 1 e)))))
   (t (cons 'todo "to compile"))))

(defun tuned-eln-opt--hard-skip-p (src)
  "Non-nil when SRC may never be compiled: outside the trusted roots, or opted
out.  The size limit is not hard: an explicit force request overrides it."
  (or (not (tuned-eln-opt--trusted-p src)) (tuned-eln-opt--opted-out-p src)))

(defun tuned-eln-opt--todo (sources)
  "SOURCES whose verdict is to compile."
  (seq-filter (lambda (src) (eq (car (tuned-eln-opt--verdict src)) 'todo)) sources))

(defun tuned-eln-opt--lock ()
  "Take the pid file.  Nil when another run is alive."
  (make-directory tuned-eln-opt-state-dir t)
  (let* ((pidfile (tuned-eln-opt--state "pid"))
         (other (and (file-exists-p pidfile)
                     (ignore-errors (string-to-number
                                     (with-temp-buffer (insert-file-contents pidfile)
                                                       (buffer-string)))))))
    (unless (tuned-eln-opt--alive-p other)
      ;; Do not let Emacs's own .#pid lock turn a race between two starts
      ;; into a `file-locked' error in batch; the pid file is advisory.
      (let ((create-lockfiles nil))
        (with-temp-file pidfile (insert (number-to-string (emacs-pid)))))
      t)))

(defun tuned-eln-opt--unlock ()
  (ignore-errors (delete-file (tuned-eln-opt--state "pid"))))

(defvar savehist-file)
(defvar recentf-save-file)

(defun tuned-eln-opt--quiet-child ()
  "In the child: write no state when it exits.  The child has loaded the
profile, so savehist, recentf and save-place are on, and they would save this
process's copies over the user's files.  Called first in every child."
  (when (fboundp 'savehist-mode) (savehist-mode -1))
  (when (fboundp 'recentf-mode) (recentf-mode -1))
  (when (fboundp 'save-place-mode) (save-place-mode -1))
  ;; Belt and braces: with no file, nothing can be written, even by a timer.
  (setq savehist-file nil
        recentf-save-file nil
        kill-emacs-hook nil))

(defvar tuned-eln-opt--run-failures 0
  "Files that failed in the last `tuned-eln-opt-run' in this process.
The child exits non-zero when it is above zero, so `tuned-jobs' lists the
run as failed and keeps its log instead of reporting a silent success.")

(defun tuned-eln-opt-run (&optional files force)
  "In the child: compile the todo list one file at a time; record failures.
With FILES, compile those instead of the history; with FORCE, do not skip
the files on the failed list.  Returns the number of files compiled.
Sets `tuned-eln-opt--run-failures' to the number of files that failed.
While the main Emacs records with `tuned-perf-trace-start', the run is
recorded too: it follows the marker between files (see
`tuned-perf-follow-marker'), and each file is a span."
  (setq tuned-eln-opt--run-failures 0)
  (catch 'tuned-eln-opt-unavailable
    (unless (tuned-eln-opt--native-available-p)
      (message "tuned-eln-opt: native compilation is not available")
      (throw 'tuned-eln-opt-unavailable 0))
    (require 'comp nil t)
    (unless (fboundp 'comp-el-to-eln-filename)
      (message "tuned-eln-opt: this Emacs has no comp-el-to-eln-filename")
      (throw 'tuned-eln-opt-unavailable 0))
    ;; Only the child runs this: load the follower here, not at init.
    (require 'tuned-perf-trace)
    (if (not (tuned-eln-opt--lock))
      (progn (message "tuned-eln-opt: another run is alive") 0)
    (unwind-protect
        ;; Start following before the run span: the span checks at entry
        ;; whether a recording is on, so the marker must be read first.
        (progn
         (tuned-perf-follow-marker "tuned-eln-opt-trace")
         (tuned-perf-with-span "tuned-eln-opt run"
          (let* ((todo (cond ((and files force)
                              (seq-remove #'tuned-eln-opt--hard-skip-p files))
                             (files (tuned-eln-opt--todo files))
                             (t (tuned-eln-opt--todo (tuned-eln-opt--history-sources)))))
                 (failed (tuned-eln-opt--failed))
                 (done 0))
            (dolist (src todo)
              ;; Between files: start or stop following the main recording.
              (tuned-perf-follow-marker "tuned-eln-opt-trace")
              (tuned-perf-with-span (format "native %s" (tuned-eln-opt--short-name src))
                (condition-case err
                    (progn
                      (tuned-eln-opt--ensure-elc src)
                      (native-compile src (comp-el-to-eln-filename src))
                      (if (file-exists-p (comp-el-to-eln-filename src))
                          (progn (tuned-eln-opt--remove-stale src)
                                 (setq failed (tuned-eln-opt--without-failure failed src))
                                 (cl-incf done))
                        (push (list src (tuned-eln-opt--mtime src) "no .eln was written"
                                    (format-time-string "%Y-%m-%d %H:%M"))
                              failed)
                        (cl-incf tuned-eln-opt--run-failures)))
                  (error
                   (let ((reason (error-message-string err)))
                     (message "tuned-eln-opt: %s failed: %s" src reason)
                     (push (list src (tuned-eln-opt--mtime src) reason
                                 (format-time-string "%Y-%m-%d %H:%M"))
                           failed)
                     (cl-incf tuned-eln-opt--run-failures))))))
            (tuned-eln-opt--save-failed failed)
            (tuned-eln-opt--facts-save)
            (let ((trampolines (tuned-eln-opt--prebuild-trampolines)))
              (message "tuned-eln-opt: %d compiled, %d todo, %d failed, %d trampolines"
                       done (length todo) tuned-eln-opt--run-failures trampolines))
            done)))
      (tuned-perf-follow-finish)
      (tuned-eln-opt--unlock)))))

;;; ---- Automatic: once per session, after Emacs has been idle ----

(defcustom tuned-eln-opt-mode 1
  "How tuned-eln-opt runs by itself.
0: only when you call `tuned-eln-opt-start' (M-x).
1: also once per session, after `tuned-eln-opt-idle' seconds of idle time."
  :type 'natnum
  :group 'tuned-eln-opt)

(defcustom tuned-eln-opt-idle 5.0
  "Seconds of idle time before the once-per-session check starts a child."
  :type 'number
  :group 'tuned-eln-opt)

(defvar tuned-eln-opt--timer nil "The idle timer, or nil once it has run or been disarmed.")
(defvar tuned-eln-opt--checked nil "Non-nil once this session has done its check.")

(defun tuned-eln-opt--alive-p (pid)
  "Non-nil if PID is a running Emacs.  A zombie (exited, not yet reaped by
its parent) is not running; `signal-process' alone cannot tell the two apart.
Nor is a process of another program: a child killed hard leaves its pid file,
and once the system hands that pid to some other program, trusting the file
would stop the background compile until the next reboot."
  (and (integerp pid) (> pid 0)
       (zerop (or (ignore-errors (signal-process pid 0)) -1))
       (let* ((attrs (ignore-errors (process-attributes pid)))
              (comm (cdr (assq 'comm attrs))))
         (and (not (equal (cdr (assq 'state attrs)) "Z"))
              ;; Where the system does not say which program it is, keep the
              ;; old answer: a live pid counts as a running child.
              (or (not (stringp comm))
                  (string-match-p "emacs" (downcase comm)))))))

(defun tuned-eln-opt--running-p ()
  "Non-nil while a child of an earlier run is alive (its pid file names it)."
  (let* ((pidfile (tuned-eln-opt--state "pid"))
         (pid (and (file-exists-p pidfile)
                   (ignore-errors (string-to-number
                                   (with-temp-buffer (insert-file-contents pidfile)
                                                     (buffer-string)))))))
    (tuned-eln-opt--alive-p pid)))

(defun tuned-eln-opt--idle ()
  "The idle timer's function: start a child, once per session.  The main Emacs
reads no file here; the child decides what there is to compile, and exits at
once when there is nothing.  `tuned-eln-opt-mode' is checked again here, so
setting it to 0 in `config.el' after `tuned-eln-opt-arm' still stops the run."
  (setq tuned-eln-opt--timer nil)
  (when (and (> tuned-eln-opt-mode 0)
             (not tuned-eln-opt--checked)
             (not (tuned-eln-opt--running-p))
             (tuned-eln-opt--native-available-p))
    (setq tuned-eln-opt--checked t)
    (tuned-eln-opt-start)))

;;;###autoload
(defun tuned-eln-opt-arm ()
  "Start the once-per-session background compile after an idle delay.
`init.el' calls this for the profile; calling it again is harmless.
When `tuned-eln-opt-mode' is 1: once per session, after
`tuned-eln-opt-idle' seconds of idle time, start a child that compiles
what the history needs.  Does nothing in batch, or when the mode is 0."
  (when (and (> tuned-eln-opt-mode 0) (not noninteractive)
             (not tuned-eln-opt--checked) (not (timerp tuned-eln-opt--timer))
             (tuned-eln-opt--native-available-p))
    (setq tuned-eln-opt--timer (run-with-idle-timer tuned-eln-opt-idle nil #'tuned-eln-opt--idle))))

;;; ---- Trampolines: remembered advised primitives, built in the child ----

;; A trampoline is named after the primitive alone, so once it is in the eln
;; cache it stays valid across edits.  A new advice, or a cleaned cache, is
;; what makes the main thread compile one (about a second).  The child loads
;; the profile, so the advices that are installed at load time build their
;; trampolines there; the list below covers the primitives that this session
;; advised but the child does not load.

(defun tuned-eln-opt--advised-primitives ()
  "The C primitives that currently carry advice, as symbols."
  (require 'nadvice)
  (let (out)
    (mapatoms
     (lambda (sym)
       (let ((fn (and (fboundp sym) (symbol-function sym))))
         (when (advice--p fn)
           (let ((base fn))
             (while (advice--p base)
               (setq base (advice--cdr base)))
             (when (and (subrp base) (not (native-comp-function-p base)))
               (push sym out)))))))
    (nreverse out)))

(defun tuned-eln-opt--advised-saved ()
  "The advised primitive names saved by earlier sessions."
  (let ((raw (tuned-eln-opt--read-setq
              (tuned-eln-opt--state "advised.eld")
              'tuned-eln-opt-advised-list)))
    (mapcar (lambda (x) (if (symbolp x) (symbol-name x) x))
            (and (listp raw) raw))))

(defun tuned-eln-opt--advised-remember ()
  "Add this Emacs's advised primitives to the saved list.
Returns the union of the saved names and the names advised now."
  (let* ((saved (tuned-eln-opt--advised-saved))
         (now (mapcar #'symbol-name (tuned-eln-opt--advised-primitives)))
         (new (seq-difference now saved)))
    (when new
      (make-directory tuned-eln-opt-state-dir t)
      (with-temp-file (tuned-eln-opt--state "advised.eld")
        (prin1 `(setq tuned-eln-opt-advised-list ',(delete-dups (append now saved)))
               (current-buffer))))
    (delete-dups (append now saved))))

(defun tuned-eln-opt--trampoline-file (name)
  "The cached trampoline file for NAME, or nil."
  (require 'comp)
  (let ((relative (comp-trampoline-filename name)))
    (seq-find #'file-exists-p
              (mapcar (lambda (dir) (expand-file-name relative dir))
                      (comp-eln-load-path-eff)))))

(defun tuned-eln-opt--prebuild-trampolines ()
  "In the child: build a trampoline for each remembered primitive lacking one.
A primitive that is advised in this process already has its trampoline: it
was built or found when the profile loaded.  The rest are primitives that a
later feature advised in an earlier session, so only the name is known.
Returns the number built."
  (let ((built 0))
    (dolist (name (tuned-eln-opt--advised-remember))
      (let ((sym (intern name)))
        ;; A raw primitive is one that is not advised here; `advice-add' dealt
        ;; with the advised ones while the profile loaded.
        (when (and (fboundp sym)
                   (subr-primitive-p (symbol-function sym))
                   (not (tuned-eln-opt--trampoline-file name)))
          (condition-case err
              (progn
                (comp-trampoline-compile sym)
                (cl-incf built))
            (error
             (message "tuned-eln-opt: trampoline for %s failed: %s"
                      name (error-message-string err)))))))
    built))

;; The child cannot run this hook (`tuned-eln-opt--quiet-child' clears it), so
;; it calls `tuned-eln-opt--prebuild-trampolines' itself.  Batch runs (tests,
;; sync) keep their hands off the user's state.
(unless noninteractive
  (add-hook 'kill-emacs-hook #'tuned-eln-opt--advised-remember))

;;; ---- The report: one line per history entry, what happens to it ----

(defun tuned-eln-opt--why-no-source (sym)
  "Why SYM has no source tuned-eln-opt can compile, as a string."
  (let ((fn (and (symbolp sym) (fboundp sym) (indirect-function sym))))
    (cond ((null fn) "not loaded in this Emacs (lazy, or not used yet)")
          ((and (subrp fn) (not (native-comp-function-p fn))) "C primitive: no Lisp source")
          (t (let* ((file (symbol-file sym 'defun))
                    (el (and file (replace-regexp-in-string "\\.elc\\'" ".el" file))))
               (cond ((null el) "no file")
                     ((not (or (file-exists-p el) (file-exists-p (concat el ".gz"))))
                      "no .el or .el.gz next to it")
                     (t "outside the trusted roots")))))))

(defun tuned-eln-opt--items ()
  "The history entries as rows: (LABEL SOURCE WHY), in scope."
  (tuned-eln-opt--rows))

(defvar tuned-eln-opt--loaded nil
  "What the Emacs that asked for the report runs, as an alist (SOURCE . KIND).
KIND is \"eln\", \"elc\" or \"lisp\".  The report is computed in a child that
loads the profile afresh, so on its own it would call every current .eln
\"eln\", even for a file that the main Emacs loaded before the .eln existed.
`tuned-eln-opt-report' fills the variable in the child with the main Emacs's
`load-history'.")

(defun tuned-eln-opt--loaded-source (file)
  "The source file of a `load-history' FILE, or nil when there is none."
  (let* ((f (expand-file-name file))
         (el (replace-regexp-in-string "\\.elc\\'" ".el" f)))
    (cond ((string-suffix-p ".el.gz" f) (and (file-exists-p f) f))
          ((file-exists-p el) el)
          ((file-exists-p (concat el ".gz")) (concat el ".gz")))))

(defun tuned-eln-opt--loaded-kind (defs)
  "What the functions in DEFS run as: \"eln\", \"elc\" or \"lisp\".
Nil when DEFS names no function."
  (require 'nadvice)
  (let (native bytecode lisp)
    (dolist (def defs)
      (when (and (consp def) (eq (car def) 'defun)
                 (symbolp (cdr def)) (fboundp (cdr def)))
        (let ((fn (indirect-function (cdr def))))
          (while (advice--p fn)
            (setq fn (advice--cdr fn)))
          (cond ((autoloadp fn) nil)
                ((native-comp-function-p fn) (setq native t))
                ((byte-code-function-p fn) (setq bytecode t))
                ((subrp fn) nil)
                (t (setq lisp t))))))
    (cond (native "eln") (bytecode "elc") (lisp "lisp"))))

(defun tuned-eln-opt--loaded-snapshot ()
  "An alist of what this Emacs runs for each loaded source: (SOURCE . KIND)."
  (let ((table (make-hash-table :test 'equal))
        out)
    (dolist (entry load-history)
      (when (and (consp entry) (stringp (car entry)))
        (let ((src (tuned-eln-opt--loaded-source (car entry))))
          (when (and src (not (gethash src table)))
            (let ((kind (or (tuned-eln-opt--loaded-kind (cdr entry))
                            ;; A file with no defun gives nothing to inspect;
                            ;; its name still says it was read as source.
                            (and (string-match-p "\\.el\\(\\.gz\\)?\\'" (car entry))
                                 "lisp"))))
              (when kind (puthash src kind table)))))))
    (maphash (lambda (src kind) (push (cons src kind) out)) table)
    out))

(defun tuned-eln-opt--status-word (verdict src)
  "What Emacs runs for SRC, as the status word: \"eln\" (native), \"eln ready\"
(an .eln is current, but this session still runs an older .elc or .el),
\"elc\" (a current .elc, bytecode), \"lisp\" (the source, interpreted),
\"failed\" or \"skipped\"."
  (let ((loaded (cdr (assoc src tuned-eln-opt--loaded))))
    (pcase (car verdict)
      ('native (if (and loaded (not (equal loaded "eln"))) "eln ready" "eln"))
      ('failed "failed")
      ('todo (or loaded
                 (let ((elc (concat (replace-regexp-in-string
                                     "\\.el\\(\\.gz\\)?\\'" "" src)
                                    ".elc")))
                   (if (and (file-exists-p elc)
                            (not (file-newer-than-file-p src elc)))
                       "elc"
                     "lisp"))))
      (_ "skipped"))))

(defun tuned-eln-opt--paint ()
  "Give the report its faces.  Only faces are added; the text stays as it is."
  (save-excursion
    (goto-char (point-min))
    (let ((section nil))
      (while (not (eobp))
        (let* ((bol (line-beginning-position))
               (eol (line-end-position))
               (line (buffer-substring bol eol)))
          (cond
           ((string-match-p "\\`tuned-eln-opt report" line)
            (add-face-text-property bol eol 'bold))
           ((string-match-p "\\`Native compilation is not" line)
            (add-face-text-property bol eol 'warning))
           ((string-match-p "\\`\\(Status:\\|NOTE:\\|Not yet compiled:\\|Not compiled, and why:\\)" line)
            (add-face-text-property bol eol 'bold)
            (setq section (cond ((string-prefix-p "Not yet" line) 'missing)
                                ((string-prefix-p "Not compiled" line) 'why)
                                (t nil))))
           ((string-match-p "\\`source +KB" line)
            (add-face-text-property bol eol 'bold))
           ((string-match "\\`  \\([0-9]+\\) " line)
            (add-face-text-property (+ bol (match-beginning 1)) (+ bol (match-end 1))
                                    'font-lock-constant-face))
           ((and (eq section 'missing) (string-match "\\`  \\(command\\|mode\\|recent\\) \\(\\S-+\\)" line))
            (add-face-text-property (+ bol (match-beginning 2)) (+ bol (match-end 2))
                                    'font-lock-function-name-face)
            (when (> (length line) 41)
              (add-face-text-property (+ bol 41) eol 'shadow)))
           ((and (eq section 'why) (string-match "\\`  \\(\\S-+\\)" line))
            (add-face-text-property (+ bol (match-beginning 1)) (+ bol (match-end 1))
                                    'font-lock-type-face)
            (when (> (length line) 27)
              (add-face-text-property (+ bol 27) eol 'shadow)))
           ((string-match-p "\\`\\S-" line)
            (let ((name-end (or (string-match " " line) (length line))))
              (add-face-text-property bol (+ bol name-end) 'font-lock-type-face))
            (when (string-match "\\`\\S-+ +[0-9.]+ +\\(eln ready\\|eln\\|elc\\|lisp\\|failed\\|skipped\\) " line)
              (let ((word (match-beginning 1)))
                (add-face-text-property (+ bol word) (+ bol (match-end 1))
                                        (pcase (match-string 1 line)
                                          ("eln" 'success)
                                          ("eln ready" 'warning)
                                          ("elc" 'font-lock-keyword-face)
                                          ("lisp" 'warning)
                                          ("skipped" 'shadow)
                                          (_ 'error)))))
            (cond ((string-match "(tuned-eln-opt-compile-file" line)
                   (add-face-text-property (+ bol (match-beginning 0)) eol 'shadow))
                  ((string-match "reboot to switch to eln" line)
                   (add-face-text-property (+ bol (match-beginning 0))
                                           (+ bol (match-end 0)) 'warning)))))
          (forward-line 1))))))

(defun tuned-eln-opt--short-name (file)
  "FILE's base name without its .el or .el.gz suffix.  The full path is
printed in the last column of the report, so the suffix is not needed."
  (replace-regexp-in-string "\\.el\\(\\.gz\\)?\\'" "" (file-name-nondirectory file)))

(defun tuned-eln-opt--force-text (status src)
  "The force column for a row whose STATUS is STATUS and source is SRC.
A current .eln that this session has not loaded needs a restart, not another
compile, so its row says so instead of naming `tuned-eln-opt-compile-file'."
  (if (equal status "eln ready")
      "reboot to switch to eln"
    ;; `%S' quotes the path for Lisp, so a backslash or a quote in a
    ;; Windows path still reads back as the same file name.
    (format "(tuned-eln-opt-compile-file %S)" (abbreviate-file-name src))))

(defun tuned-eln-opt--report-text ()
  "The report as a string.  Runs in the child; nothing is compiled."
  (let* ((items (tuned-eln-opt--items))
         (rows (seq-filter #'cadr items))
         (none (seq-filter (lambda (i) (null (cadr i))) items))
         (srcs (delete-dups (mapcar #'cadr rows)))
         (verdicts (mapcar (lambda (src) (cons src (tuned-eln-opt--verdict src))) srcs))
         (todo (seq-filter (lambda (v) (eq (cadr v) 'todo)) verdicts)))
    (with-output-to-string
      (princ "tuned-eln-opt report (report only; nothing is compiled here)\n")
      (unless (native-comp-available-p)
        (princ "\nNative compilation is not available in this Emacs: nothing here can be compiled.\n"))
      (princ (format "\nStatus:\n  %d source(s) from your history; %d entr(y/ies) without one; next run compiles %d file(s)\n\n"
                     (length srcs) (length none) (length todo)))
      (princ (format "%-28s %7s  %-10s  %-34s  %s\n" "source" "KB" "status" "from"
                     "force tuned-eln-opt-compile-file"))
      (dolist (src srcs)
        (let* ((v (cdr (assoc src verdicts)))
               (status (tuned-eln-opt--status-word v src))
               (from (delete-dups
                      (mapcar (lambda (r) (replace-regexp-in-string "\\`\\(command\\|mode\\|recent\\) " "" (car r)))
                              (seq-filter (lambda (r) (equal (cadr r) src)) rows)))))
          (princ (format "%-28s %7.1f  %-10s  %-34s  %s\n"
                         (tuned-eln-opt--short-name src)
                         (/ (tuned-eln-opt--source-bytes src) 1024.0)
                         status
                         (truncate-string-to-width (mapconcat #'identity from ", ") 34 nil nil "…")
                         (tuned-eln-opt--force-text status src)))))
      (let ((skipped (seq-remove (lambda (v) (memq (cadr v) '(todo native))) verdicts)))
        (when skipped
          (princ "\nNot compiled, and why:\n")
          (dolist (v skipped)
            (princ (format "  %-28s %s\n" (tuned-eln-opt--short-name (car v)) (cddr v))))))
      (when none
        (princ "\nNot yet compiled:\n")
        (princ (format "  %-40s %-52s%s\n" "" "reason" "force tuned-eln-opt-compile"))
        (dolist (r none)
          (let* ((why (nth 2 r))
                 (name (and (string-match "\\`\\(?:command\\|mode\\) \\(.+\\)" (car r))
                            (match-string 1 (car r))))
                 (sym (and name (intern name)))
                 ;; Only an autoload can be loaded by name, so only it gets a hint.
                 (hint (if (and sym (fboundp sym) (autoloadp (symbol-function sym)))
                           (format "(tuned-eln-opt-compile '%s)" name)
                         "")))
            (princ (format "  %-40s %-52s%s\n" (car r) why hint)))))
      (princ (format "\nScope (tuned-eln-opt-scope): %s\n" tuned-eln-opt-scope))
      (princ "\nNOTE:\n  The sources come from the scope above: savehist (commands), minor modes, and recentf (modes and Lisp files).\n")
      (princ "  Built-in libraries count too: their .el.gz is compiled.  A file is skipped\n")
      (princ "  when it is outside the trusted roots, opts out with no-native-compile, or is\n")
      (princ "  over the size limit.  A failure is kept until the file changes.\n")
      (princ "  To compile something now, use the force hints above or M-x tuned-eln-opt-start.\n"))))

(defun tuned-eln-opt--show-report (buf output)
  "Fill BUF with the report that a child printed into OUTPUT, after its marker."
  (tuned-spinner-mode-line-stop)
  (when (buffer-live-p buf)
    (with-current-buffer buf (tuned-eln-opt--draw-center nil))
    (let* ((at (string-match "<<XL-ELN-OPT-REPORT>>\n" output))
           (text (if at (substring output (match-end 0))
                   (concat "The report failed:\n" output))))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (replace-regexp-in-string "\r" "" text))
          (tuned-eln-opt--paint))
        (goto-char (point-min))))))

;; The loader: an overlay with a before-string on an empty placeholder line in
;; the middle of the window.  No text is added, so the window does not move.
(defvar-local tuned-eln-opt--center nil)
(defvar-local tuned-eln-opt--busy-text "computing the report")

(defun tuned-eln-opt--draw-center (frame)
  "Draw FRAME (the spinner's frame text) in the middle of this buffer's window.
nil removes it."
  (if (null frame)
      (when (overlayp tuned-eln-opt--center)
        (delete-overlay tuned-eln-opt--center)
        (setq tuned-eln-opt--center nil))
    (when-let* ((window (get-buffer-window (current-buffer) t)))
      (let* ((text (concat frame "  " tuned-eln-opt--busy-text))
             (pad (max 0 (/ (- (window-body-width window) (string-width text)) 2)))
             (pos (save-excursion
                    (goto-char (window-start window))
                    (forward-line (/ (window-body-height window) 2))
                    (line-beginning-position))))
        (unless (overlayp tuned-eln-opt--center)
          (setq tuned-eln-opt--center (make-overlay pos pos)))
        (move-overlay tuned-eln-opt--center pos pos)
        (overlay-put tuned-eln-opt--center 'before-string
                     (concat (make-string pad ?\s) text))))))

(defun tuned-eln-opt--report-form ()
  "The form the report child evaluates after init.el.
It carries this Emacs's loaded snapshot, because the child loads the profile
afresh and would otherwise report the new .eln files as already in use."
  (let ((print-length nil)
        (print-level nil)
        (print-escape-nonascii t)
        (print-escape-multibyte t))
    (format "(progn (require 'tuned-eln-opt) (setq tuned-eln-opt--loaded '%S) (tuned-eln-opt--quiet-child) (princ \"\\n<<XL-ELN-OPT-REPORT>>\\n\") (princ (tuned-eln-opt--report-text)))"
            (tuned-eln-opt--loaded-snapshot))))

;;;###autoload
(defun tuned-eln-opt--unsupported-text ()
  "The report on a platform without native compilation.
tuned-eln-opt is off there: no child starts, nothing is listed or compiled."
  (concat "tuned-eln-opt report\n\n"
          "This platform does not support native compilation.\n"
          "native-comp-available-p is nil, so tuned-eln-opt is disabled here:\n"
          "no source is listed, no child Emacs is started and nothing is compiled.\n"))

(defun tuned-eln-opt-report ()
  "Show what tuned-eln-opt does with each source, in one table row per source.
The report is computed in a child Emacs; the buffer shows a loader until it is
ready.  Nothing is compiled.  Where native compilation is not supported, the
buffer says so and no child is started."
  (interactive)
  (let ((buf (get-buffer-create "*tuned-eln-opt report*")))
    (tuned-windows-display-buffer buf t)
    (if (not (tuned-eln-opt--native-available-p))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (tuned-eln-opt--unsupported-text)))
          (special-mode)
          (goto-char (point-min)))
    (unless (tuned-async-busy-p 'tuned-eln-opt-report buf)
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          ;; Empty placeholder lines: the loader sits on one of them.
          (insert (make-string 400 ?\n)))
        (setq-local tuned-eln-opt--busy-text "computing the report")
        (special-mode))
      (tuned-spinner-mode-line-start "tuned-eln-opt report" :also #'tuned-eln-opt--draw-center)
      (let* ((proc (tuned-async-start
                    (tuned-eln-opt--child-args
                     "--eval" (tuned-eln-opt--report-form))
                    :name "tuned-eln-opt-report")))
        (tuned-async-own proc buf)
        (tuned-async-slot proc 'tuned-eln-opt-report)
        (tuned-async-on-exit proc (lambda (p) (tuned-eln-opt--show-report buf (tuned-async-output p)))))))
    buf))

;;; ---- Starting a child: the history, or an explicit list of files ----

(defun tuned-eln-opt--child-prefix ()
  "Arguments that come before init.el in a child.
The child's state files point at a path that does not exist and whose folder
is never created.  Loading init.el (which writes recentf, for one) and exiting
then cannot change the user's files.  The null device would be simpler, but
Emacs 30.1 on Linux cannot read it: `insert-file-contents' on /dev/null signals
\"Maximum buffer size exceeded\", and every child then failed at startup.  A
missing file is read as no state at all, which is what the child needs."
  (let ((missing (make-temp-name
                  (expand-file-name "tuned-eln-opt-quiet-child-"
                                    temporary-file-directory))))
    (list "--eval"
          (format "(setq savehist-file %S recentf-save-file %S save-place-file %S persistent-scratch-save-file %S project-list-file %S)"
                  missing missing missing missing missing))))

(defun tuned-eln-opt--child-args (&rest tail)
  "The command line of a child Emacs with the profile, then TAIL: the forms
it evaluates after init.el."
  (require 'tuned-async-evaluate)
  (tuned-async-child-command
   :init-directory user-emacs-directory
   :before-init (tuned-eln-opt--child-prefix)
   :after-init tail))

(defun tuned-eln-opt--spawn (files force)
  "Start a child that compiles FILES (or the history when nil).
Do nothing when this Emacs cannot native-compile."
  (if (not (tuned-eln-opt--native-available-p))
      (progn
        (message "tuned-eln-opt: native compilation is not available")
        nil)
    (let* ((proc (tuned-async-start
                  (tuned-eln-opt--child-args
                   "--eval" (format "(progn (require 'tuned-eln-opt) (tuned-eln-opt--quiet-child) (tuned-eln-opt-run '%S %s) (when (> tuned-eln-opt--run-failures 0) (kill-emacs 1)))"
                                    files (if force "t" "nil")))
                  :name "tuned-eln-opt")))
      (tuned-jobs-register
       :kind 'maintenance
       :resource 'child-emacs
       :label "Background native compilation"
       :process proc
       :cancel (lambda () (tuned-async-interrupt proc)))
      proc)))

;;;###autoload
(defun tuned-eln-opt-compile-file (file)
  "Native-compile FILE now, in the background, even if it is native already or
failed before."
  (interactive (list (read-file-name "Compile file: " nil nil t)))
  (unless (tuned-eln-opt--native-available-p)
    (user-error "tuned-eln-opt: native compilation is not available"))
  (if (tuned-eln-opt--trusted-p file)
      (tuned-eln-opt--spawn (list (expand-file-name file)) t)
    (user-error "tuned-eln-opt: %s is not in a trusted folder" file)))

;;;###autoload
(defun tuned-eln-opt-compile (function)
  "Native-compile now, in the background, the source of FUNCTION, even if it is
not loaded yet (an autoload is loaded first) and even if it failed before."
  (interactive (list (intern (completing-read "Compile the source of: " obarray
                                              #'fboundp t nil nil (thing-at-point 'symbol)))))
  (unless (tuned-eln-opt--native-available-p)
    (user-error "tuned-eln-opt: native compilation is not available"))
  (when (and (fboundp function) (autoloadp (symbol-function function)))
    (autoload-do-load (symbol-function function) function))
  (let ((src (tuned-eln-opt--source-of-symbol function)))
    (if src
        (tuned-eln-opt--spawn (list src) t)
      (user-error "tuned-eln-opt: no source for %s" function))))

;;; ---- Clean: remove what this module compiled, keep the trampolines ----

(defun tuned-eln-opt--cache-dir ()
  "The user's eln folder: the first entry of `native-comp-eln-load-path'."
  (and (boundp 'native-comp-eln-load-path) (car native-comp-eln-load-path)))

(defun tuned-eln-opt--clean-list ()
  "Every .eln in the user's eln folder except the subr trampolines, which are
costly to rebuild and are not compiled Lisp."
  (let ((dir (tuned-eln-opt--cache-dir)))
    (and dir (file-directory-p dir)
         (seq-remove (lambda (f) (string-prefix-p "subr--trampoline-"
                                                  (file-name-nondirectory f)))
                     (directory-files-recursively dir "\\.eln\\'")))))

;;;###autoload
(defun tuned-eln-opt-clean ()
  "Delete the .eln files tuned-eln-opt built (every eln in the user's eln folder
except the subr trampolines), and the failed list.  Refuses while a child is
running.  Interactive: asks first; the answer must be yes."
  (interactive)
  ;; Refuse before scanning the eln folder: nothing is listed under a child.
  (when (tuned-eln-opt--running-p)
    (user-error "tuned-eln-opt: a child is running; try again later"))
  (let ((files (tuned-eln-opt--clean-list)))
    (cond
     ((and (not noninteractive)
           (not (yes-or-no-p (format "Delete %d eln file(s) (trampolines are kept)? "
                                     (length files)))))
      (message "tuned-eln-opt: clean cancelled") nil)
     (t
      (dolist (f files) (ignore-errors (delete-file f)))
      (ignore-errors (delete-file (tuned-eln-opt--state "failed.eld")))
      (unless noninteractive
        (message "tuned-eln-opt: deleted %d eln file(s); trampolines kept" (length files)))
      (length files)))))

;;;###autoload
(defun tuned-eln-opt-start ()
  "Compile the files of your history in a background child Emacs.
The child loads this profile, so the trampolines of advice are built too.
Does nothing when this Emacs cannot native-compile."
  (interactive)
  (tuned-eln-opt--spawn nil nil))

(provide 'tuned-eln-opt)
;;; tuned-eln-opt.el ends here
