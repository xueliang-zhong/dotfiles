;;; tuned-eln-opt-tests.el --- ERT tests for tuned-eln-opt.el -*- lexical-binding: t; -*-
;;
;; Run without the profile (bin/tuned test eln-opt):
;;   emacs --batch -Q -L tuned-emacs/lisp -l tuned-emacs/tests/tuned-eln-opt-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; tuned-eln-opt starts a child Emacs in every interactive session and writes
;; state files, so these tests cover the decisions it takes on its own: which
;; files it trusts, how it reads savehist without evaluating it, when a file is
;; skipped or retried, and how it knows a child is still running.  Every test
;; works in temporary folders and never touches the real profile or eln cache.

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'tuned-eln-opt)

;; Make the paths special even when savehist and recentf are not loaded, so
;; a `let' binding is what `boundp' sees inside tuned-eln-opt.
(defvar savehist-file)
(defvar recentf-save-file)
(defvar tuned-root)

(defmacro tuned-eln-opt-test--with-root (var &rest body)
  "Run BODY with VAR a fresh folder that is the only trusted root.
The state folder and the facts cache are fresh too."
  (declare (indent 1))
  `(let* ((,var (file-name-as-directory (file-truename (make-temp-file "tuned-eln-root-" t))))
          (tuned-eln-opt-state-dir (expand-file-name "state/" ,var))
          (tuned-eln-opt--facts-table nil)
          (tuned-eln-opt--facts-used nil))
     (unwind-protect
         (cl-letf (((symbol-function 'tuned-eln-opt--roots) (lambda () (list ,var))))
           ,@body)
       (delete-directory ,var t))))

(defun tuned-eln-opt-test--write (file text)
  "Write TEXT to FILE, making its folder, and return FILE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text))
  file)

;;; Reading savehist and recentf files

(ert-deftest tuned-eln-opt-read-setq-finds-and-unquotes-the-value ()
  "The value of a variable in a file of setq forms, unquoted."
  (tuned-eln-opt-test--with-root root
    (let ((file (tuned-eln-opt-test--write
                 (expand-file-name "history" root)
                 ";; -*- mode: emacs-lisp -*-\n(setq savehist-minibuffer-history-variables '(a))\n(setq extended-command-history '(\"find-file\" \"magit-status\"))\n")))
      (should (equal (tuned-eln-opt--read-setq file 'extended-command-history)
                     '("find-file" "magit-status")))
      (should (equal (tuned-eln-opt--read-setq file 'savehist-minibuffer-history-variables) '(a)))
      (should-not (tuned-eln-opt--read-setq file 'no-such-variable)))))

(ert-deftest tuned-eln-opt-read-setq-ignores-an-oversized-file ()
  "A state file over the limit is ignored with one message."
  (tuned-eln-opt-test--with-root root
    (let* ((file (tuned-eln-opt-test--write
                  (expand-file-name "history" root)
                  "(setq extended-command-history '(\"a\"))"))
           (tuned-eln-opt-state-max-bytes 4)
           (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (should-not (tuned-eln-opt--read-setq file 'extended-command-history)))
      (should (= 1 (seq-count (lambda (m) (string-match-p "ignoring" m))
                              messages))))))

(ert-deftest tuned-eln-opt-read-setq-never-evaluates ()
  "A form in the file is read as data: nothing in it runs."
  (tuned-eln-opt-test--with-root root
    (let ((file (tuned-eln-opt-test--write
                 (expand-file-name "history" root)
                 "(setq extended-command-history (progn (setq tuned-eln-opt-test--ran t) nil))\n"))
          (tuned-eln-opt-test--ran nil))
      (ignore tuned-eln-opt-test--ran)
      (should (equal (tuned-eln-opt--read-setq file 'extended-command-history)
                     '(progn (setq tuned-eln-opt-test--ran t) nil)))
      (should-not (boundp 'tuned-eln-opt-test--ran-globally)))))

(ert-deftest tuned-eln-opt-read-setq-survives-missing-and-broken-files ()
  "A missing file, a folder or a truncated file gives nil, never an error."
  (tuned-eln-opt-test--with-root root
    (should-not (tuned-eln-opt--read-setq (expand-file-name "absent" root) 'x))
    (should-not (tuned-eln-opt--read-setq root 'x))
    (let ((file (tuned-eln-opt-test--write (expand-file-name "broken" root)
                                           "(setq x '(1 2 \"unterminated")))
      (should-not (tuned-eln-opt--read-setq file 'x)))))

(ert-deftest tuned-eln-opt-history-names-become-symbols ()
  "savehist keeps command and mode names as strings; both are turned into symbols."
  (should (equal (tuned-eln-opt--commands '("find-file" magit-status)) '(find-file magit-status)))
  (should (equal (tuned-eln-opt--minor-modes '("eldoc-mode")) '(eldoc-mode)))
  ;; Anything but a list (a corrupt history) gives no commands.
  (should-not (tuned-eln-opt--commands "find-file"))
  (should-not (tuned-eln-opt--minor-modes 42)))

;;; Which files may be compiled

(ert-deftest tuned-eln-opt-trusts-only-lisp-files-under-a-root ()
  "A .el or .el.gz under a root is trusted; anything else is not."
  (tuned-eln-opt-test--with-root root
    (let ((inside (tuned-eln-opt-test--write (expand-file-name "pkg/a.el" root) "(ignore)"))
          (gz (tuned-eln-opt-test--write (expand-file-name "pkg/b.el.gz" root) "x"))
          (text (tuned-eln-opt-test--write (expand-file-name "pkg/notes.txt" root) "x"))
          (outside (make-temp-file "tuned-eln-outside-" nil ".el")))
      (unwind-protect
          (progn
            (should (tuned-eln-opt--trusted-p inside))
            (should (tuned-eln-opt--trusted-p gz))
            (should-not (tuned-eln-opt--trusted-p text))
            (should-not (tuned-eln-opt--trusted-p outside))
            (should-not (tuned-eln-opt--trusted-p (expand-file-name "pkg/" root)))
            (should-not (tuned-eln-opt--trusted-p (expand-file-name "pkg/absent.el" root))))
        (delete-file outside)))))

(ert-deftest tuned-eln-opt-does-not-trust-a-link-or-a-lookalike-root ()
  "A link into a root is refused, and /root-other is not inside /root."
  (tuned-eln-opt-test--with-root root
    (let* ((real (tuned-eln-opt-test--write (expand-file-name "a.el" root) "(ignore)"))
           (link (expand-file-name "link.el" root))
           (sibling (concat (directory-file-name root) "-other/"))
           (lookalike (tuned-eln-opt-test--write (expand-file-name "c.el" sibling) "(ignore)")))
      (unwind-protect
          (progn
            (make-symbolic-link real link)
            (should (tuned-eln-opt--trusted-p real))
            (should-not (tuned-eln-opt--trusted-p link))
            (should-not (tuned-eln-opt--trusted-p lookalike)))
        (delete-directory sibling t)))))

(ert-deftest tuned-eln-opt-reads-the-opt-out-cookies ()
  "no-native-compile and no-byte-compile opt out, on the first line or in local variables."
  (tuned-eln-opt-test--with-root root
    (cl-flet ((file (name text) (tuned-eln-opt-test--write (expand-file-name name root) text)))
      (should (equal (tuned-eln-opt--opted-out-compute
                      (file "a.el" ";;; a.el --- x -*- lexical-binding: t; no-byte-compile: t; -*-\n"))
                     "no-byte-compile"))
      (should (equal (tuned-eln-opt--opted-out-compute
                      (file "b.el" ";;; b.el\n(ignore)\n;; Local Variables:\n;; no-native-compile: t\n;; End:\n"))
                     "no-native-compile"))
      (should-not (tuned-eln-opt--opted-out-compute
                   (file "c.el" ";;; c.el --- x -*- lexical-binding: t -*-\n(ignore)\n")))
      (should-not (tuned-eln-opt--opted-out-compute (expand-file-name "absent.el" root))))))

(ert-deftest tuned-eln-opt-measures-compressed-sources-uncompressed ()
  "The size limit applies to what is compiled: an .el.gz counts uncompressed."
  (tuned-eln-opt-test--with-root root
    (let* ((text (make-string 5000 ?a))
           (el (tuned-eln-opt-test--write (expand-file-name "big.el" root) text))
           (gz (concat el ".gz")))
      (should (= (tuned-eln-opt--source-bytes-compute el) 5000))
      (when (executable-find "gzip")
        (call-process "gzip" nil nil nil "-k" el)
        (should (< (file-attribute-size (file-attributes gz)) 5000))
        (should (= (tuned-eln-opt--source-bytes-compute gz) 5000)))
      (should (= (tuned-eln-opt--source-bytes-compute (expand-file-name "absent.gz" root)) 0)))))

(ert-deftest tuned-eln-opt-reads-a-file-again-only-when-it-changes ()
  "The facts of a file are cached by modification time and size."
  (tuned-eln-opt-test--with-root root
    (let ((file (tuned-eln-opt-test--write (expand-file-name "a.el" root) ";;; a.el\n"))
          (reads 0))
      (cl-letf* ((real (symbol-function 'tuned-eln-opt--opted-out-compute))
                 ((symbol-function 'tuned-eln-opt--opted-out-compute)
                  (lambda (src) (cl-incf reads) (funcall real src))))
        (tuned-eln-opt--facts file)
        (tuned-eln-opt--facts file)
        (should (= reads 1))
        (tuned-eln-opt-test--write file ";;; a.el --- x -*- no-byte-compile: t -*-\n(ignore)\n")
        (should (equal (car (tuned-eln-opt--facts file)) "no-byte-compile"))
        (should (= reads 2))))))

(ert-deftest tuned-eln-opt-facts-survive-a-save-and-reload ()
  "Saved facts are read back by a later process, and only used files are saved."
  (tuned-eln-opt-test--with-root root
    (let ((used (tuned-eln-opt-test--write (expand-file-name "used.el" root) ";;; used\n")))
      (tuned-eln-opt--facts used)
      (puthash "/elsewhere/unused.el" '(1.0 1 nil 1) tuned-eln-opt--facts-table)
      (tuned-eln-opt--facts-save)
      (let ((rows (tuned-eln-opt--read-setq (tuned-eln-opt--facts-file) 'tuned-eln-opt-facts)))
        (should (assoc used rows))
        (should-not (assoc "/elsewhere/unused.el" rows))))))

;;; Verdicts: what happens to a file

(ert-deftest tuned-eln-opt-verdict-skips-untrusted-opted-out-and-big-files ()
  "Each skip names its reason, and a missing file never signals."
  (tuned-eln-opt-test--with-root root
    (let ((opted (tuned-eln-opt-test--write (expand-file-name "o.el" root)
                                            ";;; o -*- no-native-compile: t -*-\n"))
          (big (tuned-eln-opt-test--write (expand-file-name "big.el" root) (make-string 3000 ?x)))
          (tuned-eln-opt-max-source-bytes 2048))
      (should (equal (tuned-eln-opt--verdict "/no/such/file.el")
                     '(skip . "outside the trusted roots")))
      (should (eq (car (tuned-eln-opt--verdict opted)) 'skip))
      (should (string-match-p "no-native-compile" (cdr (tuned-eln-opt--verdict opted))))
      (should (string-match-p "over the 2 KB limit" (cdr (tuned-eln-opt--verdict big))))
      (should (tuned-eln-opt--hard-skip-p opted))
      ;; The size limit is not a hard skip: a forced compile overrides it.
      (should-not (tuned-eln-opt--hard-skip-p big)))))

(ert-deftest tuned-eln-opt-skips-distribution-test-files ()
  "A test file needs its kit on `load-path'; the child would always fail.
Like the size limit, this is not a hard skip: a forced compile still tries."
  (skip-unless (and (fboundp 'native-comp-available-p) (native-comp-available-p)))
  (tuned-eln-opt-test--with-root root
    (let* ((tuned-root root)
           (test (tuned-eln-opt-test--write
                  (expand-file-name "tests/kit-test.el" root) ";;; t\n"))
           (plain (tuned-eln-opt-test--write
                   (expand-file-name "lisp/plain.el" root) ";;; p\n")))
      (should (equal (tuned-eln-opt--verdict test)
                     '(skip . "test file of the distribution")))
      (should-not (tuned-eln-opt--hard-skip-p test))
      (should (eq (car (tuned-eln-opt--verdict plain)) 'todo)))))

(ert-deftest tuned-eln-opt-retries-a-failed-file-only-after-it-changes ()
  "A failure is remembered against the file's mtime; editing the file clears it."
  (skip-unless (and (fboundp 'native-comp-available-p) (native-comp-available-p)))
  (tuned-eln-opt-test--with-root root
    (let ((src (tuned-eln-opt-test--write (expand-file-name "f.el" root) ";;; f.el\n")))
      (cl-letf (((symbol-function 'tuned-eln-opt--native-current-p) #'ignore))
        (should (eq (car (tuned-eln-opt--verdict src)) 'todo))
        (tuned-eln-opt--save-failed
         (list (list src (tuned-eln-opt--mtime src) "void-function x" "12:00")))
        (should (equal (tuned-eln-opt--verdict src) '(failed . "failed at 12:00: void-function x")))
        (should-not (tuned-eln-opt--todo (list src)))
        ;; A later edit gives the file another chance.
        (set-file-times src (time-add nil 5))
        (should (eq (car (tuned-eln-opt--verdict src)) 'todo))
        (should (equal (tuned-eln-opt--todo (list src)) (list src)))))))

(ert-deftest tuned-eln-opt-reads-old-failed-records ()
  "A failed list from an earlier version (a bare mtime) still reads."
  (tuned-eln-opt-test--with-root root
    (tuned-eln-opt--save-failed '(("/a.el" . 12.0) ("/b.el" 13.0 "boom" "09:30")))
    (should (equal (tuned-eln-opt--failed-entry "/a.el") '(12.0 "earlier run" "?")))
    (should (equal (tuned-eln-opt--failed-entry "/b.el") '(13.0 "boom" "09:30")))
    (should-not (tuned-eln-opt--failed-entry "/c.el"))))

(ert-deftest tuned-eln-opt-saves-one-failed-record-per-source ()
  "The lock race can record a file twice; only the newest record is kept.
A record whose source has changed can no longer decide a verdict, so it goes."
  (tuned-eln-opt-test--with-root root
    (let* ((src (tuned-eln-opt-test--write
                 (expand-file-name "failed-twice.el" root) ";;; x\n"))
           (mtime (tuned-eln-opt--mtime src)))
      (tuned-eln-opt--save-failed
       (list (list src mtime "newer" "12:05")
             (list src mtime "older" "12:00")
             (list src (+ mtime 5) "stale" "11:00")))
      (should (equal (tuned-eln-opt--failed)
                     (list (list src mtime "newer" "12:05"))))
      (set-file-times src (time-add nil 5))
      (tuned-eln-opt--save-failed (tuned-eln-opt--failed))
      (should-not (tuned-eln-opt--failed)))))

(ert-deftest tuned-eln-opt-child-exits-nonzero-after-a-failure ()
  "A run that recorded a failure fails the job, so jobs cannot report 0."
  (let (form)
    (cl-letf (((symbol-function 'tuned-eln-opt--native-available-p) (lambda () t))
              ((symbol-function 'tuned-async-start)
               (lambda (command &rest _) (setq form (car (last command))) nil))
              ((symbol-function 'tuned-jobs-register) #'ignore))
      (tuned-eln-opt--spawn nil nil))
    (should (stringp form))
    (should (string-match-p "tuned-eln-opt--run-failures" form))
    (should (string-match-p "kill-emacs 1" form))))

(ert-deftest tuned-eln-opt-run-counts-this-runs-failures ()
  "A file that fails is counted for the child's exit code, not only recorded."
  (skip-unless (and (fboundp 'native-comp-available-p)
                    (native-comp-available-p)))
  (tuned-eln-opt-test--with-root root
    (let ((src (tuned-eln-opt-test--write
                (expand-file-name "boom.el" root) ";;; boom\n")))
      (cl-letf (((symbol-function 'tuned-eln-opt--todo) (lambda (_) (list src)))
                ((symbol-function 'tuned-eln-opt--lock) (lambda () t))
                ((symbol-function 'tuned-eln-opt--ensure-elc) #'ignore)
                ((symbol-function 'native-compile)
                 (lambda (&rest _) (error "boom")))
                ((symbol-function 'tuned-eln-opt--prebuild-trampolines)
                 (lambda () 0))
                ((symbol-function 'tuned-perf-follow-marker) #'ignore)
                ((symbol-function 'tuned-perf-follow-finish) #'ignore))
        (should (= 0 (tuned-eln-opt-run)))
        (should (= 1 tuned-eln-opt--run-failures))
        (should (= 1 (length (tuned-eln-opt--failed))))))))

;;; One child at a time

(ert-deftest tuned-eln-opt-alive-p-knows-live-and-dead-pids ()
  "This Emacs is alive; nil, 0, negative and finished pids are not."
  (should (tuned-eln-opt--alive-p (emacs-pid)))
  (dolist (pid '(nil 0 -1 "123"))
    (should-not (tuned-eln-opt--alive-p pid)))
  (let ((proc (make-process :name "tuned-eln-dead" :command '("true") :sentinel #'ignore)))
    (while (process-live-p proc) (accept-process-output proc 0.05))
    (should-not (tuned-eln-opt--alive-p (process-id proc)))))

(ert-deftest tuned-eln-opt-lock-is-taken-once ()
  "The first lock writes this pid; a second is refused while that pid lives."
  (tuned-eln-opt-test--with-root root
    (should (tuned-eln-opt--lock))
    (should (equal (with-temp-buffer
                     (insert-file-contents (tuned-eln-opt--state "pid"))
                     (buffer-string))
                   (number-to-string (emacs-pid))))
    (should (tuned-eln-opt--running-p))
    (should-not (tuned-eln-opt--lock))
    (tuned-eln-opt--unlock)
    (should-not (tuned-eln-opt--running-p))
    (should (tuned-eln-opt--lock))))

(ert-deftest tuned-eln-opt-a-stale-or-garbled-pid-file-does-not-block ()
  "A pid file left by a crashed child, or one with junk in it, is taken over."
  (tuned-eln-opt-test--with-root root
    (let ((proc (make-process :name "tuned-eln-gone" :command '("true") :sentinel #'ignore)))
      (while (process-live-p proc) (accept-process-output proc 0.05))
      (tuned-eln-opt-test--write (tuned-eln-opt--state "pid") (number-to-string (process-id proc)))
      (should-not (tuned-eln-opt--running-p))
      (should (tuned-eln-opt--lock)))
    (tuned-eln-opt-test--write (tuned-eln-opt--state "pid") "not a pid\n")
    (should-not (tuned-eln-opt--running-p))
    (should (tuned-eln-opt--lock))))

(ert-deftest tuned-eln-opt-a-reused-pid-is-not-a-running-child ()
  "A stale pid file whose pid now belongs to another program does not block.
Without this check a recycled pid would stop the background compile for good."
  (skip-unless (executable-find "sleep"))
  (tuned-eln-opt-test--with-root root
    (let ((proc (make-process :name "tuned-eln-other" :command '("sleep" "30")
                              :sentinel #'ignore)))
      (unwind-protect
          (progn
            (tuned-eln-opt-test--write (tuned-eln-opt--state "pid")
                                       (number-to-string (process-id proc)))
            (should-not (tuned-eln-opt--running-p))
            (should (tuned-eln-opt--lock)))
        (delete-process proc)))))

;;; Starting by itself

(ert-deftest tuned-eln-opt-arm-does-nothing-in-batch-or-when-off ()
  "No idle timer in batch, or when the mode is 0."
  (let ((tuned-eln-opt--timer nil)
        (tuned-eln-opt--checked nil))
    (tuned-eln-opt-arm)
    (should-not tuned-eln-opt--timer)
    (let ((noninteractive nil)
          (tuned-eln-opt-mode 0))
      (tuned-eln-opt-arm)
      (should-not tuned-eln-opt--timer))))

(ert-deftest tuned-eln-opt-arm-sets-one-timer-and-idle-runs-once ()
  "Arming twice keeps one timer; the idle run starts one child per session."
  ;; Needs a real native compiler: without one, the Emacs cannot build .eln files.
  (skip-unless (tuned-eln-opt--native-available-p))
  (let ((tuned-eln-opt--timer nil)
        (tuned-eln-opt--checked nil)
        (noninteractive nil)
        (tuned-eln-opt-mode 1)
        (starts 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tuned-eln-opt-start) (lambda () (cl-incf starts)))
                  ((symbol-function 'tuned-eln-opt--running-p) #'ignore))
          (tuned-eln-opt-arm)
          (let ((timer tuned-eln-opt--timer))
            (should (timerp timer))
            (tuned-eln-opt-arm)
            (should (eq tuned-eln-opt--timer timer)))
          (tuned-eln-opt--idle)
          (tuned-eln-opt--idle)
          (should (= starts 1))
          (should-not tuned-eln-opt--timer))
      (when (timerp tuned-eln-opt--timer) (cancel-timer tuned-eln-opt--timer)))))

(ert-deftest tuned-eln-opt-idle-waits-for-a-running-child ()
  "The idle run does not start a second child while one is alive."
  (let ((tuned-eln-opt--timer nil)
        (tuned-eln-opt--checked nil)
        (starts 0))
    (cl-letf (((symbol-function 'tuned-eln-opt-start) (lambda () (cl-incf starts)))
              ((symbol-function 'tuned-eln-opt--running-p) (lambda () t)))
      (tuned-eln-opt--idle)
      (should (= starts 0))
      (should-not tuned-eln-opt--checked))))

(ert-deftest tuned-eln-opt-idle-does-nothing-when-the-mode-is-off ()
  "Setting the mode to 0 after arming still stops the run: the timer re-checks it."
  (let ((tuned-eln-opt--timer nil)
        (tuned-eln-opt--checked nil)
        (tuned-eln-opt-mode 0)
        (starts 0))
    (cl-letf (((symbol-function 'tuned-eln-opt-start) (lambda () (cl-incf starts)))
              ((symbol-function 'tuned-eln-opt--running-p) #'ignore))
      (tuned-eln-opt--idle)
      (should (= starts 0))
      (should-not tuned-eln-opt--checked))))

;;; Trampolines

(ert-deftest tuned-eln-opt-sees-an-advised-primitive ()
  "An advised C primitive is found through its advice wrapper."
  (let ((native-comp-enable-subr-trampolines nil))
    (unwind-protect
        (progn
          (advice-add 'car :around #'identity)
          (should (memq 'car (tuned-eln-opt--advised-primitives))))
      (advice-remove 'car #'identity))))

(ert-deftest tuned-eln-opt-remembers-advised-names-across-sessions ()
  "Names saved earlier are kept, and the names advised now are added."
  (tuned-eln-opt-test--with-root root
    (tuned-eln-opt-test--write
     (tuned-eln-opt--state "advised.eld")
     "(setq tuned-eln-opt-advised-list '(\"old-name\"))\n")
    (cl-letf (((symbol-function 'tuned-eln-opt--advised-primitives)
               (lambda () '(car))))
      (should (equal (sort (tuned-eln-opt--advised-remember) #'string<)
                     '("car" "old-name")))
      (should (equal (sort (tuned-eln-opt--advised-saved) #'string<)
                     '("car" "old-name"))))))

(ert-deftest tuned-eln-opt-prebuilds-only-missing-trampolines ()
  "A remembered primitive with a cached trampoline is not compiled again."
  (tuned-eln-opt-test--with-root root
    (tuned-eln-opt-test--write
     (tuned-eln-opt--state "advised.eld")
     "(setq tuned-eln-opt-advised-list '(\"car\" \"cdr\"))\n")
    (let (compiled)
      (cl-letf (((symbol-function 'tuned-eln-opt--trampoline-file)
                 (lambda (name) (and (equal name "cdr") "/tmp/fake-cdr.eln")))
                ((symbol-function 'comp-trampoline-compile)
                 (lambda (sym) (push sym compiled) "/tmp/fake-car.eln")))
        (should (= (tuned-eln-opt--prebuild-trampolines) 1))
        (should (equal compiled '(car)))))))

;;; Cleaning

(ert-deftest tuned-eln-opt-clean-keeps-the-trampolines ()
  "Clean lists every .eln but the subr trampolines, in subfolders too."
  ;; Needs a real native compiler: without one, the Emacs cannot build .eln files.
  (skip-unless (tuned-eln-opt--native-available-p))
  (tuned-eln-opt-test--with-root root
    (let* ((cache (expand-file-name "eln-cache/" root))
           (kept (tuned-eln-opt-test--write (expand-file-name "31.1/subr--trampoline-abc_x.eln" cache) ""))
           (gone (tuned-eln-opt-test--write (expand-file-name "31.1/consult-1a2b.eln" cache) ""))
           (native-comp-eln-load-path (list cache)))
      (should (equal (tuned-eln-opt--clean-list) (list gone)))
      (should-not (member kept (tuned-eln-opt--clean-list))))))

(ert-deftest tuned-eln-opt-clean-refuses-while-a-child-runs ()
  "Clean never deletes under a running child."
  (cl-letf (((symbol-function 'tuned-eln-opt--running-p) (lambda () t))
            ((symbol-function 'tuned-eln-opt--clean-list) (lambda () (error "must not list"))))
    (should-error (tuned-eln-opt-clean) :type 'user-error)))

(ert-deftest tuned-eln-opt-read-setq-rejects-circular-and-dotted-values ()
  "A corrupt history value is ignored instead of breaking every later map."
  (tuned-eln-opt-test--with-root root
    (let ((file (tuned-eln-opt-test--write
                 (expand-file-name "history" root)
                 "(setq extended-command-history '#1=(a . #1#))\n")))
      (should-not (tuned-eln-opt--read-setq file 'extended-command-history)))
    (let ((file (tuned-eln-opt-test--write
                 (expand-file-name "dotted" root)
                 "(setq extended-command-history '(a . b))\n")))
      (should-not (tuned-eln-opt--read-setq file 'extended-command-history)))
    ;; A circular setq pair list must not loop either.
    (let ((file (tuned-eln-opt-test--write
                 (expand-file-name "circular" root)
                 "#1=(setq a 1 . #1#)\n")))
      (should-not (tuned-eln-opt--read-setq file 'a)))))

(ert-deftest tuned-eln-opt-corrupt-failed-state-is-ignored ()
  "A failed.eld of the wrong shape or with a loop gives an empty list."
  (tuned-eln-opt-test--with-root root
    (tuned-eln-opt-test--write
     (tuned-eln-opt--state "failed.eld")
     "(setq tuned-eln-opt-failed-list 42)\n")
    (should-not (tuned-eln-opt--failed))
    (tuned-eln-opt-test--write
     (tuned-eln-opt--state "failed.eld")
     "(setq tuned-eln-opt-failed-list '#1=(a . #1#))\n")
    (should-not (tuned-eln-opt--failed))
    ;; A list holding non-cons rows is filtered, not passed to `assoc'.
    (tuned-eln-opt-test--write
     (tuned-eln-opt--state "failed.eld")
     "(setq tuned-eln-opt-failed-list '((\"/ok.el\" 1.0 \"boom\" \"12:00\") junk))\n")
    (should (equal (tuned-eln-opt--failed)
                   '(("/ok.el" 1.0 "boom" "12:00"))))))

(ert-deftest tuned-eln-opt-rows-follow-the-scope ()
  "Rows are built only from the scopes that are enabled."
  (tuned-eln-opt-test--with-root root
    (let ((file (tuned-eln-opt-test--write
                 (expand-file-name "m.el" root)
                 "(defun tuned-eln-row-a () nil)\n(defun tuned-eln-row-b () nil)\n"))
          (history (expand-file-name "history" root)))
      (load file nil t)
      (with-temp-file history
        (prin1 '(setq extended-command-history
                      '("tuned-eln-row-a" "tuned-eln-row-b"))
               (current-buffer)))
      (let ((savehist-file history)
            (tuned-eln-opt-scope '(savehist packages)))
        (should (= (length (tuned-eln-opt--rows)) 2))
        (should (equal (tuned-eln-opt--history-sources) (list file)))
        (should (seq-every-p (lambda (row) (equal (cadr row) file))
                             (tuned-eln-opt--rows))))
      (let ((tuned-eln-opt-scope nil))
        (should-not (tuned-eln-opt--rows))))))

(ert-deftest tuned-eln-opt-report-text-lists-a-source-and-its-status ()
  "The report names a trusted source, its status and the scope."
  (tuned-eln-opt-test--with-root root
    (let ((file (tuned-eln-opt-test--write
                 (expand-file-name "report-me.el" root)
                 "(defun tuned-eln-report-me () nil)\n"))
          (history (expand-file-name "history" root)))
      (load file nil t)
      (with-temp-file history
        (prin1 '(setq extended-command-history '("tuned-eln-report-me"))
               (current-buffer)))
      (let* ((savehist-file history)
             (tuned-eln-opt-scope '(savehist packages))
             (text (tuned-eln-opt--report-text)))
        (should (string-match-p "tuned-eln-opt report" text))
        (should (string-match-p "report-me" text))
        (should (string-match-p "1 source(s)" text))
        (should (string-match-p "Scope (tuned-eln-opt-scope): (savehist packages)" text))
        (should-not (string-match-p "Not yet compiled:" text))))))

(ert-deftest tuned-eln-opt-show-report-uses-the-marker-and-strips-cr ()
  "Only the text after the child's marker is shown, with Windows CRs removed."
  (let ((buf (get-buffer-create "*tuned-eln-opt-test-report*")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-spinner-mode-line-stop) #'ignore))
            (tuned-eln-opt--show-report
             buf "noise\n<<XL-ELN-OPT-REPORT>>\nhello\r\nworld\r\n")
            (with-current-buffer buf
              (should (equal (buffer-string) "hello\nworld\n")))))
      (kill-buffer buf)))
  (let ((buf (get-buffer-create "*tuned-eln-opt-test-report*")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-spinner-mode-line-stop) #'ignore))
            (tuned-eln-opt--show-report buf "child failed\n")
            (with-current-buffer buf
              (should (string-prefix-p "The report failed:" (buffer-string))))))
      (kill-buffer buf))))

(ert-deftest tuned-eln-opt-child-args-load-the-profile-and-protect-state ()
  "A child loads the profile and sends every state file to the null device."
  (let ((user-emacs-directory (file-name-as-directory
                               (make-temp-file "tuned-eln-profile-" t))))
    (unwind-protect
        (let ((args (tuned-eln-opt--child-args "--eval" "(ignore)")))
          (should (stringp (car args)))
          (should (member "--init-directory" args))
          (should (member (expand-file-name "early-init.el" user-emacs-directory)
                          args))
          (should (member (expand-file-name "init.el" user-emacs-directory)
                          args))
          ;; The state files point at a missing path, never /dev/null: Emacs
          ;; 30.1 on Linux cannot read the null device.
          (let ((form (seq-find (lambda (arg)
                                  (and (stringp arg)
                                       (string-match-p "savehist-file" arg)))
                                args)))
            (should form)
            (should-not (string-match-p "null-device" form))
            (should-not (string-match-p "/dev/null" form))))
      (delete-directory user-emacs-directory t))))

(ert-deftest tuned-eln-opt-quiet-child-state-files-are-missing-not-null ()
  "Each child state path is a missing file, so reading it finds no state.
Reading /dev/null fails on Linux Emacs 30.1, so the paths must be real names."
  (let* ((forms (tuned-eln-opt--child-prefix))
         (eval-form (cadr forms))
         (paths (let ((pos 0) found)
                  (while (string-match "\"\\([^\"]+\\)\"" eval-form pos)
                    (push (match-string 1 eval-form) found)
                    (setq pos (match-end 0)))
                  found)))
    (should (= (length paths) 5))
    (dolist (path paths)
      (should-not (string-match-p "/dev/null\\|null-device" path))
      (should-not (file-exists-p path))
      (should (string-prefix-p (file-name-as-directory
                                (expand-file-name temporary-file-directory))
                               path)))))

(ert-deftest tuned-eln-opt-compile-file-enforces-the-trusted-roots ()
  "An untrusted file is refused; a trusted one is passed to a forced child."
  ;; Needs a real native compiler: without one, the Emacs cannot build .eln files.
  (skip-unless (tuned-eln-opt--native-available-p))
  (tuned-eln-opt-test--with-root root
    (let ((file (tuned-eln-opt-test--write (expand-file-name "ok.el" root) ";;; ok\n"))
          (outside (make-temp-file "tuned-eln-outside-" nil ".el"))
          spawned)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'tuned-eln-opt--spawn)
                       (lambda (files force)
                         (setq spawned (list files force))
                         :spawned)))
              (should (eq (tuned-eln-opt-compile-file file) :spawned))
              (should (equal spawned (list (list file) t))))
            (should-error (tuned-eln-opt-compile-file outside) :type 'user-error))
        (delete-file outside)))))

(ert-deftest tuned-eln-opt-compile-refuses-a-function-with-no-source ()
  "An unknown function is a user error, and no child is started."
  (let ((spawned nil))
    (cl-letf (((symbol-function 'tuned-eln-opt--source-of-symbol) #'ignore)
              ((symbol-function 'tuned-eln-opt--spawn)
               (lambda (&rest _) (setq spawned t))))
      (should-error (tuned-eln-opt-compile 'tuned-no-such-function)
                    :type 'user-error)
      (should-not spawned))))

(ert-deftest tuned-eln-opt-status-word-names-what-emacs-loads ()
  "The status column says eln, elc, lisp, failed or skipped."
  (tuned-eln-opt-test--with-root root
    (let* ((src (tuned-eln-opt-test--write (expand-file-name "s.el" root) ";;; s\n"))
           (elc (concat src "c")))
      (should (equal (tuned-eln-opt--status-word '(native . "") src) "eln"))
      (should (equal (tuned-eln-opt--status-word '(failed . "") src) "failed"))
      (should (equal (tuned-eln-opt--status-word '(skip . "") src) "skipped"))
      (should (equal (tuned-eln-opt--status-word '(todo . "") src) "lisp"))
      (with-temp-file elc (insert "byte code"))
      (set-file-times elc (time-add (file-attribute-modification-time
                                     (file-attributes src)) 10))
      (should (equal (tuned-eln-opt--status-word '(todo . "") src) "elc"))
      (set-file-times elc (time-subtract (file-attribute-modification-time
                                          (file-attributes src)) 10))
      (should (equal (tuned-eln-opt--status-word '(todo . "") src) "lisp")))))

(ert-deftest tuned-eln-opt-status-word-says-eln-ready-until-a-restart ()
  "A current .eln that this session has not loaded is \"eln ready\"."
  ;; Needs a real native compiler: without one, the Emacs cannot build .eln files.
  (skip-unless (tuned-eln-opt--native-available-p))
  (tuned-eln-opt-test--with-root root
    (let ((src (tuned-eln-opt-test--write (expand-file-name "ready.el" root)
                                          ";;; ready\n")))
      (let ((tuned-eln-opt--loaded (list (cons src "elc"))))
        (should (equal (tuned-eln-opt--status-word '(native . "") src) "eln ready"))
        (should (equal (tuned-eln-opt--force-text "eln ready" src)
                       "reboot to switch to eln")))
      (let ((tuned-eln-opt--loaded (list (cons src "lisp"))))
        (should (equal (tuned-eln-opt--status-word '(native . "") src) "eln ready"))
        (should (equal (tuned-eln-opt--status-word '(todo . "") src) "lisp")))
      (let ((tuned-eln-opt--loaded (list (cons src "eln"))))
        (should (equal (tuned-eln-opt--status-word '(native . "") src) "eln")))
      ;; Without a snapshot the disk decides, and a compile remains the hint.
      (let ((tuned-eln-opt--loaded nil))
        (should (equal (tuned-eln-opt--status-word '(native . "") src) "eln"))
        (should (equal (tuned-eln-opt--force-text "eln" src)
                       (format "(tuned-eln-opt-compile-file \"%s\")" src)))))))

(ert-deftest tuned-eln-opt-loaded-snapshot-names-the-loaded-kind ()
  "The snapshot says lisp for an interpreted source and elc for bytecode."
  (tuned-eln-opt-test--with-root root
    (let* ((source (tuned-eln-opt-test--write
                    (expand-file-name "snap-source.el" root)
                    "(defun tuned-eln-snap-source () nil)\n"))
           ;; A source with no defun gives the kind detector nothing to
           ;; inspect; the name still says it was read as source.
           (plain (tuned-eln-opt-test--write
                   (expand-file-name "snap-plain.el" root)
                   "(setq tuned-eln-snap-plain t)\n"))
           (byte (tuned-eln-opt-test--write
                  (expand-file-name "snap-byte.el" root)
                  "(defun tuned-eln-snap-byte () nil)\n"))
           (byte-elc (concat byte "c"))
           (byte-compile-verbose nil))
      (load source nil t)
      (load plain nil t)
      (byte-compile-file byte)
      (load byte-elc nil t)
      (let ((snapshot (tuned-eln-opt--loaded-snapshot)))
        (should (equal (cdr (assoc source snapshot)) "lisp"))
        (should (equal (cdr (assoc plain snapshot)) "lisp"))
        (should (equal (cdr (assoc byte snapshot)) "elc"))))))

(ert-deftest tuned-eln-opt-report-form-carries-this-sessions-state ()
  "The child form sets the loaded snapshot before it prints the report."
  (tuned-eln-opt-test--with-root root
    (let* ((source (tuned-eln-opt-test--write
                    (expand-file-name "in-form.el" root)
                    "(defun tuned-eln-in-form () nil)\n"))
           (form (progn (load source nil t)
                        (tuned-eln-opt--report-form))))
      (should (string-match-p "tuned-eln-opt--loaded" form))
      (should (string-match-p (regexp-quote source) form))
      (should (string-match-p "XL-ELN-OPT-REPORT" form))
      (should (string-match-p "tuned-eln-opt--report-text" form)))))

(ert-deftest tuned-eln-opt-short-name-drops-folders-and-suffixes ()
  "The report's name column is the base name without .el or .el.gz."
  (should (equal (tuned-eln-opt--short-name "/a/b/foo.el") "foo"))
  (should (equal (tuned-eln-opt--short-name "/a/b/foo.el.gz") "foo"))
  (should (equal (tuned-eln-opt--short-name "plain") "plain")))

(ert-deftest tuned-eln-opt-clean-list-without-a-cache-is-nil ()
  "No eln cache means nothing to clean, not an error."
  (let ((native-comp-eln-load-path '("/no/such/tuned-eln-cache/")))
    (should-not (tuned-eln-opt--clean-list))))

(ert-deftest tuned-eln-opt-advised-saved-tolerates-a-bad-file ()
  "A saved advised list of the wrong shape gives no names."
  (tuned-eln-opt-test--with-root root
    (dolist (text '("(setq tuned-eln-opt-advised-list 42)\n"
                    "(setq tuned-eln-opt-advised-list '#1=(a . #1#))\n"
                    "(garbage"))
      (tuned-eln-opt-test--write (tuned-eln-opt--state "advised.eld") text)
      (should-not (tuned-eln-opt--advised-saved)))))

(ert-deftest tuned-eln-opt-no-native-compilation-means-no-child ()
  "Without native compilation, arming, idling and starting do nothing."
  (let ((tuned-eln-opt--timer nil)
        (tuned-eln-opt--checked nil)
        (noninteractive nil)
        (tuned-eln-opt-mode 1))
    (cl-letf (((symbol-function 'native-comp-available-p) (lambda () nil)))
      (tuned-eln-opt-arm)
      (should-not tuned-eln-opt--timer)
      (tuned-eln-opt--idle)
      (should-not tuned-eln-opt--checked)
      (should-not (tuned-eln-opt-start))
      (should-not (tuned-eln-opt--spawn nil nil))
      (should-error (tuned-eln-opt-compile-file "/tmp/x.el")
                    :type 'user-error)
      (should-error (tuned-eln-opt-compile 'car)
                    :type 'user-error))))

(ert-deftest tuned-eln-opt-run-without-native-compilation-returns-zero ()
  "The child entry point is a safe no-op on a build without native compilation."
  (tuned-eln-opt-test--with-root root
    (cl-letf (((symbol-function 'native-comp-available-p) (lambda () nil)))
      (should (= 0 (tuned-eln-opt-run)))
      (should-not (file-exists-p (tuned-eln-opt--state "pid")))
      (should-not (file-exists-p (tuned-eln-opt--state "failed.eld"))))))

(ert-deftest tuned-eln-opt-a-build-without-the-eln-helper-skips ()
  "An Emacs with native-comp-available-p but no comp helper does not crash."
  (tuned-eln-opt-test--with-root root
    (let ((src (tuned-eln-opt-test--write (expand-file-name "a.el" root)
                                          ";;; a\n")))
      (cl-letf (((symbol-function 'native-comp-available-p) (lambda () t))
                ((symbol-function 'fboundp)
                 (lambda (symbol)
                   (not (eq symbol 'comp-el-to-eln-filename)))))
        (should-not (tuned-eln-opt--eln-filename src))
        (should-not (tuned-eln-opt--existing-eln src))
        (should-not (tuned-eln-opt--remove-stale src))
        (should (equal (tuned-eln-opt--verdict src)
                       '(skip . "native compilation is not available")))))))


(ert-deftest tuned-eln-opt-lock-race-only-duplicates-work ()
  "Two children starting together either one holds the lock or both just duplicate work."
  :tags '(:fault)
  (skip-unless (not (eq system-type 'windows-nt)))
  (let* ((dir (make-temp-file "tuned-eln-race-" t))
         (state (expand-file-name "state/" dir))
         (emacs (expand-file-name invocation-name invocation-directory))
         (lisp (file-name-directory (locate-library "tuned-eln-opt")))
         (script (format
                  "(progn (require 'tuned-eln-opt) (let ((tuned-eln-opt-state-dir %S)) (princ (if (tuned-eln-opt--lock) \"yes\" \"no\"))))"
                  state))
         (processes nil))
    (unwind-protect
        (progn
          (dotimes (_ 2)
            (push (make-process
                   :name "tuned-eln-race"
                   :buffer (generate-new-buffer " *tuned-eln-race*")
                   :command (list emacs "--batch" "-Q" "--eval" "(setq load-prefer-newer t)" "-L" lisp "--eval" script)
                   :noquery t)
                  processes))
          (let ((deadline (+ (float-time) 30)))
            (while (and (seq-some #'process-live-p processes)
                        (< (float-time) deadline))
              (accept-process-output nil 0.05)))
          (let ((outputs (mapcar (lambda (process)
                                  (with-current-buffer (process-buffer process)
                                    (buffer-string)))
                                processes)))
            (should (seq-some (lambda (text) (string-match-p "yes" text))
                              outputs))
            (should-not (seq-some (lambda (text) (string-match-p "error" text))
                                  outputs))))
      (dolist (process processes)
        (when (process-live-p process) (delete-process process))
        (let ((buffer (process-buffer process)))
          (when (buffer-live-p buffer) (kill-buffer buffer))))
      (delete-directory dir t))))

;;; A platform without native compilation: the report says so and starts nothing.
(ert-deftest tuned-eln-opt-report-on-unsupported-platform-starts-no-child ()
  "Without native compilation the report explains it and no child Emacs starts."
  (cl-letf (((symbol-function 'tuned-eln-opt--native-available-p) (lambda () nil))
            ((symbol-function 'tuned-async-start)
             (lambda (&rest _) (error "a child must not start here"))))
    (let ((buf (tuned-eln-opt-report)))
      (unwind-protect
          (with-current-buffer buf
            (should (string-match-p "does not support native compilation"
                                    (buffer-string)))
            (should (string-match-p "no child Emacs is started" (buffer-string))))
        (kill-buffer buf)))))

(provide 'tuned-eln-opt-tests)
;;; A source that compiles again leaves the failed list.
(ert-deftest tuned-eln-opt-success-forgets-the-failure ()
  "Dropping one source keeps the other records and forgets only its own."
  (let ((failed '(("/a.el" 1.0 "boom" "t") ("/b.el" 2.0 "boom" "t"))))
    (should (equal (tuned-eln-opt--without-failure failed "/a.el")
                   '(("/b.el" 2.0 "boom" "t"))))
    (should (equal (tuned-eln-opt--without-failure failed "/c.el") failed))))

;;; tuned-eln-opt-tests.el ends here
