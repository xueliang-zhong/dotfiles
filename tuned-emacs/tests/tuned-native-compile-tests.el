;;; tuned-native-compile-tests.el --- ERT tests for tuned-native-compile -*- lexical-binding: t; -*-
;; Run: emacs --batch -Q -L tuned-emacs/lisp \
;;        -l tuned-emacs/tests/tuned-native-compile-tests.el \
;;        -f ert-run-tests-batch-and-exit
;;
;; The queue's decisions and the monitor's text are tested without starting a
;; child Emacs or native-compiling anything.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tuned-native-compile)

(defvar tuned-native-compile--pending)

(ert-deftest tuned-native-compile-short-name-removes-folders-and-suffixes ()
  "The monitor label is the feature name, not the path."
  (should (equal (tuned-native-compile--short-name "/a/b/tuned-async.el")
                 "tuned-async"))
  (should (equal (tuned-native-compile--short-name "/a/b/tuned-async.el.gz")
                 "tuned-async"))
  (should (equal (tuned-native-compile--short-name "plain")
                 "plain")))

(ert-deftest tuned-native-compile-source-of-prefers-el-then-el-gz ()
  "A library path resolves to its .el, or to the shipped .el.gz."
  (let ((dir (make-temp-file "tuned-native-source-" t)))
    (unwind-protect
        (let* ((elc (expand-file-name "plain.elc" dir))
               (el (expand-file-name "plain.el" dir))
               (gz (expand-file-name "zipped.el.gz" dir))
               (zipped-elc (expand-file-name "zipped.elc" dir)))
          (with-temp-file elc (insert "code"))
          (should-not (tuned-native-compile--source-of elc))
          (with-temp-file el (insert ";;; plain\n"))
          (should (equal (tuned-native-compile--source-of elc) el))
          (with-temp-file zipped-elc (insert "code"))
          (with-temp-file gz (insert "compressed"))
          (should (equal (tuned-native-compile--source-of zipped-elc) gz))
          (should-not (tuned-native-compile--source-of
                       (expand-file-name "absent.elc" dir))))
      (delete-directory dir t))))

(ert-deftest tuned-native-compile-request-deduplicates-and-counts-waiters ()
  "A file is queued once; later requests show what waits behind it."
  (let ((tuned-native-compile--pending nil)
        (pushed nil))
    (cl-letf (((symbol-function 'tuned-async-queue-push)
               (lambda (key job) (push (list key job) pushed) key)))
      (should (string-match-p "compiling one"
                              (tuned-native-compile-request "/tmp/one.el" nil)))
      (should (string-match-p "already queued or running"
                              (tuned-native-compile-request "/tmp/one.el" nil)))
      (let ((status (tuned-native-compile-request "/tmp/two.el" nil)))
        (should (string-match-p "busy compiling one" status))
        (should (string-match-p "two waits behind 1" status))))
    (should (equal tuned-native-compile--pending '("/tmp/one.el" "/tmp/two.el")))
    (should (= (length pushed) 2))))

(ert-deftest tuned-native-compile-label-counts-waiters ()
  "The spinner label says how many requests are waiting behind the one running."
  (let ((tuned-native-compile--pending '("one.el" "two.el" "three.el")))
    (should (string-match-p "native-compiling one.el (2 waiting)"
                            (tuned-native-compile--label "one.el"))))
  (let ((tuned-native-compile--pending '("one.el")))
    (should (equal "native-compiling one.el"
                   (tuned-native-compile--label "one.el")))))

(ert-deftest tuned-native-compile-append-hides-the-result-protocol ()
  "Lines used to carry a child's result never reach the monitor."
  (let ((buffer (generate-new-buffer " *tuned-native-append*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "before\n")
            (goto-char (point-max))
            (tuned-native-compile--append
             buffer "Compiling...\nXL-ASYNC-RESULT 1 (:ok \"x\")\nafter\n")
            (should (equal (buffer-string) "before\nCompiling...\nafter\n"))))
      (kill-buffer buffer))))

(ert-deftest tuned-native-compile-finish-reports-success ()
  "A successful result stops the spinner and writes the eln path."
  (let ((buffer (generate-new-buffer " *tuned-native-finish*"))
        (stopped nil)
        (process (point-marker)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-async-evaluate-result)
                     (lambda (_proc) '(:ok "/tmp/foo.eln")))
                    ((symbol-function 'tuned-spinner-mode-line-stop)
                     (lambda (text) (setq stopped text))))
            (tuned-native-compile--finish buffer "foo" process))
          (should (string-match-p "compiled foo" stopped))
          (with-current-buffer buffer
            (should (string-match-p "Compiled foo" (buffer-string)))
            (should (string-match-p "/tmp/foo.eln" (buffer-string)))))
      (kill-buffer buffer))))

(ert-deftest tuned-native-compile-finish-reports-a-failure ()
  "A failed result stops the spinner, writes the error and messages once."
  (let ((buffer (generate-new-buffer " *tuned-native-finish*"))
        (stopped nil)
        (messages nil)
        (process (point-marker)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'tuned-async-evaluate-result)
                     (lambda (_proc) '(:error "void-function x")))
                    ((symbol-function 'tuned-spinner-mode-line-stop)
                     (lambda (text) (setq stopped text)))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (tuned-native-compile--finish buffer "foo" process))
          (should (string-match-p "failed" stopped))
          (with-current-buffer buffer
            (should (string-match-p "void-function x" (buffer-string))))
          (should (string-match-p "Native compile of foo failed" (car messages))))
      (kill-buffer buffer))))

(ert-deftest tuned-native-compile-refuses-without-native-compilation ()
  "No libgccjit is a user-error, and no child is started."
  (let ((started nil))
    (cl-letf (((symbol-function 'native-comp-available-p) (lambda () nil))
              ((symbol-function 'tuned-native-compile-request)
               (lambda (&rest _) (setq started t))))
      (should-error (tuned-async-native-compile "x.el")
                    :type 'user-error)
      (should-not started))))

(ert-deftest tuned-native-compile-symbol-uses-the-source-and-profile ()
  "A symbol is resolved to its source, and the profile is added for macros."
  (let ((dir (make-temp-file "tuned-native-symbol-" t))
        (captured nil))
    (unwind-protect
        (let* ((source (expand-file-name "consult.el" dir))
               (library (expand-file-name "consult.elc" dir)))
          (with-temp-file source (insert ";;; consult\n"))
          (cl-letf (((symbol-function 'native-comp-available-p) (lambda () t))
                    ((symbol-function 'locate-library) (lambda (_) library))
                    ((symbol-function 'tuned-async-native-compile--start)
                     (lambda (file args callback)
                       (setq captured (list file args callback)))))
            (tuned-async-native-compile 'consult (lambda (_proc) nil)))
          (should (equal (car captured) source))
          (should (stringp (plist-get (cadr captured) :profile)))
          (should (functionp (caddr captured))))
      (delete-directory dir t))))

(provide 'tuned-native-compile-tests)
;;; tuned-native-compile-tests.el ends here
