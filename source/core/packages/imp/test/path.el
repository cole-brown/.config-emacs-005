;;; path.el --- Tests for imp/path.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Focused ERT coverage for `source/core/packages/imp/path.el`.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(defvar imp-roots nil)
(defvar imp-features nil)

(defconst imp-path-test--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst imp-path-test--imp-dir
  (expand-file-name ".." imp-path-test--dir))

(defun imp-path-test--load (name)
  "Load imp helper file NAME from the imp package directory."
  (load (expand-file-name name imp-path-test--imp-dir) nil 'nomessage))

(imp-path-test--load "settings")
(imp-path-test--load "fundamental")
(imp-path-test--load "output")
(imp-path-test--load "error")
(imp-path-test--load "debug")
(imp-path-test--load "list")
(imp-path-test--load "feature")
(let (imp-roots)
  (imp-path-test--load "path"))

(defmacro imp-path-test--with-temp-dir (dir &rest body)
  "Bind DIR to a fresh temporary directory for BODY."
  (declare (indent 1) (debug (symbolp body)))
  `(let ((,dir (make-temp-file "imp-path-test-" t)))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,dir t))))

(defun imp-path-test--write-file (path &optional contents)
  "Create PATH and write CONTENTS to it."
  (make-directory (file-name-directory path) t)
  (with-temp-file path
    (insert (or contents "")))
  path)

(defmacro imp-path-test--with-current-dir (dir &rest body)
  "Evaluate BODY with `imp-path-current-dir' bound to DIR."
  (declare (indent 1) (debug (symbolp body)))
  `(cl-letf (((symbol-function 'imp-path-current-dir)
              (lambda () ,dir)))
     ,@body))

;;------------------------------------------------------------------------------
;; TESTS
;;------------------------------------------------------------------------------

(ert-deftest imp-path-test:/errors/ignore-only-imp-errors ()
  (let ((debug-on-error nil)
        (calls nil))
    (should (eq (imp-ignore-errors (push 'first calls) :result) :result))
    (should-not (imp-ignore-errors
                  (push 'second calls)
                  (imp--error 'test "Failed")
                  (push 'unreachable calls)))
    (should (equal calls '(second first)))
    (should-error (imp-ignore-errors (error "Unrelated")) :type 'error :exclude-subtypes t)
    (should-error (imp-ignore-errors (car 42)) :type 'wrong-type-argument)))

(ert-deftest imp-path-test:/errors/condition-and-formatting ()
  (let ((err (should-error (imp--error 'test '("Bad " "%s") "input")
                           :type 'imp-error :exclude-subtypes t)))
    (should (equal (cadr err) (concat (imp--output-prefix :error) "test: Bad input"))))
  (let ((err (should-error (imp-path-split :foo) :type 'imp-error)))
    (should (eq (car err) 'imp-path-error))
    (should (string-match-p "imp-path-split: .*:foo" (cadr err)))))

(ert-deftest imp-path-test:/errors/output-sinks ()
  (let ((imp-output-level nil))
    (should-error (imp-path-split :foo) :type 'imp-path-error))
  (let* (messages
         (sink (lambda (fmt &rest args) (push (apply #'format fmt args) messages)))
         (imp-output-level `((:error :sink (,sink error ,sink)))))
    (should-error (imp--error 'test "Bad %s" "input") :type 'imp-error)
    (should (equal messages '("test: Bad input"))))
  (let* ((debug-on-error nil)
         (sink (lambda (&rest _) (signal 'file-error '("Sink failed"))))
         (imp-output-level `((:error :sink (,sink error)))))
    (should-error (imp-ignore-errors (imp--error 'test "Bad input"))
                  :type 'file-error)))

(ert-deftest imp-path-test:/errors/respects-debug-on-error ()
  (let ((debug-on-error t)
        (debug-ignored-errors nil)
        (imp-roots nil)
        (debugger (lambda (_reason err &rest _) (throw 'debugged (car err)))))
    (should-not (catch 'debugged (imp-path-root-get 'missing :no-error)))
    (should (eq (catch 'debugged
                  (imp-ignore-errors (imp-path-split :foo)))
                'imp-path-error))))

(defun imp-path-test--expansion (joined)
  "Return the expected runtime normalization of JOINED."
  `(abbreviate-file-name
    (file-truename (directory-file-name (expand-file-name ,joined)))))

(ert-deftest imp-path-test:/macro/standard-expansion ()
  (should
   (equal (macroexpand-1 '(imp-path user-emacs-directory 'source :user))
          (imp-path-test--expansion
           '(concat (file-name-as-directory user-emacs-directory)
                    "source/user")))))

(ert-deftest imp-path-test:/macro/runtime-variables-and-forms ()
  (let ((root "/tmp/imp-path-macro/")
        (name "first.el"))
    (should (equal (imp-path root 'source :user name)
                   "/tmp/imp-path-macro/source/user/first.el"))
    (setq name "second.el")
    (should (equal (imp-path root (concat "source/" name))
                   "/tmp/imp-path-macro/source/second.el"))))

(ert-deftest imp-path-test:/macro/expansion-never-invokes-file-name-handlers ()
  (let ((file-name-handler-alist
         (list (cons ".*" (lambda (operation &rest _args)
                            (error "File-name handler invoked during expansion: %S"
                                   operation))))))
    (should (equal (macroexpand-1 '(imp-path "/mock:root" "child"))
                   (imp-path-test--expansion "/mock:root/child")))
    (should (equal (macroexpand-1 '(imp-path root "/mock:directory" "child"))
                   (imp-path-test--expansion
                    '(concat (file-name-as-directory root)
                             "/mock:directory/child"))))))

(ert-deftest imp-path-test:/macro/literal-folding-preserves-separators ()
  (dolist (case '((("" "child") "./child")
                  (("/" "child") "/child")
                  (("/tmp/" "child") "/tmp/child")
                  (("/tmp//" "child") "/tmp//child")
                  (("/tmp" "child/") "/tmp/child/")
                  (("/tmp" "") "/tmp/")
                  (("alpha" "" "child") "alpha/./child")))
    (should (equal (macroexpand-1 (cons 'imp-path (car case)))
                   (imp-path-test--expansion (cadr case)))))
  (let ((system-type 'windows-nt))
    (should (equal (macroexpand-1 '(imp-path "C:\\root\\" "child"))
                   (imp-path-test--expansion "C:/root/child")))))

(ert-deftest imp-path-test:/macro/evaluates-once-in-order ()
  (let (calls)
    (should
     (equal (imp-path (progn (push 'root calls) "/tmp")
                      (progn (push 'directory calls) "alpha")
                      (progn (push 'file calls) "beta.el"))
            "/tmp/alpha/beta.el"))
    (should (equal (nreverse calls) '(root directory file)))))

(ert-deftest imp-path-test:/macro/defers-expressions-and-relative-base ()
  (let ((environment (list (cons 'calls 0)))
        (form '(imp-path (progn (setq calls (1+ calls)) "alpha") "../beta/")))
    (let ((expansion (macroexpand-1 form)))
      (should (= (cdr (assq 'calls environment)) 0))
      (let ((default-directory "/tmp/first/"))
        (should (equal (eval expansion environment) "/tmp/first/beta")))
      (let ((default-directory "/tmp/second/"))
        (should (equal (eval expansion environment) "/tmp/second/beta")))
      (should (= (cdr (assq 'calls environment)) 2)))))

(ert-deftest imp-path-test:/macro/compiled-call-needs-no-imp-at-runtime ()
  (let ((compiled (byte-compile '(lambda (root) (imp-path root 'source :user)))))
    (cl-letf (((symbol-function 'imp-path) nil)
              ((symbol-function 'imp--path-expand) nil))
      (should (equal (funcall compiled "/tmp/first/") "/tmp/first/source/user"))
      (should (equal (funcall compiled "/tmp/second/") "/tmp/second/source/user")))))

(ert-deftest imp-path-test:/macro/rejects-missing-or-nested-segments ()
  (should-error (macroexpand-1 '(imp-path)))
  (should-error (macroexpand-1 '(imp-path '("alpha" "beta"))))
  (should-error (macroexpand-1 '(imp-path 42))))


(ert-deftest imp-path-test:/join/same-segment-syntax-as-path ()
  (let ((root "/tmp")
        (filename "delta.el"))
    (should (equal (imp-path-join root 'alpha :beta 'gamma (concat filename "/"))
                   "/tmp/alpha/beta/gamma/delta.el"))
    (should (equal (imp-path root 'alpha :beta 'gamma (concat filename "/"))
                   "/tmp/alpha/beta/gamma/delta.el"))))

(ert-deftest imp-path-test:/join/simple-cases ()
  (should (string= (imp-path-join "/foo" "bar.el")
                   "/foo/bar.el"))
  (should (string= (imp-path-join "foo" "bar.el")
                   "foo/bar.el"))
  (should (string= (imp-path-join "foo")
                   "foo"))
  (should (string= (imp-path-join "foo" "bar/")
                   "foo/bar")))

(ert-deftest imp-path-test:/join/matching-expansion-and-validation ()
  (let ((file-name-handler-alist
         (list (cons ".*" (lambda (operation &rest _args)
                            (error "File-name handler invoked during expansion: %S"
                                   operation))))))
    (should (equal (macroexpand-1 '(imp-path-join root 'source :user))
                   '(directory-file-name
                     (concat (file-name-as-directory root) "source/user"))))
    (should (equal (macroexpand-1 '(imp-path-join "/mock:root" "child"))
                   '(directory-file-name "/mock:root/child"))))
  (dolist (macro '(imp-path imp-path-join))
    (dolist (segments '(nil (nil) (t) (42) ((quote ("foo" "bar")))))
      (should-error (macroexpand-1 (cons macro segments))))))

(ert-deftest imp-path-test:/join/evaluates-once-in-order ()
  (dolist (macro '(imp-path imp-path-join))
    (let* ((default-directory "/tmp/imp-path-source/")
           (environment (list (cons 'calls nil)))
           (expansion
            (macroexpand-1
             `(,macro (progn (push 'root calls) "alpha")
                      (progn (push 'directory calls) "beta")
                      (progn (push 'file calls) "gamma.el/")))))
      (should-not (cdr (assq 'calls environment)))
      (should (equal (eval expansion environment)
                     (if (eq macro 'imp-path)
                         "/tmp/imp-path-source/alpha/beta/gamma.el"
                       "alpha/beta/gamma.el")))
      (should (equal (reverse (cdr (assq 'calls environment)))
                     '(root directory file))))))

(ert-deftest imp-path-test:/join/compiled-call-needs-no-imp-at-runtime ()
  (let ((compiled (byte-compile '(lambda (root) (imp-path-join root 'source :user)))))
    (cl-letf (((symbol-function 'imp-path-join) nil)
              ((symbol-function 'imp--path-expand) nil)
              ((symbol-function 'imp--path-normalize-segment) nil)
              ((symbol-function 'imp--path-join-segment) nil))
      (should (equal (funcall compiled "relative/") "relative/source/user"))
      (should (equal (funcall compiled "/tmp/absolute/") "/tmp/absolute/source/user")))))

(ert-deftest imp-path-test:/join/only-path-expands-the-joined-name ()
  (let ((default-directory "/tmp/imp-path-source/"))
    (should (equal (imp-path-join "foo" ".." "bar/") "foo/../bar"))
    (should (equal (imp-path-join "~/" "foo/") "~/foo"))
    (dolist (segments '(("foo" ".." "bar/")
                        ("." "alpha/")
                        (".." "alpha/")
                        ("/tmp/absolute/" "alpha/")
                        ("~/" "alpha/")
                        ("")))
      (let ((joined (eval (cons 'imp-path-join segments)))
            (absolute (eval (cons 'imp-path segments))))
        (should (equal absolute
                       (abbreviate-file-name
                        (file-truename (directory-file-name (expand-file-name joined))))))))))

(ert-deftest imp-path-test:/split/simple-cases ()
  (should (equal (imp-path-split "/path/to/some/where.txt")
                 '("path" "to" "some" "where.txt")))

  (let ((system-type 'windows-nt))
    (should (equal (imp-path-split "C:\\path\\to\\some\\where.txt")
                   '("C:" "path" "to" "some" "where.txt"))))

  (should-error (imp-path-split :foo) :type 'imp-path-error)
  (let ((debug-on-error nil))
    (should-not (imp-ignore-errors (imp-path-split :foo)))))

(ert-deftest imp-path-test:/macro/abbreviates-relative-paths-from-home ()
  (let ((default-directory (expand-file-name "~/")))
    (should (equal (imp-path "alpha" "beta.el")
                   (abbreviate-file-name (file-truename "~/alpha/beta.el"))))))

(ert-deftest imp-path-test:/macro/resolves-dotdot-and-trailing-slash ()
  (let ((default-directory "/tmp/alpha/beta/"))
    (should (equal (imp-path "../gamma/") "/tmp/alpha/gamma"))))

(ert-deftest imp-path-test:/relative/string-and-feature-roots ()
  (imp-path-test--with-temp-dir root
    (let* ((project (expand-file-name "project" root))
           (child (expand-file-name "nested/file.el" project))
           (outside (expand-file-name "outside/file.el" root))
           (imp-roots (list (list 'project-root project))))
      (should (equal (imp-path-relative project child) "nested/file.el"))
      (should (equal (imp-path-relative 'project-root child) "nested/file.el"))
      (should-error (imp-path-relative project outside)))))

(ert-deftest imp-path-test:/relative/validates-before-expanding ()
  (should-error (imp-path-relative "relative/root" "/tmp/example.el") :type 'imp-path-error)
  (should-error (imp-path-relative "/tmp" "example.el") :type 'imp-path-error)
  (should-error (imp-path-relative "/tmp" :not-a-string) :type 'imp-path-error)
  (let ((debug-on-error nil))
    (should-not (imp-ignore-errors (imp-path-relative "relative/root" "/tmp/example.el")))
    (should-not (imp-ignore-errors (imp-path-relative "/tmp" "example.el")))))

(ert-deftest imp-path-test:/relative/normalizes-both-paths ()
  (imp-path-test--with-temp-dir root
    (let ((link (expand-file-name "link" root))
          (project (expand-file-name "project" root)))
      (make-directory project)
      (make-symbolic-link project link)
      (should (equal (imp-path-relative link (concat project "/old/../module/"))
                     "module"))
      (should (equal (imp-path-relative project (concat link "/file.el"))
                     "file.el")))))

;; todo here

(ert-deftest imp-path-test-root-rejects-files-and-missing-directories ()
  (imp-path-test--with-temp-dir root
    (let ((imp-roots nil)
          (file (imp-path-test--write-file (expand-file-name "file.el" root)))
          (missing (expand-file-name "missing" root)))
      (dolist (path (list file missing))
        (should-error (imp-path-root-set 'test path) :type 'imp-path-error)
        (let ((debug-on-error nil))
          (should-not (imp-ignore-errors (imp-path-root-set 'test path))))
        (should-not imp-roots)))))

(ert-deftest imp-path-test-parent-handles-files-and-directories ()
  (should (equal (imp-path-parent "/tmp/alpha/beta.el") "/tmp/alpha"))
  (should (equal (imp-path-parent "/tmp/alpha/beta/") "/tmp/alpha")))

(ert-deftest imp-path-test-current-file-prefers-byte-compile-load-and-current-load-list ()
  (let ((byte-compile-current-file "/tmp/byte-compile.el")
        (load-file-name nil)
        (current-load-list nil))
    (should (equal (imp-path-current-file) "/tmp/byte-compile.el")))
  (let ((byte-compile-current-file nil)
        (load-file-name "/tmp/load-file.el")
        (current-load-list nil))
    (should (equal (imp-path-current-file) "/tmp/load-file.el")))
  (let ((byte-compile-current-file nil)
        (load-file-name nil)
        (current-load-list '("/tmp/current-load.el")))
    (should (equal (imp-path-current-file) "/tmp/current-load.el"))))

(ert-deftest imp-path-test-current-file-falls-back-to-buffer-file-name ()
  (with-temp-buffer
    (setq-local buffer-file-name "/tmp/from-buffer.el")
    (let ((byte-compile-current-file nil)
          (load-file-name nil)
          (current-load-list nil))
      (should (equal (imp-path-current-file) "/tmp/from-buffer.el"))
      (should (equal (imp-file-current) "from-buffer.el"))
      (should (equal (imp-file-current t) "from-buffer"))
      (should (equal (imp-path-current-dir) "/tmp")))))

(ert-deftest imp-path-test-current-file-signals-when-no-source-is-available ()
  (with-temp-buffer
    (let ((byte-compile-current-file nil)
          (load-file-name nil)
          (current-load-list nil))
      (should-error (imp-path-current-file)))))

(ert-deftest imp-path-test-platform-agnostic-normalizes-separators-and-case-on-windows ()
  (let ((system-type 'windows-nt))
    (should (equal (imp--path-platform-agnostic "C:\\Foo\\BAR")
                   "c:/foo/bar")))
  (let ((system-type 'gnu/linux))
    (should (equal (imp--path-platform-agnostic "C:\\Foo\\BAR")
                   "C:/Foo/BAR"))))

(ert-deftest imp-path-test-converts-and-appends-path-segments ()
  (should (equal (imp--path-to-str :alpha) "alpha"))
  (should (equal (imp--path-to-str 'beta) "beta"))
  (should (equal (imp--path-to-str "/tmp/gamma") "/tmp/gamma"))
  (should-error (imp--path-to-str 42))
  (should (equal (imp--path-append nil "alpha") "alpha"))
  (should (equal (imp--path-append "/tmp" "alpha/beta") "/tmp/alpha/beta"))
  (should-error (imp--path-append "/tmp" nil)))

(ert-deftest imp-path-test-split-sans-extension-and-with-extension-handle-common-cases ()
  (should (equal (imp-path-split "/tmp/alpha/beta.el")
                 '("tmp" "alpha" "beta.el")))
  (let ((system-type 'windows-nt))
    (should (equal (imp-path-split "C:\\tmp\\alpha\\beta.el")
                   '("C:" "tmp" "alpha" "beta.el"))))
  (should (equal (imp-path-sans-extension "/tmp" "alpha.el")
                 "/tmp/alpha"))
  (should (equal (imp-path-with-extension "/tmp/alpha" "el")
                 "/tmp/alpha.el"))
  (should (equal (imp-path-with-extension "/tmp/alpha.el" ".el")
                 "/tmp/alpha.el")))

(ert-deftest imp-path-test-load-path-helpers-detect-and-locate-loadable-files ()
  (imp-path-test--with-temp-dir root
    (let* ((file (imp-path-test--write-file (expand-file-name "feature.el" root)
                                            "(provide 'feature)\n"))
           (base (file-name-sans-extension file)))
      (should (equal (imp-path-load-file file) file))
      (should (equal (imp-path-load-file base) file))
      (imp-path-test--write-file (expand-file-name "missing.el.el" root))
      (should-not (imp-path-load-file (expand-file-name "missing.el" root)))
      (should-not (imp-path-load-file (expand-file-name "missing" root)))
      (should-not (imp-path-load-file nil)))))

(ert-deftest imp-path-test-root-set-get-and-delete-manage-imp-roots ()
  (imp-path-test--with-temp-dir root
    (let ((imp-roots nil)
          (feature 'test-root))
      (imp-path-test--with-current-dir root
        (should (equal (imp-path-root-set feature root)
                       (list (list feature root))))
        (should (equal (imp-path-root-get feature) root))
        (should-not (imp-path-root-set feature root))
        (should-error (imp-path-root-set feature (expand-file-name "other" root)))
        (should (equal (imp-path-root-delete feature) nil))
        (should-not imp-roots)
        (should-error (imp-path-root-get feature))
        (should-not (imp-path-root-get feature :no-error))))))

(provide 'imp-path-test)

;;; path.el ends here
