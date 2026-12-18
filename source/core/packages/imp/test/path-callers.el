;;; path-callers.el --- Tests for migrated path callers -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Completed paths use `imp-path'; unrooted feature paths remain relative.

;;; Code:

(load (expand-file-name "path.el" (file-name-directory (or load-file-name buffer-file-name)))
      nil 'nomessage)

(let ((imp-features nil)
      (features features))
  (imp-path-test--load "parser.el")
  (imp-path-test--load "tree.el")
  (imp-path-test--load "provide.el")
  (imp-path-test--load "load.el")
  (imp-path-test--load "mux.el"))

(ert-deftest imp-path-test:/migration/rooted-and-unrooted-features ()
  (let ((imp-roots '((test "/tmp/imp-path-root/"))))
    (should (equal (imp-path-of-feature 'test:/alpha/beta)
                   "/tmp/imp-path-root/alpha/beta"))
    (should (equal (imp-path-of-feature 'test:)
                   "/tmp/imp-path-root"))
    (should (equal (imp-path-of-feature '(:test "alpha/beta" :gamma))
                   "/tmp/imp-path-root/alpha/beta/gamma"))
    (should (equal (imp-path-of-feature 'alpha/beta)
                   "alpha/beta"))
    (should (equal (imp-path-of-feature 'unknown:/alpha/../beta)
                   "unknown/alpha/../beta"))))

(ert-deftest imp-path-test:/migration/current-file-relative-feature ()
  (let ((imp-roots '((alpha "/tmp/imp-path-root/"))))
    (imp-path-test--with-current-dir "/tmp/imp-path-source/"
      ;; The directory after ./ may itself be a registered feature name.
      (should (equal (imp-path-of-feature './alpha/beta)
                     "/tmp/imp-path-source/alpha/beta")))))

(ert-deftest imp-path-test:/migration/parser-path-prefixes ()
  (imp-path-test--with-current-dir "/tmp/imp-path-source/"
    (should (equal (imp-parser-normalize-path-string 'test :path "./alpha/../beta/")
                   "/tmp/imp-path-source/beta"))
    (should (equal (imp-parser-normalize-path-string 'test :path "./")
                   "/tmp/imp-path-source")))
  (let ((imp-roots '((test "/tmp/imp-path-root/"))))
    (should (equal (imp-parser-normalize-path-string 'test :path ":/alpha/../beta/")
                   "/tmp/imp-path-root/beta"))
    (should (equal (imp-parser-normalize-path-string 'test :path ":/")
                   "/tmp/imp-path-root")))
  (should (equal (imp-parser-normalize-path-string 'test :path "alpha/beta/")
                 "alpha/beta/")))

(ert-deftest imp-path-test:/migration/parser-requires-explicit-root ()
  (let ((imp-roots '((test "/tmp/imp-path-root/"))))
    (should (equal (imp-parser-normalize-path-symbol 'test:/alpha :path 'root)
                   "/tmp/imp-path-root"))
    (should-not (imp-path-root-get 'unknown:/alpha))
    (should-error (imp-parser-normalize-path-symbol 'unknown :path 'root)
                  :type 'imp-error)
    (should-error (imp-parser-normalize-path-string 'unknown :path ":/alpha")
                  :type 'imp-error)))

(ert-deftest imp-path-test:/load/inferred-path ()
  (let ((imp-roots '((test "/tmp/imp-path-root/"))))
    (should (equal (imp-path-for-load 'test:/alpha/beta)
                   "/tmp/imp-path-root/alpha/beta"))
    (should (equal (imp-path-for-load 'test:) "/tmp/imp-path-root"))
    (imp-path-test--with-current-dir "/tmp/imp-path-source/"
      (should (equal (imp-path-for-load './alpha/beta)
                     "/tmp/imp-path-source/alpha/beta")))
    (should-error (imp-path-for-load 'alpha/beta) :type 'imp-path-error)))

(ert-deftest imp-path-test:/load/explicit-file-or-directory ()
  (imp-path-test--with-temp-dir root
    (let* ((file (imp-path-test--write-file (expand-file-name "existing.el" root)))
           (base (file-name-sans-extension file))
           (missing (expand-file-name "missing.el" root)))
      (should (equal (imp-path-for-load 'alpha/beta file) file))
      (should (equal (imp-path-for-load 'alpha/beta base) base))
      (should (equal (imp-path-for-load 'alpha/beta missing) missing))
      (should (equal (imp-path-for-load 'alpha/beta root)
                     (imp-path root "alpha/beta"))))))

(ert-deftest imp-path-test:/load/single-path-keyword ()
  (let ((imp-roots '((test "/tmp/imp-path-root/"))))
    (should (equal (plist-get (imp-parser-normalize-keywords 'test:/child nil) :path)
                   "/tmp/imp-path-root/child"))
    (should (equal (plist-get (imp-parser-normalize-keywords
                               'test:/child '(:path (imp-path "/tmp" "other.el") :optional))
                              :path)
                   "/tmp/other.el"))
    (dolist (args '((:path)
                    (:path :optional)
                    (:path nil)
                    (:path "one" "two")
                    (:path ("one" "two"))
                    (:path (list "one" "two"))
                    (:path "one" :optional :path "two")))
      (should-error (imp-parser-normalize-keywords 'test:/child args) :type 'imp-error))))

(ert-deftest imp-path-test:/load/check-arity-before-evaluation ()
  (let ((calls 0))
    (cl-letf (((symbol-function 'imp-test-path-value)
               (lambda () (cl-incf calls) "/tmp/one.el")))
      (dolist (args '((:path (imp-test-path-value) "two")
                      (:path (imp-test-path-value) :path "two")))
        (should-error (imp-parser-normalize-keywords 'test args) :type 'imp-error))
      (should (zerop calls))
      (should (equal (imp-parser-normalize/:path 'test :path '((imp-test-path-value)))
                     "/tmp/one.el"))
      (should (= calls 1)))))

(ert-deftest imp-path-test:/migration/mux-optional-segments ()
  (should (equal (imp-mux-path nil nil) imp--mux-placeholder))
  (should (equal (imp-mux-path nil "alpha/file.el")
                 (concat imp--mux-placeholder "/alpha/file.el")))
  (should (equal (imp-mux-path "/tmp/root" nil)
                 (concat "/tmp/root/" imp--mux-placeholder)))
  (should (equal (imp-mux-path "relative" "alpha/file.el")
                 (concat "relative/" imp--mux-placeholder "/alpha/file.el"))))

(ert-deftest imp-path-test:/migration/mux-split-keeps-relative-fragments ()
  (should (equal (imp--mux-path-split
                  (concat "relative/prefix/" imp--mux-placeholder "/alpha/file.el"))
                 (list "relative/prefix" imp--mux-placeholder "alpha/file.el")))
  (should (equal (imp--mux-path-split imp--mux-placeholder)
                 (list nil imp--mux-placeholder nil))))

(ert-deftest imp-path-test:/migration/mux-find-handles-missing-suffix ()
  (imp-path-test--with-temp-dir temporary
    (let* ((default-directory (file-name-as-directory temporary))
           (hash-directory (concat "root/" imp--mux-placeholder)))
      (make-directory hash-directory t)
      (cl-letf (((symbol-function 'imp--mux-system-rx)
                 (lambda () (regexp-quote imp--mux-placeholder))))
        (should (equal (imp--mux-path-find hash-directory) hash-directory))
        (should (equal (imp--mux-path-find (concat hash-directory "/alpha/file.el"))
                       (concat hash-directory "/alpha/file.el")))))))

(provide 'imp-path-callers-test)
;;; path-callers.el ends here
