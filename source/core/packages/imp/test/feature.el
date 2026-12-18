;;; feature.el --- Tests for imp dependency checks -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'bytecomp)

(load (expand-file-name "../init.el" (file-name-directory (or load-file-name buffer-file-name)))
      nil 'nomessage)

(defvar features)

(ert-deftest imp-feature-test:/provide/from-root ()
  (let ((imp-roots '((example "/tmp/example")))
        (imp-features nil)
        (features features)
        (load-file-name "/tmp/example/config/tools.el"))
    (should (eq (imp-provide-from-root example) 'example:/config/tools))
    (should (imp-feature-exists? 'example:/config/tools))
    (should (featurep 'example:/config/tools))
    (should-error (imp-provide-from-root unknown) :type 'imp-error)))

(ert-deftest imp-feature-test:/assert/provided-by-imp-or-emacs ()
  (let ((imp-roots '((example "/tmp/example")))
        (imp-features nil)
        (features features))
    (imp--feature-add 'example:/tools)
    (should-not (featurep 'example:/tools))
    (should (eq (imp-feature-assert 'example:/tools) 'example:/tools))
    (provide 'example:/other)
    (should (eq (imp-feature-assert 'example:/other) 'example:/other))))

(ert-deftest imp-feature-test:/assert/missing-dependency-does-not-load ()
  (let ((imp-roots '((example "/tmp/example")))
        (imp-features nil))
    (cl-letf (((symbol-function 'imp--load)
               (lambda (&rest _) (ert-fail "Attempted to load a dependency"))))
      (should-not (imp-feature? 'example:/missing))
      (should-error (imp-feature-assert 'example:/missing) :type 'imp-error))))

(ert-deftest imp-feature-test:/eval-after/compiler-warning-guard ()
  (let ((byte-compile-current-file "example.el")
        (features features))
    (should (eq (car (macroexpand-1 '(imp-eval-after imp-test-dependency (ignore))))
                'with-no-warnings))
    (provide 'imp-test-dependency)
    (should (eq (car (macroexpand-1 '(imp-eval-after imp-test-dependency (ignore))))
                'progn))))

(provide 'imp-feature-test)
;;; feature.el ends here
