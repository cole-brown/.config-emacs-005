;;; feature.el --- Test exact feature identity  -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "../init.el" (file-name-directory (or load-file-name buffer-file-name)))
      nil 'nomessage)

(defvar features)

(ert-deftest imp-feature-test:/provide/from-root ()
  (let ((imp-roots '((example "/tmp/example")))
        (features features)
        (load-file-name "/tmp/example/config/tools.el"))
    (should (eq (imp-provide-from-root example) 'example:/config/tools))
    (should (featurep 'example:/config/tools))
    (should-error (imp-provide-from-root unknown) :type 'imp-error)
    (should-error (imp-feature-from-file 'example "/tmp/elsewhere.el") :type 'imp-path-error)))

(ert-deftest imp-feature-test:/assert/exact-feature ()
  (let ((features features)
        (imp-roots nil))
    (provide 'imp-test-root:/child)
    (should-error (imp-feature-assert 'imp-test-root) :type 'imp-error)
    (should-error (imp-feature-assert 'imp-test-root/child) :type 'imp-error)
    (imp-path-root-set 'imp-test-root temporary-file-directory)
    (should (eq (imp-feature-assert 'imp-test-root:/child) 'imp-test-root:/child))
    (should-error (imp-feature-assert 'imp-test-root) :type 'imp-error)
    (provide 'imp-test-root)
    (should (eq (imp-feature-assert 'imp-test-root) 'imp-test-root))))

(ert-deftest imp-feature-test:/assert/missing-dependency-does-not-load ()
  (cl-letf (((symbol-function 'imp-resolve-file)
             (lambda (&rest _) (ert-fail "Attempted to load a dependency"))))
    (should-error (imp-feature-assert 'imp-test-missing) :type 'imp-error)))

(defvar imp-test-bound-root 'wrong)

(ert-deftest imp-feature-test:/provide/literal-root-and-runtime-file ()
  (let* ((features features)
         (imp-roots nil)
         (form (macroexpand-all '(imp-provide-from-root imp-test-bound-root))))
    (should (eq (car form) 'provide))
    (imp-path-root-set 'imp-test-bound-root temporary-file-directory)
    (let ((load-file-name (expand-file-name "mod+ule.elc" temporary-file-directory)))
      (should (eq (eval form t) 'imp-test-bound-root:/mod+ule))
      (should-not (featurep 'wrong:/mod+ule)))))

(provide 'imp-feature-test)
;;; feature.el ends here
