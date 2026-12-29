;;; imp/feature.el --- Check and provide exact Emacs features  -*- lexical-binding: t; -*-

;;; Code:

(defun imp-feature-assert (feature)
  "Return FEATURE if provided, otherwise signal `imp-error' without loading it."
  (unless (featurep feature)
    (imp--error 'imp-feature-assert "Required feature is not loaded: %S" feature))
  feature)

(defun imp-feature-from-file (root file)
  "Return a ROOT:/name symbol for FILE relative to registered ROOT."
  (let ((name (file-name-sans-extension (imp-path-relative root file))))
    (intern (format "%s:/%s" root name))))

(defmacro imp-provide-from-root (root)
  "Provide the current file relative to the literal root symbol ROOT."
  (unless (and root (symbolp root) (not (keywordp root)) (not (eq root t)))
    (imp--error 'imp-provide-from-root "Expected a literal root symbol, got %S" root))
  `(provide (imp-feature-from-file ',root (imp-path-current-file))))

(provide 'imp:/provide)
;;; feature.el ends here
