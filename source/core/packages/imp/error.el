;;; imp/error.el --- Conditions and diagnostics  -*- lexical-binding: t; -*-

;;; Code:

(define-error 'imp-error "Imp error")
(define-error 'imp-path-error "Imp path error" 'imp-error)

(defun imp--error (caller format-string &rest args)
  "Signal an `imp-error' from CALLER using FORMAT-STRING and ARGS."
  (signal 'imp-error (list (format "%s: %s" caller (apply #'format format-string args)))))

(defun imp--path-error (caller format-string &rest args)
  "Signal an `imp-path-error' from CALLER using FORMAT-STRING and ARGS."
  (signal 'imp-path-error (list (format "%s: %s" caller (apply #'format format-string args)))))

(defmacro imp-ignore-errors (&rest body)
  "Evaluate BODY, returning nil for imp errors unless debugging."
  (declare (indent 0) (debug t))
  `(condition-case-unless-debug nil
       (progn ,@body)
     (imp-error nil)))

(defvar imp--debugging? (or init-file-debug debug-on-error (getenv "DEBUG"))
  "When non-nil, log file resolution in *Messages*.")

(defun imp-debug-toggle ()
  "Toggle logging of imp file resolution."
  (interactive)
  (setq imp--debugging? (not imp--debugging?))
  (message "Imp debugging %s" (if imp--debugging? "enabled" "disabled")))

;;; error.el ends here
