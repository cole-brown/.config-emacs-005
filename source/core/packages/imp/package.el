;;; imp/package.el --- Report use-package timing and failures  -*- lexical-binding: t; -*-

;; With `use-package-compute-statistics' enabled, show declarations in
;; the imp load tree.  Leave warning and error handling to `use-package'.

;;; Code:

(require 'cl-lib)

(defvar use-package-statistics)

(defvar imp--use-package-phase (make-hash-table :weakness 'key)
  "Outermost phase being reported for each package's statistics table.")

(defvar imp--use-package-current nil
  "Statistics table for the package currently producing warnings.")

(defun imp--use-package-statistics (keyword name after)
  "Show NAME and elapsed time from `use-package-statistics-gather'.
Print the name before the declaration runs, even if it never finishes.
Include configuration that runs after the declaration has returned."
  (when (and imp-timing-enabled? (memq keyword '(:use-package :init :config)))
    (let* ((stats (gethash name use-package-statistics))
           (phase (gethash stats imp--use-package-phase)))
      ;; Fold immediate :init and :config into the declaration.  A new
      ;; declaration starts fresh even if the last one exited nonlocally.
      (when (if after
                (eq keyword phase)
              (or (eq keyword :use-package) (null phase)))
        (if after
            (let ((duration (intern (format "%s-secs" keyword))))
              (remhash stats imp--use-package-phase)
              (imp--timing-message :leaf imp--timing-format-time
                                   (float-time (gethash duration stats))))
          (puthash stats keyword imp--use-package-phase)
          (imp--timing-message :root "use-package %s%s..." name
                               (if (eq keyword :use-package) "" (format " %s" keyword)))))
      (setq imp--use-package-current (and (gethash stats imp--use-package-phase) stats)))))

(defun imp--use-package-warning (type message &optional level _buffer)
  "Mirror errors reported by `use-package' without changing `display-warning'."
  (when (and (memq level '(:error :emergency))
             (eq (if (consp type) (car type) type) 'use-package)
             imp-timing-enabled?
             ;; Emacs calls `display-warning' again after startup for warnings
             ;; already logged in the tree during init.
             (not (backtrace-frame 0 #'display-delayed-warnings)))
    ;; A missing file ends the branch even though use-package still reports
    ;; elapsed time.  A caught :init or :config error can have more siblings.
    (when (string-prefix-p "Cannot load " message)
      (remhash imp--use-package-current imp--use-package-phase)
      (setq imp--use-package-current nil))
    (cl-incf imp--timing-failures)
    (imp--timing-message (if imp--use-package-current :branch :leaf)
                         "FAILED %s" message)))

(with-eval-after-load 'use-package-core
  (advice-add 'use-package-statistics-gather :after #'imp--use-package-statistics)
  (advice-add 'display-warning :before #'imp--use-package-warning))

(provide 'imp:/package)
;;; package.el ends here
