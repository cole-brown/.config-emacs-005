;;; imp/init.el --- Load configuration files by name  -*- lexical-binding: t; -*-

;; Load this file from init.el before using imp.  For example,
;; (imp-path-root-set 'user (imp-path user-emacs-directory "source/user"))
;; (imp user:/config/emacs/package)
;;
;; Files can provide their own literal feature with (provide 'example)
;; or use (imp-provide-from-root user) to derive one from the file name.

;;; Code:

(defgroup imp nil
  "Loading and timing Emacs configuration files."
  :group 'initialization)

(defconst imp-version "0.4")

(let ((directory (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (name '("error" "path" "feature" "mux" "timing-mode" "timing"
                  "load" "package"))
    (load (expand-file-name name directory) nil 'nomessage))
  (imp-path-root-set 'imp directory))

(provide 'imp)
;;; init.el ends here
