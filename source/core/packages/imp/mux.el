;;; imp/mux.el --- Select a configuration directory for this machine  -*- lexical-binding: t; -*-

;;; Code:

(defconst imp--mux-placeholder "imp-dabb1e-babb1e-mux")

(defun imp-mux-system ()
  "Return this host's directory identifier, preserving the existing format."
  (let ((hash (secure-hash 'sha512 (concat (system-name) (symbol-name system-type)))))
    (format "imp-%s-%s-mux" (substring hash 0 6) (substring hash -6))))

(defun imp-mux-system-info ()
  "Return host details and directory identifier.  Display them interactively."
  (interactive)
  (let ((info (format "%s + %s = %s" (system-name) system-type (imp-mux-system))))
    (when (called-interactively-p 'interactive)
      (message "%s" info))
    info))

(defun imp-mux-path (root &optional rest)
  "Mark a directory under ROOT for `imp' with `:mux hash', followed by REST.
A nil ROOT means the directory of the file making the declaration."
  (imp-path-join (or root ".") imp--mux-placeholder (or rest "")))

(defun imp--mux-system-rx ()
  "Match this host's identifier, with optional dashes, inside a filename."
  (concat "\\b" (string-replace "-" "-?" (imp-mux-system)) "\\b"))

(defun imp--mux-path-split (path)
  "Split PATH at its first mux component into (BASE MARKER SUFFIX)."
  (let ((marker (rx word-boundary "imp" (? "-") (= 6 hex) (? "-")
                    (= 6 hex) (? "-") "mux" word-boundary)))
    (when (string-match marker path)
      (let* ((prefix (substring path 0 (match-beginning 0)))
             (base (file-name-directory prefix))
             (tail (substring path (length base)))
             (parts (string-split tail "/" t)))
        (list (when base (directory-file-name base)) (car parts)
              (when (cdr parts) (string-join (cdr parts) "/")))))))

(defun imp--mux-path-find (path)
  "Return PATH with its mux component resolved, or nil for a missing match."
  (when-let* ((parts (imp--mux-path-split path))
              (base (car parts))
              ((file-directory-p base))
              (name (car (directory-files base nil (imp--mux-system-rx)))))
    (imp-path-join base name (or (nth 2 parts) ""))))

;;; mux.el ends here
