;;; imp/load.el --- Declare configuration file loads  -*- lexical-binding: t; -*-

;;; Code:

(defmacro imp (feature &rest args)
  "Load the file named by literal FEATURE, even if already provided.

Use (imp FEATURE :keyword VALUE ...).  Each keyword needs one value.
FEATURE is a symbol such as user:/config/undo or ./types, or a relative
string such as \"./types\".  A plain name needs a root or an explicit path.
The file chooses which features, if any, to provide.

:path EXPR      Evaluate EXPR once to get a filename or base directory.
                A ./ prefix uses the current file at load time, :/ uses
                the registered root, and other relative paths use
                `default-directory'.  Bare variables are ordinary Elisp.
                If a base does not locate a file and does not end in .el,
                append the feature's segments and try load suffixes.
:root NAME      Register the located file's parent before loading it.
                Use t for FEATURE's first segment, or the first segment
                of a literal symbol or string.
:mux hash       Select the system directory marked by `imp-mux-path'.
                The literal values t and nil enable and disable selection.
:optional EXPR  When non-nil, report a missing file and return nil.
                Invalid paths and errors in the file still propagate.
:if EXPR        Continue only when EXPR is non-nil.  :when is equivalent.
:unless EXPR    Continue only when EXPR is nil.
:disabled EXPR  Skip when EXPR is non-nil.  A literal t expands to nil.
:after SYMBOL   Defer loading until the named Emacs feature is provided.
                Repeat for multiple dependencies.  Use a registered root
                for a stable location across deferred loads.

Guards run in declaration order before registering any :after callbacks.
Only :if, :when, :unless and :after may repeat.  Path and optional forms run
when the load is due, never during expansion."
  (declare (indent defun))
  (when (and (stringp feature) (string-prefix-p "./" feature))
    (setq feature (intern feature)))
  (unless (and (symbolp feature) feature (not (eq feature t)) (not (keywordp feature)))
    (imp--error 'imp "Expected a literal feature name, got %S" feature))
  (let (seen root options guards after disabled)
    (while args
      (let ((key (pop args)))
        (unless (keywordp key)
          (imp--error 'imp "%S expected a keyword, got %S" feature key))
        (when (or (null args) (keywordp (car args)))
          (imp--error 'imp "%S needs a value for %S" feature key))
        (when (memq key seen)
          (imp--error 'imp "%S repeats %S" feature key))
        (let ((value (pop args)))
          (pcase key
            (:path
             (push key seen)
             (unless (or (stringp value)
                         (and value (symbolp value) (not (eq value t)))
                         (and (consp value)
                              (if (eq (car value) 'quote)
                                  (stringp (cadr value))
                                (or (symbolp (car value))
                                    (eq (car-safe (car value)) 'lambda)))))
               (imp--error 'imp "Invalid :path expression %S" value))
             (setq options (plist-put options :path value)))
            (:root
             (push key seen)
             (when (eq (car-safe value) 'quote) (setq value (cadr value)))
             (setq root (cond ((eq value t) (imp--path-root-name feature))
                              ((stringp value) (imp--path-root-name (intern value)))
                              ((and value (symbolp value)) (imp--path-root-name value))
                              (t (imp--error 'imp "Invalid :root name %S" value)))))
            (:mux
             (push key seen)
             (unless (memq value '(hash t nil))
               (imp--error 'imp "Expected :mux hash, t or nil, got %S" value))
             (when value (setq options (plist-put options :mux t))))
            (:optional
             (push key seen)
             (setq options (plist-put options :optional value)))
            ((or :if :when) (push value guards))
            (:unless (push `(not ,value) guards))
            (:disabled
             (push key seen)
             (if (eq value t) (setq disabled t) (push `(not ,value) guards)))
            (:after
             (unless (and value (symbolp value) (not (eq value t)))
               (imp--error 'imp "Expected a feature symbol for :after, got %S" value))
             (push value after))
            (_ (imp--error 'imp "Unknown keyword %S for %S" key feature))))))
    (unless disabled
      (let ((form `(let ((imp--file (imp-resolve-file ',feature ,@options)))
                     (when imp--file
                       ,@(when root
                           `((imp-path-root-set ',root (file-name-directory imp--file))))
                       (imp-timing ',feature imp--file
                         (load imp--file nil 'nomessage 'nosuffix))))))
        (dolist (dep after)
          (setq form `(with-eval-after-load ',dep ,form)))
        (if guards `(when (and ,@(nreverse guards)) ,form) form)))))

(provide 'imp:/load)
;;; load.el ends here
