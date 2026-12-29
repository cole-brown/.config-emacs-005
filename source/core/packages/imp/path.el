;;; imp/path.el --- Path Functions -*- lexical-binding: t; -*-
;;
;; Author:     Cole Brown <https://github.com/cole-brown>
;; Maintainer: Cole Brown <code@brown.dev>
;; URL:        https://github.com/cole-brown/.config-emacs
;; Created:    2021-05-07
;; Timestamp:  2026-11-06
;;
;; These are not the GNU Emacs droids you're looking for.
;; We can go about our business.
;; Move along.
;;
;;; Commentary:
;;
;;                                 ──────────
;; ╔════════════════════════════════════════════════════════════════════════╗
;; ║                                  Path                                  ║
;; ╚════════════════════════════════════════════════════════════════════════╝
;;                                   ──────
;;         Don't forget to use Special Relativity for relative paths.
;;                                 ──────────
;;
;; Paths. File, directory, relative, absolute, load, root...
;;
;; ---
;;
;; Path construction operates on filenames; the named files and directories
;; need not exist.
;;
;; During macro expansion, path construction must only inspect syntax and
;; generate code. It must not evaluate argument forms, invoke file-name
;; handlers, or access the filesystem. Invalid syntax may signal an error.
;;
;; At runtime, `imp-path' resolves symlinks and abbreviates the result.
;; Use `imp-path-join' to join segments without resolving them.
;;
;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cl-lib)

(defvar imp-roots nil
  "List of (ROOT DIRECTORY) entries registered by `imp-path-root-set'.")

(defun imp--path-error (caller string &rest args)
  "Signal `imp-path-error' with CALLER, STRING and ARGS formatted by `imp--output'."
  (imp--output :error caller string args 'imp-path-error))


(defun imp--path-validate (path)
  "Return PATH if absolute, otherwise signal `imp-path-error'."
  (unless (and (stringp path) (file-name-absolute-p path))
    (imp--path-error 'imp--path-validate "Expected an absolute path, got %S" path))
  path)

(eval-and-compile
  (defun imp--path-normalize-segment (segment)
    "Normalize SEGMENT syntax for `imp-path' and `imp-path-join'.

Return a literal string for strings, keywords, and quoted strings or symbols.
Keywords use their symbol names without the leading colon; other quoted symbols
use their names. Bare variables and other forms are returned unchanged for
evaluation at runtime, where they must produce strings.

Signal an error for invalid literal arguments, including nil, t, and quoted
lists. A quoted t is a literal symbol name and becomes the string \"t\".

This function must not evaluate SEGMENT, invoke file-name handlers, or access
the filesystem."
    (declare (pure t) (side-effect-free t))
    (cond
     ;; Keep strings as-is.
     ((stringp segment) segment)

     ;; Remove ':' from keywords.
     ((keywordp segment) (substring (symbol-name segment) 1))

     ;; Remove `quote' and normalize what's quoted.
     ((eq (car-safe segment) 'quote)
      (unless (and (consp (cdr segment))
                   (null (cddr segment))
                   (or (stringp (cadr segment))
                       (and (symbolp (cadr segment))
                            (cadr segment))))
        (error "imp-path expects a quoted string or symbol: %S" segment))
      (let ((literal (cadr segment)))
        (cond ((stringp literal) literal)
              ((keywordp literal) (substring (symbol-name literal) 1))
              (t (symbol-name literal)))))

     ;; Keep variables and functions as-is.
     ((and segment               ; truthy...
           (not (eq segment t))  ; and not literal true...
           (or (symbolp segment) ; and is a symbol or cons/list.
               (consp segment)))
      segment)

     ;; default: error
     (t (error "Invalid imp-path segment (%S): %S"
               (type-of segment)
               segment))))

  (defun imp--path-join-segment (joined segment)
    "Return a path expression with SEGMENT prepended to JOINED.

SEGMENT is argument syntax normalized by `imp--path-normalize-segment'.
JOINED is the suffix already built by `imp--path-expand', represented by a
literal string or an unevaluated expression.

If both arguments are strings, fold them into one string using only string
operations. Otherwise, return a standard Elisp form that converts SEGMENT to
a directory name and concatenates JOINED at runtime. Each expression appears
once, with SEGMENT evaluated before JOINED.

Do not call `file-name-as-directory' during expansion: it can dispatch to
`file-name-handler-alist' handlers, which may perform I/O or signal errors.
Such calls belong in the generated runtime form. This function must not
evaluate either argument, invoke file-name handlers, or access the filesystem."
    ;; The result depends on platform and filename settings, so it is not pure.
    (declare (side-effect-free t))
    (if (and (stringp segment) (stringp joined))
        ;; Never dispatch to a file-name handler while folding.
        (let ((directory
               (if (memq system-type '(windows-nt ms-dos))
                   (subst-char-in-string ?\\ ?/ segment)
                 segment)))
          (when (and (eq system-type 'windows-nt)
                     (bound-and-true-p w32-downcase-file-names))
            (setq directory (downcase directory)))
          (concat directory
                  (cond ((equal directory "") "./")
                        ((string-suffix-p "/" directory) "")
                        (t "/"))
                  joined))
      `(concat (file-name-as-directory ,segment) ,joined)))

  (defun imp--path-expand (segments)
    "Return a standard Elisp expression joining flat path SEGMENTS.

Strings, keywords, and quoted symbols are literal segments.  Other symbols
and forms are expressions whose values must be strings at execution time.

Expansion uses only syntax and string operations. It must not evaluate
argument forms, invoke file-name handlers, or access the filesystem.
Invalid segment syntax may signal an error."
    (declare (side-effect-free t))
    (unless segments
      (error "imp-path requires at least one segment"))

    (let ((segments (mapcar #'imp--path-normalize-segment segments)))
      ;; Build from the right so adjacent literals become a single suffix.
      ;; Each expression still appears once, in left-to-right evaluation order.
      (let* ((reversed (reverse segments))
             (joined (car reversed)))
        (dolist (segment (cdr reversed))
          (setq joined (imp--path-join-segment joined segment)))
        joined))))


;;------------------------------------------------------------------------------
;; Path Construction Macros
;;------------------------------------------------------------------------------

(defmacro imp-path-join (&rest segments)
  "Join flat SEGMENTS without making relative paths absolute.

Use the same argument syntax as `imp-path': strings, keywords, and quoted
symbols are literal segments; bare variables and forms must produce strings
at runtime. Evaluate each expression once, from left to right.

Remove trailing slashes, but do not expand tilde prefixes or simplify `.'
and `..' components. Only `imp-path' calls `expand-file-name'.

The expansion uses only standard Elisp calls and must not evaluate argument
forms, invoke file-name handlers, or access the filesystem during expansion.
Nested segment lists and nil segments are not supported."
  (declare (debug (&rest form)))
  `(directory-file-name ,(imp--path-expand segments)))
;; (macroexpand-1 '(imp-path-join root 'source :user))


(defmacro imp-path (&rest segments)
  "Join flat SEGMENTS and expand to an absolute path without a trailing slash.

Strings, keywords, and quoted symbols denote literal path segments:
  (imp-path user-emacs-directory \='source :user)

Bare variables and forms are evaluated once, from left to right, and must
return strings.  Relative paths use `default-directory' at execution time.
Nested segment lists are not supported; pass each segment separately.

The expansion uses only standard Elisp calls.  At runtime, `file-truename'
consults the filesystem to resolve symlinks, then `abbreviate-file-name'
shortens the result.  See `imp-path-join' to keep relative paths relative."
  (declare (debug (&rest form)))
  ;; Convert "/home/USER/" to "~/".
  `(abbreviate-file-name
    ;; Follow symlinks, remove ".."
    (file-truename
     ;; Remove trailing slash.
     (directory-file-name
      ;; Get absolute path. Use `default-directory' to root relative paths.
      (expand-file-name ,(imp--path-expand segments))))))
;; (macroexpand-1 '(imp-path user-emacs-directory 'source :user))
;; (macroexpand-1 '(imp-path (locate-user-emacs-file "init.el")))


;;------------------------------------------------------------------------------
;; Path Components
;;------------------------------------------------------------------------------

(defun imp-path-split (path)
  "Split PATH into a list of dir/file names.

(imp-path-split \"/path/to/some/where.txt\")
  => (\"path\" \"to\" \"some\" \"where.txt\")

Split on forward or backward slash if `system-type' is `windows-nt'.
Else split on forward slash only."
  (declare (side-effect-free t))
  (if (stringp path)
      (string-split path
                    ;; Only backslashes if Windows path.
                    (if (eq system-type 'windows-nt)
                        (rx (any "/" "\\"))
                      (rx "/"))
                    t)
    (imp--path-error 'imp-path-split
                     "PATH must be a string; got '%s'. PATH = %S"
                     (type-of path)
                     path)))
;; (imp-path-split (imp-path-current-file))
;; (imp-path-split "/path/to/some/where.txt")
;; (imp-path-split "C:\\path\\to\\some\\where.txt")
;; (imp-path-split :foo)
;; (imp-ignore-errors (imp-path-split :foo))


(defun imp-path-sans-extension (path ext)
  "Remove the extension of PATH if it matches EXT, or any extension for :any."
  (unless (and (stringp path) (or (stringp ext) (memq ext '(t any :any))))
    (imp--path-error 'imp-path-sans-extension "Invalid path or extension: %S %S" path ext))
  (if (or (symbolp ext) (equal (file-name-extension path) (string-remove-prefix "." ext)))
      (file-name-sans-extension path)
    path))

(defun imp-path-parent (path)
  "Return the parent directory of PATH without a trailing slash."
  (unless (stringp path)
    (imp--path-error 'imp-path-parent "Expected a path string, got %S" path))
  (directory-file-name (file-name-directory (directory-file-name path))))

(defun imp-path-current-file ()
  "Return the path of the file this function is called from."
  (cond
   ;;------------------------------
   ;; Look for a valid "current file" variable.
   ;;------------------------------
   ((bound-and-true-p byte-compile-current-file))

   ((bound-and-true-p load-file-name))

   ((stringp (car-safe current-load-list))
    (car current-load-list))

   ;; Indirect buffers don't have a `buffer-file-name'; you need to get their
   ;; base buffer first. But direct buffers have a `nil' base buffer, so... this
   ;; works for both direct and indirect buffers:
   ((buffer-file-name (buffer-base-buffer)))

   ;;------------------------------
   ;; Error: Didn't find anything valid.
   ;;------------------------------
   (t
    (imp--path-error 'imp-path-current-file
                     "Cannot get this file-path"))))
;; (imp-path-current-file)


(defun imp-path-current-dir ()
  "Return the directory path of the file this is called from."
  (directory-file-name (file-name-directory (imp-path-current-file))))
;; (imp-path-current-dir)


(defun imp-file-current (&optional no-ext)
  "Return the current filename, omitting its last extension if NO-EXT is non-nil."
  (let ((path (imp-path-current-file)))
    (if no-ext (file-name-base path) (file-name-nondirectory path))))
;; (imp-file-current)
;; (imp-file-current t)


;;------------------------------------------------------------------------------
;; Locating Loadable Files
;;------------------------------------------------------------------------------

(defun imp-path-load-file (path-absolute)
  "Locate PATH-ABSOLUTE on disk, trying load suffixes only if needed."
  (when (stringp path-absolute)
    (let ((suffixes (get-load-suffixes)))
      (locate-file path-absolute '("/")
                   (unless (seq-some (lambda (ext) (string-suffix-p ext path-absolute))
                                     suffixes)
                     suffixes)))))


;;------------------------------------------------------------------------------
;; Feature Roots
;;------------------------------------------------------------------------------

(defun imp-path-root-get (root)
  "Return the directory registered for ROOT, or nil."
  (cadr (assq root imp-roots)))

(defun imp-path-root-set (root directory)
  "Register DIRECTORY under the symbol ROOT.  Repeating a registration is safe."
  (unless (and (symbolp root) root (not (eq root t)) (not (keywordp root)))
    (imp--path-error 'imp-path-root-set "Expected a root symbol, got %S" root))
  (let ((dir (imp-path directory))
        (old (imp-path-root-get root)))
    (cond (old
           (unless (equal old dir)
             (imp--path-error 'imp-path-root-set "Root %S already points to %S, not %S"
                              root old dir)))
          ((not (file-directory-p dir))
           (imp--path-error 'imp-path-root-set "Not a directory: %S" dir))
          (t (push (list root dir) imp-roots)))))

(defun imp-path-root-delete (root)
  "Remove ROOT from the directory registry."
  (setq imp-roots (assq-delete-all root imp-roots)))

(defun imp-path-relative (root path)
  "Return the part of absolute PATH under ROOT, resolving symlinks.
ROOT is a registered symbol or an absolute directory name."
  (let* ((dir (if (symbolp root) (imp-path-root-get root) root))
         (base (file-name-as-directory (imp-path (imp--path-validate dir))))
         (file (imp-path (imp--path-validate path))))
    (unless (string-prefix-p base file)
      (imp--path-error 'imp-path-relative "%S is outside root %S" path root))
    (string-remove-prefix base file)))

;; File lookup

(defun imp--path-root-name (feature)
  "Return the first segment of the literal FEATURE symbol for path lookup."
  (intern (string-remove-suffix ":" (car (string-split (symbol-name feature) "/")))))

(defun imp-path-of-feature (feature)
  "Resolve FEATURE under its registered root or relative to the calling file.
Return a relative name when no root is registered."
  (let* ((name (symbol-name feature))
         (root (imp-path-root-get (imp--path-root-name feature))))
    (cond ((string-prefix-p "./" name)
           (imp-path (imp-path-current-dir) (substring name 2)))
          (root
           (let ((slash (string-search "/" name)))
             (imp-path root (if slash (substring name (1+ slash)) ""))))
          (t (string-replace ":/" "/" name)))))

(defun imp--path-expand-load-name (feature path)
  "Expand PATH relative to the caller, FEATURE's root or `default-directory'."
  (cond ((not (stringp path))
         (imp--path-error 'imp-resolve-file "Expected a path string for %S, got %S"
                          feature path))
        ((string-prefix-p "./" path)
         (imp-path (imp-path-current-dir) (substring path 2)))
        ((string-prefix-p ":/" path)
         (if-let* ((root (imp-path-root-get (imp--path-root-name feature))))
             (imp-path root (substring path 2))
           (imp--path-error 'imp-resolve-file "No registered root for %S" feature)))
        (t (imp-path path))))

(cl-defun imp-resolve-file (feature &key (path nil supplied) mux optional)
  "Locate FEATURE at runtime, returning the exact filename for `load'.
An explicit PATH names a file or a base directory.  Apply MUX before
looking up load suffixes.  OPTIONAL permits a missing file, returning nil.
Invalid paths and missing roots always signal an error."
  (let* ((expanded (if supplied
                       (imp--path-expand-load-name feature path)
                     (imp-path-of-feature feature)))
         (base (imp--path-validate expanded))
         (name (if mux (imp--mux-path-find base) base))
         (file (and name (imp-path-load-file name))))
    ;; A missing mux match must never fall back to the parent directory.
    (when (and supplied name (not file) (not (string-suffix-p ".el" name)))
      (setq name (imp-path name (string-replace ":/" "/" (symbol-name feature)))
            file (imp-path-load-file name)))
    (when imp--debugging?
      (message "imp: %s at %s -> %s" feature (or name base) file))
    (cond (file)
          (optional
           (imp-timing-skip-optional-dne feature (or name base))
           nil)
          (t (imp--error 'imp-resolve-file "Cannot locate %S at %S" feature (or name base))))))

;;; path.el ends here
