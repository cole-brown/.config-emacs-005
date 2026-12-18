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


;;------------------------------------------------------------------------------
;; Error Handling
;;------------------------------------------------------------------------------

(defvar imp-path-error? t
  "Should imp path functions raise errors?

nil     - raise errors
non-nil - ignore errors; return nil")


(defun imp--path-error (caller string &rest args)
  "Error function that respects `imp-path-error?'."
  (apply #'imp--error-if imp-path-error? caller string args))

;; TODO: instead of `imp-path-error?', make a macro that puts FORMS inside
;; of a `condition-case-unless-debug'? `imp-error-ignore'?


;;------------------------------------------------------------------------------
;; Path Builders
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
;; (let (imp-path-error?) (imp-path-split :foo))


;;------------------------------------------------------------------------------
;; Path Macros
;;------------------------------------------------------------------------------

(eval-and-compile
  ;; TODO: Move to Path Builders section? Or Internal Helpers? Macro Helpers?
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

  ;; TODO: Move to Path Builders section?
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

  ;; TODO: Move to Path Builders section?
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
;; Path Validation
;;------------------------------------------------------------------------------

(defun imp--path-validate (path)
  "PATH is an absolute path string."
  (cond ((not (stringp path))
         (imp--path-error 'imp--path-validate
                          "PATH must be string. Got a %s: '%s'"
                          (type-of path)
                          path))

        ((not (file-name-absolute-p path))
         (imp--path-error 'imp--path-validate
                          "PATH string must be an absolute path. Got: '%s'"
                          path))

        ;; OK: PATH is string and absolute path
         (t
          path)))


;;------------------------------------------------------------------------------
;; Path Normalization
;;------------------------------------------------------------------------------

(defun imp-path-of-feature (feature)
  "Convert FEATURE into a path string.

Path string will be absolute if FEATURE:
  - has a root in `imp-path-roots'
  - starts with `./'
Else path string will be relative."
  (declare (side-effect-free t))
  (let ((feature (imp-feature-normalize feature)))
    ;; Does FEATURE have a root path?
    (if-let* ((feature-root (imp-feature-root feature))
              (path-root (imp-path-root-get feature-root)))
        ;; Join feature's root path with the rest of feature.
        (imp-path path-root
                  ;; TODO: use `imp-path-join' instead of `mapconcat'?
                  (mapconcat #'symbol-name (imp-feature-unrooted feature) "/"))

      ;; Is FEATURE rooted "here"?
      (if (string-prefix-p "./" (symbol-name feature))
          (imp-path (imp-path-current-dir)
                    (mapconcat #'identity
                               (imp-feature-split (imp-feature-rest feature)) "/"))

        ;; No root; make relative path.
        (imp-path-join (mapconcat #'identity (imp-feature-split feature) "/"))))))
;; (imp-path-of-feature 'imp:/foo/bar)
;; (imp-path-of-feature 'imp)
;; (imp-path-of-feature './foo/bar)
;; (imp-path-of-feature 'foo/bar)


(defun imp-path-relative (root path)
  "Get segment of PATH that is relative to ROOT.

ROOT should be:
  - feature - Something that `imp-feature-normalize' can handle.
    - Returned path will be relative to the entry in `imp-roots'.
    - Will raise an error if the feature does not have a path root.
  - string - an absolute path
    - Returned path will be relative to this absolute path.

PATH should be an absolute path string."
  (declare (side-effect-free t))
  ;; Both ROOT and PATH must be valid (absolute) paths.
  (when-let* ((root (imp--path-validate (if (and root (symbolp root))
                                            (imp-path-of-feature root)
                                          root)))
              (path (imp--path-validate path))
              (root (file-name-as-directory (imp-path root)))
              (path (imp-path path))
              ;; Don't like `file-relative-name' as it can return weird things
              ;; when it goes off looking for actual directories and files...
              ;; This path library is for theoretical paths.
              (path-relative (replace-regexp-in-string
                              ;; Make sure root dir has ending slash.
                              root ;; Look for root directory path...
                              ""        ;; Replace with nothing to get a relative path.
                              path
                              :fixedcase
                              :literal)))

    ;; End up with the same thing? Not a relative path - signal error?
    (if (string= path-relative path)
        (imp--path-error 'imp-path-relative
                         '("PATH is not relative to ROOT!\n"
                           "  PATH: %S\n"
                           "  ROOT: %S\n"
                           "---> result:    %s")
                         path
                         root
                         path-relative)
      path-relative)))
;; (imp-path-relative 'imp:/path (imp-path (imp-path-current-dir) "path/to/thing"))
;; (imp-path-relative (imp-path-current-dir) (imp-path (imp-path-current-dir) "path/to/thing"))
;; (imp-path-relative nil (imp-path (imp-path-current-dir) "path/to/thing"))


;;------------------------------------------------------------------------------
;; File Helpers
;;------------------------------------------------------------------------------

(defun imp-file-current (&optional no-ext)
  "Return the current filename, omitting its last extension if NO-EXT is non-nil."
  (when-let* ((path (imp-path-current-file)))
    (if no-ext (file-name-base path) (file-name-nondirectory path))))
;; (imp-file-current)
;; (imp-file-current t)

(defun imp-path-sans-extension (path ext)
  "Remove EXT from PATH, if present.

EXT should be a string or one of these symbols:
  `t', `any', `:any'
If EXT is string, only remove PATH's extension if it matches EXT.
If EXT is a valid symbol, remove whatever extension that PATH has.

(imp-path-sans-extension \"jeff/jill.el\" \".el\")
  ->\"jeff/jill\""
  (let ((any-ext '(t any :any)))
    ;; NOTE: This should work with just about any path/file string,
    ;; so go easy on input validation.
    (cond ((and (not (stringp ext))
                (not (memq ext any-ext)))
           (imp--path-error 'imp-path-sans-extension
                            "EXT must be a string. Got %S: %S"
                            (type-of ext)
                            ext))
          ((not (stringp path))
           (imp--path-error 'imp-path-sans-extension
                            "PATH must be a string. Got %S: %S"
                            (type-of path)
                            path))
          ;; Remove whatever EXT.
          ((memq ext any-ext)
           (file-name-sans-extension path))
          ;; Remove specific EXT.
          ((string= (file-name-extension path)
                    (string-remove-prefix "." ext))
           (file-name-sans-extension path))
          ;; EXT not found to remove; return original PATH.
          (t
           path))))
;; (imp-path-sans-extension "foo/bar/" ".el")
;; (imp-path-sans-extension "foo/bar/" t)
;; (imp-path-sans-extension "foo/bar/baz.el" ".el")
;; (imp-path-sans-extension "foo/bar/baz.el" "el")
;; (imp-path-sans-extension "foo/bar/baz.el" :any)


;;------------------------------------------------------------------------------
;; Path Helpers
;;------------------------------------------------------------------------------

(defun imp-path-parent (path)
  "Return the parent directory component of PATH."
  (cond
   ;;------------------------------
   ;; Validation
   ;;------------------------------
   ((not (stringp path))
    (imp--path-error 'imp-path-parent
                     "PATH must be a string. Got %S: %S"
                     (type-of path)
                     path))

   ;;------------------------------
   ;; Figure out path type so we can figure out parent.
   ;;------------------------------
   ;; Directory path?
   ((string= (file-name-as-directory path) path)
    ;; First get the dirname:      "/foo/bar/" -> "/foo/bar"
    ;; Then get its parent dir:    "/foo/bar"  -> "/foo/"
    ;; Then get the parent's name: "/foo/"     -> "/foo"
    (directory-file-name
     (file-name-directory
      (directory-file-name path))))

   ;; File path?
   (t
    ;; First get its parent dir:   "/foo/bar.el" -> "/foo/"
    ;; Then get the parent's name: "/foo/"       -> "/foo"
    (directory-file-name (file-name-directory path)))))
;; (imp-path-parent "/foo/bar/")
;; (imp-path-parent "/foo/bar.el")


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
  (when-let (path (imp-path-current-file))
    (directory-file-name (file-name-directory path))))
;; (imp-path-current-dir)


;;------------------------------------------------------------------------------
;; `load' Paths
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
;; Root Paths
;;------------------------------------------------------------------------------

(defun imp-path-root-set (feature dirpath)
  "Register DIRPATH as the root of FEATURE for future `imp-require' calls.

Check that a new root names an existing directory.  Repeating the same
registration is harmless."
  (let* ((base (imp-feature-first feature))
         (root (imp-path dirpath))
         (existing (imp-path-root-get base :no-error)))
    (cond (existing
           (unless (string= existing root)
             (imp--path-error 'imp-path-root-set
                              "Feature %S already has root %S, cannot set it to %S"
                              base existing root)))
          ((not (file-directory-p root))
           (imp--path-error 'imp-path-root-set
                            "Path does not exist or is not a directory: %s" root))
          (t
           (push (list base root) imp-roots)))))
;; (imp-path-root-set 'imp (imp-path-current-dir))


(defun imp-path-root-get (feature &optional no-error?)
  "Return the registered root directory for FEATURE.
If NO-ERROR? is non-nil, return nil for an unknown root."
  (if-let* ((dir (car (imp--alist-get-value (imp-feature-first feature) imp-roots))))
      (imp-path dir)
    (unless no-error?
      (imp--path-error 'imp-path-root-get "Feature has no root: %S" feature))))
;; (imp-path-root-get 'imp)
;; (imp-path-root-get 'imp 'no-error)
;; (imp-path-root-get 'dne)
;; (imp-path-root-get 'dne t)


(defun imp-path-root-delete (feature)
  "Delete the root path for FEATURE."
  (imp--alist-delete (imp-feature-first feature) imp-roots))
;; imp-roots
;; (imp-path-root-delete 'imp)


;;------------------------------------------------------------------------------
;; The Init.
;;------------------------------------------------------------------------------
;; Set `imp' root idempotently.
;;   - Might as well automatically fill ourself in.
;;     - dogfood, etc.
(unless (imp-path-root-get 'imp :no-error)
  (imp-path-root-set 'imp (imp-path-current-dir)))


;;------------------------------------------------------------------------------
;; The End.
;;------------------------------------------------------------------------------
