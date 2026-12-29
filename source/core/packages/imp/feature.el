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

(defconst imp--feature-replace-rx
  (list
   ;;------------------------------
   ;; Not allowed for specific reasons:
   ;;------------------------------
   ;; Features have to be symbols sometimes, so no whitespace.
   (list (rx-to-string '(or (any whitespace) "\n") :no-group)
         "")

   ;; Features use colon to denote the feature root (a feature with an entry
   ;; in `imp-roots'). eg `imp:/feature' is this file.
   ;; Disallow it everywhere, then carefully insert it in the correct place?
   '(":" "")

   ;;------------------------------
   ;; Not allowed for no real reason, in Qwerty keyboard order:
   ;;------------------------------
   (list (rx-to-string '(or "`" "~" "!" "@" "#" "$" "%" "^" "&" "*" "(" ")"
                            "[" "]" "{" "}" "\\" "|"
                            ";" "'" "\""
                            ",")
                       :no-group)
         ""))
  "Alist of regexs to replace and their replacement strings.

Using lists instead of cons for alist entries because `cons' doesn't like
strings.

Used symbol-by-symbol in `imp-feature-normalize' when
translating an imp symbol chain into one symbol for Emacs.")
;; (imp-feature-normalize :imp 'test?-xx:y::z '+!@$%^&*| 'symbols)


(defconst imp--feature-separator-chain
  "/"
  "Separator to use in between chain links when translating an imp feature
chain to a single, normalized symbol.")


(defconst imp--feature-separator-root
  ":"
  "Separator to use in between a feature root and subfeatures.")

(defun imp--feature-string (name)
  (let*((funcname 'imp--feature-string)
        (string (cond ((null name)
                       (imp--error funcname
                                   "Cannot convert nil to string: %S"
                                   (type-of name)
                                   name))
                      ((stringp name)
                       name)
                      ((symbolp name)
                       (symbol-name name))
                      (t
                       (imp--error funcname
                                   "Cannot convert %s to string: %S"
                                   (type-of name)
                                   name)))))
    ;; A bare root (eg "imp:") should trim off root separator.
    (if (string-suffix-p imp--feature-separator-root string)
        (string-remove-suffix imp--feature-separator-root string)
      string)))
;; (imp--feature-string 'imp)
;; (imp--feature-string 'imp:)


(defun imp--feature-symbol (name)
  (when name
    (intern (imp--feature-string name))))
;; (imp--feature-symbol "imp")
;; (imp--feature-symbol "imp:")
;; (imp--feature-symbol 'imp)
;; (imp--feature-symbol 'imp:)


(defun imp--feature-split (name)
  (string-split name imp--feature-separator-chain))
;; (imp--feature-split "imp:/foo/bar/baz")


(defun imp--feature-join (&rest name)
  (mapconcat #'identity
             name
             imp--feature-separator-chain))
;; (apply #'imp--feature-join (imp--feature-split "imp:/foo/bar/baz"))


(defun imp--feature-normalize-link (name)
  "Normalize NAME to a list of strings.

Uses `imp--feature-replace-rx' to replace invalid characters in the NAME
string or symbol name."
  (let ((funcname 'imp--feature-normalize-link))
    (imp--feature-split ; Split on "/".
     ;; Run string through rx replacements.
     (seq-reduce (lambda (value rx-pair)
                   (let ((replaced (replace-regexp-in-string (nth 0 rx-pair)
                                                             (nth 1 rx-pair)
                                                             value)))
                     (if (or (null replaced)
                             (string-empty-p replaced))
                         (imp--error funcname
                                     "Cannot convert to string; ended up with nothing: '%s'"
                                     name))
                     replaced))
                 imp--feature-replace-rx
                 ;; Normalize name to string.
                 (imp--feature-string name)))))
;; (imp--feature-normalize-link 'imp:/foo/bar/baz)
;; (imp--feature-normalize-link "foo:/bar")
;; (imp--feature-normalize-link "	white  space\n")
;; (imp--feature-normalize-link "foo")
;; (imp--feature-normalize-link :foo)
;; (imp--feature-normalize-link 'foo)
;; (imp--feature-normalize-link 'test?-xx:y::z)
;; (imp--feature-normalize-link "+!@$%^&*|")
;; (imp--feature-normalize-link nil)
;; (imp--feature-normalize-link "!@$%^&*|")


(defun imp--feature-normalize-chain (&rest chain)
  "Normalize CHAIN to a list of normalized strings."
  (let ((funcname 'imp--feature-normalize-chain)
        (normalized (imp--list-flatten
                     (seq-map #'imp--feature-normalize-link
                              (imp--list-flatten chain :unqoute))
                     :unqoute)))
    (if normalized
        normalized
      (imp--error funcname
                  "Nothing normalized from CHAIN: %S"
                  chain))))
;; (imp--feature-normalize-chain 'imp:/foo/bar/baz)
;; (imp--feature-normalize-chain "	white  space\n")
;; (imp--feature-normalize-chain "+spydez" "foo" "bar")
;; (imp--feature-normalize-chain "+spydez/foo/bar")
;; (imp--feature-normalize-chain '((nil)))
;; (imp--feature-normalize-chain 'test?-xx:y::z)
;; (imp--feature-normalize-chain '+!@$%^&*|)
;; (imp--feature-normalize-chain :imp 'test?-xx:y::z "+!@$%^&*|" 'symbols)
;; (imp--feature-normalize-chain :imp)


;; TODO(path,feature): Delete. Not allowed to use path.el here.
(defun imp--feature-root? (normalized-chain)
  (let ((root-maybe (imp--feature-symbol (car-safe normalized-chain))))
    (when (imp--alist-get-value root-maybe imp-roots)
        root-maybe)))
;; (imp--feature-root? (imp--feature-normalize-chain :imp 'foo 'bar "baz"))
;; (imp--feature-root? '("imp"))
;; (imp--feature-root? '(":dne"))


;; TODO(path,feature): Delete. Not allowed to use path.el here.
(defun imp-feature-root (&rest feature)
  "Return root of FEATURE, if any. Else nil."
  (imp--feature-root? (apply #'imp--feature-normalize-chain feature)))
;; (imp-feature-root nil)
;; (imp-feature-root 'imp:/foo/bar/baz)
;; (imp-feature-root :imp 'foo 'bar "baz")
;; (imp-feature-root 'imp)
;; (imp-feature-root "imp")
;; (imp-feature-root '+layout/spydez)
;; (imp-feature-root ":spydez")
;; (imp-feature-root ":spydez" "foo" "bar")
;; (imp-feature-root "spydez" "foo" "bar")
;; (imp-feature-root '("+spydez" "foo" "bar"))


(defun imp-feature-unrooted (&rest feature)
  "Return FEATURE sans root, if any. Else nil."
  (let* ((normalized (apply #'imp--feature-normalize-chain feature))
         (root (imp--feature-root? normalized)))
    (seq-map #'imp--feature-symbol
             (if root
                 (cdr normalized)
               normalized))))
;; (imp-feature-unrooted 'imp:/foo/bar/baz)
;; (imp-feature-unrooted :imp 'foo 'bar "baz")
;; (imp-feature-unrooted 'imp)
;; (imp-feature-unrooted 'dne:/foo/bar/baz)


(defun imp-feature-first (&rest feature)
  "Return first symbol in FEATURE, regardless of root."
  (imp--feature-symbol (car-safe (apply #'imp--feature-normalize-chain feature))))
;; (imp-feature-first nil)
;; (imp-feature-first 'imp:/foo/bar/baz)
;; (imp-feature-first 'dne/foo/bar/baz)


(defun imp-feature-rest (&rest feature)
  "Return FEATURE without first symbol in feature, regardless of root."
  (apply #'imp-feature-normalize (cdr-safe (apply #'imp--feature-normalize-chain feature))))
;; (imp-feature-rest nil)
;; (imp-feature-rest 'imp:/foo/bar/baz)
;; (imp-feature-rest 'dne/foo/bar/baz)


(defun imp-feature-join (&rest feature)
  (let* ((normalized (apply #'imp--feature-normalize-chain feature))
         (rooted (apply #'imp-feature-root normalized)))
    (apply #'imp--feature-join
           (if rooted
               (cons (concat (imp--feature-string rooted)
                             imp--feature-separator-root)
                     (cdr normalized))
             normalized))))
;; (imp-feature-join 'imp:/foo/bar/baz)
;; (imp-feature-join :imp 'foo 'bar "baz")
;; (imp-feature-join '(:imp foo bar "baz"))
;; (imp-feature-join "+foo/bar/baz")
;; (imp-feature-join "+foo" "bar" "baz")
;; (imp-feature-join '((nil)))
;; (imp-feature-join 'test?-xx:y::z)
;; (imp-feature-join '+!@$%^&*|)
;; (imp-feature-join :imp 'test?-xx:y::z "+!@$%^&*|" 'symbols)


(defun imp-feature-split (feature &optional symbols?)
  "`foo:/bar/baz' -> '(\"foo\" \"bar\" \"baz\")

Return list of strings.
If SYMBOLS? is non-nil, return list of symbols."
  (let ((split (apply #'imp--feature-normalize-chain
                      (if (proper-list-p feature)
                          feature
                        (list feature)))))
    (seq-map (if symbols? #'imp--feature-symbol #'identity)
             (cons (string-remove-suffix imp--feature-separator-root
                                         (car split))
                   (cdr split)))))
;; (imp-feature-split nil)
;; (imp-feature-split '+layout/spydez)
;; (imp-feature-split '+layout/spydez t)
;; (imp-feature-split 'foo:/bar/baz)
;; (imp-feature-split 'dne)
;; (imp-feature-split 'dne:/thing)
;; (imp-feature-split :imp 'foo 'bar "baz")
;; (imp-feature-split (imp-feature-join :imp 'foo 'bar "baz"))
;; (imp-feature-split (imp-feature-join "+spydez" "foo" "bar") t)


;; TODO(feature): alias to `imp-feature'?
;; TODO(feature): have a "no error" version or param. `imp-feature-errorless'?
(defun imp-feature-normalize (&rest feature)
  "Translate the feature to a single symbol appropriate for Emacs' `provide'.

FEATURE should be:
  1) A keyword/symbol,
  2) or a list of keywords/symbols.

FEATURE will be normalized, then converted into a single symbol."
  (imp--feature-symbol (apply #'imp-feature-join feature)))

(provide 'imp:/provide)
;;; feature.el ends here
