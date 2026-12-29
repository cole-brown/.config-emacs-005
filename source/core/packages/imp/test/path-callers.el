;;; path-callers.el --- Tests for migrated path callers -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Completed paths use `imp-path'; unrooted feature paths remain relative.

;;; Code:

(defvar features)

(load (expand-file-name "path.el" (file-name-directory (or load-file-name buffer-file-name)))
      nil 'nomessage)

(ert-deftest imp-path-test:/migration/rooted-and-unrooted-features ()
  (let ((imp-roots '((test "/tmp/imp-path-root/"))))
    (should (equal (imp-path-of-feature 'test:/alpha/beta)
                   "/tmp/imp-path-root/alpha/beta"))
    (should (equal (imp-path-of-feature 'test:)
                   "/tmp/imp-path-root"))
    (should (equal (imp-path-of-feature 'alpha/beta)
                   "alpha/beta"))
    (should (equal (imp-path-of-feature 'unknown:/alpha/../beta)
                   "unknown/alpha/../beta"))))

(ert-deftest imp-path-test:/migration/current-file-relative-feature ()
  (let ((imp-roots '((alpha "/tmp/imp-path-root/"))))
    (imp-path-test--with-current-dir "/tmp/imp-path-source/"
      ;; The directory after ./ may itself be a registered feature name.
      (should (equal (imp-path-of-feature './alpha/beta)
                     "/tmp/imp-path-source/alpha/beta")))))

(defun imp-path-test--requested-path (feature arg)
  "Run a declaration and return the last name it tried to locate."
  (let ((imp-timing-enabled? nil)
        requested)
    (cl-letf (((symbol-function 'imp-path-load-file)
               (lambda (path) (setq requested path) nil)))
      (eval `(imp ,feature :path ,arg :optional t) t))
    requested))

(ert-deftest imp-path-test:/load/prefixes-and-shortcuts ()
  (let ((imp-roots '((test "/tmp/imp-path-root/")))
        (default-directory "/tmp/imp-path-default/")
        (user-emacs-directory "/tmp/imp-path-emacs/"))
    (imp-path-test--with-current-dir "/tmp/imp-path-source/"
      (should (equal (imp-path-test--requested-path 'alpha "./")
                     "/tmp/imp-path-source/alpha"))
      (should (equal (imp-path-test--requested-path 'alpha 'user-emacs-directory)
                     "/tmp/imp-path-emacs/alpha"))
      (dolist (arg '("./alpha/../beta.el" (concat "./" "beta.el")))
        (should (equal (imp-path-test--requested-path 'alpha arg)
                       "/tmp/imp-path-source/beta.el")))
      (should (equal (imp-path-test--requested-path 'alpha "beta.el")
                     "/tmp/imp-path-default/beta.el"))
      (should (equal (imp-path-test--requested-path 'test ":/alpha/../beta.el")
                     "/tmp/imp-path-root/beta.el")))))

(ert-deftest imp-path-test:/load/explicit-root ()
  (let ((imp-roots '((test "/tmp/imp-path-root/"))))
    (should (equal (imp-path-test--requested-path 'test:/child ":/")
                   "/tmp/imp-path-root/test/child"))
    (should-error (imp-path-test--requested-path 'unknown ":/") :type 'imp-path-error)
    (should-not (imp-path-root-get 'unknown:/alpha))))

(ert-deftest imp-path-test:/load/invalid-values ()
  (dolist (arg '(42 t (quote ("file.el"))))
    (should-error (macroexpand-1 `(imp test :path ,arg)) :type 'imp-error))
  (dolist (arg '((identity nil) (list "one" "two")))
    (let ((form (macroexpand-1 `(imp test :optional t :path ,arg))))
      (should-error (eval form t) :type 'imp-path-error)))
  (should-error (eval (macroexpand-1 '(imp test :path (car 42))) t)
                :type 'wrong-type-argument))

(ert-deftest imp-path-test:/load/inferred-path ()
  (imp-path-test--with-temp-dir root
    (let ((imp-roots (list (list 'test root)))
          (file (imp-path-test--write-file (imp-path root "alpha/beta.el"))))
      (should (equal (imp-resolve-file 'test:/alpha/beta) file))
      (imp-path-test--with-current-dir root
        (should (equal (imp-resolve-file './alpha/beta) file)))
      (should-error (imp-resolve-file 'alpha/beta) :type 'imp-path-error))))

(ert-deftest imp-path-test:/load/explicit-file-or-directory ()
  (imp-path-test--with-temp-dir root
    (let* ((file (imp-path-test--write-file (imp-path root "alpha/beta.el")))
           (base (file-name-sans-extension file)))
      (dolist (path (list file base root))
        (should (equal (imp-resolve-file 'alpha/beta :path path) file))))))

(ert-deftest imp-path-test:/load/single-path-keyword ()
  (dolist (args '((:path)
                  (:path :optional t)
                  (:path nil)
                  (:path "one" "two")
                  (:path ("one" "two"))
                  (:path (error "evaluated") "two")
                  (:path (error "evaluated") :optional t :path "two")))
    (should-error (macroexpand-1 `(imp test:/child ,@args)) :type 'imp-error)))

(ert-deftest imp-path-test:/load/rejects-invalid-keywords ()
  (dolist (key '(:path :root :mux :optional :disabled :if :when :unless :after))
    (should-error (macroexpand-1 `(imp test ,key)) :type 'imp-error)
    (should-error (macroexpand-1 `(imp test ,key :path "x")) :type 'imp-error))
  (dolist (args '((:root t :root t) (:mux unknown) (:optional nil :optional t)
                  (:error nil) (:requires other) (:multiplex hash) (:unknown t)
                  (:statistics t) (:stats t) (:after nil) (:after (:or a b))
                  (:root nil) (:root 42) (:root (progn 'test))))
    (should-error (macroexpand-1 `(imp test ,@args)) :type 'imp-error))
  (dolist (name '(nil 42 :test (user config) (quote user)))
    (should-error (macroexpand-1 `(imp ,name)) :type 'imp-error)))

(ert-deftest imp-path-test:/load/literal-root-names ()
  (imp-path-test--with-temp-dir root
    (let ((file (imp-path-test--write-file (imp-path root "init.el")))
          (imp-timing-enabled? nil))
      (dolist (name '(t car 'car "car" car:/child))
        (let (imp-roots)
          (should (eval `(imp car:/example :root ,name :path ,file) t))
          (should (equal (imp-path-root-get 'car) root)))))))

(ert-deftest imp-path-test:/load/directory-variables ()
  (imp-path-test--with-temp-dir root
    (let ((imp-timing-enabled? nil))
      (imp-path-test--write-file (imp-path root "example.el"))
      (should (imp example :path root :optional nil :disabled nil)))))

(ert-deftest imp-path-test:/load/expansion-only-inspects-syntax ()
  (let ((forbidden (lambda (&rest args) (error "Expansion touched %S" args))))
    (cl-letf (((symbol-function 'imp-path-current-dir) forbidden)
              ((symbol-function 'imp-path-root-get) forbidden)
              ((symbol-function 'imp-resolve-file) forbidden)
              ((symbol-function 'imp-path-load-file) forbidden)
              ((symbol-function 'imp--mux-path-find) forbidden)
              ((symbol-function 'imp-path-root-set) forbidden)
              (file-name-handler-alist (list (cons ".*" forbidden))))
      (dolist (form '((imp ./child)
                      (imp unknown:/child)
                      (imp test :path "missing.el" :root t)
                      (imp test :path ":/missing.el")
                      (imp test :path "./")
                      (imp test :path .emacs)
                      (imp test :path unbound-path :mux hash)
                      (imp test :path (imp-path (error "evaluated") "file.el"))))
        (should (macroexpand-all form))))))

(ert-deftest imp-path-test:/load/evaluates-path-once-at-runtime ()
  (imp-path-test--with-temp-dir root
    (let* ((imp-timing-enabled? nil)
           (calls 0)
           (lookups 0)
           (locate (symbol-function 'imp-path-load-file))
           (file (imp-path-test--write-file (expand-file-name "feature.el" root)))
           (base (file-name-sans-extension file)))
      (cl-letf (((symbol-function 'imp-path-load-file)
                 (lambda (path) (cl-incf lookups) (funcall locate path))))
        (should (imp test :path (progn (cl-incf calls) base)))
        (should (= calls 1))
        (should (= lookups 1))))))

(ert-deftest imp-path-test:/load/guards-skip-path-and-registration ()
  (let ((imp-roots nil)
        (enabled nil))
    (should-not (imp test :root t :if enabled :path (error "evaluated")))
    (should-not (imp test :unless t :path (error "evaluated")))
    (should-not (imp test :when enabled :path (error "evaluated")))
    (should-not (imp test :disabled t :path (error "evaluated")))
    (should-not imp-roots)))

(ert-deftest imp-path-test:/load/optional-and-required-misses ()
  (imp-path-test--with-temp-dir root
    (let ((missing (expand-file-name "missing.el" root))
          (imp-roots nil)
          skipped)
      (cl-letf (((symbol-function 'imp-timing-skip-optional-dne)
                 (lambda (feature path) (setq skipped (list feature path)))))
        (should-not (imp test :root t :path missing :optional t))
        (should (equal skipped (list 'test missing)))
        (should-error (imp test :root t :path missing) :type 'imp-error)
        (should-not imp-roots)))))

(ert-deftest imp-path-test:/load/compiled-declaration-uses-runtime-root ()
  (let* ((imp-roots nil)
         (imp-timing-enabled? nil)
         (compiled (byte-compile '(lambda (file)
                                    (imp test :root t :path file)
                                    (imp test:/child)))))
    (imp-path-test--with-temp-dir root
      (let ((file (imp-path-test--write-file
                   (expand-file-name "init.el" root)
                   "(unless (imp-path-root-get 'test) (error \"Root missing\"))")))
        (imp-path-test--write-file (expand-file-name "child.el" root))
        (should (funcall compiled file))
        (should (equal (imp-path-root-get 'test) (imp-path root)))))))

(ert-deftest imp-path-test:/load/runtime-multiplex ()
  (imp-path-test--with-temp-dir root
    (let* ((imp-timing-enabled? nil)
           (name (imp-mux-path root "child"))
           (form (macroexpand-1 `(imp test :path ,name :mux hash :optional t))))
      ;; No matching system directory yet.  Never load the parent's file.
      (imp-path-test--write-file (expand-file-name "child.el" root)
                                 "(error \"Wrong mux directory\")")
      (should-not (eval form t))
      (imp-path-test--write-file (imp-path root (imp-mux-system) "child.el"))
      (should (eval form t)))))

(ert-deftest imp-path-test:/load/mux-relative-to-calling-file ()
  (imp-path-test--with-temp-dir root
    (let* ((default-directory (file-name-as-directory root))
           (imp-timing-enabled? nil)
           (imp-roots nil)
           (features features)
           (init (imp-path-test--write-file
                  (imp-path root "config/init.el")
                  "(imp secret:/mux :mux hash :path (imp-mux-path nil \"init.el\") :optional t)")))
      (imp-path-test--write-file (imp-path root (imp-mux-system) "init.el")
                                 "(error \"Loaded mux from default-directory\")")
      (imp-path-test--write-file (imp-path root "config" (imp-mux-system) "init.el")
                                 "(provide 'imp-test-mux-loaded)")
      (should (imp secret.d :root t :path init))
      (should (featurep 'imp-test-mux-loaded)))))

(ert-deftest imp-path-test:/load/skip-reason-is-a-direct-child ()
  (with-temp-buffer
    (let ((imp-timing-enabled? t)
          (imp-timing-buffer (buffer-name))
          (imp-timing-buffer-tail? nil)
          (imp-timing-buffer-show-auto? nil)
          (imp--timing-indent 2))
      (imp-timing-skip-optional-dne 'secret/mux "missing.el")
      (should (equal (buffer-string)
                     "│ ├─skip: secret/mux
│ │ └─reason: optional file does not exist: missing.el")))))

(ert-deftest imp-path-test:/load/after-preserves-lexical-path ()
  (imp-path-test--with-temp-dir root
    (let ((imp-timing-enabled? nil)
          (after-load-alist nil)
          (features features)
          (calls 0))
      (let ((file (expand-file-name "delayed.el" root)))
        (imp test :after imp-test-trigger :path (progn (cl-incf calls) file))
        (should (zerop calls))
        (imp-path-test--write-file file))
      (provide 'imp-test-trigger)
      (should (= calls 1)))))

(ert-deftest imp-path-test:/migration/mux-optional-segments ()
  (should (equal (imp-mux-path nil nil) (concat "./" imp--mux-placeholder)))
  (should (equal (imp-mux-path nil "alpha/file.el")
                 (concat "./" imp--mux-placeholder "/alpha/file.el")))
  (should (equal (imp-mux-path "/tmp/root" nil)
                 (concat "/tmp/root/" imp--mux-placeholder)))
  (should (equal (imp-mux-path "relative" "alpha/file.el")
                 (concat "relative/" imp--mux-placeholder "/alpha/file.el"))))

(ert-deftest imp-path-test:/migration/mux-split-keeps-relative-fragments ()
  (should (equal (imp--mux-path-split
                  (concat "relative/prefix/" imp--mux-placeholder "/alpha/file.el"))
                 (list "relative/prefix" imp--mux-placeholder "alpha/file.el")))
  (should (equal (imp--mux-path-split imp--mux-placeholder)
                 (list nil imp--mux-placeholder nil))))

(ert-deftest imp-path-test:/migration/mux-find-handles-missing-suffix ()
  (imp-path-test--with-temp-dir temporary
    (let* ((default-directory (file-name-as-directory temporary))
           (hash-directory (concat "root/" imp--mux-placeholder)))
      (make-directory hash-directory t)
      (cl-letf (((symbol-function 'imp--mux-system-rx)
                 (lambda () (regexp-quote imp--mux-placeholder))))
        (should (equal (imp--mux-path-find hash-directory) hash-directory))
        (should (equal (imp--mux-path-find (concat hash-directory "/alpha/file.el"))
                       (concat hash-directory "/alpha/file.el")))))))

(ert-deftest imp-path-test:/load/after-waits-for-both-features ()
  (dolist (order '((imp-test-one imp-test-two) (imp-test-two imp-test-one)))
    (imp-path-test--with-temp-dir root
      (let ((imp-timing-enabled? nil)
            (after-load-alist nil)
            (features features)
            (file (imp-path-test--write-file (imp-path root "example.el")))
            calls)
        (imp example
          :after imp-test-one
          :if (push 'guard calls)
          :after imp-test-two
          :path (progn (push 'path calls) file)
          :optional (progn (push 'optional calls) nil))
        (should (equal calls '(guard)))
        (provide (car order))
        (should (equal calls '(guard)))
        (provide (cadr order))
        (should (equal calls '(optional path guard)))))))

(ert-deftest imp-path-test:/load/guards-short-circuit-before-after ()
  (let ((after-load-alist nil)
        (disabled t))
    (imp example :when t :disabled disabled :unless (error "late guard")
      :after imp-test-not-registered :path (error "late path"))
    (should-not (assq 'imp-test-not-registered after-load-alist))))

(defvar imp-path-test--loads 0)

(ert-deftest imp-path-test:/load/load-is-independent-of-provide ()
  (imp-path-test--with-temp-dir root
    (let ((imp-timing-enabled? nil)
          (features features)
          (imp-path-test--loads 0)
          (file (imp-path-test--write-file
                 (imp-path root "init.el")
                 "(cl-incf imp-path-test--loads) (provide 'imp-test-other)")))
      (provide 'imp-test-label)
      (dotimes (_ 2) (should (imp imp-test-label :path file)))
      (should (featurep 'imp-test-other))
      (should (= imp-path-test--loads 2))
      (imp-path-test--write-file file "(signal 'file-error '(\"broken file\"))")
      (should-error (imp imp-test-label :path file :optional t) :type 'file-error))))

(ert-deftest imp-path-test:/load/expanded-load-without-imp ()
  (imp-path-test--with-temp-dir root
    (let* ((features features)
           (imp-timing-enabled? nil)
           (imp-roots (list (list 'example root)))
           (file (imp-path-test--write-file (imp-path root "child.el")
                                            "(provide 'imp-test-expanded)"))
           (form '(imp example:/child))
           (original (copy-tree form))
           (expanded (macroexpand-all form))
           (resolved (imp-resolve-file 'example:/child)))
      (should (equal form original))
      (should (equal resolved file))
      (should (memq 'load (flatten-tree expanded)))
      (let ((plain (cl-subst resolved '(imp-resolve-file 'example:/child)
                             expanded :test #'equal)))
        (cl-letf (((symbol-function 'imp) nil)
                  ((symbol-function 'imp-timing) nil)
                  ((symbol-function 'imp-resolve-file) nil)
                  ((symbol-function 'imp--timing-start) nil)
                  ((symbol-function 'imp--timing-end) nil))
          (should (eval plain t))
          (should (featurep 'imp-test-expanded)))))))

(ert-deftest imp-path-test:/mux/preserves-host-identifiers ()
  (let ((system-type 'gnu/linux))
    (cl-letf (((symbol-function 'system-name) (lambda () "imp-example")))
      (should (equal (imp-mux-system) "imp-5d1873-e89e41-mux")))))

(provide 'imp-path-callers-test)
;;; path-callers.el ends here
