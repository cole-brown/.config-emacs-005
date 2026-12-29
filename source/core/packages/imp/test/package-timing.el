;;; package-timing.el --- Tests for use-package timing -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'use-package)
(require 'warnings)

(load (expand-file-name "../init.el" (file-name-directory (or load-file-name buffer-file-name)))
      nil 'nomessage)

;; Dynamically isolate features added by `provide' in delayed callbacks.
(defvar features)

(defmacro imp-package-test--with-tree (&rest body)
  "Run BODY with an isolated timing tree and no package installation."
  (declare (indent 0))
  `(with-temp-buffer
     (let ((imp-timing-enabled? t)
           (imp-timing-buffer (buffer-name))
           (imp-timing-buffer-tail? nil)
           (imp-timing-buffer-show-auto? nil)
           (imp-timing-sum 0.0)
           (imp--timing-failures 0)
           (imp--timing-finalized? nil)
           (imp--timing-indent 1)
           (imp--use-package-current nil)
           (imp--use-package-phase (make-hash-table))
           (use-package-always-ensure nil)
           (use-package-compute-statistics t)
           (use-package-statistics (make-hash-table))
           (use-package-expand-minimally nil)
           (use-package-verbose nil)
           (features features)
           (after-load-alist nil))
       ,@body)))

(ert-deftest imp-package-test:/relative-feature-display ()
  (imp-package-test--with-tree
    (let ((imp-roots '((user "/tmp/user"))))
      (imp-timing-mode)
      (imp--timing-start 'user:/config/custom "custom.el")
      (imp--timing-start './elisp/init "init.el")
      (imp-timing-skip-optional-dne './+load/example "missing.el")
      (should (equal (buffer-string)
                     "├─loading user:/config/custom...
├─loading ./elisp/init...
├─skip: ./+load/example
│ └─reason: optional file does not exist: missing.el"))
      (font-lock-ensure)
      (goto-char (point-min))
      (dolist (path '("config/custom" "elisp/init" "+load/example"))
        (should (search-forward path nil t))
        (should-not (text-property-not-all (match-beginning 0) (point)
                                           'face 'font-lock-variable-name-face))))))

(ert-deftest imp-package-test:/status-labels ()
  (imp-package-test--with-tree
    (imp-timing-mode)
    (let ((imp--timing-indent 0))
      (imp--timing-start 'example "example.el"))
    (eval '(use-package use-package :config (ignore)) t)
    (font-lock-ensure)
    (goto-char (point-min))
    (dolist (label '("loading" "use-package"))
      (should (search-forward label nil t))
      (should-not (text-property-not-all (match-beginning 0) (point)
                                         'face 'font-lock-comment-face)))
    (should (search-forward "use-package" nil t))
    (should-not (get-text-property (match-beginning 0) 'face))))

(ert-deftest imp-package-test:/declaration ()
  (imp-package-test--with-tree
    (let ((form (macroexpand-1 '(use-package cl-lib :config (ignore)))))
      (should (zerop (buffer-size)))
      (dotimes (_ 2)
        (erase-buffer)
        (eval form t)
        (should (string-match-p "\\`├─use-package cl-lib\\.\\.\\.\n│ └─[0-9.]+ seconds\\'"
                                (buffer-string)))))
    (should (gethash :use-package-secs (gethash 'cl-lib use-package-statistics)))))

(ert-deftest imp-package-test:/uncaught-error ()
  (imp-package-test--with-tree
    (let ((err (should-error
                (eval '(use-package cl-lib :catch nil
                         :init (signal 'file-error '("broken init"))) t)
                :type 'file-error)))
      (should (equal err '(file-error "broken init"))))
    (should (equal (buffer-string) "├─use-package cl-lib..."))))

(ert-deftest imp-package-test:/deferred-config-after-summary ()
  (imp-package-test--with-tree
    (let ((imp-timing-buffer-show-auto? t)
          (imp--timing-indent 0)
          shown)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (push buffer shown))))
        (eval '(use-package imp-test-late :defer t :config (ignore)) t)
        (should (member imp-timing-buffer shown))
        (setq shown nil)
        (imp--timing-final)
        (should (member imp-timing-buffer shown))
        (setq shown nil)
        (provide 'imp-test-late)
        (goto-char (point-min))
        (should (search-forward "total" nil t))
        (should (search-forward "use-package imp-test-late :config..." nil t))
        (should-not shown)
        (imp-timing-restart)
        (should (member imp-timing-buffer shown))))))

(ert-deftest imp-package-test:/deferred-config-error ()
  (imp-package-test--with-tree
    (eval '(use-package imp-test-delayed :defer t :catch nil
             :config (error "broken config")) t)
    (should-not (string-match-p ":config" (buffer-string)))
    (should (equal (should-error (provide 'imp-test-delayed)) '(error "broken config")))
    (should (string-suffix-p "use-package imp-test-delayed :config..." (buffer-string)))))

(ert-deftest imp-package-test:/delayed-init ()
  (imp-package-test--with-tree
    (eval '(use-package imp-test-later :after imp-test-trigger :catch nil
             :init (error "delayed init")) t)
    (should (equal (should-error (provide 'imp-test-trigger)) '(error "delayed init")))
    (should (string-suffix-p "use-package imp-test-later :init..." (buffer-string)))))

(ert-deftest imp-package-test:/reported-error ()
  (imp-package-test--with-tree
    (imp-timing-mode)
    (let ((debug-on-error nil)
          (warning-suppress-log-types '((use-package))))
      (eval '(use-package cl-lib :init (error "broken init")) t))
    (font-lock-ensure)
    (goto-char (point-min))
    (should (search-forward "FAILED cl-lib/:init: broken init" nil t))
    (should (eq (get-text-property (1- (point)) 'face) 'error))))

(ert-deftest imp-package-test:/failure-tree ()
  (imp-package-test--with-tree
    (let ((debug-on-error nil)
          (warning-suppress-log-types '((use-package))))
      (let ((imp--timing-indent 0))
        (imp--timing-start 'user/config/test "test.el"))
      (eval '(use-package cl-lib :config (error "bad config")) t)
      (eval '(use-package imp-missing-example) t))
    (should (equal (replace-regexp-in-string "[0-9]+\\.[0-9]+ seconds" "TIME" (buffer-string))
                   "loading user/config/test...
├─use-package cl-lib...
│ ├─FAILED cl-lib/:config: bad config
│ └─TIME
├─use-package imp-missing-example...
│ └─FAILED Cannot load imp-missing-example"))
    (should (= imp--timing-failures 2))))

(ert-deftest imp-package-test:/failure-summary-and-restart ()
  (imp-package-test--with-tree
    (let ((warning-suppress-log-types '((use-package))))
      (dotimes (_ 37)
        (display-warning 'use-package "Cannot load example" :error)))
    (setq imp-timing-sum 1.6764)
    (imp--timing-final)
    (should (string-suffix-p "
┌──────────┬──────────────────┐
│ total    │   1.6764 seconds │
│ FAILURES │  37              │
└──────────┴──────────────────┘" (buffer-string)))
    (imp-timing-restart)
    (imp--timing-final)
    (should (string-suffix-p "
┌───────┬──────────────────┐
│ total │   0.0000 seconds │
└───────┴──────────────────┘" (buffer-string)))))

(ert-deftest imp-package-test:/startup-warning-is-still-delivered ()
  (imp-package-test--with-tree
    (let ((delayed-warnings-list nil)
          (warning-suppress-log-types '((use-package))))
      (let ((noninteractive nil)
            (after-init-time nil))
        (display-warning 'use-package "Cannot load example" :error))
      (should (equal (buffer-string) "│ └─FAILED Cannot load example"))
      (should (equal delayed-warnings-list '((use-package "Cannot load example" :error nil))))
      (display-delayed-warnings)
      (should-not delayed-warnings-list)
      (should (= imp--timing-failures 1))
      (should (equal (buffer-string) "│ └─FAILED Cannot load example")))))

(ert-deftest imp-package-test:/warning-filter-and-disabled-timing ()
  (imp-package-test--with-tree
    (let ((warning-suppress-log-types '((use-package) (other))))
      (display-warning 'other "unrelated" :error)
      (display-warning 'use-package "ordinary warning" :warning)
      (let ((imp-timing-enabled? nil))
        (display-warning 'use-package "disabled" :error)
        (eval '(use-package cl-lib) t))
      (should (zerop (buffer-size)))
      (should (zerop imp--timing-failures))
      (display-warning 'use-package "Cannot load example" :error)
      (should (equal (buffer-string) "│ └─FAILED Cannot load example")))))

(ert-deftest imp-package-test:/timing/single-expansion ()
  (let ((expansions 0))
    (macroexpand-all '(imp-timing 'outer "file.el" (imp-test-count))
                     (list (cons 'imp-test-count (lambda () (cl-incf expansions)))))
    (should (= expansions 1))))

(ert-deftest imp-package-test:/timing/restores-parent-on-error ()
  (imp-package-test--with-tree
    (let ((imp--timing-indent 0)
          (imp--timing-feature-current nil))
      (should
       (eq (imp-timing 'outer "outer.el"
             (imp-timing 'child "child.el"
               (should (eq imp--timing-feature-current 'child))
               (should (= imp--timing-indent 2)))
             (should (eq imp--timing-feature-current 'outer))
             (should-error (imp-timing 'broken "broken.el" (error "broken")))
             (should (eq imp--timing-feature-current 'outer))
             (should (= imp--timing-indent 1))
             (should (zerop imp-timing-sum))
             :result)
           :result))
      (should-error (imp-timing 'broken "broken.el" (error "broken")))
      (should-not imp--timing-feature-current)
      (should (zerop imp--timing-indent))
      (should (string-prefix-p "loading outer...\n├─loading child..." (buffer-string))))))

(ert-deftest imp-package-test:/timing/disabled ()
  (let ((imp-timing-enabled? nil)
        (calls 0))
    (should (= (imp-timing 'test (error "unused path") (cl-incf calls)) 1))
    (should (= calls 1))))

(provide 'imp-package-timing-test)
;;; package-timing.el ends here
