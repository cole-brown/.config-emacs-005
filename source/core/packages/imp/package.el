;;; imp/package.el --- Package timing and deferred configuration -*- lexical-binding: t; -*-
;;
;; Author:     Cole Brown <https://github.com/cole-brown>
;; Maintainer: Cole Brown <code@brown.dev>
;; URL:        https://github.com/cole-brown/.config-emacs
;; Created:    2022-04-20
;; Timestamp:  2026-12-17
;;
;; These are not the GNU Emacs droids you're looking for.
;; We can go about our business.
;; Move along.
;;
;;; Commentary:
;;
;;                                 ──────────
;; ╔════════════════════════════════════════════════════════════════════════╗
;; ║               Use a Package, Evaluate After a Package...               ║
;; ╚════════════════════════════════════════════════════════════════════════╝
;;                                   ──────
;;                            Free(ish) Shipping!
;;                                 ──────────
;;
;; With `use-package-compute-statistics' enabled, show declarations in
;; the imp load tree.  Leave warning and error handling to `use-package'.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)

;;------------------------------------------------------------------------------
;; Use-Package Timing
;;------------------------------------------------------------------------------

(defvar use-package-statistics)

(defvar imp--use-package-phase (make-hash-table :weakness 'key)
  "Outermost phase being reported for each package's statistics table.")

(defvar imp--use-package-current nil
  "Statistics table for the package currently producing warnings.")

(defun imp--use-package-statistics (keyword name after)
  "Show NAME and elapsed time from `use-package-statistics-gather'.
Print the name before the declaration runs, even if it never finishes.
Include configuration that runs after the declaration has returned."
  (when (and (imp-timing-enabled?) (memq keyword '(:use-package :init :config)))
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
             (imp-timing-enabled?)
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


;;------------------------------------------------------------------------------
;; Evaluate After Package(s)/Feature(s) Load
;;------------------------------------------------------------------------------
;; Happily stolen from Doom. This is Doom's `after!' macro (from
;; "core/core-lib.el"), broken up so I could grok it.

;; TODO: Currently only supports stuff provided to Emacs as a feature.
;;   - Is that acceptable or should it work also on imp-only features?
(defmacro imp-eval-after (feature &rest body)
  "Evaluate BODY after FEATURE(s) have loaded.

FEATURE is a symbol or list of them. These are package/feature names, not modes,
functions or variables. It can be:

- An unquoted imp or Emacs feature symbol (the name of a package/feature)
    (imp-eval-after helm BODY...)
    (imp-eval-after :foo BODY...)
- An unquoted imp feature symbol list
    (imp-eval-after (:foo bar) BODY...)
- An unquoted, nested list of compound feature lists, using any combination of
  :or/:any and :and/:all
    (imp-eval-after (:or feature-a feature-b ...)  BODY...)
    (imp-eval-after (:or :jeff (:foo bar) ...)  BODY...)
    (imp-eval-after (:and feature-a feature-b ...) BODY...)
    (imp-eval-after (:and feature-a (:or feature-b feature-c) ...) BODY...)

NOTE: FEATURE must ultimately be provided to Emacs; cannot work on imp-only
features.

This is a wrapper around `eval-after-load' that:
1. Suppresses warnings for disabled features at compile-time
2. Supports compound feature statements
3. Prevents eager expansion pulling in autoloaded macros all at once"
  (declare (indent 1) (debug t))
  ;;------------------------------
  ;; Error Cases
  ;;------------------------------
  (cond ((null feature)
         (error "imp-eval-after: FEATURE must not be null! Got: %S" feature))

        ((and (listp feature)
              (eq 'quote (car feature)))
         (error "imp-eval-after: FEATURE should not be quoted! Got: %S" feature))

        ;;------------------------------
        ;; Single Feature
        ;;------------------------------
        ((symbolp feature)
         (list (if (or (not (bound-and-true-p byte-compile-current-file))
                       (imp-feature? feature))
                   #'progn
                 #'with-no-warnings)
               ;; We intentionally avoid `with-eval-after-load' to prevent eager
               ;; macro expansion from pulling (or failing to pull) in autoloaded
               ;; macros/features.
               `(eval-after-load ',(if (keywordp feature)
                                       (imp-feature-normalize feature)
                                     feature)
                  ',(macroexp-progn body))))

        ((and (listp feature)
              (not (memq (car feature) '(:and :all :or :any))))
         ;; Convert imp feature list to Emacs feature symbol & recurse to hit the above case.
         `(imp-eval-after ,(apply #'imp-feature-normalize feature) ,@body))

        ;;------------------------------
        ;; Multiple Features
        ;;------------------------------
        ;; Figure out `:and'/`:or' condition, then recurse.
        (t
         (let ((condition (car feature))
               (rest      (cdr feature)))
           ;;---
           ;; OR
           ;;---
           (cond ((memq condition '(:or :any))
                  ;; Make an `imp-eval-after' for each feature and let them each
                  ;; run after their feature loads, so... can/will eval BODY multiple
                  ;; times.
                  (macroexp-progn
                   (cl-loop for next in rest
                            collect `(imp-eval-after ,next ,@body))))
                 ;;---
                 ;; AND
                 ;;---
                 ((memq condition '(:and :all))
                  ;; Chain `imp-eval-after' for the features in the order they
                  ;; are supplied. So... Waits for the first feature to be loaded
                  ;; before waiting for the second, etc.
                  (dolist (next (reverse rest) (car body))
                    (setq body `((imp-eval-after ,next ,@body)))))

                 ;;---
                 ;; ERROR?!
                 ;;---
                 ;; Should not get here, since anything that is not
                 ;; `:and'/`:all'/`:or'/`:any' should be considered an imp feature
                 ;; keyword, but to be complete: signal an error.
                 (t
                  `(imp--error "imp-eval-after"
                               "Unhandled condition `%S' for features: %S"
                               condition
                               feature)))))))
;; (imp-eval-after nil (message "hi"))
;; (imp-eval-after :imp (message "hi"))
;; (imp-eval-after imp (message "hi"))
;; (imp-eval-after (:imp package) (message "hi"))
;; (imp-eval-after (:and :imp (imp package)) (message "hi"))
;; Incorrect:
;;   (imp-eval-after ':imp (message "hi"))


;;------------------------------------------------------------------------------
;; The End.
;;------------------------------------------------------------------------------
(imp-provide imp package)
