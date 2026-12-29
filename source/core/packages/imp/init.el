;;; imp/init.el --- Structured IMPort of elisp features  -*- lexical-binding: t; -*-
;;
;; Author:     Cole Brown <https://github.com/cole-brown>
;; Maintainer: Cole Brown <code@brown.dev>
;; URL:        https://github.com/cole-brown/.config-emacs
;; Created:    2021-05-07
;; Timestamp:  2026-12-17
;; Version:    0.4
;;
;; These are not the GNU Emacs droids you're looking for.
;; We can go about our business.
;; Move along.
;;
;;; Commentary:
;;
;; ------------------------------------------------------------------------------
;; Add to Your .emacs
;; ------------------------------------------------------------------------------
;;
;; (load (expand-file-name "path/to/imp/init.el" user-emacs-directory))
;;
;; ;; optional customizations
;; (customize-set-variable 'imp-timing-enabled? t)
;;
;; ------------------------------------------------------------------------------
;; Usage
;; ------------------------------------------------------------------------------
;;
;; Load a file explicitly.  Register a root to resolve subsequent paths.
;; (imp-path-root-set 'example "/path/to/example")
;; (imp example:/tools)
;;
;; Provide a literal feature to Emacs.
;; (provide 'example:/tools)
;;
;; Check a dependency without loading it.
;; (featurep 'example:/tools)           ; Return nil if missing.
;; (imp-feature-assert 'example:/tools) ; Signal an error if missing.
;;
;;; Code:

;; Require everything that any imp file uses here to keep track of
;; external dependencies?
(require 'cl-macs)
(require 'cl-lib)
(require 'seq)
(require 'rx)


;;------------------------------------------------------------------------------
;; Constants & Variables
;;------------------------------------------------------------------------------

(defconst imp-version "0.4"
  "This version of `imp'.")


(defvar imp-roots nil
  "List of (FEATURE DIRECTORY) entries registered by `imp-path-root-set'.

Example:
  `imp' entry is: '(imp \"/path/to/imp/\")")
;; imp-roots
;; (setq imp-roots nil)


(cl-flet ((imp--init-load (path-relative)
            ;; Given PATH-RELATIVE, find the absolute path and load the file.
            (let (file-name-handler-alist)
              (load (expand-file-name
                     path-relative
                     (directory-file-name
                      (file-name-directory
                       ;; This is just `imp-path-current-file' as of 2025-10-29
                       (cond ((bound-and-true-p byte-compile-current-file))
                             ((bound-and-true-p load-file-name))
                             ((stringp (car-safe current-load-list))
                              (car current-load-list))
                             ((buffer-file-name (buffer-base-buffer)))
                             ((error "Cannot find filepath for filename '%s'"))))))
                    nil
                    ;; NOTE: Commenting out this `nomessage' can help debug Emacs start-up.
                    'nomessage))))

  ;;------------------------------------------------------------------------------
  ;; Load our files...
  ;;------------------------------------------------------------------------------

  ;; Look here for all the defcustoms.
  (imp--init-load "settings")

  ;;------------------------------
  ;; Required by debug.
  ;;------------------------------
  (imp--init-load "fundamental")
  (imp--init-load "output")
  (imp--init-load "error")

  ;;------------------------------
  ;; Debug: Get it initialized ASAP, cuz I bug a lot.
  ;;------------------------------
  (imp--init-load "debug")

  ;;------------------------------
  ;; Order matters.
  ;;------------------------------
  (imp--init-load "parser")
  (imp--init-load "list")
  (imp--init-load "feature")
  (imp--init-load "path")
  (imp--init-load "mux")
  (imp--init-load "timing-mode")
  (imp--init-load "timing")
  (imp--init-load "load")
  (imp--init-load "package"))


;;------------------------------------------------------------------------------
;; The End.
;;------------------------------------------------------------------------------
(provide 'imp)
;;; imp/init.el ends here
