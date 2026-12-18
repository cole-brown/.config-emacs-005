;;; imp/error.el --- imp error helpers -*- lexical-binding: t; -*-
;;
;; Author:     Cole Brown <https://github.com/cole-brown>
;; Maintainer: Cole Brown <code@brown.dev>
;; URL:        https://github.com/cole-brown/.config-emacs
;; Created:    2023-06-22
;; Timestamp:  2025-10-29
;;
;; These are not the GNU Emacs droids you're looking for.
;; We can go about our business.
;; Move along.
;;
;;; Commentary:
;;
;;                                 ──────────
;; ╔════════════════════════════════════════════════════════════════════════╗
;; ║                                 Errors                                 ║
;; ╚════════════════════════════════════════════════════════════════════════╝
;;                                   ──────
;;                           404 - Error Not Found
;;                                 ──────────
;;
;;; Code:


;;------------------------------------------------------------------------------
;; Error
;;------------------------------------------------------------------------------

(define-error 'imp-error "Imp error")
(define-error 'imp-path-error "Imp path error" 'imp-error)


(defmacro imp-ignore-errors (&rest body)
  "Evaluate BODY and return its last value, or nil on an `imp-error'.
An imp error skips the rest of BODY.  Other errors propagate normally.
Allow the debugger to run when `debug-on-error' is enabled."
  (declare (indent 0) (debug t))
  `(condition-case-unless-debug nil
       (progn ,@body)
     (imp-error nil)))


(defun imp--error (caller string &rest args)
  "Signal `imp-error' with CALLER, STRING and ARGS formatted by `imp--output'."
  (imp--output :error caller string args 'imp-error))
;; (imp--error "test-func" "True == %s" "False")


;;------------------------------------------------------------------------------
;; The End.
;;------------------------------------------------------------------------------
;; Don't provide - entirely internal to imp.
;; (imp-provide imp error)
