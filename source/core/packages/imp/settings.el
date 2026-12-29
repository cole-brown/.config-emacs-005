;;; imp/fundamental.el --- string helpers, etc -*- lexical-binding: t; -*-
;;
;; Author:     Cole Brown <https://github.com/cole-brown>
;; Maintainer: Cole Brown <code@brown.dev>
;; URL:        https://github.com/cole-brown/.config-emacs
;; Created:    2025-04-16
;; Timestamp:  2025-12-10
;;
;; These are not the GNU Emacs droids you're looking for.
;; We can go about our business.
;; Move along.
;;
;;; Commentary:
;;
;;                                 ──────────
;; ╔════════════════════════════════════════════════════════════════════════╗
;; ║                                Settings                                ║
;; ╚════════════════════════════════════════════════════════════════════════╝
;;                                   ──────
;;                                 defcustoms
;;                                 ──────────
;;
;;; Code:


;;------------------------------------------------------------------------------
;; THE GROUP!
;;------------------------------------------------------------------------------

(defgroup imp nil
  "A `imp' declaration for simplifying your `.emacs'."
  :group 'initialization
  ;; :link '(custom-manual "(imp) Top")
  :version "30.2")

;; Below here: the groupies.


;;------------------------------------------------------------------------------
;; `imp' Macro Settings
;;------------------------------------------------------------------------------

(defcustom imp-output-buffer "*imp-log*"
  "Name of the output buffer used by `imp--output-sink'."
  :group 'imp
  :type '(string))


(defcustom imp-output-level
  '((:error      . (:display "ERROR"
                    :sink (error imp--output-sink)))
    ;; (:error:user . (:display "ERROR:user"
    ;;                 :sink (user-error imp--output-sink)))
    (:warning    . (:display "Warning"
                    :sink (warn imp--output-sink)))
    (:info       . (:display "info"
                    :sink (message imp--output-sink)))
    (:debug      . (:display "debug"
                    :align right ; default/nil: left
                    ;; :sink message
                    :sink (message imp--output-sink)))

    ;; No prefix.
    (:blank . (;; :sink message
               :sink imp--output-sink)))
  "Output message level (:debug, :error, etc) settings."
  :group 'imp
  :type '(alist :key-type symbol
                :value-type plist))
