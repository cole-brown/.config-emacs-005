;;; namespaced/emacs-server.el --- Daemons, Servers, and Demonic Waitresses -*- lexical-binding: t; -*-
;;
;; Author:     Cole Brown <https://github.com/cole-brown>
;; Maintainer: Cole Brown <code@brown.dev>
;; URL:        https://github.com/cole-brown/.config-emacs
;; Created:    2022-03-22
;; Timestamp:  2025-11-11
;;
;; These are not the GNU Emacs droids you're looking for.
;; We can go about our business.
;; Move along.
;;
;;; Commentary:
;;
;; If you start two copies of Emacs and run `server-start' in the first,
;; `server-running-p' can return t in both.  Only the first has a live
;; `server-process'.
;;
;; Use `emacs-server:running?' to check whether this Emacs owns a server.
;; Use `emacs-server:running-anywhere?' before starting a named server so
;; another Emacs can keep serving emacsclient requests.
;;
;; Background on the distinction
;;   https://emacshorrors.com/posts/determining-if-the-server-is-started-or-the-wonders-of-server-running-p.html
;;   https://lists.gnu.org/archive/html/bug-gnu-emacs/2018-06/msg00723.html
;;
;; For daemonic things, see:
;;   https://www.emacswiki.org/emacs/EmacsAsDaemon
;;
;;; Code:


(require 'server)


;;------------------------------------------------------------------------------
;; Variables
;;------------------------------------------------------------------------------

(defvaralias 'emacs-server:dir:socket 'server-socket-dir)
(defvaralias 'emacs-server:dir:auth   'server-auth-dir)
(defvaralias 'emacs-server:name       'server-name)
(defvaralias 'emacs-server:process    'server-process)


;;------------------------------------------------------------------------------
;; Functions
;;------------------------------------------------------------------------------

(defun emacs-server:path ()
  "Return the configured socket or TCP authentication file path if it exists.
A stale file can survive a server crash."
  (let* ((dir (if server-use-tcp server-auth-dir server-socket-dir))
         (path (expand-file-name server-name dir)))
    (when (file-exists-p path)
      path)))
;; (emacs-server:path)


(defun emacs-server:running? ()
  "Return this Emacs instance's live server process, or nil."
  (when (process-live-p server-process)
    server-process))

(defalias 'emacs-server:process? #'emacs-server:running?)


(defalias 'emacs-server:running-anywhere? #'server-running-p
  "Check for server NAME in any Emacs instance using the configured transport.
NAME defaults to `server-name'.  Return t if the server appears to be
running, nil if absent, or :other if the TCP check is inconclusive.")


(defun emacs-server:start-if-needed ()
  "Start a server only if this Emacs has none and the name is available."
  ;; `server-start' would restart our own server and disconnect its clients.
  (unless (or (emacs-server:running?)
              (emacs-server:running-anywhere?))
    (server-start)))


;;------------------------------------------------------------------------------
;; The End!
;;------------------------------------------------------------------------------
(imp-provide emacs-server)
