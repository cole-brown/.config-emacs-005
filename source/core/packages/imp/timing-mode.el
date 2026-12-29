;;; imp/timing-mode.el --- Display startup statistics  -*- lexical-binding: t; -*-

;;; Code:

(defcustom imp-timing-buffer "*imp-statistics*"
  "Name of the timing buffer, or :messages to log via `message'."
  :type '(choice string (const :messages)) :group 'imp)

(defcustom imp-timing-buffer-tail? t
  "Keep the end of the timing log visible in its windows."
  :type 'boolean :group 'imp)

(defcustom imp-timing-buffer-show-auto? t
  "Show timing output automatically through the startup total."
  :type 'boolean :group 'imp)

(defconst imp--timing-font-lock
  `((,(rx (any (#x2500 . #x257f))) . font-lock-comment-delimiter-face)
    (,(rx (or "..." "…")) . font-lock-comment-face)
    (,(rx (or line-start "─") (group (or "loading" "use-package")) " ")
     1 font-lock-comment-face)
    (,(rx "skip: ") . font-lock-warning-face)
    (,(rx "reason: " (* nonl)) 0 font-lock-warning-face t)
    (,(rx (group (+ digit) "." (+ digit)) " seconds") 1 font-lock-function-name-face)
    (,(rx (or "loading " "skip: ") (or "./" (seq (+ (not (any " \n"))) ":/"))
          (group (+ nonl)))
     1 font-lock-variable-name-face t)
    (,(rx "FAILED " (* nonl)) 0 'error t)))

(define-derived-mode imp-timing-mode special-mode "imp-timing"
  "Display the tree of startup times and package failures."
  (setq-local font-lock-defaults '(imp--timing-font-lock)))

(defun imp-timing-buffer ()
  "Return the name of the timing buffer."
  (if (eq imp-timing-buffer :messages) messages-buffer-name imp-timing-buffer))

(defun imp--timing-buffer-insert (text)
  "Append TEXT to the timing log, showing it automatically during startup."
  (let ((name (imp-timing-buffer)))
    (if (equal name messages-buffer-name)
        (message "%s" text)
      (unless (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (imp-timing-mode)))
      (with-current-buffer name
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (unless (bobp) (insert "\n"))
          (insert text))
        (when imp-timing-buffer-tail?
          (dolist (window (get-buffer-window-list nil nil t))
            (set-window-point window (point-max))))))
    (when (and imp-timing-buffer-show-auto? (not imp--timing-finalized?))
      (display-buffer name '(display-buffer-same-window)))))

(defun imp-cmd-timing-buffer-bury ()
  "Bury the timing buffer."
  (interactive)
  (when-let* ((window (get-buffer-window (imp-timing-buffer))))
    (with-selected-window window (bury-buffer))))

(defun imp-cmd-timing-buffer-kill ()
  "Kill the dedicated timing buffer."
  (interactive)
  (when-let* ((buffer (get-buffer (imp-timing-buffer)))
              ((not (equal (buffer-name buffer) messages-buffer-name))))
    (kill-buffer buffer)))

;;; timing-mode.el ends here
