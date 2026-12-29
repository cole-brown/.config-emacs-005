;;; imp/timing.el --- Measure nested startup operations  -*- lexical-binding: t; -*-

;;; Code:

(defcustom imp-timing-enabled? t
  "Record file and package timings."
  :type 'boolean :group 'imp)

(defvar imp-timing-sum 0.0 "Total seconds spent in outermost timed operations.")
(defvar imp--timing-indent 0)
(defvar imp--timing-feature-current nil)
(defvar imp--timing-failures 0)
(defvar imp--timing-finalized? nil)
(defconst imp--timing-format-time "%07.4f seconds")

(defun imp--timing-message (type format-string &rest args)
  "Format a TYPE of entry at the current depth with FORMAT-STRING and ARGS."
  (when imp-timing-enabled?
    (let* ((root (eq type :root))
           (depth (if root (max 0 (1- imp--timing-indent)) imp--timing-indent))
           (prefix (cond ((eq type :leaf) "└─")
                         ((and root (zerop imp--timing-indent)) "")
                         (t "├─"))))
      (imp--timing-buffer-insert
       (concat (apply #'concat (make-list depth "│ ")) prefix
               (apply #'format format-string args))))))

(defun imp--timing-start (feature path)
  "Log FEATURE at PATH and return its start time."
  (imp--timing-message :root "loading %s..." (or feature path))
  (current-time))

(defun imp--timing-end (start)
  "Record elapsed time since START at the original nesting depth."
  (let ((elapsed (float-time (time-since start))))
    (imp--timing-message :leaf imp--timing-format-time elapsed)
    (when (zerop imp--timing-indent)
      (setq imp-timing-sum (+ imp-timing-sum elapsed)))))

(defmacro imp-timing (feature path &rest body)
  "Time BODY as FEATURE at PATH and return its final value.
Expand BODY once.  Restore the parent before recording elapsed time,
including when BODY exits nonlocally.  Only outer times count toward the sum."
  (declare (indent 2) (debug (form form body)))
  (let ((label (make-symbol "label"))
        (start (make-symbol "start")))
    `(let* ((,label (and (bound-and-true-p imp-timing-enabled?) ,feature))
            (,start (when (and ,label (not (equal ,label imp--timing-feature-current)))
                      (imp--timing-start ,label ,path))))
       (unwind-protect
           (let ((imp--timing-feature-current ,label)
                 (imp--timing-indent (if ,start (1+ imp--timing-indent)
                                       (or (bound-and-true-p imp--timing-indent) 0))))
             ,@body)
         (when ,start (imp--timing-end ,start))))))

(defun imp-timing-skip-optional-dne (feature path)
  "Log a missing optional FEATURE and the requested PATH."
  (imp--timing-message :root "skip: %s" feature)
  (imp--timing-message :leaf "reason: optional file does not exist: %s" path))

(defun imp-timing-restart ()
  "Reset elapsed time and failures and resume automatic display."
  (setq imp-timing-sum 0.0
        imp--timing-failures 0
        imp--timing-finalized? nil)
  (when (and imp-timing-enabled?
             (not (equal (imp-timing-buffer) messages-buffer-name))
             (get-buffer (imp-timing-buffer)))
    (imp--timing-buffer-insert (concat "\n\n" (make-string 80 ?─)))))

(defun imp--timing-summary ()
  "Return the total box with a count of failures if any were logged."
  (let ((elapsed (format "%.4f seconds" imp-timing-sum)))
    (if (zerop imp--timing-failures)
        (format "
┌───────┬──────────────────┐
│ total │ %16s │
└───────┴──────────────────┘" elapsed)
      (format "
┌──────────┬──────────────────┐
│ total    │ %16s │
│ FAILURES │ %-16s │
└──────────┴──────────────────┘" elapsed (format "%3d" imp--timing-failures)))))

(defun imp--timing-final (&optional separator)
  "Print the total and an optional SEPARATOR."
  (when imp-timing-enabled?
    (imp--timing-buffer-insert (imp--timing-summary))
    (setq imp--timing-finalized? t)
    (when separator
      (imp--timing-buffer-insert (concat "\n\n" (make-string 80 ?═))))))

(defun imp--timing-finish-when-ready (separator)
  "Wait for active measurements before printing the total and SEPARATOR."
  (if (> imp--timing-indent 0)
      (run-with-timer 1 nil #'imp--timing-finish-when-ready separator)
    (imp--timing-final separator)))

(defun imp-timing-final (&optional separator)
  "Schedule the total after startup, optionally followed by a SEPARATOR."
  (add-hook 'emacs-startup-hook
            (lambda () (run-with-timer 1 nil #'imp--timing-finish-when-ready separator))))

;;; timing.el ends here
