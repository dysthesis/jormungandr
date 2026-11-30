;;; latency.el --- Measure how long Emacs keeps the user waiting  -*- lexical-binding: t -*-

;;; Commentary:

;; People perceive a response within about 100 ms as instant.  This
;; library measures, for each command, the time Emacs is busy between
;; the key press and the end of the next redisplay.  Time spent waiting
;; for more input inside a command, such as an Evil operator waiting
;; for its motion, does not count.
;;
;; `latency-mode' records every command that exceeds
;; `latency-budget' in `latency-log' and, if `latency-warn' is
;; non-nil, reports it.  `M-x latency-report' shows the slowest
;; commands.  The build runs the same measurement on scripted sessions.

;;; Code:

(defgroup latency nil
  "Measure command latency."
  :group 'environment)

(defcustom latency-budget 0.1
  "Seconds a command may keep the user waiting."
  :type 'number)

(defcustom latency-warn nil
  "Non-nil means display a message for each command over budget."
  :type 'boolean)

(defvar latency-log nil
  "Commands over budget, newest first, as (COMMAND SECONDS BUFFER-SIZE MODE).")

(defvar latency-log-size 100
  "Number of entries to keep in `latency-log'.")

(defvar latency--start nil
  "Time the current command started, or nil.")

(defvar latency--waiting 0.0
  "Seconds the current command has spent waiting for input.")

(defvar latency--command nil
  "The command being measured.")

(defvar latency-functions nil
  "Functions called with (COMMAND SECONDS) after each measured command.")

(defvar latency-input-time-function nil
  "Function that returns when the current command's input arrived, or nil.
When nil, timing starts when the command starts, so time the input
spent queued behind other work is not counted.  Tests that inject
input set this to include that wait.")

(defun latency--input-advice (function &rest args)
  "Call FUNCTION with ARGS and count the call as time waiting for input."
  (if (not latency--start)
      (apply function args)
    (let ((start (float-time)))
      (unwind-protect (apply function args)
        (setq latency--waiting (+ latency--waiting (- (float-time) start)))))))

(defun latency--pre-command ()
  "Start timing the current command."
  (setq latency--start (or (and latency-input-time-function
                                (funcall latency-input-time-function))
                           (float-time))
        latency--waiting 0.0
        latency--command this-command))

(defun latency--finish ()
  "Record the command timed by `latency--pre-command'.
Run after redisplay so that the time includes the screen update."
  (when latency--start
    (let ((seconds (- (float-time) latency--start latency--waiting))
          (command latency--command))
      (setq latency--start nil)
      (run-hook-with-args 'latency-functions command seconds)
      (when (> seconds latency-budget)
        (push (list command seconds (buffer-size) major-mode) latency-log)
        (when (nthcdr latency-log-size latency-log)
          (setcdr (nthcdr (1- latency-log-size) latency-log) nil))
        (when latency-warn
          (message "latency: %s took %.0f ms" command (* 1000 seconds)))))))

(defun latency--post-command ()
  "Finish timing after the redisplay that follows the command."
  (when latency--start
    ;; Redisplay runs after `post-command-hook'; a zero timer runs
    ;; after that redisplay.
    (run-at-time 0 nil #'latency--finish)))

;;;###autoload
(define-minor-mode latency-mode
  "Measure how long each command keeps the user waiting."
  :global t
  (dolist (function '(read-key-sequence read-key-sequence-vector read-event
                      read-char read-from-minibuffer))
    (if latency-mode
        (advice-add function :around #'latency--input-advice)
      (advice-remove function #'latency--input-advice)))
  (if latency-mode
      (progn (add-hook 'pre-command-hook #'latency--pre-command -100)
             (add-hook 'post-command-hook #'latency--post-command 100))
    (remove-hook 'pre-command-hook #'latency--pre-command)
    (remove-hook 'post-command-hook #'latency--post-command)))

;;;###autoload
(defun latency-report ()
  "Show the commands that exceeded `latency-budget', slowest first."
  (interactive)
  (with-current-buffer (get-buffer-create "*latency*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Commands over %.0f ms\n\n" (* 1000 latency-budget)))
      (pcase-dolist (`(,command ,seconds ,size ,mode)
                     (sort (copy-sequence latency-log)
                           (lambda (a b) (> (cadr a) (cadr b)))))
        (insert (format "%6.0f ms  %-30s %-20s %d chars\n"
                        (* 1000 seconds) command mode size))))
    (special-mode)
    (display-buffer (current-buffer))))

(provide 'latency)
;;; latency.el ends here
