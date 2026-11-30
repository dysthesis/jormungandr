;;; plus.el --- Module helpers  -*- lexical-binding: t -*-

;; Version: 0
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:

;; `+set' records option ownership in a Custom theme named after the
;; source file. For example, (get 'fill-column 'theme-value) can return
;; ((+base 80)). The themes are not enabled, so switching display themes
;; does not disable module settings.
;;
;; `+bind' records key ownership in `plus-bindings' the same way, so
;; checks can report keys that two modules bind or that another keymap
;; hides.
;;
;; `+defer' and `+defer-steps' move work off the critical path between
;; a key press and its result: they run it in idle time, in short steps,
;; and stop as soon as input arrives.

;;; Code:

(eval-and-compile
  (defun plus--owner ()
    "Return the module that the code being expanded belongs to.
Use the `user' theme if there is no source file."
    (if-let* ((file (macroexp-file-name)))
        ;; Map copied autoload forms back to the source theme.
        (intern (replace-regexp-in-string
                 "-autoloads\\'" "" (file-name-base file)))
      'user)))

;;;###autoload
(defmacro +set (&rest pairs)
  "Set each OPTION to VALUE and record which file set it.
Evaluate VALUE where the call runs.  Use the `user' theme if there
is no source file.  If OPTION is not defined yet, Custom applies
the setting when `defcustom' runs.

\(fn [OPTION VALUE]...)"
  (unless (zerop (% (length pairs) 2))
    (signal 'wrong-number-of-arguments (list '+set (length pairs))))
  (let ((theme (plus--owner)))
    ;; Apply settings now without enabling the theme.
    `(let ((custom--inhibit-theme-enable nil))
       (unless (custom-theme-p ',theme)
         (custom-declare-theme ',theme nil))
       (custom-theme-set-variables
        ',theme
        ,@(mapcar (lambda (pair)
                    `(list ',(car pair) (list 'quote ,(cadr pair))))
                  (seq-split pairs 2))))))

;;;###autoload
(defvar plus-bindings nil
  "Key bindings made by `+bind', as (OWNER KEYMAP KEY DEFINITION).
KEYMAP is the variable that holds the keymap.")

;;;###autoload
(defmacro +bind (keymaps &rest pairs)
  "Bind each KEY to DEFINITION in KEYMAPS and record which file did it.
KEYMAPS is a keymap variable or a list of them, such as
`global-map' or (evil-normal-state-map evil-visual-state-map).
KEY is a string that satisfies `key-valid-p'.

\(fn KEYMAPS [KEY DEFINITION]...)"
  (unless (zerop (% (length pairs) 2))
    (signal 'wrong-number-of-arguments (list '+bind (length pairs))))
  (let ((owner (plus--owner)))
    (macroexp-progn
     (mapcan (lambda (keymap)
               (unless (symbolp keymap)
                 (error "+bind: %S is not a keymap variable" keymap))
               (mapcar (pcase-lambda (`(,key ,def))
                         (unless (and (stringp key) (key-valid-p key))
                           (error "+bind: %S is not a valid key" key))
                         (let ((value (make-symbol "def")))
                           `(let ((,value ,def))
                              (keymap-set ,keymap ,key ,value)
                              (push (list ',owner ',keymap ,key ,value)
                                    plus-bindings))))
                       (seq-split pairs 2)))
             (ensure-list keymaps)))))

;;;; Background work

(defvar plus-idle-delay 0.5
  "Seconds Emacs must be idle before `+defer' work starts.")

(defvar plus-chunk-limit 0.02
  "Seconds one `+defer' step may run before it should yield.
A key that arrives during a step waits for it, so this bounds the
delay that background work adds to the critical path.")

(defvar plus-atomic-idle-delay 1.0
  "Seconds of idle time before `:atomic' work may start.
Atomic work cannot yield, so wait until a key press is unlikely.")

(defvar plus--queue nil
  "Pending background work as (OWNER NAME FUNCTION ATOMIC), oldest first.")

(defvar plus--timer nil
  "Idle timer that runs `plus--queue', or nil.")

(defvar plus-deferred-log nil
  "Finished background steps as (OWNER NAME SECONDS ATOMIC), newest first.
The checks read this to find steps that ran longer than
`plus-chunk-limit'.")

(defun plus--ready-p (entry)
  "Return non-nil if queued ENTRY may run now."
  (or (not (nth 3 entry))
      (time-less-p plus-atomic-idle-delay (or (current-idle-time) 0))))

(defun plus--run-queue ()
  "Run queued steps until input arrives or the queue is empty.
Run at least one step, so work progresses even under steady input.
Leave `:atomic' work queued until Emacs has been idle long enough."
  (setq plus--timer nil)
  (let ((first t) waiting)
    (while (and plus--queue (or first (not (input-pending-p))))
      (setq first nil)
      (if (not (plus--ready-p (car plus--queue)))
          (push (pop plus--queue) waiting)
      (pcase-let* ((`(,owner ,name ,function ,atomic) (pop plus--queue))
                   (start (float-time))
                   (more (condition-case err (funcall function)
                           (error (message "%s: background %s failed: %S"
                                           owner name err)
                                  nil))))
        (push (list owner name (- (float-time) start) atomic) plus-deferred-log)
        (when (nthcdr 200 plus-deferred-log)
          (setcdr (nthcdr 199 plus-deferred-log) nil))
        ;; A step that returns non-nil has more to do; run it again later.
        (when more
          (setq plus--queue (nconc plus--queue
                                   (list (list owner name function atomic))))))))
    (setq plus--queue (nconc (nreverse waiting) plus--queue)))
  (when plus--queue
    (setq plus--timer
          (run-with-idle-timer
           (time-add (or (current-idle-time) 0)
                     (if (seq-every-p #'plus--ready-p plus--queue)
                         0.05
                       (max 0.05 (- plus-atomic-idle-delay
                                    (float-time (or (current-idle-time) 0))))))
           nil #'plus--run-queue))))

;;;###autoload
(defun plus-defer-function (owner name function &optional atomic)
  "Queue FUNCTION to run in idle time, recorded as NAME from OWNER.
If ATOMIC is non-nil, FUNCTION cannot yield; see `+defer'."
  (setq plus--queue (nconc plus--queue (list (list owner name function atomic))))
  (unless plus--timer
    (setq plus--timer (run-with-idle-timer plus-idle-delay nil #'plus--run-queue))))

;;;###autoload
(defmacro +defer (name &rest body)
  "Run BODY once when Emacs is idle, off the critical path.
NAME is a symbol that identifies the work in reports.  Use this for
work no command needs at once, such as loading a library a command
will need later.  A key press interrupts the queue between steps,
so keep BODY under `plus-chunk-limit'.  For longer work, use
`+defer-steps'.

If BODY starts with `:atomic', BODY may run longer because it cannot
be split.  It then waits for `plus-atomic-idle-delay' seconds of idle
time, so that it rarely delays a key press.

\(fn NAME [:atomic] BODY...)"
  (declare (indent 1))
  (let ((atomic (eq (car body) :atomic)))
    `(plus-defer-function ',(plus--owner) ',name
                          (lambda () ,@(if atomic (cdr body) body) nil)
                          ,atomic)))

;;;###autoload
(defmacro +defer-steps (name function)
  "Call FUNCTION in idle time until it returns nil.
Each call is one step and should take under `plus-chunk-limit'.
Return non-nil to be called again; input that arrives between steps
runs first.  NAME identifies the work in reports."
  `(plus-defer-function ',(plus--owner) ',name ,function))

(provide 'plus)
;;; plus.el ends here
