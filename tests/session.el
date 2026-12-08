;;; session.el --- Type scripted sessions and fail on slow commands  -*- lexical-binding: t -*-

;;; Commentary:

;; Run in a graphical frame, for example under headless Weston:
;;
;;   emacs -l session.el
;;
;; Type each script in `session-scripts' with idle time between keys.
;; Fail if any command exceeds `latency-budget', or any timer exceeds
;; `session-chunk-budget', because a key that arrives during a timer
;; waits for it.
;;
;; A garbage collection lands wherever allocation crosses the
;; threshold, so unrelated changes move it between commands and timers.
;; Charge its pause to neither; fail if a pause exceeds `latency-budget'.

;;; Code:

(require 'latency)

(defvar session-lines 2500
  "Number of four-line functions in each generated source file.")

(defun session--file (name template)
  "Write a file NAME from TEMPLATE repeated `session-lines' times."
  (let ((file (expand-file-name name (make-temp-file "session" t))))
    (with-temp-file file
      (dotimes (i session-lines) (insert (format template i i))))
    file))

(defun session--commit (file)
  "Commit FILE in a new Git repository in its directory, and return FILE."
  (let ((default-directory (file-name-directory file)))
    (dolist (args `(("init" "--quiet")
                    ("add" ,(file-name-nondirectory file))
                    ("-c" "user.name=Session" "-c" "user.email=session@example.org"
                     "commit" "--quiet" "--message=Add")))
      (unless (zerop (apply #'process-file "git" nil nil nil args))
        (error "git %s failed" (car args))))
    file))

(defvar session-scripts
  (let ((rust (session--file "main.rs" "fn f%d(x: i32) -> i32 {\n    if x > %d { return x; }\n    x\n}\n"))
        (python (session--file "main.py" "def f%d(x):\n    if x > %d:\n        return x\n    return x\n"))
        (nix (session--file "main.nix" "{ f%d = x: if x > %d then x else x; }\n"))
        (lean (session--file "Main.lean" "def f%d (x : Nat) : Nat :=\n  if x > %d then x else x\n\n"))
        (text (session--file "notes.txt" "Paragraph %d of prose for the session test, line %d.\n")))
    (append
     (mapcar (lambda (file)
               (list file "j j 4000 G d d u x u o a <escape> u w w b C-d C-u G g g | SPC s C-g | SPC b C-. C-g C-g"))
             (list rust python nix lean text))
     ;; Folds, text objects and syntax motions in code.
     (mapcar (lambda (file)
               (list file "4000 G <tab> <tab> z m z r | ] m ] m [ m v a f <escape> d i f u"))
             (list rust python))
     (let* ((session-lines 1250)
            (org (session--file
                  "reading.org"
                  "* TODO Section %d :notes:\nProse %d with *emphasis* and a [[https://orgmode.org][link]].\n- [ ] An item\n\n#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n\n")))
       (list (list org "j j o More prose <escape> u | g g <tab> <tab> <backtab> <backtab> | G g g C-d C-u | C-c v C-c v")))
     ;; The change gutter in a Git repository, updated while typing.
     (let ((file (session--commit (session--file "repo.py" "def f%d(x):\n    if x > %d:\n        return x\n    return x\n"))))
       (list (list file "j j o x = 1 <escape> | 4000 G o y = 2 <escape> | g g ] h ] h [ h | d d"
                   :ready (lambda () (bound-and-true-p diff-hl-mode))
                   ;; Doom-style bars in a real frame, not margin text.
                   :check (lambda ()
                            (seq-find (lambda (ov)
                                        (when-let* ((string (overlay-get ov (quote before-string))))
                                          (eq (nth 1 (car (get-text-property 0 (quote display) string)))
                                              (quote +vc-gutter-bar))))
                                      (overlays-in (point-min) (point-max)))))))))
  "Files and the keys to type in each.")

(defvar session-chunk-budget 0.05
  "Seconds a timer may run.  Input waits for a running timer.")

(defvar session-key-interval 0.15
  "Seconds between keys.  Idle timers run in the gaps, as with a person.")

(defvar session--results nil
  "Measured commands as (FILE COMMAND SECONDS).")

(defvar session--file nil)

(defvar session--keys nil
  "Keys of the script being run, for problem reports.")

(defvar session--timers nil
  "Longest run of each timer function, as (FUNCTION . SECONDS).")

(defvar session--hooks nil
  "Longest call of each per-command hook function, as (FUNCTION . SECONDS).")

(defun session--max (alist key seconds)
  "Return ALIST with KEY's entry raised to SECONDS if that is larger."
  (let ((cell (assoc key alist)))
    (if cell (progn (setcdr cell (max (cdr cell) seconds)) alist)
      (cons (cons key seconds) alist))))

(defun session--name (function)
  "Return a printable name for FUNCTION."
  (if (symbolp function) function (format "%.40S" function)))

(defvar session--gc-pauses nil
  "Garbage collection pauses in seconds, newest first.")

(defvar session--gc-elapsed gc-elapsed
  "`gc-elapsed' after the last garbage collection.")

(defun session--record-gc ()
  "Record the pause of the garbage collection that just finished."
  (push (- gc-elapsed session--gc-elapsed) session--gc-pauses)
  (setq session--gc-elapsed gc-elapsed))

(defun session--time-timer (handler timer)
  "Run HANDLER on TIMER and record how long the timer's function ran.
Garbage collection time is not counted."
  (let ((start (float-time))
        (gc gc-elapsed))
    (prog1 (funcall handler timer)
      ;; The driver's own timers visit files and type keys.
      (unless (let ((function (timer--function timer)))
                ;; jsonrpc schedules closures, which have no plist.
                (and (symbolp function) (get function 'session-driver)))
        (setq session--timers
              (session--max session--timers
                            (session--name (timer--function timer))
                            (- (float-time) start (- gc-elapsed gc))))))))

(defun session--wrap-hooks ()
  "Time every function on the per-command hooks."
  (dolist (hook '(pre-command-hook post-command-hook))
    (dolist (function (default-value hook))
      (when (and (symbolp function) (not (eq function t))
                 (not (memq function '(latency--pre-command latency--post-command))))
        (advice-add function :around
                    (lambda (f &rest args)
                      (let ((start (float-time)))
                        (prog1 (apply f args)
                          (setq session--hooks
                                (session--max session--hooks function
                                              (- (float-time) start)))))))))))

(defvar session--command-gc 0.0
  "`gc-elapsed' when the measured command's input arrived.")

(defun session--record (command seconds)
  "Record COMMAND, which took SECONDS including garbage collection."
  (push (list session--file command
              (- seconds (- gc-elapsed session--command-gc)))
        session--results))

(defvar session--input-time nil
  "When the last key was injected, or nil once a command consumed it.")

(defvar session--input-gc nil
  "`gc-elapsed' when the last key was injected, or nil.")

(defun session--input-time ()
  "Return when the key that started this command was injected."
  (setq session--command-gc (or session--input-gc gc-elapsed)
        session--input-gc nil)
  (prog1 session--input-time (setq session--input-time nil)))

(defvar session-pause 1.5
  "Seconds of thought that `|' stands for in a script.")

(defun session--events (keys)
  "Return the events in KEYS, with the symbol `pause' for each `|'."
  (mapcan (lambda (part)
            (append (listify-key-sequence (key-parse (string-trim part)))
                    (list 'pause)))
          (split-string keys "|")))

(defun session--type (keys then)
  "Type KEYS one event at a time, then call THEN.
A `|' in KEYS stands for a pause, as before reaching for a picker."
  (let ((events (butlast (session--events keys))))
    (cl-labels ((next ()
                  (if events
                      (let ((event (pop events)))
                        (if (eq event 'pause)
                            (run-with-timer session-pause nil (session--driver #'next))
                          ;; As typed: Evil reads operators such as
                          ;; `gu' back from `this-command-keys'.  Keys
                          ;; queued behind a slow command keep their order.
                          (setq unread-command-events
                                (append unread-command-events
                                        (list (cons t event))))
                          (setq session--input-time (float-time)
                                session--input-gc gc-elapsed)
                          (run-with-timer session-key-interval nil (session--driver #'next))))
                    (run-with-timer 0.5 nil (session--driver then)))))
      (run-with-timer 0.5 nil (session--driver #'next)))))

(defun session--driver (function)
  "Return FUNCTION marked as part of the session driver."
  (let ((symbol (make-symbol "session-driver")))
    (fset symbol function)
    (put symbol 'session-driver t)
    symbol))

(defvar session-wait-timeout 120
  "Seconds a script's :ready or :check condition may take to hold.")

(defvar session--problems nil
  "Failed :ready and :check conditions, and other failures, as strings.")

(defvar session-before-report-hook nil
  "Hook run before the report, for example to stop servers.
Functions may push failures onto `session--problems'.")

(defun session--await (label condition then)
  "Poll CONDITION in the selected window's buffer until it holds, then call THEN.
Record a problem named LABEL if it does not hold within
`session-wait-timeout' seconds.  The polls are driver timers, so
their time is not charged to the configuration."
  (let* ((start (float-time))
         (deadline (+ start session-wait-timeout))
         last-error)
    (cl-labels ((poll ()
                  (cond ((with-current-buffer (window-buffer (selected-window))
                           ;; Catch every signal: a check runs in a timer,
                           ;; and an uncaught one would stop the driver.
                           (condition-case err (funcall condition)
                             (t (setq last-error err) nil)))
                         (unless (eq condition #'always)
                           (princ (format "session: %s %s held after %.1f s\n"
                                          session--file label (- (float-time) start))
                                  #'external-debugging-output))
                         (funcall then))
                        ((> (float-time) deadline)
                         (push (format "%s: %s did not hold within %ss (keys %S)%s"
                                       session--file label session-wait-timeout
                                       session--keys
                                       (if last-error
                                           (format "; last error: %S" last-error)
                                         ""))
                               session--problems)
                         (funcall then))
                        (t (run-with-timer 0.2 nil (session--driver #'poll))))))
      (poll))))

(defun session--run (scripts)
  "Run SCRIPTS in turn, then report and exit.
Each script is (FILE KEYS [:ready CONDITION] [:check CONDITION]).
Wait for :ready before typing and :check after it."
  (if (not scripts)
      (session--report)
    (pcase-let* ((`(,file ,keys . ,options) (car scripts))
                 (ready (or (plist-get options :ready) #'always))
                 (check (or (plist-get options :check) #'always)))
      (setq session--file (file-name-nondirectory file)
            session--keys keys)
      (find-file file)
      (delete-other-windows)
      (session--await
       "ready" ready
       (lambda ()
         (session--type
          keys (lambda ()
                 (session--await "check" check
                                 (lambda () (session--run (cdr scripts)))))))))))

(defun session--report ()
  "Print the slowest commands and exit with the result."
  (run-hooks 'session-before-report-hook)
  (let* ((sorted (sort session--results (lambda (a b) (> (nth 2 a) (nth 2 b)))))
         (slow (seq-filter (lambda (r) (> (nth 2 r) latency-budget)) sorted))
         (long (seq-filter (lambda (e) (> (cdr e) session-chunk-budget)) session--timers))
         ;; Atomic work may run long; it is bounded by waiting for idle time.
         (steps (seq-filter (lambda (e) (and (> (nth 2 e) (* 2 plus-chunk-limit))
                                              (not (nth 3 e))))
                            plus-deferred-log))
         (long (seq-remove (lambda (e) (eq (car e) 'plus--run-queue)) long))
         (pauses (seq-filter (lambda (s) (> s latency-budget)) session--gc-pauses)))
    (dolist (r (seq-take sorted 10))
      (princ (format "session: %-10s %-28s %5.1f ms\n"
                     (nth 0 r) (nth 1 r) (* 1000 (nth 2 r)))
             #'external-debugging-output))
    (dolist (entry (seq-take (sort session--timers (lambda (a b) (> (cdr a) (cdr b)))) 6))
      (princ (format "session: timer %-34s %5.1f ms\n" (car entry) (* 1000 (cdr entry)))
             #'external-debugging-output))
    (dolist (entry (seq-take (sort session--hooks (lambda (a b) (> (cdr a) (cdr b)))) 6))
      (princ (format "session: hook  %-34s %5.2f ms\n" (car entry) (* 1000 (cdr entry)))
             #'external-debugging-output))
    (pcase-dolist (`(,owner ,name ,seconds ,atomic) plus-deferred-log)
      (princ (format "session: defer %-12s %-22s %5.1f ms%s\n" owner name (* 1000 seconds)
                     (if atomic " (atomic)" ""))
             #'external-debugging-output))
    (dolist (problem (reverse session--problems))
      (princ (format "session: problem %s\n" problem) #'external-debugging-output))
    (princ (format "session: %d GC pauses, longest %.1f ms\n"
                   (length session--gc-pauses)
                   (* 1000 (apply #'max 0 session--gc-pauses)))
           #'external-debugging-output)
    (princ (format "session: %d commands, %d over %.0f ms; %d timers over %.0f ms; %d GC pauses over %.0f ms; %d deferred steps over %.0f ms\n"
                   (length sorted) (length slow) (* 1000 latency-budget)
                   (length long) (* 1000 session-chunk-budget)
                   (length pauses) (* 1000 latency-budget)
                   (length steps) (* 2000 plus-chunk-limit))
           #'external-debugging-output)
    (kill-emacs (if (or slow long pauses steps session--problems) 1 0))))

;; Headless Weston has no clipboard; owning the selection crashes pgtk.
(setq select-enable-clipboard nil select-enable-primary nil)

(setq latency-input-time-function #'session--input-time)
(advice-add 'timer-event-handler :around #'session--time-timer)
(session--wrap-hooks)
(add-hook 'latency-functions #'session--record)
(add-hook 'post-gc-hook #'session--record-gc)
(latency-mode 1)
(run-with-timer 1 nil (session--driver (lambda () (session--run session-scripts))))

;;; session.el ends here
