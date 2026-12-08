;;; fuzz.el --- Fuzz editing in a real frame -*- lexical-binding: t -*-

;;; Commentary:

;; Run in the configuration's graphical Emacs with FUZZ_SEED, FUZZ_OUT
;; and FUZZ_FIXTURES set.  FUZZ_ACTIONS defaults to 1000.  FUZZ_REPLAY
;; replaces generation with the actions from a previous trace.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function latency-mode "latency" (&optional arg))
(defvar latency-mode)
(defvar latency-budget)
(defvar latency-functions)
(defvar evil-state)
(defvar evil-local-mode)
(defvar plus-bindings)
(defvar plus-idle-delay)
(defvar plus-atomic-idle-delay)
(defvar eglot-send-changes-idle-time)

(defconst fuzz--weights
  '((motion . 30) (operator . 12) (insert . 8) (visual . 5) (edit . 6)
    (binding . 14) (window . 4) (visit . 3) (goto . 6) (file . 2)
    (cancel . 2) (pause . 3))
  "Weights for the action kinds enabled by the swarm.")

;; C-u starts a prefix argument in this configuration.
(defconst fuzz--motions
  '("h" "j" "k" "l" "w" "b" "e" "W" "B" "E" "0" "$" "^" "G" "g g"
    "{" "}" "%" "H" "M" "L" "C-d" "C-f" "C-b" "z z" "n" "N"
    "*" "#" "f (" "t )" ";" "," "C-o" "C-i")
  "Motion keys used alone or after an operator.")

(defconst fuzz--objects
  '("i w" "a w" "i p" "a p" "i (" "a (" "i \"" "a \"" "i [" "i {"
    "i f" "a f" "i c" "a c" "i a" "i t")
  "Text objects for operators.")

(defconst fuzz--text
  '("x" "foo" "SPC" "(" ")" "[" "]" "{" "}" "\"" "'" "RET" "TAB" "DEL"
    "C-w" "-" "*" "#" "M-/" "C-n" "C-p")
  "Keys to type in an editing state.")

(defconst fuzz--prompt-keys
  '("C-n" "C-p" "RET" "TAB" "DEL" "SPC" "y" "n" "a" "x" "C-g" "C-g"
    "<escape>" "M-RET")
  "Keys to type in a prompt, favouring cancellation.")

(defconst fuzz--targets
  '("\\<[a-z]+\\>" "\\<[A-Z]+\\>" "[[:punct:]]" "^$" "\\`" "\\'")
  "Regular expressions for point placements.")

(defconst fuzz--recovery '(keys "<escape> C-g C-g C-g <escape>")
  "Keys to return to a resting state.")

(defvar fuzz--random nil "Random state private to the driver.")
(defvar fuzz--swarm nil "Weighted kinds enabled in this run.")
(defvar fuzz--workspace nil "Writable copy of the fixture directory.")
(defvar fuzz--files nil "Fixture names, sorted in visit order.")
(defvar fuzz--out nil "Directory for this run's outputs.")
(defvar fuzz--index 0 "Index of the current action, or zero during setup.")
(defvar fuzz--limit nil "Number of actions to execute.")
(defvar fuzz--start-time nil "Time when the run began.")
(defvar fuzz--replay nil "Remaining actions in replay order.")
(defvar fuzz--messages nil "Marker after the last message checked.")
(defvar fuzz--seen (make-hash-table :test #'equal)
  "Finding keys already recorded.")
(defvar fuzz--exiting nil "Non-nil while the driver exits Emacs.")
(defvar fuzz--functions-seen (make-hash-table :test #'equal))
(defvar fuzz--states-seen (make-hash-table :test #'equal))
(defvar fuzz--coverage nil "New coverage lines waiting to be written.")

;;;; Coverage

(defun fuzz--elapsed ()
  "Return the seconds since the run began, to one decimal."
  (/ (round (* 10 (- (float-time) fuzz--start-time))) 10.0))

(defun fuzz--cover (seen kind name)
  "Record a new NAME of KIND in the SEEN table and output batch."
  (puthash name t seen)
  (push (format "%d\t%.1f\t%s\t%s\n" fuzz--index (fuzz--elapsed) kind name)
        fuzz--coverage))

(defun fuzz--cover-state ()
  "Record the selected window's state after a command."
  (with-current-buffer (window-buffer (selected-window))
    (let* ((evil (or (and (bound-and-true-p evil-local-mode)
                          (bound-and-true-p evil-state))
                     "-"))
           ;; Anonymous commands must still fit on one line.
           (command (if (symbolp this-command) this-command
                      (substring (fuzz--print this-command) 0 -1)))
           (state (format "%s %s %s" major-mode evil command)))
      (unless (gethash state fuzz--states-seen)
        (fuzz--cover fuzz--states-seen "s" state)))))

(defun fuzz--start-coverage ()
  "List and instrument the configuration functions loaded now."
  (let (names)
    (mapatoms
     (lambda (symbol)
       (let ((name (symbol-name symbol)))
         (when (and (string-prefix-p "+" name)
                    (fboundp symbol)
                    (not (macrop symbol))
                    (not (special-form-p symbol))
                    (not (autoloadp (indirect-function symbol))))
           (push name names)
           (advice-add symbol :before
                       (lambda (&rest _)
                         (unless (gethash name fuzz--functions-seen)
                           (fuzz--cover fuzz--functions-seen "f" name))))))))
    (fuzz--write "functions.txt" (mapconcat (lambda (name) (concat name "\n"))
                                           (sort names #'string<) ""))))

(defun fuzz--flush-coverage ()
  "Append the pending coverage batch to disk."
  (when fuzz--coverage
    (fuzz--write "coverage.txt" (apply #'concat (reverse fuzz--coverage)) t)
    (setq fuzz--coverage nil)))

;;;; Generation

(defun fuzz--roll (limit)
  "Return a private random integer below LIMIT."
  (cl-random limit fuzz--random))

(defun fuzz--pick (choices)
  "Pick one of CHOICES uniformly."
  (nth (fuzz--roll (length choices)) choices))

(defun fuzz--kind ()
  "Pick an enabled kind using its weight."
  (let ((roll (fuzz--roll (apply #'+ (mapcar #'cdr fuzz--swarm)))))
    (cl-loop for (kind . weight) in fuzz--swarm
             if (< roll weight) return kind
             do (cl-decf roll weight))))

(defun fuzz--count ()
  "Return an optional Evil count and its separator."
  (if (zerop (fuzz--roll 5)) (format "%d " (1+ (fuzz--roll 20))) ""))

(defun fuzz--motion ()
  "Generate a motion with an optional count."
  (let ((motion (fuzz--pick fuzz--motions)))
    ;; A zero after a count extends it instead of moving.
    (if (equal motion "0")
        motion
      (concat (fuzz--count) motion))))

(defun fuzz--type (count)
  "Return COUNT text tokens."
  (cl-loop repeat count collect (fuzz--pick fuzz--text)))

(defun fuzz--binding ()
  "Pick a currently active key from the configuration, or a motion."
  (let ((keys
         (delete-dups
          (cl-loop for (_owner _map key def) in plus-bindings
                   when (and def (symbolp def)
                             (eq (key-binding (key-parse key)) def))
                   collect key))))
    (if keys (fuzz--pick keys) (fuzz--motion))))

(defun fuzz--pause ()
  "Pick an idle gap relative to the current configuration."
  (fuzz--pick
   (cons 0.05
         (cl-loop for var in '(plus-idle-delay plus-atomic-idle-delay
                               eglot-send-changes-idle-time)
                  when (boundp var)
                  append (let ((delay (symbol-value var)))
                           (list (* delay 0.5) (* delay 1.5)))))))

(defun fuzz--normal-action ()
  "Generate an action from the enabled kinds."
  (pcase (fuzz--kind)
    ('visit (list 'visit (fuzz--pick fuzz--files)))
    ('goto (list 'goto (fuzz--pick fuzz--targets) (fuzz--roll 1000)))
    ('pause (list 'pause (fuzz--pause)))
    (kind
     (list
      'keys
      (pcase kind
        ('motion (fuzz--motion))
        ('operator
         (concat (fuzz--count)
                 (fuzz--pick '("d" "c" "y" ">" "<" "=" "g u" "g U" "g ~"))
                 " " (fuzz--pick (if (zerop (fuzz--roll 2))
                                    fuzz--motions fuzz--objects))))
        ('insert
         (string-join
          (cons (fuzz--pick '("i" "a" "o" "O" "A" "I" "c c" "s"))
                (append (fuzz--type (fuzz--roll 6)) '("<escape>")))
          " "))
        ('visual
         (if (eq (bound-and-true-p evil-state) 'visual)
             (fuzz--pick '("d" "y" "<escape>" ">" "J" "u" "U" "o" "j" "w" "S )"))
           (concat (fuzz--pick '("v" "V" "C-v")) " " (fuzz--pick fuzz--motions))))
        ('edit (fuzz--pick '("u" "C-r" "." "x" "p" "P" "d d" "J" "~" "r x" "y y p")))
        ('binding (fuzz--binding))
        ('window (fuzz--pick '("C-w v" "C-w s" "C-w c" "C-w o" "C-h" "C-j"
                               "C-k" "C-l" "M-h" "M-l" "C-w =")))
        ('file (fuzz--pick '(": w RET" ": e ! RET")))
        ('cancel (fuzz--pick '("C-g" "<escape>"))))))))

(defun fuzz--generate ()
  "Generate an action for the current editing context."
  (cond
   ((zerop (% fuzz--index 30)) fuzz--recovery)
   ((> (minibuffer-depth) 0) (list 'keys (fuzz--pick fuzz--prompt-keys)))
   ((memq (bound-and-true-p evil-state) '(insert replace emacs))
    (list 'keys (if (zerop (fuzz--roll 3))
                    "<escape>"
                  (string-join (fuzz--type (1+ (fuzz--roll 6))) " "))))
   (t (fuzz--normal-action))))

;;;; Oracles

(defun fuzz--finding (kind message &optional signature)
  "Record unique finding KIND with MESSAGE and optional SIGNATURE."
  (setq message (substring-no-properties message))
  (unless signature
    (let ((normal (replace-regexp-in-string "[0-9]+" "N" message)))
      (setq signature (substring normal 0 (min (length normal) 120)))))
  (let ((key (cons kind signature)))
    (unless (gethash key fuzz--seen)
      (fuzz--write "findings.eld"
                   (fuzz--print
                    (list :kind kind :signature signature :message message
                          :action fuzz--index :time (fuzz--elapsed)
                          :buffer (buffer-name) :mode major-mode
                          :state (bound-and-true-p evil-state)))
                   t)
      (puthash key t fuzz--seen))))

(defconst fuzz--background-error
  (concat "Error running timer\\|error in process filter\\|error in process sentinel"
          "\\|Error during redisplay\\|Error in [^ ]+-\\(hook\\|functions\\)")
  "Pattern for errors reported outside a command.")

(defun fuzz--check-messages ()
  "Record background errors in the new part of the message log."
  (let ((new
         (with-current-buffer (messages-buffer)
           (save-restriction
             (widen)
             (unless (eq (marker-buffer fuzz--messages) (current-buffer))
               (set-marker fuzz--messages (point-min)))
             (prog1 (buffer-substring-no-properties fuzz--messages (point-max))
               (set-marker fuzz--messages (point-max)))))))
    (dolist (line (split-string new "\n" t))
      ;; A message may follow another on its line and end in a repeat count.
      (when (string-match fuzz--background-error line)
        (fuzz--finding 'background-error
                       (replace-regexp-in-string
                        " \\[[0-9]+ times\\]\\'" ""
                        (substring line (match-beginning 0))))))))

(defun fuzz--check-command (data)
  "Record command error DATA unless it is an expected editing error."
  (let ((symbol (car data)))
    (unless (or (memq symbol '(error user-error quit minibuffer-quit
                              beginning-of-buffer end-of-buffer beginning-of-line
                              end-of-line text-read-only buffer-read-only
                              search-failed end-of-file mark-inactive))
                (memq 'user-error (get symbol 'error-conditions)))
      (fuzz--finding 'command-error (error-message-string data)))))

(defun fuzz--command-error (original data context caller)
  "Check error DATA before passing it to ORIGINAL with CONTEXT and CALLER."
  (fuzz--check-command data)
  (funcall original data context caller))

(defun fuzz--check-rest ()
  "Record remaining minibuffers, recursive edits or non-resting Evil states."
  (let ((minibuffer (minibuffer-depth))
        (recursion (recursion-depth))
        (state (bound-and-true-p evil-state)))
    (unless (and (zerop minibuffer) (zerop recursion)
                 (or (not (bound-and-true-p evil-local-mode))
                     (memq state '(normal motion emacs))))
      (fuzz--finding 'not-at-rest
                     (format "Minibuffer depth %d, recursion depth %d, Evil state %s"
                             minibuffer recursion state)))))

(defun fuzz--check-latency (command seconds)
  "Record COMMAND if SECONDS exceeds the configured budget."
  (when (> seconds latency-budget)
    (let ((name (format "%s" command)))
      (fuzz--finding 'slow (format "%s took %.0f ms" name (* seconds 1000))
                     name))))

;;;; Driver

(defun fuzz--guard-exit (original &rest args)
  "Call ORIGINAL with ARGS only during a driver exit."
  (unless fuzz--exiting (user-error "Fuzz: exit or suspension blocked"))
  (apply original args))

(defun fuzz--macro-without-queued-keys (original &rest args)
  "Call ORIGINAL with ARGS while the driver's queued keys are hidden.
A keyboard macro reads `unread-command-events' before its own keys, so it
would run keys of later actions.  Keys a user types ahead wait in the
keyboard buffer instead, which a macro does not read."
  (let ((queued unread-command-events))
    (setq unread-command-events nil)
    (unwind-protect (apply original args)
      (setq unread-command-events (append unread-command-events queued)))))

(defun fuzz--guard-agent (&rest _)
  "Prevent the command from starting an external agent."
  (interactive)
  (user-error "Fuzz: external agent command blocked"))

(defun fuzz--block-agents ()
  "Block all currently defined Claude commands, including autoloads."
  (mapatoms
   (lambda (symbol)
     (let ((name (symbol-name symbol)))
       (when (and (or (string-prefix-p "claude-code-ide" name)
                      (string-prefix-p "+claude" name))
                  (commandp symbol)
                  (not (advice-member-p #'fuzz--guard-agent symbol)))
         (advice-add symbol :override #'fuzz--guard-agent))))))

(defun fuzz--print (form)
  "Return FORM printed on one line."
  (let ((print-length nil) (print-level nil) (print-escape-newlines t)
        (print-escape-control-characters t))
    (concat (prin1-to-string form) "\n")))

(defun fuzz--write (file text &optional append)
  "Write TEXT to output FILE, or APPEND it."
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region text nil (expand-file-name file fuzz--out) append 'silent)))

(defun fuzz--read-trace (file)
  "Return the header and actions from replay FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((header (read (current-buffer)))
          actions)
      (unless (and (integerp (plist-get header :seed))
                   (plist-member header :kinds))
        (error "Invalid fuzz trace header"))
      (while (progn (skip-chars-forward " \t\r\n") (not (eobp)))
        (push (read (current-buffer)) actions))
      (cons header (nreverse actions)))))

(defun fuzz--copy-fixtures (source)
  "Copy fixtures from SOURCE and initialise their Git repository."
  (setq fuzz--workspace (file-name-as-directory (make-temp-file "fuzz-" t))
        fuzz--files (directory-files source nil "\\`[^.]"))
  (unless fuzz--files (error "No fuzz fixtures in %s" source))
  (dolist (name fuzz--files)
    (let ((file (expand-file-name name fuzz--workspace)))
      (copy-file (expand-file-name name source) file)
      (set-file-modes file #o600)))
  ;; A fixed date gives the same commit on every run, so replays match.
  (let ((default-directory fuzz--workspace)
        (process-environment (append '("GIT_AUTHOR_DATE=2000-01-01T00:00:00Z"
                                       "GIT_COMMITTER_DATE=2000-01-01T00:00:00Z")
                                     process-environment)))
    (dolist (args '(("init" "--quiet") ("add" "--all")
                    ("-c" "user.name=Fuzz" "-c" "user.email=fuzz@example.org"
                     "commit" "--quiet" "--message=Add fixtures")))
      (unless (equal 0 (apply #'process-file "git" nil nil nil args))
        (error "Git %s failed in %s" (car args) default-directory)))))

(defun fuzz--visit (name)
  "Visit fixture NAME, recording unexpected errors from its hooks."
  (unless (member name fuzz--files) (error "Not a fuzz fixture: %S" name))
  (condition-case data
      (find-file (expand-file-name name fuzz--workspace))
    ((error quit) (fuzz--check-command data))))

(defun fuzz--goto (regexp index)
  "Move to match INDEX modulo the number of matches for REGEXP."
  (let ((case-fold-search nil)
        matches)
    (save-excursion
      (save-match-data
        (goto-char (point-min))
        (let (done)
          (while (and (not done) (re-search-forward regexp nil t))
            (push (match-beginning 0) matches)
            (when (= (match-beginning 0) (point))
              (if (eobp) (setq done t) (forward-char)))))))
    (when matches
      (goto-char (nth (mod index (length matches)) (nreverse matches)))
      (set-window-point (selected-window) (point)))))

(defun fuzz--exit (status)
  "Exit Emacs with STATUS, bypassing the exit guard."
  (unwind-protect (fuzz--flush-coverage)
    (let ((fuzz--exiting t))
      (kill-emacs status))))

(defun fuzz--call (function args)
  "Call driver FUNCTION with ARGS, exiting on a driver error."
  (condition-case data
      (apply function args)
    (error
     (princ (format "Fuzz driver: %s\n" (error-message-string data))
            #'external-debugging-output)
     (fuzz--exit 2))))

(defun fuzz--later (delay function &rest args)
  "Schedule driver FUNCTION with ARGS after DELAY seconds."
  (run-with-timer delay nil #'fuzz--call function args))

(defun fuzz--finish ()
  "Write the message log, then exit."
  (with-current-buffer (messages-buffer)
    (save-restriction
      (widen)
      (write-region nil nil (expand-file-name "messages.txt" fuzz--out)
                    nil 'silent)))
  (fuzz--exit (if (zerop (hash-table-count fuzz--seen)) 0 1)))

(defun fuzz--after (action)
  "Run oracles after ACTION and schedule the next step."
  (with-current-buffer (window-buffer (selected-window))
    (fuzz--check-messages)
    (when (equal action fuzz--recovery)
      (fuzz--check-rest)))
  (fuzz--later 0.02 #'fuzz--step))

(defun fuzz--poll (action deadline)
  "Wait for ACTION's queued events to drain, at most until DEADLINE."
  (cond
   ((not unread-command-events) (fuzz--after action))
   ((>= (float-time) deadline)
    (with-current-buffer (window-buffer (selected-window))
      ;; One signature: a stuck Emacs leaves every later action queued too.
      (fuzz--finding 'stuck-input (format "Input still queued after 10 s: %S" action)
                     "Input still queued"))
    (setq unread-command-events nil)
    (fuzz--after action))
   (t (fuzz--later 0.01 #'fuzz--poll action deadline))))

(defun fuzz--step ()
  "Trace and execute one action, or finish the run."
  (with-current-buffer (window-buffer (selected-window))
    (if (= fuzz--index fuzz--limit)
        (progn (fuzz--check-messages) (fuzz--finish))
      (fuzz--flush-coverage)
      (cl-incf fuzz--index)
      (let ((action (if fuzz--replay (pop fuzz--replay) (fuzz--generate))))
        (fuzz--write "trace.eld" (fuzz--print action) t)
        (pcase action
          (`(keys ,keys)
           ;; Mark events as typed, so Evil can see them in this-command-keys.
           ;; Unlike a real C-g, an injected one is a plain key: it does
           ;; not interrupt a running command or a `read-event'.
           (setq unread-command-events
                 (append unread-command-events
                         (mapcar (lambda (event) (cons t event)) (key-parse keys))))
           (fuzz--later 0.01 #'fuzz--poll action (+ (float-time) 10)))
          (`(pause ,seconds) (fuzz--later seconds #'fuzz--after action))
          (`(visit ,name) (fuzz--visit name) (fuzz--after action))
          (`(goto ,regexp ,index) (fuzz--goto regexp index) (fuzz--after action))
          (_ (error "Invalid fuzz action: %S" action)))))))

(defun fuzz--start ()
  "Set up the fixture repository, trace and first action."
  (require 'latency)
  (let* ((seed (string-to-number (getenv "FUZZ_SEED")))
         (replay (getenv "FUZZ_REPLAY"))
         (trace (and replay (fuzz--read-trace replay)))
         (header (car trace)))
    (setq fuzz--out (file-name-as-directory (expand-file-name (getenv "FUZZ_OUT")))
          fuzz--random (cl-make-random-state seed)
          fuzz--replay (cdr trace)
          fuzz--limit (+ (length fuzz--replay)
                         (string-to-number (or (getenv "FUZZ_ACTIONS")
                                               (if trace "0" "1000"))))
          fuzz--swarm (cl-remove-if-not
                       (lambda (entry)
                         (if trace (memq (car entry) (plist-get header :kinds))
                           (or (eq (car entry) 'motion) (zerop (fuzz--roll 2)))))
                       fuzz--weights))
    ;; Findings and coverage are timed from here, setup included.
    (setq fuzz--start-time (float-time))
    (fuzz--write "findings.eld" "")
    (fuzz--write "coverage.txt" "")
    (fuzz--copy-fixtures (getenv "FUZZ_FIXTURES"))
    (add-function :around command-error-function #'fuzz--command-error)
    (add-hook 'latency-functions #'fuzz--check-latency)
    (unless latency-mode (latency-mode 1))
    (setq fuzz--messages (make-marker))
    (fuzz--visit (car fuzz--files))
    (fuzz--check-messages)
    (setq header (or header (list :seed seed :kinds (mapcar #'car fuzz--swarm))))
    (setq header (plist-put header :start fuzz--start-time))
    (setq header (plist-put header :limit fuzz--limit))
    (fuzz--write "trace.eld" (fuzz--print header))
    (fuzz--start-coverage)
    (add-hook 'post-command-hook #'fuzz--cover-state 100)
    (fuzz--later 0.02 #'fuzz--step)))

;; Headless Weston has no clipboard; owning the selection crashes pgtk.
(setq select-enable-clipboard nil select-enable-primary nil)
(dolist (command '(kill-emacs save-buffers-kill-terminal save-buffers-kill-emacs suspend-frame))
  (advice-add command :around #'fuzz--guard-exit))
(advice-add 'execute-kbd-macro :around #'fuzz--macro-without-queued-keys)
(fuzz--block-agents)
(with-eval-after-load 'claude-code-ide (fuzz--block-agents))

(add-hook 'window-setup-hook (lambda () (fuzz--later 1 #'fuzz--start)) 90)

;;; fuzz.el ends here
