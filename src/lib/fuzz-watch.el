;;; fuzz-watch.el --- Monitor fuzz runs  -*- lexical-binding: t -*-

;;; Commentary:

;; Show the runner's output files.  Findings and coverage are dated by
;; their run's start plus the time the driver recorded, earliest first.
;; A directory with stats.json is the LibAFL engine's: show its
;; statistics, and its objectives and initial runs as the runs.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'seq)
(require 'subr-x)

(declare-function evil-set-initial-state "evil-core" (mode state))

(defvar-local fuzz-watch--directory nil)
(defvar-local fuzz-watch--cache nil)
(defvar-local fuzz-watch--uncovered nil)
(defvar-local fuzz-watch--timer nil)

(defvar fuzz-watch--process nil
  "The run started from the status screen, or nil.")

(defvar fuzz-watch--history nil
  "Runs started from the status screen, newest first.")

(cl-defstruct fuzz-watch--run
  name start limit actions end status findings coverage functions)

(cl-defstruct fuzz-watch--finding
  data time runs
  (run nil :documentation "The run whose occurrence DATA and TIME describe."))

(defun fuzz-watch--read-form (line)
  "Read exactly one Lisp form from LINE."
  (let* ((read-circle nil)
         (parsed (read-from-string line)))
    (unless (string-match-p "\\`[ \t\r]*\\'" (substring line (cdr parsed)))
      (error "Extra text after Lisp form"))
    (car parsed)))

(defun fuzz-watch--read-trace ()
  "Read the trace header and count the remaining lines."
  (let* ((header (fuzz-watch--read-form
                  (buffer-substring-no-properties (point) (line-end-position))))
         (start (plist-get header :start))
         (limit (plist-get header :limit)))
    (unless (and (numberp start) (<= 0 start) (< start 1.0e+INF)
                 (natnump limit))
      (error "Invalid trace header"))
    (forward-line 1)
    (list start limit (count-lines (point) (point-max)))))

(defun fuzz-watch--read-status ()
  "Read the process exit status."
  (unless (looking-at-p "[0-9]+\\(?:\n\\)?\\'")
    (error "Invalid exit status"))
  (string-to-number (buffer-string)))

(defun fuzz-watch--read-finding (line)
  "Read and check one finding on LINE."
  (let ((finding (fuzz-watch--read-form line)))
    (unless (and (keywordp (car finding))
                 (symbolp (plist-get finding :kind))
                 (plist-get finding :kind)
                 (stringp (plist-get finding :signature))
                 (stringp (plist-get finding :message))
                 (natnump (plist-get finding :action))
                 (numberp (plist-get finding :time)))
      (error "Invalid finding"))
    finding))

(defun fuzz-watch--read-coverage (line)
  "Return the time, kind and name of the coverage item on LINE."
  (unless (string-match
           "\\`[0-9]+\t\\([0-9]+\\.[0-9]\\)\t\\([fs]\\)\t\\([^\t\n]+\\)\\'" line)
    (error "Invalid coverage record"))
  (list (string-to-number (match-string 1 line))
        (string= "f" (match-string 2 line))
        (match-string 3 line)))

(defun fuzz-watch--read-lines (parse-line)
  "Call PARSE-LINE on each line in the current buffer."
  (let (items)
    (while (not (eobp))
      (push (funcall parse-line
                     (buffer-substring-no-properties (point) (line-end-position)))
            items)
      (forward-line 1))
    (nreverse items)))

(defun fuzz-watch--read-function (line)
  "Check that LINE names a configuration function."
  (unless (string-prefix-p "+" line)
    (error "Invalid function name"))
  line)

(defun fuzz-watch--file (dir file parser &rest args)
  "Return (SIZE MTIME DATA) for FILE in DIR, parsed by PARSER with ARGS.
Return nil for a missing file and use :invalid for malformed data."
  (let* ((path (expand-file-name file dir))
         (attrs (file-attributes path))
         (old (gethash path fuzz-watch--cache)))
    (if (not attrs)
        (progn (remhash path fuzz-watch--cache) nil)
      (let ((size (file-attribute-size attrs))
            (mtime (file-attribute-modification-time attrs)))
        (if (and (equal size (nth 0 old)) (equal mtime (nth 1 old)))
            old
          (let ((data
                 ;; The writer may be in the middle of an append.
                 (condition-case nil
                     (with-temp-buffer
                       (unless (and (null (file-attribute-type attrs))
                                    (file-regular-p path))
                         (error "Not a regular output file"))
                       (let ((coding-system-for-read 'utf-8-unix))
                         (insert-file-contents path))
                       (unless (or (eq parser #'fuzz-watch--read-status)
                                   (eobp) (eq (char-before (point-max)) ?\n))
                         (error "Incomplete final line"))
                       (let ((case-fold-search nil))
                         (apply parser args)))
                   (error :invalid))))
            (puthash path (list size mtime data) fuzz-watch--cache)))))))

(defun fuzz-watch--read-stats ()
  "Read and check the engine statistics."
  (let ((stats (json-parse-buffer :object-type 'plist :null-object nil)))
    (unless (and (cl-every (lambda (key) (natnump (plist-get stats key)))
                           '(:clients :executions :corpus :objectives :edges))
                 (numberp (plist-get stats :exec_sec))
                 (cl-every (lambda (key) (let ((time (plist-get stats key)))
                                           (or (null time) (numberp time))))
                           '(:last_new_corpus :last_new_objective)))
      (error "Invalid engine statistics"))
    stats))

(defun fuzz-watch--data (file)
  "Return the parsed data in FILE, or nil if it could not be read."
  (let ((data (nth 2 file)))
    (unless (eq data :invalid) data)))

(defun fuzz-watch--read-run (name)
  "Read the run in subdirectory NAME, if its trace and status are usable."
  (let* ((dir (expand-file-name name fuzz-watch--directory))
         (trace (fuzz-watch--file dir "trace.eld" #'fuzz-watch--read-trace))
         (header (fuzz-watch--data trace)))
    (when header
      (let* ((status-file (fuzz-watch--file dir "status" #'fuzz-watch--read-status))
             (status (fuzz-watch--data status-file)))
        (when (or status (not status-file))
          (let ((findings (fuzz-watch--file dir "findings.eld" #'fuzz-watch--read-lines
                                           #'fuzz-watch--read-finding)))
            (make-fuzz-watch--run
             :name name :start (nth 0 header) :limit (nth 1 header)
             :actions (nth 2 header) :end (float-time (nth 1 trace))
             :status status :findings (fuzz-watch--data findings)
             :coverage (fuzz-watch--data
                        (fuzz-watch--file dir "coverage.txt" #'fuzz-watch--read-lines
                                          #'fuzz-watch--read-coverage))
             :functions (fuzz-watch--data
                         (fuzz-watch--file dir "functions.txt" #'fuzz-watch--read-lines
                                           #'fuzz-watch--read-function)))))))))

(defun fuzz-watch--run-names ()
  "Return the names of the run directories, relative to the watched directory.
The engine keeps its runs in objectives/ and initial/."
  (if (not (file-exists-p (expand-file-name "stats.json" fuzz-watch--directory)))
      (directory-files fuzz-watch--directory nil directory-files-no-dot-files-regexp)
    (cl-loop for subdirectory in '("objectives" "initial")
             for dir = (expand-file-name subdirectory fuzz-watch--directory)
             when (file-directory-p dir)
             append (mapcar (lambda (name) (concat subdirectory "/" name))
                            (directory-files dir nil directory-files-no-dot-files-regexp)))))

(defun fuzz-watch--unique-findings (runs)
  "Collect the unique findings in RUNS, newest first.
Each keeps the data and time of its earliest occurrence."
  (let ((unique (make-hash-table :test #'equal)))
    (dolist (run runs)
      (dolist (data (fuzz-watch--run-findings run))
        (let* ((key (cons (plist-get data :kind) (plist-get data :signature)))
               (time (+ (fuzz-watch--run-start run) (plist-get data :time)))
               (finding (gethash key unique)))
          (if (not finding)
              (puthash key (make-fuzz-watch--finding
                            :data data :time time :run (fuzz-watch--run-name run)
                            :runs (list (fuzz-watch--run-name run)))
                       unique)
            (when (< time (fuzz-watch--finding-time finding))
              (setf (fuzz-watch--finding-data finding) data
                    (fuzz-watch--finding-time finding) time
                    (fuzz-watch--finding-run finding) (fuzz-watch--run-name run)))
            (push (fuzz-watch--run-name run) (fuzz-watch--finding-runs finding))))))
    (let (findings)
      (maphash (lambda (_ finding)
                 (setf (fuzz-watch--finding-runs finding)
                       (sort (fuzz-watch--finding-runs finding) #'string<))
                 (push finding findings))
               unique)
      (sort findings (lambda (a b) (> (fuzz-watch--finding-time a)
                                      (fuzz-watch--finding-time b)))))))

(defun fuzz-watch--coverage (runs)
  "Return the function and state counts and latest new coverage across RUNS."
  (let ((available (make-hash-table :test #'equal))
        (functions (make-hash-table :test #'equal))
        (states (make-hash-table :test #'equal))
        latest)
    (dolist (run runs)
      (dolist (name (fuzz-watch--run-functions run))
        (puthash name t available))
      (pcase-dolist (`(,seconds ,functionp ,name) (fuzz-watch--run-coverage run))
        (let* ((table (if functionp functions states))
               (time (+ (fuzz-watch--run-start run) seconds)))
          (puthash name (min time (gethash name table time)) table))))
    (dolist (table (list functions states))
      (maphash (lambda (_ time) (setq latest (max time (or latest time)))) table))
    (setq fuzz-watch--uncovered
          (sort (cl-loop for name being the hash-keys of available
                         unless (gethash name functions) collect name)
                #'string<))
    (list (hash-table-count functions) (hash-table-count available)
          (hash-table-count states) latest)))

(defun fuzz-watch--duration (seconds)
  "Format SECONDS as hours, minutes and seconds, or nil as a dash."
  (if (not seconds) "-"
    (let ((n (floor (max 0 seconds))))
      (format "%d h %02d m %02d s" (/ n 3600) (% (/ n 60) 60) (% n 60)))))

(defun fuzz-watch--age (time now)
  "Format the age of TIME at NOW, or a dash if TIME is nil."
  (if time (concat (fuzz-watch--duration (- now time)) " ago") "-"))

(defun fuzz-watch--number (number)
  "Format the integer NUMBER with comma group separators."
  (if (< number 1000) (number-to-string number)
    (format "%s,%03d" (fuzz-watch--number (/ number 1000)) (% number 1000))))

(defun fuzz-watch--fit (text width &optional right)
  "Pad or truncate TEXT to WIDTH display columns; align RIGHT if non-nil."
  (let* ((clean (replace-regexp-in-string "[[:cntrl:]]" " " text))
         (clipped (truncate-string-to-width clean width nil nil "…"))
         (pad (make-string (- width (string-width clipped)) ?\s)))
    (if right (concat pad clipped) (concat clipped pad))))

(defun fuzz-watch--short-path (dir width)
  "Format DIR within WIDTH columns, keeping the end of a long path."
  (let* ((path (replace-regexp-in-string
                "[[:cntrl:]]" " "
                (abbreviate-file-name (directory-file-name dir))))
         (length (string-width path)))
    (if (<= length width) path
      (concat "…" (truncate-string-to-width path length (1+ (- length width)))))))

(defun fuzz-watch--rule (label width)
  "Return a horizontal rule of WIDTH columns with LABEL."
  (let ((text (concat "─ " (propertize label 'face 'font-lock-keyword-face) " ")))
    (concat text (make-string (- width (string-width text)) ?─))))

(defun fuzz-watch--row (text)
  "Insert a full-width row containing TEXT."
  (insert "│ " (fuzz-watch--fit text 76) " │\n"))

(defun fuzz-watch--timing-row (label value result count)
  "Insert a split row with timing LABEL and VALUE beside RESULT and COUNT."
  (insert "│" (fuzz-watch--fit (format "%18s : %s" label value) 44)
          "│" (fuzz-watch--fit (format "%10s : %s" result count) 33) "│\n"))

(defun fuzz-watch--run-row (run now)
  "Insert one row for RUN, using NOW for runs still in progress."
  (let* ((status (fuzz-watch--run-status run))
         (actions (fuzz-watch--run-actions run))
         (limit (fuzz-watch--run-limit run))
         (seconds (- (if status (fuzz-watch--run-end run) now)
                     (fuzz-watch--run-start run)))
         (filled (if (zerop limit) (if status 20 0) (min 20 (/ (* 20 actions) limit)))))
    (fuzz-watch--row
     (string-join
      (list (fuzz-watch--fit (file-name-nondirectory (fuzz-watch--run-name run)) 11 t)
            (concat (make-string filled ?█)
                    (propertize (make-string (- 20 filled) ?░) 'face 'shadow))
            (fuzz-watch--fit (format "%d/%d" actions limit) 14 t)
            (fuzz-watch--fit (if (> seconds 0) (format "%.1f/s" (/ actions seconds)) "-") 9 t)
            (fuzz-watch--fit (format "%d found" (length (fuzz-watch--run-findings run))) 9 t)
            (propertize (if status (format "exit %d" status) "running")
                        'face (cond ((not status) 'success)
                                    ((= status 0) 'shadow)
                                    ((= status 1) 'warning)
                                    (t 'error))))
      " "))))

(defun fuzz-watch--finding-row (finding)
  "Insert a row for FINDING with its action and replay target as properties."
  (let* ((data (fuzz-watch--finding-data finding))
         (runs (fuzz-watch--finding-runs finding))
         (beginning (point)))
    (fuzz-watch--row
     (concat (fuzz-watch--fit (symbol-name (plist-get data :kind)) 17) " "
             (fuzz-watch--fit (plist-get data :message) 41) " "
             (fuzz-watch--fit (mapconcat #'file-name-nondirectory runs ", ") 16)))
    (add-text-properties
     beginning (point)
     (list 'face 'warning
           'fuzz-watch-key (cons (plist-get data :kind) (plist-get data :signature))
           'fuzz-watch-target (cons (fuzz-watch--finding-run finding)
                                    (plist-get data :action))))))

(defun fuzz-watch--section (label)
  "Insert a full-width section divider with LABEL."
  (insert "├" (fuzz-watch--rule label 78) "┤\n"))

(defun fuzz-watch--engine (stats now)
  "Insert the engine statistics STATS as of NOW."
  (insert "├" (fuzz-watch--rule "engine" 44) "┼" (make-string 33 ?─) "┤\n")
  (fuzz-watch--timing-row "executions" (fuzz-watch--number (plist-get stats :executions))
                         "clients" (plist-get stats :clients))
  (fuzz-watch--timing-row "execs/s" (format "%.2f" (plist-get stats :exec_sec))
                         "corpus" (fuzz-watch--number (plist-get stats :corpus)))
  (fuzz-watch--timing-row "last new corpus" (fuzz-watch--age (plist-get stats :last_new_corpus) now)
                         "objectives" (fuzz-watch--number (plist-get stats :objectives)))
  (fuzz-watch--timing-row "last new objective"
                         (fuzz-watch--age (plist-get stats :last_new_objective) now)
                         "edges" (fuzz-watch--number (plist-get stats :edges))))

(defun fuzz-watch--render (runs stats now)
  "Render RUNS and the engine STATS, if any, as of NOW."
  (let* ((running (cl-count-if-not #'fuzz-watch--run-status runs))
         (elapsed (and runs (- (if (> running 0) now (apply #'max (mapcar #'fuzz-watch--run-end runs)))
                               (apply #'min (mapcar #'fuzz-watch--run-start runs)))))
         (findings (fuzz-watch--unique-findings runs)))
    (pcase-let ((`(,covered ,total ,states ,last-cover) (fuzz-watch--coverage runs)))
      (insert (propertize " jormungandr fuzz" 'face 'bold) " ─ "
              (fuzz-watch--short-path fuzz-watch--directory 60)
              (if (process-live-p fuzz-watch--process)
                  (propertize "\n run in progress: k stops it" 'face 'success)
                (propertize "\n s starts a run" 'face 'shadow))
              "\n┌" (fuzz-watch--rule "process timing" 44)
              "┬" (fuzz-watch--rule "overall results" 33) "┐\n")
      (fuzz-watch--timing-row "run time" (fuzz-watch--duration elapsed)
                             "runs" (format "%d (%d running)" (length runs) running))
      (fuzz-watch--timing-row "last new find"
                             (fuzz-watch--age (and findings (fuzz-watch--finding-time (car findings))) now)
                             "unique" (length findings))
      (fuzz-watch--timing-row "last new cover" (fuzz-watch--age last-cover now)
                             "actions" (fuzz-watch--number (apply #'+ (mapcar #'fuzz-watch--run-actions runs))))
      (when stats (fuzz-watch--engine stats now))
      (insert "├" (fuzz-watch--rule "coverage" 44) "┴" (make-string 33 ?─) "┤\n")
      (fuzz-watch--row (format "functions : %d / %d (%d%%)     states : %d"
                               covered total (if (zerop total) 0 (/ (* 100 covered) total)) states)))
    (fuzz-watch--section "runs")
    (cl-loop for run in runs repeat 12 do (fuzz-watch--run-row run now))
    (when (> (length runs) 12)
      (fuzz-watch--row (format "… %d more" (- (length runs) 12))))
    (fuzz-watch--section "findings")
    (dolist (finding findings)
      (fuzz-watch--finding-row finding))
    (insert "└" (make-string 78 ?─) "┘\n")))

(defun fuzz-watch--refresh ()
  "Refresh the status screen."
  (interactive)
  (let* ((runs (delq nil (mapcar #'fuzz-watch--read-run (fuzz-watch--run-names))))
         ;; A malformed file shows no engine statistics until the next refresh.
         (stats (fuzz-watch--data (fuzz-watch--file fuzz-watch--directory "stats.json"
                                                    #'fuzz-watch--read-stats)))
         (key (get-text-property (point) 'fuzz-watch-key))
         (line (line-number-at-pos))
         (inhibit-read-only t))
    (erase-buffer)
    (fuzz-watch--render runs stats (float-time))
    (goto-char (point-min))
    (if-let* ((match (and key (text-property-search-forward 'fuzz-watch-key key t))))
        (goto-char (prop-match-beginning match))
      (forward-line (1- line)))))

(defun fuzz-watch--tick (buffer)
  "Refresh BUFFER while it is visible."
  ;; A run or its output directory can disappear during a refresh.
  (condition-case nil
      (when (get-buffer-window buffer 'visible)
        (with-current-buffer buffer (fuzz-watch--refresh)))
    (error nil)))

(defun fuzz-watch--stop ()
  "Cancel this buffer's refresh timer."
  (when fuzz-watch--timer
    (cancel-timer fuzz-watch--timer)
    (setq fuzz-watch--timer nil)))

(defun fuzz-watch--target ()
  "Return (TRACE . ACTION) for the finding at point."
  (let ((target (get-text-property (point) 'fuzz-watch-target)))
    (unless target (user-error "No finding on this line"))
    (cons (expand-file-name "trace.eld"
                            (expand-file-name (car target) fuzz-watch--directory))
          (cdr target))))

(defun fuzz-watch--open-trace ()
  "Open the trace at the action for the finding at point."
  (interactive)
  (pcase-let ((`(,trace . ,action) (fuzz-watch--target)))
    (find-file-other-window trace)
    (goto-char (point-min))
    (forward-line action)))

(defun fuzz-watch--copy-replay ()
  "Copy a replay command for the finding at point."
  (interactive)
  (kill-new (concat "nix run .#fuzz -- --replay "
                    (shell-quote-argument (car (fuzz-watch--target)))))
  (message "Copied replay command"))

(defun fuzz-watch--show-uncovered ()
  "Show configuration functions not hit by any run."
  (interactive)
  (let ((names fuzz-watch--uncovered))
    (with-current-buffer (get-buffer-create "*fuzz-watch coverage*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (name names) (insert name "\n"))
        (goto-char (point-min)))
      (special-mode)
      (display-buffer (current-buffer)))))

(defun fuzz-watch-start (command)
  "Start COMMAND, an app of the project's flake and its arguments.
The run writes to the watched directory; its output goes to *fuzz-run*."
  (interactive
   (list (read-string "Run: " (or (car fuzz-watch--history) "fuzz --jobs 4 --actions 1000")
                      'fuzz-watch--history)))
  (when (process-live-p fuzz-watch--process)
    (user-error "A run is in progress; stop it with k"))
  (let* ((words (split-string-and-unquote command))
         (project (or (project-current nil fuzz-watch--directory)
                      (user-error "The watched directory is not in a project")))
         (default-directory (project-root project)))
    (setq fuzz-watch--process
          (make-process
           :name "fuzz-run" :buffer (get-buffer-create "*fuzz-run*")
           :command `("nix" "run" ,(concat ".#" (car words)) "--"
                      ,@(cdr words) "--out" ,fuzz-watch--directory)
           :connection-type 'pipe
           :sentinel (lambda (process event)
                       (when (memq (process-status process) '(exit signal))
                         (message "Fuzz run %s" (string-trim event))))))
    (message "Started: %s" command)))

(defun fuzz-watch-stop ()
  "Stop the run started from the status screen, with its sandboxes.
Signal its whole process group: the runner's background jobs ignore
SIGINT, and each sandbox dies with its parent."
  (interactive)
  (unless (process-live-p fuzz-watch--process)
    (user-error "No run in progress"))
  (signal-process (- (process-id fuzz-watch--process)) 'SIGTERM)
  (message "Stopping the fuzz run"))

(defvar-keymap fuzz-watch-mode-map
  :parent special-mode-map
  "s" #'fuzz-watch-start
  "k" #'fuzz-watch-stop
  "g" #'fuzz-watch--refresh
  "q" #'quit-window
  "RET" #'fuzz-watch--open-trace
  "w" #'fuzz-watch--copy-replay
  "c" #'fuzz-watch--show-uncovered)

(define-derived-mode fuzz-watch-mode special-mode "Fuzz Watch"
  "Major mode for monitoring configuration fuzz runs."
  (setq-local truncate-lines t)
  (add-hook 'kill-buffer-hook #'fuzz-watch--stop nil t)
  (add-hook 'change-major-mode-hook #'fuzz-watch--stop nil t))

;; Keep the status keys when global Evil is active.
(with-eval-after-load 'evil
  (evil-set-initial-state 'fuzz-watch-mode 'emacs))

(defun fuzz-watch--default-directory ()
  "Return the project's fuzz output directory if it exists."
  (let* ((project (project-current))
         (out (and project (expand-file-name "fuzz-out/" (project-root project)))))
    (if (and out (file-directory-p out)) out default-directory)))

;;;###autoload
(defun fuzz-watch (&optional directory)
  "Watch fuzz runs in DIRECTORY."
  (interactive (list (read-directory-name "Fuzz output directory: "
                                          (fuzz-watch--default-directory) nil t)))
  (let ((dir (file-name-as-directory (expand-file-name (or directory (fuzz-watch--default-directory)))))
        (buffer (get-buffer-create "*fuzz-watch*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'fuzz-watch-mode) (fuzz-watch-mode))
      (unless (equal dir fuzz-watch--directory)
        (setq fuzz-watch--directory dir
              fuzz-watch--cache (make-hash-table :test #'equal))
        (goto-char (point-min)))
      (fuzz-watch--refresh)
      (unless fuzz-watch--timer
        (setq fuzz-watch--timer (run-with-timer 1 1 #'fuzz-watch--tick buffer))))
    (pop-to-buffer buffer)))

(provide 'fuzz-watch)
;;; fuzz-watch.el ends here
