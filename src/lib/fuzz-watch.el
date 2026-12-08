;;; fuzz-watch.el --- Monitor fuzz runs  -*- lexical-binding: t -*-

;;; Commentary:

;; Show the runner's output files.  Findings and coverage are dated by
;; their run's start plus the time the driver recorded, earliest first.
;; A directory with stats.json is the LibAFL engine's: show its
;; statistics, and its objectives and initial runs as the runs.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'transient)
(require 'vtable)

(declare-function evil-set-initial-state "evil-core" (mode state))

(defvar-local fuzz-watch--directory nil)
(defvar-local fuzz-watch--cache nil)
(defvar-local fuzz-watch--uncovered nil)
(defvar-local fuzz-watch--timer nil)

(defvar-local fuzz-watch--runs :none
  "The runs the tables show, or :none before the first render.")

(defvar-local fuzz-watch--findings nil
  "The unique findings in `fuzz-watch--runs'.")

(defvar-local fuzz-watch--totals nil
  "The coverage counts of `fuzz-watch--runs', from `fuzz-watch--coverage'.")

(defvar-local fuzz-watch--tables nil
  "The runs and findings tables, as a list of two vtables.")

(defvar-local fuzz-watch--tables-start nil
  "Marker at the end of the summary, where the tables start.")

(defvar fuzz-watch--process nil
  "The run started from the status buffer, or nil.")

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

(defun fuzz-watch--clean (text)
  "Replace the control characters in TEXT with spaces."
  (replace-regexp-in-string "[[:cntrl:]]" " " text))

(defun fuzz-watch--field (label value)
  "Insert a summary line with LABEL and VALUE."
  (insert (propertize label 'face 'font-lock-keyword-face)
          (propertize " " 'display '(space :align-to 22))
          (fuzz-watch--clean value) "\n"))

(defun fuzz-watch--heading (text)
  "Insert a section heading TEXT after an empty line."
  (insert "\n" (propertize text 'face '(font-lock-function-name-face bold)) "\n"))

(defun fuzz-watch--insert-engine (stats now)
  "Insert the engine statistics STATS as of NOW."
  (fuzz-watch--heading "Engine")
  (fuzz-watch--field "Executions" (fuzz-watch--number (plist-get stats :executions)))
  (fuzz-watch--field "Execs/s" (format "%.2f" (plist-get stats :exec_sec)))
  (fuzz-watch--field "Clients" (fuzz-watch--number (plist-get stats :clients)))
  (fuzz-watch--field "Corpus" (fuzz-watch--number (plist-get stats :corpus)))
  (fuzz-watch--field "Objectives" (fuzz-watch--number (plist-get stats :objectives)))
  (fuzz-watch--field "Edges" (fuzz-watch--number (plist-get stats :edges)))
  (fuzz-watch--field "Last new corpus" (fuzz-watch--age (plist-get stats :last_new_corpus) now))
  (fuzz-watch--field "Last new objective"
                     (fuzz-watch--age (plist-get stats :last_new_objective) now)))

(defun fuzz-watch--insert-summary (stats now)
  "Insert the summary of `fuzz-watch--runs' and the engine STATS as of NOW."
  (let* ((runs fuzz-watch--runs)
         (findings fuzz-watch--findings)
         (running (cl-count-if-not #'fuzz-watch--run-status runs))
         (elapsed (and runs (- (if (> running 0) now (apply #'max (mapcar #'fuzz-watch--run-end runs)))
                               (apply #'min (mapcar #'fuzz-watch--run-start runs))))))
    (pcase-let ((`(,covered ,total ,states ,last-cover) fuzz-watch--totals))
      (fuzz-watch--field "Directory" (abbreviate-file-name (directory-file-name fuzz-watch--directory)))
      (fuzz-watch--field "Run time" (fuzz-watch--duration elapsed))
      (fuzz-watch--field "Runs" (format "%d, %d running" (length runs) running))
      (fuzz-watch--field "Actions" (fuzz-watch--number (apply #'+ (mapcar #'fuzz-watch--run-actions runs))))
      (fuzz-watch--field "Unique findings" (number-to-string (length findings)))
      (fuzz-watch--field "Last new finding"
                         (fuzz-watch--age (and findings (fuzz-watch--finding-time (car findings))) now))
      (fuzz-watch--field "Last new coverage" (fuzz-watch--age last-cover now))
      (fuzz-watch--field "Coverage"
                         (format "functions %d / %d (%d%%), states %d"
                                 covered total (if (zerop total) 0 (/ (* 100 covered) total)) states)))
    (when stats (fuzz-watch--insert-engine stats now))))

(defun fuzz-watch--progress (run _table)
  "Return the percentage of its action limit that RUN has done."
  (let ((limit (fuzz-watch--run-limit run)))
    (cond ((zerop limit) (if (fuzz-watch--run-status run) 100 0))
          (t (min 100 (/ (* 100 (fuzz-watch--run-actions run)) limit))))))

(defun fuzz-watch--speed (run _table)
  "Return the actions per second of RUN until its last trace write.
Round to one decimal: vtable sizes the column by the unformatted value."
  (let ((seconds (- (fuzz-watch--run-end run) (fuzz-watch--run-start run))))
    (if (> seconds 0) (/ (round (* 10 (fuzz-watch--run-actions run)) seconds) 10.0) 0.0)))

(defun fuzz-watch--status (run _table)
  "Return the status of RUN in a face that shows its outcome."
  (let ((status (fuzz-watch--run-status run)))
    (propertize (if status (format "exit %d" status) "running")
                'face (cond ((not status) 'success)
                            ((= status 0) 'shadow)
                            ((= status 1) 'warning)
                            (t 'error)))))

(defun fuzz-watch--colour (face)
  "Return the foreground of FACE as a hexadecimal colour for SVG."
  (apply #'color-rgb-to-hex
         (append (color-name-to-rgb (face-foreground face nil 'default)) '(2))))

(defun fuzz-watch--bar (percent width _table)
  "Show PERCENT as a bar WIDTH pixels wide, or as text in a terminal."
  (let ((text (format "%d%%" percent)))
    (if (not (display-graphic-p))
        text
      (let* ((height (frame-char-height))
             (svg (svg-create width height)))
        (svg-rectangle svg 0 (/ height 4) width (/ height 2) :rx 2
                       :fill (fuzz-watch--colour 'shadow) :fill-opacity 0.4)
        (svg-rectangle svg 0 (/ height 4) (/ (* width percent) 100) (/ height 2) :rx 2
                       :fill (fuzz-watch--colour 'success))
        (propertize text 'display (svg-image svg :ascent 'center :scale 1))))))

(defvar-keymap fuzz-watch--table-map
  :doc "Keys on the table rows, over `vtable-map'."
  "g" #'fuzz-watch--refresh)

(defun fuzz-watch--columns (columns)
  "Return COLUMNS, each at least as wide as its name and a sort indicator.
A :min-width in a column takes precedence."
  (mapcar (lambda (column)
            (append column (list :min-width (+ 2 (string-width (plist-get column :name))))))
          columns))

(defun fuzz-watch--runs-table (sort-by)
  "Insert the table of `fuzz-watch--runs', sorted by SORT-BY."
  (make-vtable
   :columns (fuzz-watch--columns
             `((:name "Run" :align left
                :getter ,(lambda (run _) (file-name-nondirectory (fuzz-watch--run-name run))))
               (:name "Progress" :align right :width 12
                :getter fuzz-watch--progress :displayer fuzz-watch--bar)
               (:name "Actions" :align right
                :getter ,(lambda (run _) (fuzz-watch--run-actions run)))
               ;; The formatter adds text after vtable measures the width.
               (:name "Speed" :align right :min-width 9 :getter fuzz-watch--speed
                :formatter ,(lambda (speed) (format "%.1f/s" speed)))
               (:name "Found" :align right
                :getter ,(lambda (run _) (length (fuzz-watch--run-findings run))))
               (:name "Status" :align left :getter fuzz-watch--status)))
   :objects fuzz-watch--runs
   :face 'default :use-header-line nil :sort-by sort-by
   :keymap fuzz-watch--table-map))

(defun fuzz-watch--trace (finding)
  "Return the trace of the run in which FINDING occurred first."
  (expand-file-name "trace.eld" (expand-file-name (fuzz-watch--finding-run finding)
                                                  fuzz-watch--directory)))

(defun fuzz-watch--open-trace (finding)
  "Open the trace of FINDING at the action that found it."
  (let ((trace (fuzz-watch--trace finding)))
    (find-file-other-window trace)
    (goto-char (point-min))
    (forward-line (plist-get (fuzz-watch--finding-data finding) :action))))

(defun fuzz-watch--copy-replay (finding)
  "Copy a replay command for FINDING."
  (kill-new (concat "nix run .#fuzz -- --replay "
                    (shell-quote-argument (fuzz-watch--trace finding))))
  (message "Copied replay command"))

(defun fuzz-watch--findings-table (sort-by)
  "Insert the table of `fuzz-watch--findings', sorted by SORT-BY."
  (make-vtable
   :columns (fuzz-watch--columns
             `((:name "Kind" :align left
                :getter ,(lambda (finding _)
                           (propertize (symbol-name (plist-get (fuzz-watch--finding-data finding) :kind))
                                       'face 'warning)))
               (:name "Message" :align left :max-width 60
                :getter ,(lambda (finding _)
                           (fuzz-watch--clean (plist-get (fuzz-watch--finding-data finding) :message))))
               (:name "Runs" :align left :max-width 30
                :getter ,(lambda (finding _)
                           (mapconcat #'file-name-nondirectory (fuzz-watch--finding-runs finding) ", ")))))
   :objects fuzz-watch--findings
   :face 'default :use-header-line nil :sort-by sort-by
   :actions '("RET" fuzz-watch--open-trace "w" fuzz-watch--copy-replay)
   :keymap fuzz-watch--table-map))

(defun fuzz-watch--insert-tables ()
  "Insert the runs and findings tables, keeping their sort orders."
  (let ((sorts (mapcar #'vtable-sort-by fuzz-watch--tables)))
    (fuzz-watch--heading "Runs")
    (let ((runs (fuzz-watch--runs-table (nth 0 sorts))))
      (goto-char (point-max))
      (fuzz-watch--heading "Findings")
      (setq fuzz-watch--tables (list runs (fuzz-watch--findings-table (nth 1 sorts)))))))

(defun fuzz-watch--key (object)
  "Return what identifies the table row OBJECT across refreshes, or nil."
  (cond ((fuzz-watch--run-p object) (fuzz-watch--run-name object))
        ((fuzz-watch--finding-p object)
         (let ((data (fuzz-watch--finding-data object)))
           (cons (plist-get data :kind) (plist-get data :signature))))))

(defun fuzz-watch--place (position)
  "Return the table row key, line and column of POSITION."
  (save-excursion
    (goto-char position)
    (list (fuzz-watch--key (get-text-property position 'vtable-object))
          (line-number-at-pos) (current-column))))

(defun fuzz-watch--position (place)
  "Return the position of PLACE: its table row if it has one, else its line."
  (pcase-let ((`(,key ,line ,column) place))
    (save-excursion
      (goto-char (point-min))
      (if-let* ((match (and key (text-property-search-forward
                                 'vtable-object key
                                 (lambda (key object) (equal key (fuzz-watch--key object)))))))
          (goto-char (prop-match-beginning match))
        (forward-line (1- line)))
      (move-to-column column)
      (point))))

(defun fuzz-watch--refresh ()
  "Refresh the status buffer.
Redraw the tables only if the runs changed; keep point and the
window starts on the same rows."
  (interactive)
  (let* ((runs (delq nil (mapcar #'fuzz-watch--read-run (fuzz-watch--run-names))))
         ;; A malformed file shows no engine statistics until the next refresh.
         (stats (fuzz-watch--data (fuzz-watch--file fuzz-watch--directory "stats.json"
                                                    #'fuzz-watch--read-stats)))
         (changed (not (equal runs fuzz-watch--runs)))
         (point (fuzz-watch--place (point)))
         (windows (mapcar (lambda (window)
                            (list window (fuzz-watch--place (window-start window))
                                  (fuzz-watch--place (window-point window))))
                          (get-buffer-window-list nil nil t)))
         (inhibit-read-only t))
    (when changed
      (setq fuzz-watch--runs runs
            fuzz-watch--findings (fuzz-watch--unique-findings runs)
            fuzz-watch--totals (fuzz-watch--coverage runs)))
    (delete-region (point-min) (if changed (point-max) fuzz-watch--tables-start))
    (goto-char (point-min))
    (fuzz-watch--insert-summary stats (float-time))
    (set-marker fuzz-watch--tables-start (point))
    (when changed (fuzz-watch--insert-tables))
    (goto-char (fuzz-watch--position point))
    (pcase-dolist (`(,window ,start ,window-point) windows)
      (set-window-start window (fuzz-watch--position start) t)
      (set-window-point window (fuzz-watch--position window-point)))))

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

(defun fuzz-watch-start (app args)
  "Start APP, an app of the project's flake, with the arguments ARGS.
The run writes to the watched directory; its output goes to *fuzz-run*."
  (when (process-live-p fuzz-watch--process)
    (user-error "A run is in progress; stop it with k"))
  (let* ((project (or (project-current nil fuzz-watch--directory)
                      (user-error "The watched directory is not in a project")))
         (default-directory (project-root project)))
    (setq fuzz-watch--process
          (make-process
           :name "fuzz-run" :buffer (get-buffer-create "*fuzz-run*")
           :command `("nix" "run" ,(concat ".#" app) "--"
                      ,@args "--out" ,fuzz-watch--directory)
           :connection-type 'pipe
           :sentinel (lambda (process event)
                       (when (memq (process-status process) '(exit signal))
                         (force-mode-line-update t)
                         (message "Fuzz run %s" (string-trim event))))))
    (force-mode-line-update)
    (message "Started: %s" (string-join (cons app args) " "))))

(defconst fuzz-watch--options
  '(("fuzz" "--jobs=" "--actions=" "--seed=")
    ("libafl" "--cores=" "--initial=" "--actions=" "--extend="))
  "The options that each app of the project's flake accepts.")

(defun fuzz-watch--start-run (args)
  "Start the engine chosen in ARGS with the options it accepts.
The apps take each option and its value as two arguments."
  (interactive (list (transient-args 'fuzz-watch-dispatch)))
  (let ((app (or (transient-arg-value "--engine=" args) "fuzz")))
    (fuzz-watch-start
     app (mapcan (lambda (option)
                   (when-let* ((value (transient-arg-value option args)))
                     (list (string-remove-suffix "=" option) value)))
                 (cdr (assoc app fuzz-watch--options))))))

(transient-define-prefix fuzz-watch-dispatch ()
  "Start a fuzz run that writes to the watched directory."
  :value '("--engine=fuzz" "--jobs=4" "--actions=1000")
  :remember-value 'exit
  ["Engine"
   ("e" "Engine" "--engine=" :choices ("fuzz" "libafl") :always-read t)]
  [["fuzz"
    ("-j" "Jobs" "--jobs=" :reader transient-read-number-N+)
    ("-s" "Seed" "--seed=" :reader transient-read-number-N0)]
   ["libafl"
    ("-c" "Cores" "--cores=" :reader transient-read-number-N+)
    ("-i" "Initial runs" "--initial=" :reader transient-read-number-N+)
    ("-x" "Extend" "--extend=" :reader transient-read-number-N0)]
   ["Both"
    ("-a" "Actions" "--actions=" :reader transient-read-number-N+)]]
  ["Run"
   ("s" "Start" fuzz-watch--start-run)])

(defun fuzz-watch-stop ()
  "Stop the run started from the status buffer, with its sandboxes.
Signal its whole process group: the runner's background jobs ignore
SIGINT, and each sandbox dies with its parent."
  (interactive)
  (unless (process-live-p fuzz-watch--process)
    (user-error "No run in progress"))
  (signal-process (- (process-id fuzz-watch--process)) 'SIGTERM)
  (message "Stopping the fuzz run"))

(defun fuzz-watch--header-line ()
  "Return the header line: the run state and the main keys."
  (concat (if (process-live-p fuzz-watch--process)
              (propertize "Run in progress — k stops it" 'face 'success)
            (propertize "s starts a run" 'face 'shadow))
          (mapconcat (lambda (key)
                       (concat "   " (propertize (car key) 'face 'help-key-binding)
                               " " (cdr key)))
                     '(("g" . "refresh") ("c" . "uncovered functions") ("?" . "keys"))
                     "")))

(defvar-keymap fuzz-watch-mode-map
  :parent special-mode-map
  "s" #'fuzz-watch-dispatch
  "k" #'fuzz-watch-stop
  "g" #'fuzz-watch--refresh
  "q" #'quit-window
  "c" #'fuzz-watch--show-uncovered
  "?" #'describe-mode)

(define-derived-mode fuzz-watch-mode special-mode "Fuzz Watch"
  "Major mode for monitoring configuration fuzz runs.
On a finding, RET opens its trace at the action that found it and w
copies a replay command.  Click a column heading to sort its table.

\\{fuzz-watch-mode-map}"
  (setq-local truncate-lines t
              header-line-format '(:eval (fuzz-watch--header-line))
              fuzz-watch--tables-start (copy-marker (point-min)))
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
              fuzz-watch--cache (make-hash-table :test #'equal)
              fuzz-watch--runs :none)
        (goto-char (point-min)))
      (fuzz-watch--refresh)
      (unless fuzz-watch--timer
        (setq fuzz-watch--timer (run-with-timer 1 1 #'fuzz-watch--tick buffer))))
    (pop-to-buffer buffer)))

(provide 'fuzz-watch)
;;; fuzz-watch.el ends here
