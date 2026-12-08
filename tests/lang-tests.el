;;; lang-tests.el --- Shared language behaviour  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.

;;; Code:

(require 'ert)
(require 'flymake)
(require 'compile)
(require 'project)

(ert-deftest lang-indent-below-unmatched-close-parens ()
  "Indent Lisp below unmatched close parens without changing the line above."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert ")))\n(a\nb)\n")
    (let ((start (save-excursion
                   (goto-char (point-min))
                   (forward-line 1)
                   (point))))
      (indent-region start (point-max))
      (should (equal (buffer-substring-no-properties (point-min) start)
                     ")))\n")))))

(defun lang-tests--backend (report &rest _)
  "Report two diagnostics on line 2 and one on line 3 to REPORT."
  (funcall report
           (list (flymake-make-diagnostic (current-buffer) 16 17 :error "first problem")
                 (flymake-make-diagnostic (current-buffer) 16 17 :warning "second problem")
                 (flymake-make-diagnostic (current-buffer) 31 32 :error "other line"))))

(defun lang-tests--eol-text ()
  "Return the end-of-line diagnostic text of each line, as (LINE . TEXT)."
  (let (texts)
    (dolist (o (overlays-in (point-min) (point-max)) (sort texts #'car-less-than-car))
      (when (overlay-get o 'flymake--eol-overlay)
        (push (cons (line-number-at-pos (overlay-start o))
                    (and (overlay-get o 'display)
                         (string-trim (substring-no-properties (overlay-get o 'display)))))
              texts)))))

(ert-deftest lang-inline-diagnostic-on-current-line ()
  "Only point's line shows text: the most severe message and a count."
  (with-temp-buffer
    (insert "fn main() {\n    let x = 1;\n    let y = 2;\n}\n")
    (prog-mode)
    (setq-local flymake-diagnostic-functions '(lang-tests--backend))
    (flymake-mode 1)
    (flymake-start)
    (goto-char 16)
    (run-hooks 'post-command-hook)
    (should (equal (lang-tests--eol-text)
                   '((2 . "first problem (1 more)") (3 . nil))))
    (goto-char 31)
    (run-hooks 'post-command-hook)
    (should (equal (lang-tests--eol-text)
                   '((2 . nil) (3 . "other line"))))))

(defun lang-tests--two-on-a-line (report &rest _)
  "Report diagnostics on \"one\" and \"two\" in line 1 to REPORT, last first."
  (funcall report
           (list (flymake-make-diagnostic (current-buffer) 5 8 :error "second")
                 (flymake-make-diagnostic (current-buffer) 1 4 :error "first"))))

(ert-deftest lang-inline-diagnostic-survives-deleted-source ()
  "A newline is typed above a line whose diagnostic text was deleted.
Deleting a diagnostic's text deletes its overlay; the line's end-of-line
overlay must not fail on it."
  (with-temp-buffer
    (insert "one two three\nfour\n")
    (prog-mode)
    (setq-local flymake-diagnostic-functions '(lang-tests--two-on-a-line))
    (flymake-mode 1)
    (flymake-start)
    (delete-region 5 8)
    (goto-char (point-min))
    (insert "\n")
    (should (equal (buffer-string) "\none  three\nfour\n"))))

(ert-deftest lang-eglot-skips-unmade-changes ()
  "Eglot sends the real changes around a case change that changed nothing.
`downcase-region' on lower-case text runs `before-change-functions' only."
  (require 'eglot)
  (with-temp-buffer
    (insert "alpha beta\n")
    (setq-local eglot--recent-changes nil)
    (add-hook 'before-change-functions #'eglot--before-change nil t)
    (add-hook 'after-change-functions #'eglot--after-change nil t)
    (let (sent)
      (cl-letf (((symbol-function 'eglot--current-server-or-lose) (lambda () 'server))
                ((symbol-function 'eglot-server-capable) (lambda (&rest _) 2))
                ((symbol-function 'eglot--VersionedTextDocumentIdentifier)
                 (lambda () '(:uri "file:///a" :version 1)))
                ((symbol-function 'jsonrpc--call-deferred) #'ignore)
                ((symbol-function 'jsonrpc-notify)
                 (lambda (_server _method params) (setq sent params))))
        (goto-char (point-min))
        (insert "x")
        (downcase-region 2 7)
        (goto-char (point-max))
        (insert "y")
        (eglot--signal-textDocument/didChange)
        (when eglot--change-idle-timer (cancel-timer eglot--change-idle-timer)))
      (should (json-serialize sent))
      (should (equal (mapcar (lambda (change) (plist-get change :text))
                             (plist-get sent :contentChanges))
                     '("x" "y")))
      (should-not eglot--recent-changes))))

(ert-deftest lang-xref-sorted-by-file-and-line ()
  "References sort by file, then line, then column."
  (require 'xref)
  (let* ((mk (lambda (file line col)
               (xref-make "x" (xref-make-file-location file line col))))
         (items (list (funcall mk "b.rs" 1 0) (funcall mk "a.rs" 30 0)
                      (funcall mk "a.rs" 4 9) (funcall mk "a.rs" 4 2))))
    (should (equal (mapcar (lambda (x) (let ((l (xref-item-location x)))
                                         (list (xref-location-group l) (xref-location-line l)
                                               (xref-file-location-column l))))
                           (sort (copy-sequence items) #'+lang-xref-lessp))
                   '(("a.rs" 4 2) ("a.rs" 4 9) ("a.rs" 30 0) ("b.rs" 1 0))))
    (require 'eglot)
    (should (eq eglot-xref-lessp-function #'+lang-xref-lessp))))

(defvar eglot-inlay-hints-mode)
(ert-deftest lang-hints-refresh-visible-text ()
  "When Eglot starts, text already shown is fontified again for hints."
  (should (memq #'+lang--refresh-visible-hints eglot-managed-mode-hook))
  (with-temp-buffer
    (insert "fn main() {}\n")
    (let ((eglot-inlay-hints-mode t) refreshed)
      (cl-letf (((symbol-function 'get-buffer-window-list) (lambda (&rest _) (list 'w)))
                ((symbol-function 'window-start) (lambda (&rest _) 1))
                ((symbol-function 'window-end) (lambda (&rest _) 5))
                ((symbol-function 'jit-lock-refontify)
                 (lambda (beg end) (push (cons beg end) refreshed))))
        (+lang--refresh-visible-hints))
      (should (equal refreshed '((1 . 5)))))))

(ert-deftest lang-every-tree-sitter-mode-has-a-parser ()
  "Each built-in Tree-sitter mode that replaces a classic mode parses."
  (dolist (mode (seq-uniq (mapcar #'cdr treesit-major-mode-remap-alist)))
    (with-temp-buffer
      (funcall mode)
      (should (equal (list mode (and (treesit-parser-list) t)) (list mode t))))))

(ert-deftest lang-markdown-uses-tree-sitter ()
  "A Markdown file opens in `markdown-ts-mode' and highlights code blocks."
  (let ((file (expand-file-name "README.md" (make-temp-file "lang-md" t))))
    (with-temp-file file (insert "# Title\n\n```rust\nfn f() { let x = 1; }\n```\n"))
    (with-current-buffer (find-file-noselect file)
      (unwind-protect
          (progn
            (should (eq major-mode 'markdown-ts-mode))
            (font-lock-ensure)
            (goto-char (point-min))
            (search-forward "let")
            (should (get-text-property (1- (point)) 'face)))
        (kill-buffer)))))

(ert-deftest lang-compilation-output-is-plain ()
  "Compilation commands are asked for plain output, so `next-error' finds locations."
  (let* ((dir (make-temp-file "lang-compile" t))
         ;; Print colour codes unless NO_COLOR is set, as Cargo does.
         (command (concat "if [ -n \"$NO_COLOR\" ]; then printf 'warning: unused\\n --> src/main.rs:1:17\\n';"
                          " else printf '\\033[33mwarning\\033[0m: unused\\n \\033[94m--> \\033[0msrc/main.rs:1:17\\n'; fi"))
         (buffer (let ((default-directory dir)
                       (shell-file-name "sh"))
                   (compilation-start command))))
    (unwind-protect
        (with-current-buffer buffer
          (while (get-buffer-process buffer) (accept-process-output nil 0.05))
          (compilation--ensure-parse (point-max))
          (goto-char (point-min))
          (compilation-next-error 1)
          (let ((loc (compilation--message->loc
                      (get-text-property (point) 'compilation-message))))
            (should (equal (caar (compilation--loc->file-struct loc)) "src/main.rs"))
            (should (= (compilation--loc->line loc) 1))))
      (kill-buffer buffer))))

(ert-deftest base-dired-revisit-shows-new-files ()
  "Revisiting a directory updates a listing that changed on disk."
  (let* ((dir (file-name-as-directory (make-temp-file "base-dired" t)))
         (buffer (dired-noselect dir)))
    (unwind-protect
        (progn
          ;; Directory times have one-second resolution on some systems.
          (sleep-for 1.1)
          (with-temp-file (expand-file-name "made-outside.txt" dir))
          (with-current-buffer (dired-noselect dir)
            (goto-char (point-min))
            (should (search-forward "made-outside.txt" nil t))))
      (kill-buffer buffer))))

(ert-deftest base-undo-keeps-many-block-edits ()
  "Garbage collection keeps the undo history of 400 block edits."
  (with-temp-buffer
    (buffer-enable-undo)
    (dotimes (i 10000) (insert (format "line %d of a moderately long buffer\n" i)))
    (undo-boundary)
    (setq buffer-undo-list nil)
    (let ((original (buffer-string)))
      (dotimes (i 400)
        (goto-char (point-min))
        (forward-line (* i 20))
        (let ((start (point)))
          (forward-line 20)
          (upcase-region start (point)))
        (undo-boundary)
        (garbage-collect))
      (undo-start)
      (condition-case nil (while t (undo-more 1)) (user-error nil) (error nil))
      (should (equal (buffer-string) original)))))

(ert-deftest base-indent-with-spaces ()
  "Indenting Lisp inserts spaces; Makefiles keep tabs."
  (with-temp-buffer
    (insert "(defun f ()\n(let ((x 1))\n(if x\n(progn\n(message \"deep\")))))\n")
    (emacs-lisp-mode)
    (indent-region (point-min) (point-max))
    (should-not (string-search "\t" (buffer-string))))
  (with-temp-buffer
    (makefile-mode)
    (should indent-tabs-mode)))

(ert-deftest base-auto-save-data-does-not-pause ()
  "Opening a file with newer auto-save data reports it without a pause."
  (let* ((file (expand-file-name "x.txt" (make-temp-file "base-auto-save" t)))
         messages)
    (with-temp-file file (insert "saved\n"))
    (with-current-buffer (find-file-noselect file)
      ;; A daemon started for a check may not auto-save by default.
      (auto-save-mode 1)
      (insert "unsaved ")
      (do-auto-save t)
      (should (file-exists-p buffer-auto-save-file-name))
      (set-buffer-modified-p nil)
      (kill-buffer))
    ;; `after-find-file' warns only in interactive sessions.
    (let ((start (float-time)) (noninteractive nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (when format (push (apply #'format-message format args) messages)))))
        (kill-buffer (find-file-noselect file)))
      (should (< (- (float-time) start) 0.1)))
    (should (seq-find (lambda (m) (string-match-p "auto save data" m)) messages))))

(ert-deftest base-jujutsu-repository-is-a-project ()
  "A directory with only .jj is a project root."
  (let ((root (file-name-as-directory (make-temp-file "base-jj" t))))
    (make-directory (expand-file-name ".jj/repo" root) t)
    (make-directory (expand-file-name "src/deep" root) t)
    (let ((default-directory (expand-file-name "src/deep/" root)))
      (should (equal (expand-file-name (project-root (project-current))) root)))))

;;;; Connecting in idle time

(defmacro lang-tests--connecting (tools &rest body)
  "Run BODY with TOOLS on PATH and a stub queue and Eglot.
Bind `queued' to the deferred work of `+lang', `started' to `eglot'
calls and `messages' to messages.  Other modules' deferred work, such
as loading Magit for a file in a Git repository, does not run."
  (declare (indent 1))
  `(let ((+lang--attempted nil) queued started messages)
     (require 'eglot)
     (cl-letf (((symbol-function 'executable-find)
                (lambda (name &rest _) (and (member name ,tools) name)))
               ((symbol-function 'plus-defer-function)
                (lambda (owner _name function &optional _atomic)
                  (when (eq owner '+lang)
                    (push function queued))))
               ((symbol-function 'eglot)
                (lambda (modes _project _class contact ids &rest _)
                  (push (list modes contact ids) started)))
               ((symbol-function 'message)
                (lambda (format &rest args)
                  (push (apply #'format-message format args) messages))))
       ,@body)))

(defun lang-tests--visit (name)
  "Visit a new file NAME in a temporary project and return its buffer."
  (let ((dir (make-temp-file "lang-tests" t)))
    (with-temp-file (expand-file-name ".git" dir))
    (find-file-noselect (expand-file-name name dir))))

(defun lang-tests--run (queued)
  "Run the QUEUED steps, oldest first."
  (mapc #'funcall (reverse queued)))

(ert-deftest lang-connect-first-server-on-path ()
  "A Nix file connects in idle time to the first server on PATH."
  (lang-tests--connecting '("nixd")
    (let ((buffer (lang-tests--visit "default.nix")))
      (should (eq (buffer-local-value 'major-mode buffer) 'nix-ts-mode))
      (should-not started)
      (lang-tests--run queued)
      (should (equal started '(((nix-ts-mode) ("nixd") ("nix")))))
      (kill-buffer buffer))))

(ert-deftest lang-connect-reports-missing-server-once ()
  "Without a server, a project reports once and starts nothing."
  (lang-tests--connecting nil
    (let* ((a (lang-tests--visit "a.nix"))
           (b (with-current-buffer a
                (find-file-noselect (expand-file-name "b.nix")))))
      (lang-tests--run queued)
      (should-not started)
      (should (= 1 (seq-count (lambda (m) (string-match-p "no nil or nixd on PATH" m))
                              messages)))
      (mapc #'kill-buffer (list a b)))))

(ert-deftest lang-connect-waits-for-direnv ()
  "The connection waits until direnv has loaded the environment."
  (lang-tests--connecting '("nil")
    (let ((buffer (lang-tests--visit "default.nix")) timers)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (_secs _repeat function &rest args)
                   (push (cons function args) timers))))
        (with-current-buffer buffer (setq-local envrc--running t))
        (lang-tests--run queued)
        (should-not started)
        (should (= 1 (length timers)))
        (with-current-buffer buffer (setq-local envrc--running nil))
        (setq queued nil)
        (apply (caar timers) (cdar timers))
        (lang-tests--run queued)
        (should (equal (caar started) '(nix-ts-mode))))
      (kill-buffer buffer))))

(ert-deftest lang-lean-connects-only-in-lake-packages ()
  "A Lean file connects to `lake serve' only in a Lake package."
  (lang-tests--connecting '("lake")
    (let ((loose (lang-tests--visit "Loose.lean")))
      (should (eq (buffer-local-value 'major-mode loose) 'nael-mode))
      (lang-tests--run queued)
      (should-not started)
      (setq queued nil)
      (let* ((dir (make-temp-file "lake" t))
             (_ (with-temp-file (expand-file-name "lakefile.toml" dir)))
             (file (expand-file-name "Main.lean" dir))
             (buffer (find-file-noselect file)))
        (lang-tests--run queued)
        (should (equal started '(((nael-mode) ("lake" "serve") ("lean4")))))
        (with-current-buffer buffer
          (should (equal (expand-file-name (project-root (project-current)))
                         (file-name-as-directory dir))))
        (mapc #'kill-buffer (list loose buffer))))))

;;;; Checking

(ert-deftest lang-check-editable-files-with-a-checker ()
  "Flymake starts in idle time only in an editable file whose mode has a checker."
  (lang-tests--connecting nil
    (let* ((lisp (lang-tests--visit "a.el"))
           (gone (lang-tests--visit "b.el"))
           (off (lang-tests--visit "d.el"))
           (changed (lang-tests--visit "e.el"))
           (text (lang-tests--visit "a.txt"))
           (store (find-file-noselect (locate-library "plus.el")))
           (locked (let ((file (expand-file-name "c.el" (make-temp-file "lang-tests" t))))
                     (with-temp-file file)
                     (set-file-modes file #o444)
                     (find-file-noselect file))))
      (should (= 4 (length queued)))
      (with-current-buffer changed (text-mode))
      ;; As Magit's view of an old revision does after its mode hooks.
      (with-current-buffer gone (setq buffer-file-name nil))
      ;; As .dir-locals.el or the user may do before the step runs.
      (with-current-buffer off (flymake-mode -1))
      (lang-tests--run queued)
      (should (buffer-local-value 'flymake-mode lisp))
      (dolist (buffer (list gone off changed text store locked))
        (should-not (buffer-local-value 'flymake-mode buffer)))
      (with-current-buffer gone (set-buffer-modified-p nil))
      (mapc #'kill-buffer (list lisp gone off changed text store locked)))))

(defun lang-tests--yaml-report (output &optional status text)
  "Check TEXT with a yamllint that prints OUTPUT and exits with STATUS,
or is killed if STATUS is `killed'.
Return the reports, each as a list of (LINE TYPE MESSAGE), or the
symbol `panic'."
  (let* ((bin (make-temp-file "lang-yamllint" t))
         (script (expand-file-name "yamllint" bin))
         (exec-path (cons bin exec-path))
         reports)
    (with-temp-file script
      (insert "#!/bin/sh\ncat >/dev/null\nprintf '%s' " (shell-quote-argument output)
              (if (eq status 'killed) "\nkill -9 $$\n" (format "\nexit %d\n" (or status 1)))))
    (set-file-modes script #o755)
    (with-temp-buffer
      (insert (or text "a: 1\nb: 2\nc: 3\n"))
      (yaml-ts-mode)
      (should (memq #'+lang-yaml-flymake flymake-diagnostic-functions))
      (+lang-yaml-flymake
       (lambda (diagnostics &rest _)
         (push (if (eq diagnostics :panic)
                   'panic
                 (mapcar (lambda (d)
                           (list (with-current-buffer (flymake-diagnostic-buffer d)
                                   (line-number-at-pos (flymake-diagnostic-beg d)))
                                 (flymake-diagnostic-type d)
                                 (flymake-diagnostic-text d '(message))))
                         diagnostics))
               reports)))
      (lang-tests--wait (lambda () reports)))
    reports))

(ert-deftest lang-yaml-checker-reports-once ()
  "The YAML checker reports once with every problem, or once with none.
A failed yamllint is a failure, not a clean file."
  (should (equal (lang-tests--yaml-report
                  (concat "stdin:3:1: [error] three (z)\n"
                          "stdin:1:1: [error] one (x)\n"
                          "stdin:2:3: [warning] two (y)\n"))
                 '(((1 :error "one (x)") (2 :warning "two (y)") (3 :error "three (z)")))))
  (should (equal (lang-tests--yaml-report "" 0) '(nil)))
  (dolist (status '(1 255))
    (should (equal (lang-tests--yaml-report "invalid config" status)
                   '(((1 :error "yamllint failed: invalid config"))))))
  (should (equal (lang-tests--yaml-report "" 'killed)
                 '(((1 :error "yamllint failed: ")))))
  ;; A problem past the last character still covers one.
  (let ((report (car (lang-tests--yaml-report "stdin:2:1: [error] syntax error (syntax)\n"
                                               1 "a: [1, 2\n"))))
    (should (equal (mapcar #'car report) '(1)))))

(ert-deftest lang-yaml-checker-many-problems ()
  "A problem on each of 20,000 lines is read in well under a second."
  (let* ((bin (make-temp-file "lang-yamllint" t))
         (output (expand-file-name "out" bin))
         (script (expand-file-name "yamllint" bin))
         (exec-path (cons bin exec-path))
         count start)
    (with-temp-file output
      (dotimes (i 20000) (insert (format "stdin:%d:1: [warning] long (line-length)\n" (1+ i)))))
    (with-temp-file script
      (insert "#!/bin/sh\ncat >/dev/null\ncat " (shell-quote-argument output) "\nexit 1\n"))
    (set-file-modes script #o755)
    (with-temp-buffer
      (dotimes (i 20000) (insert (format "k%d: v\n" i)))
      (yaml-ts-mode)
      (setq start (float-time))
      (+lang-yaml-flymake (lambda (diagnostics &rest _) (setq count (length diagnostics))))
      (lang-tests--wait (lambda () count)))
    (should (= count 20000))
    (should (< (- (float-time) start) 1.0))))

(ert-deftest lang-html-has-no-tidy-checker ()
  "HTML buffers do not run tidy, which rejects valid modern HTML."
  (with-temp-buffer
    (mhtml-ts-mode)
    (should-not (memq #'mhtml-ts-mode-flymake-mhtml flymake-diagnostic-functions))))

(defun lang-tests--overlay-backend (report &rest _)
  "Report one diagnostic on the first character to REPORT."
  (funcall report (list (flymake-make-diagnostic (current-buffer) 1 2 :warning "old"))))

(ert-deftest lang-check-mode-change-clears-diagnostics ()
  "A new major mode, as on a revert, leaves no diagnostic overlays behind."
  (with-temp-buffer
    (insert "text\n")
    (prog-mode)
    (setq-local flymake-diagnostic-functions '(lang-tests--overlay-backend))
    (flymake-mode 1)
    (flymake-start)
    (should (flymake--really-all-overlays))
    (prog-mode)
    (should-not (flymake--really-all-overlays))))

;;;; Formatting

(defun lang-tests--wait (condition)
  "Wait up to 10 s for CONDITION to return non-nil, and return its value."
  (let ((deadline (+ (float-time) 10)) value)
    (while (and (not (setq value (funcall condition))) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    value))

(ert-deftest lang-format-on-save ()
  "Saving formats the file after the write and writes it again."
  (let* ((file (expand-file-name "a.txt" (make-temp-file "lang-format" t)))
         (buffer (progn (with-temp-file file (insert "one\n"))
                        (find-file-noselect file))))
    (with-current-buffer buffer
      (should apheleia-mode)
      (require 'apheleia)
      (add-to-list 'apheleia-formatters '(lang-tests-upcase "tr" "a-z" "A-Z"))
      (setq-local apheleia-formatter 'lang-tests-upcase)
      (goto-char (point-max))
      (insert "two\n")
      (save-buffer)
      (should (lang-tests--wait
               (lambda () (and (not (buffer-modified-p))
                               (equal (with-temp-buffer (insert-file-contents file)
                                                        (buffer-string))
                                      "ONE\nTWO\n")))))
      (kill-buffer))))

(ert-deftest lang-format-leaves-lisp-alone ()
  "Formatters that are Emacs functions depend on the session, so no mode uses them."
  (require 'apheleia)
  (dolist (mode '(emacs-lisp-mode lisp-mode bibtex-mode))
    (with-temp-buffer
      (funcall mode)
      (should-not (apheleia--get-formatters))))
  (with-temp-buffer
    (python-ts-mode)
    (should (apheleia--get-formatters))))

(ert-deftest lang-format-web-templates ()
  "Modes with extra parent modes get their own formatter, not a parent's."
  (require 'apheleia)
  (pcase-dolist (`(,mode ,formatter) '((mhtml-ts-mode prettier-html)
                                       (heex-ts-mode mix-format)
                                       (less-css-mode prettier-less)
                                       (css-ts-mode prettier-css)))
    (with-temp-buffer
      (funcall mode)
      (should (equal (list mode (apheleia--get-formatters)) (list mode (list formatter)))))))

(ert-deftest lang-format-skips-wrapped-missing-program ()
  "A formatter behind a wrapper script is skipped when its program is missing."
  (require 'apheleia)
  (with-temp-buffer
    (elixir-ts-mode)
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should (apheleia--disallowed-p)))
    (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) name)))
      (should-not (apheleia--disallowed-p)))))

(ert-deftest lang-format-keeps-project-indent ()
  "Prettier gets no indent width from Emacs, so the project's settings apply."
  (require 'apheleia)
  (with-temp-buffer
    (js-ts-mode)
    (should-not (seq-find (lambda (arg) (equal arg "--tab-width"))
                          (flatten-tree
                           (mapcar (lambda (arg) (if (consp arg) (eval arg t) arg))
                                   (alist-get 'prettier-javascript apheleia-formatters)))))))

(ert-deftest lang-format-error-does-not-stop-saves ()
  "An unknown formatter is a message, and the other buffers still save."
  (let* ((dir (make-temp-file "lang-format" t))
         (a (find-file-noselect (expand-file-name "a.txt" dir)))
         (b (find-file-noselect (expand-file-name "b.txt" dir))))
    (with-current-buffer a
      (setq-local apheleia-formatter 'lang-tests-no-such-formatter)
      (insert "a\n"))
    (with-current-buffer b (insert "b\n"))
    (save-some-buffers t (lambda () (memq (current-buffer) (list a b))))
    (should-not (buffer-modified-p a))
    (should-not (buffer-modified-p b))
    (mapc #'kill-buffer (list a b))))

(ert-deftest lang-format-off-from-dir-locals ()
  "`apheleia-inhibit' in .dir-locals.el turns formatting off."
  (let ((dir (make-temp-file "lang-format" t)))
    (with-temp-file (expand-file-name ".dir-locals.el" dir)
      (insert "((nil . ((apheleia-inhibit . t))))\n"))
    (with-current-buffer (find-file-noselect (expand-file-name "a.el" dir))
      (should-not apheleia-mode)
      (kill-buffer))))

(ert-deftest lang-format-prefers-server ()
  "A server that can format replaces the mode's formatter once it manages the buffer.
It stays when the server stops.  A formatter chosen in .dir-locals.el stays."
  (require 'eglot)
  (dolist (case '((nil nil eglot) (black nil black) (nil t nil)))
    (pcase-let ((`(,chosen ,incapable ,expected) case))
      (with-temp-buffer
        (when chosen (setq-local apheleia-formatter chosen))
        (cl-letf (((symbol-function 'eglot-managed-p) #'always)
                  ((symbol-function 'eglot-server-capable) (lambda (&rest _) (not incapable))))
          (+lang--prefer-server-formatter))
        (should (eq apheleia-formatter expected))
        (cl-letf (((symbol-function 'eglot-managed-p) #'ignore))
          (+lang--prefer-server-formatter))
        (should (eq apheleia-formatter expected))))))

(defmacro lang-tests--server-formatting (reply &rest body)
  "Run BODY with a stub server that calls the function named by REPLY.
REPLY is :success-fn, :error-fn or :timeout-fn; the stub passes it
`answer'.  Bind `messages' to the messages."
  (declare (indent 1))
  `(let (messages answer)
     (require 'eglot)
     (cl-letf (((symbol-function 'eglot-current-server) (lambda () 'server))
               ((symbol-function 'eglot--signal-textDocument/didChange) #'ignore)
               ((symbol-function 'jsonrpc-async-request)
                (lambda (_server method _params &rest args)
                  (should (eq method :textDocument/formatting))
                  (if (eq ,reply :timeout-fn)
                      (funcall (plist-get args ,reply))
                    (funcall (plist-get args ,reply) answer))))
               ((symbol-function 'message)
                (lambda (format &rest args)
                  (push (apply #'format-message format args) messages))))
       ,@body)))

(defun lang-tests--format-with-server (text)
  "Format TEXT with `+lang-format-with-server'; return (RESULT ERROR)."
  (let ((buffer (generate-new-buffer " lang-format"))
        (scratch (generate-new-buffer " lang-format-scratch"))
        result)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert text)
            (setq buffer-file-name (expand-file-name "a.rs" temporary-file-directory)))
          (with-current-buffer scratch (insert text))
          (+lang-format-with-server
           :buffer buffer :scratch scratch
           :callback (lambda (&optional err)
                       (setq result (list (with-current-buffer scratch (buffer-string)) err))))
          result)
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (mapc #'kill-buffer (list buffer scratch)))))

(ert-deftest lang-format-with-server-applies-edits ()
  "Server edits apply in UTF-16 columns, and inserts at one place keep their order."
  (lang-tests--server-formatting :success-fn
    (setq answer
          (vector '(:range (:start (:line 0 :character 3) :end (:line 0 :character 4))
                   :newText " = ")
                  '(:range (:start (:line 1 :character 0) :end (:line 1 :character 0))
                   :newText "a")
                  '(:range (:start (:line 1 :character 0) :end (:line 1 :character 0))
                   :newText "b")))
    (should (equal (lang-tests--format-with-server "😀x=1\nc\n")
                   '("😀x = 1\nabc\n" nil)))
    (should-not messages)))

(ert-deftest lang-format-with-server-edge-positions ()
  "A position past the last line is the end, and an insertion precedes a
replacement at the same place."
  (lang-tests--server-formatting :success-fn
    (setq answer
          (vector '(:range (:start (:line 2 :character 0) :end (:line 2 :character 0))
                   :newText "\n")))
    (should (equal (car (lang-tests--format-with-server "key: a\nother: b"))
                   "key: a\nother: b\n"))
    (setq answer
          (vector '(:range (:start (:line 0 :character 0) :end (:line 0 :character 3))
                   :newText "XYZ")
                  '(:range (:start (:line 0 :character 0) :end (:line 0 :character 0))
                   :newText "<")))
    (should (equal (car (lang-tests--format-with-server "abcdef\n"))
                   "<XYZdef\n"))))

(ert-deftest lang-format-with-server-many-edits ()
  "An edit on each of 10,000 lines applies in far less than a second."
  (lang-tests--server-formatting :success-fn
    (setq answer (vconcat (mapcar (lambda (line)
                                    (list :range (list :start (list :line line :character 0)
                                                       :end (list :line line :character 4))
                                          :newText "  "))
                                  (number-sequence 0 9999))))
    (let* ((text (with-temp-buffer
                   (dotimes (i 10000) (insert (format "    line %d\n" i)))
                   (buffer-string)))
           (start (float-time))
           (result (lang-tests--format-with-server text)))
      (should (< (- (float-time) start) 0.5))
      (should (equal (car result) (replace-regexp-in-string "^    " "  " text))))))

(ert-deftest lang-format-with-server-runs-first ()
  "Server edits fit the buffer, so the server refuses text another formatter changed."
  (lang-tests--server-formatting :success-fn
    (let ((buffer (generate-new-buffer " lang-format"))
          (scratch (generate-new-buffer " lang-format-scratch"))
          result)
      (with-current-buffer buffer (insert "x\n"))
      (with-current-buffer scratch (insert "X\n"))
      (+lang-format-with-server :buffer buffer :scratch scratch
                                :callback (lambda (&optional err) (setq result err)))
      (should (equal result '(error . "Another formatter ran first")))
      (mapc #'kill-buffer (list buffer scratch)))))

(ert-deftest lang-format-with-server-reports-failure ()
  "A failed or unanswered request is a message and an error for Apheleia."
  (lang-tests--server-formatting :error-fn
    (setq answer '(:code -32603 :message "Failed to spawn rustfmt"))
    (should (equal (lang-tests--format-with-server "x\n")
                   '("x\n" (error . "Failed to spawn rustfmt"))))
    (should (equal messages '("eglot: not formatted: Failed to spawn rustfmt"))))
  (lang-tests--server-formatting :timeout-fn
    (should (equal (cadr (lang-tests--format-with-server "x\n"))
                   '(error . "the server did not answer")))))

;;;; Nix and Lean

(ert-deftest lang-nix-highlighting ()
  "Bindings and control flow use their role faces."
  (with-temp-buffer
    (insert "{ pkgs, ... }@args: let x = 1; in if x then assert true; x else 2\n")
    (nix-ts-mode)
    (font-lock-ensure)
    (cl-flet ((face (text) (goto-char (point-min)) (search-forward text)
                (get-text-property (1- (point)) 'face)))
      (should (eq (face "pkgs") 'colour-binding))
      (should (eq (face "@args") 'colour-binding))
      (should (eq (face "x") 'colour-binding))
      (should (eq (face "if") 'colour-control-structure))
      (should (eq (face "assert") 'colour-control-transfer)))))

(ert-deftest lang-nix-server-does-not-format ()
  "Nix keeps the mode's formatter after a server connects; .dir-locals.el may choose."
  (require 'eglot)
  (require 'apheleia)
  (let ((dir (make-temp-file "lang-nix" t)))
    (with-current-buffer (find-file-noselect (expand-file-name "a.nix" dir))
      (cl-letf (((symbol-function 'eglot-managed-p) #'always)
                ((symbol-function 'eglot-server-capable) #'always))
        (+lang--prefer-server-formatter))
      (should-not apheleia-formatter)
      (should (equal (apheleia--get-formatters) '(nix)))
      (kill-buffer))
    (with-temp-file (expand-file-name ".dir-locals.el" dir)
      (insert "((nix-ts-mode . ((apheleia-formatter . alejandra))))\n"))
    (let ((file (expand-file-name "b.nix" dir)))
      (with-temp-file file (insert "{a=1;}\n"))
      (with-current-buffer (find-file-noselect file)
        (should (eq apheleia-formatter 'alejandra))
        (should (assq 'alejandra apheleia-formatters))
        (kill-buffer)))))

(ert-deftest lang-nix-formatter-follows-path ()
  "Nix files use nixfmt or alejandra, whichever comes first on PATH."
  (let* ((root (file-name-as-directory (make-temp-file "lang-nix-path" t)))
         (first (expand-file-name "first" root))
         (second (expand-file-name "second" root))
         (default-directory root))
    (make-directory first)
    (make-directory second)
    (cl-flet ((add (dir program)
                (let ((file (expand-file-name program dir)))
                  (with-temp-file file)
                  (set-file-modes file #o755))))
      (let ((exec-path (list first second)))
        (should (equal (+lang--nix-formatter-command) '("nixfmt")))
        (add second "nixfmt")
        (add first "alejandra")
        (should (equal (+lang--nix-formatter-command) '("alejandra" "--quiet" "-")))
        (add first "nixfmt")
        (should (equal (+lang--nix-formatter-command) '("nixfmt")))))))

(ert-deftest lang-alejandra-finds-project-config ()
  "alejandra gets the nearest alejandra.toml, also from a subdirectory."
  (let* ((root (file-name-as-directory (make-temp-file "lang-alejandra" t)))
         (default-directory (expand-file-name "sub/" root)))
    (make-directory default-directory)
    (should-not (+lang--alejandra-config))
    (with-temp-file (expand-file-name "alejandra.toml" root))
    (should (equal (+lang--alejandra-config)
                   (list "--experimental-config" (expand-file-name "alejandra.toml" root))))))

(ert-deftest lang-format-choice-is-safe-before-apheleia-loads ()
  "A formatter chosen in .dir-locals.el is safe before Apheleia loads."
  (should (safe-local-variable-p 'apheleia-formatter 'alejandra))
  (should (safe-local-variable-p 'apheleia-formatter '(eglot alejandra)))
  (should-not (safe-local-variable-p 'apheleia-formatter "alejandra")))

(ert-deftest lang-lean-abbrev-input ()
  "Typing \\a and a space in a Lean buffer inserts alpha."
  (with-temp-buffer
    (nael-mode)
    (should abbrev-mode)
    (dolist (char (string-to-list "\\a "))
      (let ((last-command-event char))
        (self-insert-command 1)))
    (should (equal (buffer-string) "α "))))

(ert-deftest lang-direnv-in-background ()
  "direnv runs in the background for every buffer, when it is on PATH."
  (should envrc-global-mode)
  (should (eq envrc-async t))
  (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "direnv")))
    (with-temp-buffer
      (text-mode)
      (should envrc-mode))))

;;; lang-tests.el ends here
