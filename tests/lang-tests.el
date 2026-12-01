;;; lang-tests.el --- Shared language behaviour  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.

;;; Code:

(require 'ert)
(require 'flymake)
(require 'compile)
(require 'project)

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

;;; lang-tests.el ends here
