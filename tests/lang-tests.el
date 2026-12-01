;;; lang-tests.el --- Shared language behaviour  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.

;;; Code:

(require 'ert)
(require 'flymake)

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

;;;; Connecting in idle time

(defmacro lang-tests--connecting (tools &rest body)
  "Run BODY with TOOLS on PATH and a stub queue and Eglot.
Bind `queued' to deferred work, `started' to `eglot' calls and
`messages' to messages."
  (declare (indent 1))
  `(let ((+lang--attempted nil) queued started messages)
     (require 'eglot)
     (cl-letf (((symbol-function 'executable-find)
                (lambda (name &rest _) (and (member name ,tools) name)))
               ((symbol-function 'plus-defer-function)
                (lambda (_owner _name function &optional _atomic)
                  (push function queued)))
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
