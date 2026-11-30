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

;;; lang-tests.el ends here
