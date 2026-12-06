;;; typst-tests.el --- Typst with a live tinymist  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup, with tinymist and typstyle on PATH.  Idle timers
;; do not run here, so each test runs its queued steps itself and sends
;; its edits to the server as Eglot's idle timer would.

;;; Code:

(require 'ert)

(defun typst-tests--wait (predicate)
  "Wait up to 30 seconds for PREDICATE to return non-nil, and return it."
  (let ((end (+ (float-time) 30)))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall predicate)))

(defun typst-tests--visit (text)
  "Visit a new Typst file with TEXT, connect it, and return its buffer."
  (let* ((file (expand-file-name "doc.typ" (make-temp-file "typst-tests" t)))
         queued)
    (with-temp-file file (insert text))
    (cl-letf (((symbol-function 'plus-defer-function)
               (lambda (_owner _name function &optional _atomic)
                 (push function queued))))
      (with-current-buffer (find-file-noselect file)
        (mapc #'funcall (reverse queued))
        (should (typst-tests--wait #'eglot-managed-p))
        (with-current-buffer "*Messages*"
          (should-not (string-search "unsupported capability" (buffer-string))))
        (current-buffer)))))

(defun typst-tests--pdf ()
  "Return the PDF file of the current Typst buffer."
  (concat (file-name-sans-extension buffer-file-name) ".pdf"))

(defun typst-tests--done (buffer)
  "Stop BUFFER's server and kill BUFFER and its PDF's buffer."
  (with-current-buffer buffer
    (let ((pdf (get-file-buffer (typst-tests--pdf))))
      (eglot-shutdown (eglot-current-server))
      (when pdf (kill-buffer pdf)))
    (set-buffer-modified-p nil)
    (kill-buffer)))

(ert-deftest typst-mode ()
  "Typst files open in the Tree-sitter mode."
  (with-current-buffer (find-file-noselect (make-temp-file "typst" nil ".typ"))
    (should (eq major-mode 'typst-ts-mode))
    (should (treesit-parser-list nil 'typst))
    ;; As the formatters do.
    (insert "#let f(x) = {\nx\n}\n")
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string) "#let f(x) = {\n  x\n}\n"))
    (set-buffer-modified-p nil)
    (kill-buffer)))

(ert-deftest typst-pdf-as-you-type ()
  "tinymist writes the PDF on an edit, and the preview follows it."
  (let ((buffer (typst-tests--visit "= Title\n\nText.\n")))
    (with-current-buffer buffer
      (let ((pdf (typst-tests--pdf)))
        (should-not (file-exists-p pdf))
        (should-error (typst-ts-preview) :type 'user-error)
        (goto-char (point-max))
        (insert "More text.\n")
        (eglot--signal-textDocument/didChange)
        (should (typst-tests--wait (lambda () (file-exists-p pdf))))
        (delete-other-windows)
        (set-window-buffer nil buffer)
        (typst-ts-preview)
        (should (eq (window-buffer) buffer))
        (let ((view (get-file-buffer pdf)))
          (should (get-buffer-window view))
          (with-current-buffer view
            (should (eq major-mode 'pdf-view-mode))
            (should (equal evil-normal-state-cursor '(nil)))
            (should (= 1 (pdf-cache-number-of-pages))))
          (insert "#pagebreak()\nPage two.\n")
          (eglot--signal-textDocument/didChange)
          (should (typst-tests--wait
                   (lambda () (with-current-buffer view
                                (= 2 (pdf-cache-number-of-pages)))))))))
    (typst-tests--done buffer)))

(ert-deftest typst-server-formats-as-typstyle ()
  "tinymist formats as the typstyle program does."
  (let* ((text "#let f(alpha, beta, gamma, delta, epsilon, zeta, eta, theta, iota, kappa, lambda) = alpha\n")
         (buffer (typst-tests--visit text)))
    (with-current-buffer buffer
      (should (eq apheleia-formatter 'eglot))
      (eglot-format-buffer)
      (should-not (equal (buffer-string) text))
      (should (equal (buffer-string)
                     (with-temp-buffer
                       (insert text)
                       (should (zerop (call-process-region
                                       (point-min) (point-max) "typstyle" t t)))
                       (buffer-string)))))
    (typst-tests--done buffer)))

;;; typst-tests.el ends here
