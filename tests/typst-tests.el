;;; typst-tests.el --- Typst with a live tinymist  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup, in a graphical frame, with tinymist and typstyle
;; on PATH.  The command loop does not run here, so idle timers do not
;; either: each test runs its queued steps itself and sends its edits
;; to the server as Eglot's idle timer would.

;;; Code:

(require 'ert)
;; A graphical frame keeps ERT's report in *Messages*; print it.
(add-hook 'kill-emacs-hook
          (lambda ()
            (with-current-buffer "*Messages*"
              (princ (buffer-string) #'external-debugging-output))))

(defun typst-tests--wait (predicate &optional seconds)
  "Wait up to SECONDS, or 30, for PREDICATE to return non-nil, and return it.
Redisplay and handle events meanwhile, as the command loop would;
file notifications, which revert a PDF, arrive as events."
  (let ((end (+ (float-time) (or seconds 30)))
        (noninteractive nil))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (sit-for 0.05))
    (funcall predicate)))

(defun typst-tests--visit (text &optional file)
  "Visit FILE, a new Typst file with TEXT, connect it, and return its buffer.
FILE defaults to doc.typ in a new directory."
  (let ((file (or file (expand-file-name "doc.typ" (make-temp-file "typst-tests" t))))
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

(defun typst-tests--select (buffer)
  "Show BUFFER alone in the selected window, as a command would.
Redisplay runs the window hooks, and nothing redisplays here before
the test types, so call the hook function as redisplay would."
  (delete-other-windows)
  (set-window-buffer nil buffer)
  (with-current-buffer buffer
    (should (memq #'+typst--focus window-buffer-change-functions))
    (should (memq #'+typst--focus window-selection-change-functions)))
  (+typst--focus (selected-window)))

(defun typst-tests--pdf ()
  "Return the PDF file of the current Typst buffer."
  (concat (file-name-sans-extension buffer-file-name) ".pdf"))

(defun typst-tests--done (&rest buffers)
  "Stop the server of BUFFERS and kill them and their PDFs' buffers."
  (with-current-buffer (car buffers)
    (eglot-shutdown (eglot-current-server)))
  (dolist (buffer buffers)
    (with-current-buffer buffer
      (when-let* ((pdf (get-file-buffer (typst-tests--pdf))))
        (kill-buffer pdf))
      (set-buffer-modified-p nil)
      (kill-buffer))))

(ert-deftest typst-mode ()
  "Typst files open in the Tree-sitter mode."
  (with-current-buffer (find-file-noselect (make-temp-file "typst" nil ".typ"))
    (should (eq major-mode 'typst-ts-mode))
    (should (treesit-parser-list nil 'typst))
    ;; Its newline rule for pairs stays in its own buffers.
    (should electric-pair-mode)
    (should (memq #'typst-ts-electric-pair-open-newline-between-pairs-psif
                  post-self-insert-hook))
    (should-not (memq #'typst-ts-electric-pair-open-newline-between-pairs-psif
                      (default-value 'post-self-insert-hook)))
    ;; As the formatters do.
    (insert "#let f(x) = {\nx\n}\n")
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string) "#let f(x) = {\n  x\n}\n"))
    (set-buffer-modified-p nil)
    (kill-buffer)))

(ert-deftest typst-preview ()
  "The preview key exports an unedited document and shows its PDF beside it.
The PDF then follows each export as you type, and a window that shows
it again stays on a page that exists.  A large PDF opens without a
question."
  (let ((buffer (typst-tests--visit "= Title\n\nText.\n"))
        (threshold large-file-warning-threshold))
    (setq large-file-warning-threshold 1)
    (unwind-protect
        (with-current-buffer buffer
          (let ((pdf (typst-tests--pdf)))
            (should-not (file-exists-p pdf))
            (typst-tests--select buffer)
            (should (eq (key-binding (kbd "C-c C-p")) #'+typst-preview))
            (call-interactively #'+typst-preview)
            (should (typst-tests--wait (lambda () (get-file-buffer pdf))))
            (should (eq (window-buffer) buffer))
            (let* ((view (get-file-buffer pdf))
                   (window (get-buffer-window view)))
              (should window)
              (with-current-buffer view
                (should (eq major-mode 'pdf-view-mode))
                (should (equal evil-normal-state-cursor '(nil)))
                (should +pdf--watch)
                ;; The idle prefetch can run while PDF Tools sets up a new
                ;; window, before it has a page, as on a first display
                ;; while Emacs is busy; it then does nothing.
                (should pdf-cache-prefetch-minor-mode)
                (let ((prefetch (lambda (winprops)
                                  (with-selected-window (car winprops)
                                    (pdf-cache--prefetch-start view)))))
                  (advice-add 'pdf-view-new-window-function :before prefetch)
                  (unwind-protect
                      (let ((new (split-window window)))
                        (set-window-buffer new view)
                        (image-mode-winprops new)
                        (delete-window new))
                    (advice-remove 'pdf-view-new-window-function prefetch)))
                (should (= 1 (pdf-cache-number-of-pages))))
              (goto-char (point-max))
              (insert "#pagebreak()\nPage two.\n")
              (eglot--signal-textDocument/didChange)
              (should (typst-tests--wait
                       (lambda () (with-current-buffer view
                                    (= 2 (pdf-cache-number-of-pages))))))
              (with-current-buffer view
                (pdf-view-goto-page 2 window))
              ;; As after a tab or window configuration hides the PDF's
              ;; window, then brings it back.
              (let ((configuration (current-window-configuration)))
                (delete-window window)
              (search-backward "#pagebreak")
              (delete-region (point) (point-max))
              (eglot--signal-textDocument/didChange)
              (should (typst-tests--wait
                       (lambda () (with-current-buffer view
                                    (= 1 (pdf-cache-number-of-pages))))
                       ;; A change soon after another shows at once.
                       1))
                (set-window-configuration configuration))
              (with-current-buffer view
                (should (= 1 (pdf-view-current-page window))))
              ;; It still follows the file, at once, after the file is
              ;; deleted, as by a clean, and written again.
              (delete-file pdf)
              (dolist (pages '(2 3))
                (insert "#pagebreak()\nMore.\n")
                (eglot--signal-textDocument/didChange)
                (should (typst-tests--wait
                         (lambda () (with-current-buffer view
                                      (= pages (pdf-cache-number-of-pages))))
                         1)))
              ;; It keeps unsaved changes, such as annotations.
              (with-current-buffer view (set-buffer-modified-p t))
              (insert "#pagebreak()\nMore.\n")
              (eglot--signal-textDocument/didChange)
              (typst-tests--wait #'ignore 1)
              (with-current-buffer view
                (should (buffer-modified-p))
                (should (= 3 (pdf-cache-number-of-pages)))
                (set-buffer-modified-p nil)))))
      (setq large-file-warning-threshold threshold)
      (typst-tests--done buffer))))

(ert-deftest typst-export-follows-selection ()
  "Typing exports the selected document, not the last one opened."
  (let* ((dir (make-temp-file "typst-tests" t))
         (a (typst-tests--visit "= A\n" (expand-file-name "a.typ" dir)))
         (b (typst-tests--visit "= B\n" (expand-file-name "b.typ" dir))))
    (typst-tests--select a)
    (with-current-buffer a
      (goto-char (point-max))
      (insert "Text.\n")
      (eglot--signal-textDocument/didChange)
      (should (typst-tests--wait (lambda () (file-exists-p (typst-tests--pdf))))))
    (with-current-buffer b
      (should-not (file-exists-p (typst-tests--pdf))))
    (typst-tests--done a b)))

(ert-deftest typst-preview-where-tinymist-writes ()
  "The preview shows the PDF that tinymist wrote, wherever its settings put it.
It shows the PDF beside the window it ran in, even if another window
is selected when the PDF is ready."
  (let ((dir (make-temp-file "typst-tests" t)))
    (with-temp-file (expand-file-name ".dir-locals.el" dir)
      (prin1 '((nil . ((eglot-workspace-configuration
                        . (:tinymist (:exportPdf "onType" :outputPath "$root/out/$name"))))))
             (current-buffer)))
    (let ((buffer (typst-tests--visit "= Title\n" (expand-file-name "doc.typ" dir)))
          (pdf (expand-file-name "out/doc.pdf" dir)))
      (typst-tests--select buffer)
      (set-window-buffer (split-window-right) (get-buffer-create "*notes*"))
      (with-current-buffer buffer (call-interactively #'+typst-preview))
      (other-window 1)
      (should (typst-tests--wait (lambda () (get-file-buffer pdf))))
      (should (get-buffer-window buffer))
      (should (get-buffer-window (get-file-buffer pdf)))
      (kill-buffer (get-file-buffer pdf))
      (typst-tests--done buffer))))

(ert-deftest typst-preview-refusals ()
  "The preview says why it shows no PDF."
  (let ((buffer (typst-tests--visit "#let x = (\n")))
    (with-current-buffer buffer
      (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
        (should-error (+typst-preview) :type 'user-error))
      (call-interactively #'+typst-preview)
      (should (typst-tests--wait
               (lambda () (with-current-buffer "*Messages*"
                            (string-search "tinymist exported no PDF" (buffer-string)))))))
    (typst-tests--done buffer)))

(ert-deftest typst-export-after-revert ()
  "A selected document whose file is read again, as after a checkout, exports."
  (let* ((buffer (typst-tests--visit "= Title\n"))
         (pdf (with-current-buffer buffer (typst-tests--pdf))))
    (typst-tests--select buffer)
    (with-current-buffer buffer
      (should-not (file-exists-p pdf))
      (write-region "= Another title\n" nil buffer-file-name)
      (revert-buffer t t))
    (should (typst-tests--wait (lambda () (file-exists-p pdf))))
    (typst-tests--done buffer)))

(ert-deftest typst-file-names ()
  "tinymist gets a document's true file name, through any symbolic link.
Its PDF, opened through the link, follows each export at once.  A
buffer without a file has no name to give."
  (let* ((dir (make-temp-file "typst-tests" t))
         (real (expand-file-name "real" dir))
         (link (expand-file-name "link" dir)))
    (make-directory real)
    (make-symbolic-link real link)
    (let ((buffer (typst-tests--visit "= Title\n" (expand-file-name "doc.typ" link))))
      (typst-tests--select buffer)
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "Text.\n")
        (eglot--signal-textDocument/didChange))
      (should (typst-tests--wait
               (lambda () (file-exists-p (expand-file-name "doc.pdf" real)))))
      (let ((view (find-file-noselect (expand-file-name "doc.pdf" link))))
        (with-current-buffer buffer
          (insert "#pagebreak()\nMore.\n")
          (eglot--signal-textDocument/didChange))
        (should (typst-tests--wait
                 (lambda () (with-current-buffer view (= 2 (pdf-cache-number-of-pages))))
                 1))
        (kill-buffer view))
      ;; Last: killing an indirect buffer makes Eglot close the document.
      (with-current-buffer buffer
        (with-current-buffer (clone-indirect-buffer nil nil)
          (should-error (+typst-preview) :type 'user-error)
          (kill-buffer)))
      (typst-tests--done buffer))))

(ert-deftest typst-pdf-buffers ()
  "PDF buffers that are not plain visits of the file.
The preview sends unsent changes first, and views a buffer visited
before its PDF existed.  A clone
leaves its base buffer's watch, and a buffer without a file, as from
eww or Magit, has none."
  (let* ((buffer (typst-tests--visit "= Title\n"))
         (pdf (with-current-buffer buffer (typst-tests--pdf)))
         (early (find-file-noselect pdf)))
    (typst-tests--select buffer)
    ;; A change Eglot has not sent yet, as within its pause after typing.
    (with-current-buffer buffer
      (goto-char (point-max))
      (insert "#pagebreak()\nTwo.\n")
      (call-interactively #'+typst-preview))
    (should (typst-tests--wait
             (lambda () (when-let* ((view (find-buffer-visiting pdf)))
                          (get-buffer-window view)))))
    ;; The same buffer, so the windows that show it keep showing it.
    (should (eq early (find-buffer-visiting pdf)))
    (with-current-buffer early (should (derived-mode-p 'pdf-view-mode)))
    (with-current-buffer (find-buffer-visiting pdf)
      (should (= 2 (pdf-cache-number-of-pages))))
    (with-current-buffer (find-buffer-visiting pdf)
      (let ((watch +pdf--watch))
        (should watch)
        (kill-buffer (clone-indirect-buffer nil nil))
        (should (file-notify-valid-p watch))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally pdf)
      (pdf-view-mode)
      (should-not +pdf--watch)
      (+pdf--revert-if-changed (current-buffer) (list nil 'changed pdf)))
    ;; A buffer visited literally, or with unsaved changes, stays as it is.
    (kill-buffer early)
    (let ((literal (find-file-noselect pdf nil t)))
      (should (eq literal (+typst--pdf-buffer pdf)))
      (with-current-buffer literal
        (should-not (derived-mode-p 'pdf-view-mode))
        (should-not enable-multibyte-characters)
        (insert "x")
        (should (eq literal (+typst--pdf-buffer pdf)))
        (set-buffer-modified-p nil))
      (kill-buffer literal))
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
