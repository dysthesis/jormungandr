;;; org-tests.el --- Org reading and Evil integration -*- lexical-binding: t -*-
;;; Code:
;; Headless PGTK must not try to own an absent clipboard.
(setq select-enable-clipboard nil select-enable-primary nil)
(require 'ert)
(require 'org)
(require 'org-indent)
(require 'cl-lib)
(when (display-graphic-p)
  (add-hook 'kill-emacs-hook
            (lambda ()
              (with-current-buffer "*Messages*"
                (princ (buffer-string) #'external-debugging-output)))))

(defconst org-test--sample
  "#+title: A quiet document
* TODO Reading :notes:
Prose with *emphasis*, =code=, and [[*Details][a link]].
** Details
- [ ] One item
- [X] Another item

| Name  | Value |
|-------+-------|
| Alpha |    42 |

#+begin_src emacs-lisp :tangle no
(message \"Hello\")
(use-package +lang :demand t)
;; Font-size regression sample.
(+ 1 2)
#+end_src

- A nested block:
  #+begin_example
  fixed width
  #+end_example
")

;; Open before window-setup-hook, as a command-line file argument does.
(defvar org-test--early-buffer
  (when (display-graphic-p)
    (let ((buffer (generate-new-buffer " *org-early*")))
      (with-current-buffer buffer
        (insert org-test--sample)
        (org-mode))
      buffer)))

(defmacro org-test--with-buffer (&rest body)
  "Show an Org sample, then run BODY with window cleanup."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (insert org-test--sample)
       (org-mode)
       (org-indent-initialize-buffer (current-buffer) nil)
       (font-lock-ensure)
       (goto-char (point-min))
       ,@body)))

(ert-deftest org-reading-defaults ()
  (org-test--with-buffer
    (should +org-reading-mode)
    (should org-indent-mode)
    (should olivetti-mode)
    (should visual-line-mode)
    (should evil-org-mode)
    (should-not buffer-read-only)
    (should mode-line-format)
    (should-not global-hl-line-mode)
    (should-not display-line-numbers)
    (should-not indicate-buffer-boundaries)
    (should (= olivetti-body-width 80))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   org-test--sample))
    (should-not (text-property-any (point-min) (point-max) 'invisible 'outline))
    (should (eq (not (bound-and-true-p org-modern-mode))
                (not (display-graphic-p))))
    (should (eq (not (bound-and-true-p mixed-pitch-mode))
                (not (display-graphic-p))))))

(ert-deftest org-reading-toggle-is-local-and-idempotent ()
  (org-test--with-buffer
    (+org-reading-mode -1)
    (setq-local line-spacing 0.3 org-hide-emphasis-markers nil)
    (let ((before (buffer-substring-no-properties (point-min) (point-max)))
          (cursor cursor-type)
          (remaps (copy-tree face-remapping-alist))
          (modified (buffer-modified-p))
          (tick (buffer-chars-modified-tick)))
      (dotimes (_ 3)
        (+org-reading-mode 1)
        (+org-reading-mode 1)
        (+org-reading-mode -1)
        (should-not +org--reading-state)
        (should-not +org--reading-faces)
        (should-not olivetti-mode)
        (should-not (bound-and-true-p mixed-pitch-mode))
        (should-not (bound-and-true-p org-modern-mode))
        (should-not (bound-and-true-p org-modern-indent-mode))
        (should (equal face-remapping-alist remaps))
        (should (equal line-spacing 0.3))
        (should-not org-hide-emphasis-markers)
        (should visual-line-mode)
        (should (equal cursor-type cursor))
        (should (eq modified (buffer-modified-p)))
        (should (= tick (buffer-chars-modified-tick)))
        (should (equal before (buffer-substring-no-properties
                               (point-min) (point-max))))))))

(ert-deftest org-reading-hides-sticky-line-highlight ()
  "Window-sticky highlighting must honour the view's local mode value."
  (org-test--with-buffer
    ;; Space-prefixed names are excluded anyway; test a file-like name.
    (rename-buffer "org-hl-line-test" t)
    (should-not (buffer-match-p global-hl-line-buffers (current-buffer)))
    (+org-reading-mode -1)
    (should (buffer-match-p global-hl-line-buffers (current-buffer)))))

(ert-deftest org-reading-restores-pre-existing-modes ()
  (org-test--with-buffer
    (+org-reading-mode -1)
    (olivetti-mode 1)
    (setq-local olivetti-body-width 68)
    (+org-reading-mode 1)
    (+org-reading-mode -1)
    (should olivetti-mode)
    (should (= olivetti-body-width 68))))

(ert-deftest org-reading-major-mode-cleanup ()
  ;; Not text-mode: it turns on Olivetti for its own measure.
  (org-test--with-buffer
    (fundamental-mode)
    (should-not (bound-and-true-p +org-reading-mode))
    (should-not olivetti-mode)
    (should-not (assq 'org-level-1 face-remapping-alist))
    (should-not (bound-and-true-p mixed-pitch-mode))
    (should-not (bound-and-true-p org-modern-indent-mode))))

(ert-deftest org-reading-rejects-other-major-modes ()
  (with-temp-buffer
    (text-mode)
    (should-error (+org-reading-mode 1) :type 'user-error)
    (should-not +org-reading-mode)))

(ert-deftest org-evil-keys ()
  (org-test--with-buffer
    (dolist (state '(evil-normal-state evil-visual-state))
      (funcall state)
      (dolist (key '("<tab>" "TAB"))
        (should (eq (key-binding (kbd key)) #'org-cycle)))
      (should (eq (key-binding (kbd "<backtab>")) #'org-shifttab))
      (should (eq (key-binding (kbd "RET")) #'org-open-at-point))
      (should (eq (key-binding (kbd "j")) #'evil-next-visual-line))
      (should (eq (key-binding (kbd "gj")) #'org-forward-element))
      (should (eq (key-binding (kbd "]]")) #'org-next-visible-heading))
      (should (eq (key-binding (kbd "[[")) #'org-previous-visible-heading)))
    (evil-normal-state)
    (should (eq (key-binding (kbd "C-h")) #'windmove-left))
    (should (eq (key-binding (kbd "C-j")) #'windmove-down))
    (should (equal (key-binding (kbd "M-j"))
                   (lookup-key evil-normal-state-map (kbd "M-j"))))
    (evil-insert-state)
    (should (eq (key-binding (kbd "RET")) #'evil-org-return))
    (should (eq (key-binding (kbd "TAB")) #'org-cycle))
    (should (eq (key-binding (kbd "<tab>")) #'org-cycle))
    (should (eq (key-binding (kbd "SPC")) #'org-self-insert-command))
    (should (eq (key-binding (kbd "C-c v")) #'+org-reading-mode))
    (should (eq (key-binding (kbd "C-c C-x v")) #'org-copy-visible))))

(ert-deftest org-evil-fold-and-edit ()
  (org-test--with-buffer
    (search-forward "* TODO")
    (beginning-of-line)
    (org-cycle)
    (forward-line)
    (should (org-invisible-p))
    (forward-line -1)
    (org-cycle)
    (should-not (org-invisible-p (line-beginning-position 2)))
    (search-forward "[ ]")
    (org-toggle-checkbox)
    (should (save-excursion (beginning-of-line) (looking-at "- \\[X\\]")))
    (search-forward "| Alpha")
    (org-table-next-field)
    (should (org-at-table-p))))

(ert-deftest org-evil-agenda ()
  (require 'org-agenda)
  (with-temp-buffer
    (org-agenda-mode)
    (should (evil-motion-state-p))
    (should (eq (key-binding (kbd "j")) #'org-agenda-next-line))
    (should (eq (key-binding (kbd "RET")) #'org-agenda-switch-to))
    (should (eq (key-binding (kbd "q")) #'org-agenda-quit))
    (should (eq (key-binding (kbd "C-j")) #'windmove-down))
    (should (eq (key-binding (kbd "M-j"))
                (keymap-lookup evil-normal-state-map "M-j")))))

(ert-deftest org-evil-source-editing ()
  (org-test--with-buffer
    (search-forward "(message")
    (org-edit-special)
    (unwind-protect
        (progn
          (should (derived-mode-p 'emacs-lisp-mode))
          (should org-src-mode)
          (should-not (bound-and-true-p +org-reading-mode))
          (should (eq (lookup-key org-src-mode-map [remap evil-save-and-close])
                      #'org-edit-src-exit))
          (should (eq (lookup-key org-src-mode-map [remap evil-quit])
                      #'org-edit-src-abort)))
      (org-edit-src-exit))))

(ert-deftest org-ui-command-line-fonts ()
  (skip-unless (buffer-live-p org-test--early-buffer))
  (unwind-protect
      (with-current-buffer org-test--early-buffer
        (should mixed-pitch-mode)
        (should (cl-some
                 (lambda (spec)
                   (and (listp spec)
                        (equal (plist-get spec :family)
                               "Atkinson Hyperlegible Next")))
                 (cdr (assq 'default face-remapping-alist)))))
    (kill-buffer org-test--early-buffer)))

(ert-deftest org-ui-fonts-and-brackets ()
  (skip-unless (display-graphic-p))
  (org-test--with-buffer
    (should mixed-pitch-mode)
    (should org-modern-mode)
    (should org-modern-indent-mode)
    (should (assq 'org-table face-remapping-alist))
    (should (assq 'org-block face-remapping-alist))
    (should (assq 'org-indent face-remapping-alist))
    (should (assq 'org-level-1 face-remapping-alist))
    (should (equal (face-attribute 'variable-pitch :family)
                   "Atkinson Hyperlegible Next"))
    (should (equal (face-attribute 'fixed-pitch :family)
                   "IosevkaCadmusEmacs Nerd Font"))
    (should (face-attribute 'org-link :underline nil t))
    (search-forward "(message")
    (should (string-match-p "│" (get-text-property (point) 'line-prefix)))
    (should-not (get-text-property (point) 'org-modern--table))
    (let ((cursor cursor-type))
      (evil-insert-state)
      (should-not (equal cursor cursor-type))
      (evil-normal-state)
      (should (equal cursor cursor-type)))))

(defun org-test--x-height (position)
  "Return the rendered x-height at POSITION."
  (aref (aref (font-get-glyphs (font-at position) 0 1 "x") 0) 7))

(ert-deftest org-ui-font-proportions-and-weight ()
  (skip-unless (display-graphic-p))
  (org-test--with-buffer
    (dolist (scale '(0 2 -1))
      (text-scale-set scale)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "Prose")
      (let* ((prose (- (point) 5))
             (font (font-at prose))
             (height (org-test--x-height prose)))
        (ert-info ((format "scale=%S font=%S variable=%S remaps=%S"
                           scale font (face-attribute 'variable-pitch :weight)
                           (assq 'default face-remapping-alist)))
          (should (memq (font-get font :weight) '(normal regular))))
        (search-forward "=code=")
        ;; Compare ink height, not nominal point size.
        (should (<= (abs (- height (org-test--x-height (- (point) 4)))) 1))
        (search-forward "(message")
        (should (<= (abs (- height (org-test--x-height (1- (point))))) 1))))))

(ert-deftest org-ui-code-syntax-has-one-size ()
  "Syntax colouring must not shrink selected tokens inside a block."
  (skip-unless (display-graphic-p))
  (org-test--with-buffer
    (dolist (scale '(0 2 -1))
      (text-scale-set scale)
      (font-lock-ensure)
      (goto-char (point-min))
      (search-forward "+lang")
      (let ((size (font-get (font-at (- (point) 5)) :size)))
        (dolist (word '("emacs-lisp" ":tangle" "no"
                        "message" "Hello" "use-package" ":demand" "Font-size" "1"))
          (goto-char (point-min))
          (search-forward "#+begin_src")
          (search-forward word)
          (let ((font (font-at (- (point) (length word)))))
            (ert-info ((format "scale=%S token=%S font=%S" scale word font))
              (should (equal (font-get font :size) size))
              (should (equal (font-get font :family)
                             (intern "IosevkaCadmusEmacs Nerd Font"))))))))))

(ert-deftest org-ui-guide-geometry ()
  (skip-unless (display-graphic-p))
  (org-test--with-buffer
    ;; Add a real empty line, not spaces, inside the list-nested block.
    (search-forward "fixed width")
    (end-of-line)
    (insert "\n\n  more")
    (org-indent-initialize-buffer (current-buffer) nil)
    (org-modern-indent-init)
    (dolist (scale '(0 2 -1))
      (text-scale-set scale)
      (font-lock-ensure)
      (redisplay t)
      (let* ((prefixes (org-modern-indent--prefix 4 2))
             (prefix (car prefixes))
             (image (get-text-property 0 'display prefix))
             (size (image-size image t)))
        (should (eq (car image) 'image))
        (should (= (car size) (* (length prefix)
                                 (window-font-width nil 'org-indent))))
        (should (= (cdr size) (window-font-height nil 'default)))
        ;; The image is reused, not rebuilt for every block line.
        (should (eq image (get-text-property
                           0 'display (car (org-modern-indent--prefix 4 2))))))
      (goto-char (point-min))
      (search-forward "fixed width")
      (beginning-of-line)
      (let ((image (get-text-property (point) 'org-modern-indent-display)))
        ;; Real indentation uses the graphic directly, not a nested string
        ;; whose display properties Emacs would ignore.
        (should (eq (car image) 'image)))
      (forward-line)
      (should (eolp))
      (should-not (get-text-property (point) 'org-modern-indent-display))
      (should (eq (car (get-text-property
                        0 'display (get-text-property (point) 'line-prefix)))
                  'image)))))

(ert-deftest org-ui-heading-symbol-sizes ()
  (skip-unless (display-graphic-p))
  (org-test--with-buffer
    (dolist (scale '(0 2))
      (text-scale-set scale)
      (font-lock-ensure)
      (should-not org-modern--folded-star-cache)
      (dotimes (level 5)
        (let* ((face (intern (format "org-level-%d" (1+ level))))
               (star (aref org-modern--expanded-star-cache level))
               (text (propertize "Heading" 'face face)))
          (should (member face (get-text-property 0 'face star)))
          (should (equal (font-get (font-at 0 nil star) :size)
                         (font-get (font-at 0 nil text) :size)))
          (should (= (aref star 0) (aref "◉○◈◇✳" level)))))
      (goto-char (point-min))
      (search-forward "* TODO")
      (beginning-of-line)
      (font-lock-ensure)
      (let ((star (get-text-property (point) 'display)))
        (org-cycle)
        (font-lock-ensure)
        (should (equal star (get-text-property (point) 'display)))))))

(ert-deftest org-ui-theme-and-splits ()
  "Remaps survive theme reloads and narrow splits without leaking."
  (skip-unless (display-graphic-p))
  (org-test--with-buffer
    (let ((remaps (copy-tree face-remapping-alist)))
      (colour-refresh)
      (should (equal face-remapping-alist remaps))
      (should (face-attribute 'org-link :underline nil t))
      (split-window-right)
      (olivetti-set-buffer-windows)
      (dolist (window (get-buffer-window-list (current-buffer)))
        (should (>= (window-body-width window) 30)))
      (delete-other-windows))
    (let ((other (generate-new-buffer " *org-other*")))
      (unwind-protect
          (with-current-buffer other
            (text-mode)
            (should-not (assq 'org-level-1 face-remapping-alist))
            (should-not (bound-and-true-p mixed-pitch-mode)))
        (kill-buffer other)))))

(ert-deftest org-ui-multiple-buffers-retain-indent-advice ()
  "Disabling brackets in one buffer must not break another."
  (skip-unless (display-graphic-p))
  (org-test--with-buffer
    (let ((first (current-buffer)))
      (org-test--with-buffer
        (let ((second (current-buffer)))
          (with-current-buffer first (+org-reading-mode -1))
          (should (advice-member-p #'org-modern-indent--refresh-maybe-watch
                                   'org-indent-refresh-maybe))
          (with-current-buffer second
            (goto-char (point-min))
            (search-forward "** Details")
            (beginning-of-line)
            (org-promote-subtree)
            (font-lock-ensure)
            (search-forward "(message")
            (should (string-match-p
                     "│" (get-text-property (point) 'line-prefix)))))))))

;;; org-tests.el ends here
