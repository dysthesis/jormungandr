;;; ui-tests.el --- Display behaviour  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.

;;; Code:

(require 'ert)

(defun ui-tests--display (mode)
  "Return which display modes MODE turns on, as a plist."
  (with-temp-buffer
    (funcall mode)
    (list :numbers (bound-and-true-p display-line-numbers-mode)
          :wrap (bound-and-true-p visual-line-mode)
          :measure (bound-and-true-p olivetti-mode))))

(ert-deftest ui-data-displays-as-code ()
  "YAML, TOML and conf files get line numbers, not a prose measure."
  (dolist (mode '(yaml-ts-mode toml-ts-mode conf-unix-mode))
    (should (equal (ui-tests--display mode)
                   '(:numbers t :wrap nil :measure nil)))))

(ert-deftest ui-prose-and-code-display ()
  "Prose wraps at a measure; code has line numbers."
  (should (equal (ui-tests--display 'text-mode)
                 '(:numbers nil :wrap t :measure t)))
  (should (equal (ui-tests--display 'prog-mode)
                 '(:numbers t :wrap nil :measure nil))))

(defun ui-tests--sized-faces ()
  "Return the faces whose height is relative to the text below them."
  (seq-filter (lambda (face) (floatp (face-attribute face :height nil t)))
              (face-list)))

(ert-deftest ui-one-text-size ()
  "No face changes the text size, even one defined or themed later."
  (dolist (feature '(eglot flymake info org-modern shr typst-ts-mode))
    (require feature))
  (should-not (ui-tests--sized-faces))
  (defface ui-tests-small '((t :height 0.8 :weight bold)) "A small face."
    :group 'ui)
  (should (eq (face-attribute 'ui-tests-small :weight) 'bold))
  (colour-refresh)
  (should-not (ui-tests--sized-faces)))

(ert-deftest ui-same-named-files ()
  "Files with the same name are told apart by directory, first."
  (let* ((root (make-temp-file "ui-tests" t))
         (buffers (mapcar (lambda (dir)
                            (let ((file (expand-file-name (concat dir "/main.rs") root)))
                              (make-directory (file-name-directory file) t)
                              (write-region "" nil file)
                              (find-file-noselect file)))
                          '("demo" "model"))))
    (unwind-protect
        (should (equal (mapcar #'buffer-name buffers)
                       '("demo/main.rs" "model/main.rs")))
      (mapc #'kill-buffer buffers)
      (delete-directory root t))))

(ert-deftest ui-leader-prefix-names ()
  "which-key names the leader prefixes, and their keys still work."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (text-mode)
    (evil-local-mode 1)
    (dolist (state '(evil-normal-state evil-visual-state))
      (funcall state)
      (let ((names (mapcar (lambda (b) (cons (substring-no-properties (car b))
                                             (substring-no-properties (nth 2 b))))
                           (which-key--get-bindings (kbd "SPC")))))
        (should (equal (assoc "g" names) '("g" . "+vc")))
        (should (equal (assoc "c" names) '("c" . "+claude"))))
      (should (eq (key-binding (kbd "SPC g g")) '+vc-status))
      (should (eq (key-binding (kbd "SPC c c")) 'claude-code-ide)))))

(ert-deftest ui-mode-line-name-not-coloured ()
  "A changed buffer's name keeps its colour; files get a modified icon."
  (with-temp-buffer
    (insert "x")
    (should-not (memq 'doom-modeline-buffer-modified
                      (flatten-tree (get-text-property
                                     0 'face (doom-modeline--buffer-name)))))))

(ert-deftest ui-bell-flashes-mode-line ()
  "The bell remaps the mode line to the bell face, then restores it."
  (with-temp-buffer
    (funcall ring-bell-function)
    (should (member '(:inherit +ui-bell) (alist-get 'mode-line-active face-remapping-alist)))
    (should (equal (face-attribute '+ui-bell :background)
                   (cadr (assq 'error (colour-resolved-roles)))))
    (sleep-for 0.3)
    (should-not (alist-get 'mode-line-active face-remapping-alist))))

(defun ui-tests--flashes ()
  "Return the flashed spans in this buffer, as (START END)."
  (mapcar (lambda (o) (list (overlay-start o) (overlay-end o)))
          (seq-filter (lambda (o) (eq (overlay-get o 'face) '+ui-flash))
                      (overlays-in (point-min) (point-max)))))

(ert-deftest ui-yank-flashes-text ()
  "An Evil yank highlights the yanked text briefly."
  (with-temp-buffer
    (insert "hello world")
    (evil-local-mode 1)
    (let ((kill-ring nil))
      (evil-yank 1 6))
    (should (equal (ui-tests--flashes) '((1 6))))
    (sleep-for 0.3)
    (should-not (ui-tests--flashes))))

(ert-deftest ui-paste-flashes-text ()
  "An Evil paste highlights the pasted text."
  (with-temp-buffer
    (insert "ab")
    (goto-char (point-min))
    (evil-local-mode 1)
    (let ((kill-ring (list "xyz")) (kill-ring-yank-pointer nil))
      (setq kill-ring-yank-pointer kill-ring)
      (evil-paste-after 1))
    (should (equal (buffer-string) "axyzb"))
    (should (equal (ui-tests--flashes) '((2 5))))))

(ert-deftest ui-jumps-flash-line ()
  "Consult and Evil jumps flash the line; Consult still recentres."
  (require 'consult)
  (should (memq 'recenter consult-after-jump-hook))
  (should (memq '+ui-flash-line evil-jumps-post-jump-hook))
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "one\ntwo\nthree\n")
    (consult--jump 5)
    (should (equal (ui-tests--flashes) '((5 9))))))

(ert-deftest ui-search-count ()
  "A search records the match number and total for this buffer only."
  (let ((other (generate-new-buffer " other")))
    (unwind-protect
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "a b a b a")
          (text-mode)
          (should anzu-mode)
          (goto-char (point-min))
          (evil-local-mode 1)
          (evil-normal-state)
          (setq evil-ex-search-pattern (evil-ex-make-search-pattern "a")
                evil-ex-search-direction 'forward)
          (evil-ex-search-next)
          (should (equal (list anzu--current-position anzu--total-matched)
                         '(2 3)))
          (should-not (buffer-local-value 'anzu--state other)))
      (kill-buffer other))))

;;; ui-tests.el ends here
