;;; keys-tests.el --- Check Evil and picker bindings -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.

;;; Code:

(require 'ert)

(ert-deftest keys-evil-editing-states ()
  (with-temp-buffer
    (text-mode)
    (should (evil-normal-state-p))
    (should (eq (key-binding (kbd "SPC f")) #'+evil-find-file))
    (should (eq (key-binding (kbd "SPC /")) #'consult-ripgrep))
    (should (eq (key-binding (kbd "<f1> k")) #'describe-key))
    (should (eq (key-binding (kbd "<tab>")) #'kirigami-toggle-fold))
    (should (eq (key-binding (kbd "C-i")) #'evil-jump-forward))
    (should (eq (key-binding (kbd "<backtab>")) #'evil-jump-backward))
    (should (eq (key-binding (kbd "SPC a")) #'eglot-code-actions))
    (should (eq (key-binding (kbd "SPC S")) #'+evil-find-symbol))
    (should (eq (key-binding (kbd "SPC x x")) #'+rust-run-at-point))
    (should (eq (key-binding (kbd "SPC x f")) #'+rust-run-pick))
    (should (eq (key-binding (kbd "SPC x l")) #'+rust-run-last))
    (should (eq (key-binding (kbd "SPC x r")) #'+rust-run-failed))
    (should (eq (key-binding (kbd "SPC x d")) #'+rust-debug-at-point))
    (should (eq (key-binding (kbd "SPC x b")) #'+rust-toggle-breakpoint))
    (evil-visual-state)
    (should (eq (key-binding (kbd "SPC s")) #'consult-imenu))
    (should (eq (key-binding (kbd "SPC a")) #'eglot-code-actions))
    (evil-insert-state)
    (should (eq (key-binding (kbd "SPC")) #'self-insert-command))
    (should-not (eq (key-binding (kbd "C-j")) #'windmove-down))))

(ert-deftest keys-evil-split-movement-and-resize ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (let* ((left (selected-window))
             (right (split-window-right))
             (width (window-total-width left)))
        (call-interactively (key-binding (kbd "C-l")))
        (should (eq (selected-window) right))
        ;; At the right edge, the left window supplies the boundary.
        (let ((current-prefix-arg 2))
          (call-interactively (key-binding (kbd "M-l"))))
        (should (= (window-total-width left) (+ width 6)))
        (call-interactively (key-binding (kbd "C-h")))
        (should (eq (selected-window) left))
        (call-interactively (key-binding (kbd "M-h")))
        (should (= (window-total-width left) (+ width 3))))
      (delete-other-windows)
      (let* ((top (selected-window))
             (bottom (split-window-below))
             (height (window-total-height top)))
        (call-interactively (key-binding (kbd "C-j")))
        (should (eq (selected-window) bottom))
        (call-interactively (key-binding (kbd "M-k")))
        (should (= (window-total-height top) (- height 3)))
        (call-interactively (key-binding (kbd "C-k")))
        (should (eq (selected-window) top))
        (call-interactively (key-binding (kbd "M-j")))
        (should (= (window-total-height top) height))))))

(ert-deftest keys-find-symbol-without-server ()
  "Without a language server, SPC S picks from open buffers."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (called)
      (cl-letf (((symbol-function 'consult-imenu-multi)
                 (lambda () (interactive) (setq called 'imenu))))
        (+evil-find-symbol))
      (should (eq called 'imenu)))))

(ert-deftest keys-evil-jumps-persist ()
  "Savehist saves Evil's jump list, even before a history file exists."
  (should savehist-mode)
  (should (memq 'evil-jumps-history savehist-additional-variables)))

(ert-deftest keys-vertico-candidate-movement ()
  (should (eq (keymap-lookup vertico-map "C-j") #'vertico-next))
  (should (eq (keymap-lookup vertico-map "C-k") #'vertico-previous)))

(ert-deftest keys-leader-does-not-answer-yes ()
  "SPC in a yes-or-no prompt does not mean yes."
  (let ((map (make-composed-keymap y-or-n-p-map query-replace-map)))
    (should (eq (keymap-lookup map "SPC") #'y-or-n-p-insert-other))
    (should (eq (command-remapping (keymap-lookup map "y") nil (list map))
                #'y-or-n-p-insert-y))))

(ert-deftest keys-escape-clears-search-highlights ()
  "ESC in Normal state removes the highlights of the last search."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "one needle\ntwo needle\n")
    (text-mode)
    (evil-normal-state)
    (goto-char (point-min))
    (evil-ex-search-activate-highlight (list "needle" t t))
    (evil-ex-hl-update-highlights)
    (should (evil-ex-hl-active-p 'evil-ex-search))
    (call-interactively (key-binding (kbd "<escape>")))
    (should-not (evil-ex-hl-active-p 'evil-ex-search))
    (should (evil-normal-state-p))))

(defmacro keys-tests--rust (text &rest body)
  "Run BODY in a Rust buffer holding TEXT, in Normal state at its start."
  (declare (indent 1))
  `(let ((file (expand-file-name "main.rs" (make-temp-file "keys-rust" t))))
     (with-temp-file file (insert ,text))
     (with-current-buffer (find-file-noselect file)
       (unwind-protect
           (progn
             (switch-to-buffer (current-buffer))
             (evil-normal-state)
             (goto-char (point-min))
             ,@body)
         (set-buffer-modified-p nil)
         (kill-buffer)))))

(ert-deftest keys-block-insert-that-joins-lines ()
  "I on two visual lines, then C-w at line start, joins each line to the one above.
The repeat on the second line changes text outside the first line's
range; change hooks must still get a valid range, and Evil must return
to Normal state."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (text-mode)
    (evil-normal-state)
    (insert "alpha\nbeta\n")
    (goto-char (point-min))
    (forward-line)
    (let (ranges)
      (add-hook 'after-change-functions
                (lambda (beg end _length) (push (cons beg end) ranges)) nil t)
      (execute-kbd-macro (kbd "V j I C-w <escape>"))
      (should (evil-normal-state-p))
      (should (equal (buffer-string) "alphabeta"))
      (should (cl-every (lambda (range) (<= (car range) (cdr range))) ranges)))))

(ert-deftest keys-counted-insert-that-fails-to-repeat ()
  "An error while repeating an insert must not prevent Normal state."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (text-mode)
    (evil-normal-state)
    (insert "ab cd")
    (goto-char (point-min))
    (execute-kbd-macro (kbd "2 a C-w <escape>"))
    (should (evil-normal-state-p))))

(ert-deftest keys-invert-case-makes-one-change ()
  "g~ reports one change and u restores the original text."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (evil-normal-state)
      (insert "abc DEF")
      (buffer-enable-undo)
      (goto-char (point-min))
      (let ((changes 0))
        (add-hook 'after-change-functions
                  (lambda (&rest _) (cl-incf changes)) nil t)
        (execute-kbd-macro (kbd "g ~ $"))
        (should (equal (buffer-string) "ABC def"))
        (should (= changes 1)))
      (execute-kbd-macro (kbd "u"))
      (should (equal (buffer-string) "abc DEF")))))

(ert-deftest keys-tree-sitter-text-objects ()
  "daf deletes the function after point; yif copies its body."
  (keys-tests--rust "fn a() {\n    1\n}\n\nfn b(x: i32) {\n    x\n}\n"
    (search-forward "x\n")
    (execute-kbd-macro "daf")
    (should (equal (buffer-string) "fn a() {\n    1\n}\n\n"))
    (goto-char (point-min))
    (execute-kbd-macro "yif")
    (should (equal (current-kill 0) "{\n    1\n}"))))

(ert-deftest keys-tree-sitter-motions ()
  "]m and [m move between functions, ]P between parameters, as jumps."
  (keys-tests--rust "fn a() {}\nfn b(x: i32, y: i32) {}\nfn c() {}\n"
    (execute-kbd-macro "2]m")
    (should (looking-at "fn c"))
    (execute-kbd-macro "[m")
    (should (looking-at "fn b"))
    (execute-kbd-macro "]P")
    (should (looking-at "x: i32"))
    (execute-kbd-macro "]P")
    (should (looking-at "y: i32"))
    (execute-kbd-macro "\C-o")
    (should (looking-at "x: i32"))
    (goto-char (point-max))
    (should-error (execute-kbd-macro "]m"))))

(defun keys-tests--folded-p ()
  "Return non-nil if text on the line after point is hidden."
  (save-excursion (forward-line 1) (invisible-p (point))))

(ert-deftest keys-fold-backend-per-buffer ()
  "Tree-sitter code uses treesit-fold, other code hideshow, Markdown outline."
  (keys-tests--rust "fn a() {\n    1\n}\n"
    (should treesit-fold-mode))
  (with-temp-buffer
    (emacs-lisp-mode)
    (should hs-minor-mode)
    (should-not (bound-and-true-p treesit-fold-mode)))
  (with-temp-buffer
    (markdown-ts-mode)
    (should outline-minor-mode))
  ;; The rules for go.mod name nodes that the grammar lacks.
  (with-temp-buffer
    (go-mod-ts-mode)
    (should-not (bound-and-true-p treesit-fold-mode))
    (should hs-minor-mode)))

(ert-deftest keys-tab-toggles-fold ()
  "TAB folds the block on the line, else the block that holds point.
C-i still jumps forward."
  (keys-tests--rust "fn a() {\n    1\n}\n\nfn b() {\n    2\n}\n"
    (execute-kbd-macro (kbd "<tab>"))
    (should (keys-tests--folded-p))
    (execute-kbd-macro (kbd "<tab>"))
    (should-not (keys-tests--folded-p))
    (execute-kbd-macro "zm")
    (should (keys-tests--folded-p))
    (execute-kbd-macro "zr")
    (should-not (keys-tests--folded-p))
    ;; Inside the body of b, TAB folds b.
    (search-forward "2")
    (let ((body (point)))
      (execute-kbd-macro (kbd "<tab>"))
      (should (invisible-p body))
      (execute-kbd-macro (kbd "<tab>"))
      (should-not (invisible-p body)))
    (goto-char (point-min))
    (let ((start (point)))
      (execute-kbd-macro "G")
      (execute-kbd-macro (kbd "C-o"))
      (should (= (point) start))
      (execute-kbd-macro (kbd "C-i"))
      (should (= (point) (point-max))))))

(ert-deftest keys-tab-folds-elisp-and-markdown ()
  "TAB folds with hideshow and outline too."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "(defun f ()\n  1)\n")
    (emacs-lisp-mode)
    (evil-normal-state)
    (goto-char (point-min))
    (execute-kbd-macro (kbd "<tab>"))
    (should (keys-tests--folded-p)))
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "# A\n\ntext\n")
    (markdown-ts-mode)
    (evil-normal-state)
    (goto-char (point-min))
    (execute-kbd-macro (kbd "<tab>"))
    (should (keys-tests--folded-p))))

(ert-deftest keys-leader-search-and-resume ()
  "SPC F finds files with fd; SPC ' reopens the last picker."
  (with-temp-buffer
    (text-mode)
    (evil-normal-state)
    (should (eq (key-binding (kbd "SPC F")) #'consult-fd))
    (should (eq (key-binding (kbd "SPC '")) #'vertico-repeat))))

(ert-deftest keys-edit-exported-references ()
  "In exported references, i edits the matches and ZZ ends editing.
Each edit changes the file's buffer."
  (let* ((dir (make-temp-file "keys-xref" t))
         (file (expand-file-name "a.txt" dir)))
    (with-temp-file file (insert "old one\nold two\n"))
    (save-window-excursion
      (let ((xrefs (xref-matches-in-files "old" (list file))))
        (with-current-buffer (xref--show-xref-buffer (lambda () xrefs) nil)
          (unwind-protect
              (progn
                (evil-normal-state)
                (execute-kbd-macro "i")
                (should (eq major-mode 'xref-edit-mode))
                (goto-char (point-min))
                (re-search-forward "old one")
                (replace-match "new one")
                (execute-kbd-macro "ZZ")
                (should (eq major-mode 'xref--xref-buffer-mode))
                (with-current-buffer (find-buffer-visiting file)
                  (should (equal (buffer-string) "new one\nold two\n"))
                  (set-buffer-modified-p nil)
                  (kill-buffer)))
            (kill-buffer)))))))

(ert-deftest keys-edit-exported-matches ()
  "In exported ripgrep matches, i edits them and ZZ ends editing."
  (with-temp-buffer
    (grep-mode)
    (evil-normal-state)
    (should (eq (key-binding "i") #'grep-change-to-grep-edit-mode))
    (grep-change-to-grep-edit-mode)
    (should (eq (key-binding (kbd "ZZ")) #'grep-edit-save-changes))))

;;; keys-tests.el ends here
