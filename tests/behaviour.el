;;; behaviour.el --- Snapshot behaviour a user can observe  -*- lexical-binding: t -*-

;;; Commentary:

;; Write the state that a user can observe after startup to the file
;; named by $BEHAVIOUR_OUT: option values, faces, key bindings in each
;; Evil state, and the faces of highlighted sample code.  The order
;; check compares two snapshots taken with different module load
;; orders.  Hook order is not compared directly; it matters only when
;; it changes one of these results.

;;; Code:

(defvar behaviour--samples
  '((rust-ts-mode "fn main() {\n    let x = 1;\n    if x > 0 { return; }\n}\n")
    (python-ts-mode "def f(x):\n    for y in x:\n        return y\n")
    (nix-ts-mode "{ pkgs, ... }@args: let x = 1; in if x then assert true; x else 2\n")
    (nael-mode "def f (x : Nat) : Nat :=\n  if x > 0 then x else 0\n")
    (emacs-lisp-mode "(defun f (x)\n  ;; comment\n  (let ((y x)) y))\n")
    (text-mode "Some prose.\n")
    (org-mode "#+title: Notes\n* TODO Read :notes:\nA *quiet* [[https://orgmode.org][link]].\n| a | b |\n#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n"))
  "Major modes and sample text for highlighting and key checks.")

(defvar behaviour--keys
  '("SPC f" "SPC /" "SPC b" "C-h" "C-j" "C-k" "C-l" "M-h" "M-j" "<f1> k"
    "<tab>" "<backtab>" "C-." "C-x b" "M-y" "M-s l" "M-s r" "C-<left>"
    "u" "C-r" "/" "n" "TAB" "RET" "gj" "]]" "C-c v")
  "Keys to look up in each sample buffer and Evil state.")

(defun behaviour--name (binding)
  "Describe BINDING without printing keymaps or closures."
  (cond ((symbolp binding) binding)
        ((keymapp binding) 'keymap)
        (t 'function)))

(defun behaviour--buffer (mode text)
  "Describe a buffer in MODE holding TEXT."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert text)
    (funcall mode)
    (font-lock-ensure)
    (list mode
          :minor-modes (sort (seq-filter (lambda (m) (and (boundp m) (symbol-value m)))
                                         (copy-sequence local-minor-modes))
                             #'string<)
          :faces (let (faces)
                   (dotimes (i (1- (point-max)) (nreverse faces))
                     (push (get-text-property (1+ i) 'face) faces)))
          :keys (mapcar (lambda (state)
                          (when (fboundp state) (funcall state))
                          (cons state
                                (mapcar (lambda (key)
                                          (behaviour--name (key-binding (key-parse key))))
                                        behaviour--keys)))
                        '(evil-normal-state evil-visual-state evil-insert-state)))))

(defun behaviour--options ()
  "Return every user option with a non-standard value."
  (let (options)
    (mapatoms (lambda (symbol)
                (when (and (custom-variable-p symbol) (default-boundp symbol)
                           (get symbol 'standard-value))
                  (let ((value (default-value symbol)))
                    (unless (equal value (ignore-errors
                                           (eval (car (get symbol 'standard-value)) t)))
                      (push (cons symbol
                                  ;; Hooks: compare members, not order.
                                  (if (and (string-match-p "-\\(?:hook\\|functions\\)\\'"
                                                           (symbol-name symbol))
                                           (listp value))
                                      (sort (mapcar #'behaviour--name value) #'string<)
                                    value))
                            options))))))
    (sort options (lambda (a b) (string< (car a) (car b))))))

(defun behaviour--faces ()
  "Return the attributes of every face."
  (mapcar (lambda (face)
            (cons face (mapcar (lambda (attribute)
                                 (face-attribute face attribute nil t))
                               '(:foreground :background :weight :slant
                                 :underline :inverse-video :family :height))))
          (sort (face-list) #'string<)))

;; Visit the samples first so that their libraries, and any options
;; that modules set for them, are loaded before options are recorded.
(let* ((buffers (mapcar (lambda (sample) (apply #'behaviour--buffer sample))
                        behaviour--samples))
       (print-length nil) (print-level nil) (print-circle t))
  (with-temp-file (getenv "BEHAVIOUR_OUT")
    (pp (list :options (behaviour--options)
              :faces (behaviour--faces)
              :buffers buffers)
        (current-buffer))))
(kill-emacs 0)

;;; behaviour.el ends here
