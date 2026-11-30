;;; plus.el --- Module helpers  -*- lexical-binding: t -*-

;; Version: 0
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:

;; `+set' records option ownership in a Custom theme named after the
;; source file. For example, (get 'fill-column 'theme-value) can return
;; ((+base 80)). The themes are not enabled, so switching display themes
;; does not disable module settings.
;;
;; `+bind' records key ownership in `plus-bindings' the same way, so
;; checks can report keys that two modules bind or that another keymap
;; hides.

;;; Code:

(eval-and-compile
  (defun plus--owner ()
    "Return the module that the code being expanded belongs to.
Use the `user' theme if there is no source file."
    (if-let* ((file (macroexp-file-name)))
        ;; Map copied autoload forms back to the source theme.
        (intern (replace-regexp-in-string
                 "-autoloads\\'" "" (file-name-base file)))
      'user)))

;;;###autoload
(defmacro +set (&rest pairs)
  "Set each OPTION to VALUE and record which file set it.
Evaluate VALUE where the call runs.  Use the `user' theme if there
is no source file.  If OPTION is not defined yet, Custom applies
the setting when `defcustom' runs.

\(fn [OPTION VALUE]...)"
  (unless (zerop (% (length pairs) 2))
    (signal 'wrong-number-of-arguments (list '+set (length pairs))))
  (let ((theme (plus--owner)))
    ;; Apply settings now without enabling the theme.
    `(let ((custom--inhibit-theme-enable nil))
       (unless (custom-theme-p ',theme)
         (custom-declare-theme ',theme nil))
       (custom-theme-set-variables
        ',theme
        ,@(mapcar (lambda (pair)
                    `(list ',(car pair) (list 'quote ,(cadr pair))))
                  (seq-split pairs 2))))))

;;;###autoload
(defvar plus-bindings nil
  "Key bindings made by `+bind', as (OWNER KEYMAP KEY DEFINITION).
KEYMAP is the variable that holds the keymap.")

;;;###autoload
(defmacro +bind (keymaps &rest pairs)
  "Bind each KEY to DEFINITION in KEYMAPS and record which file did it.
KEYMAPS is a keymap variable or a list of them, such as
`global-map' or (evil-normal-state-map evil-visual-state-map).
KEY is a string that satisfies `key-valid-p'.

\(fn KEYMAPS [KEY DEFINITION]...)"
  (unless (zerop (% (length pairs) 2))
    (signal 'wrong-number-of-arguments (list '+bind (length pairs))))
  (let ((owner (plus--owner)))
    (macroexp-progn
     (mapcan (lambda (keymap)
               (unless (symbolp keymap)
                 (error "+bind: %S is not a keymap variable" keymap))
               (mapcar (pcase-lambda (`(,key ,def))
                         (unless (and (stringp key) (key-valid-p key))
                           (error "+bind: %S is not a valid key" key))
                         (let ((value (make-symbol "def")))
                           `(let ((,value ,def))
                              (keymap-set ,keymap ,key ,value)
                              (push (list ',owner ',keymap ,key ,value)
                                    plus-bindings))))
                       (seq-split pairs 2)))
             (ensure-list keymaps)))))

(provide 'plus)
;;; plus.el ends here
