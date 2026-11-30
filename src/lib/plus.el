;;; plus.el --- Module helpers  -*- lexical-binding: t -*-

;; Version: 0
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:

;; `+set' records option ownership in a Custom theme named after the
;; source file. For example, (get 'fill-column 'theme-value) can return
;; ((+base 80)). The themes are not enabled, so switching display themes
;; does not disable module settings.

;;; Code:

;;;###autoload
(defmacro +set (&rest pairs)
  "Set each OPTION to VALUE and record which file set it.
Evaluate VALUE where the call runs.  Use the `user' theme if there
is no source file.  If OPTION is not defined yet, Custom applies
the setting when `defcustom' runs.

\(fn [OPTION VALUE]...)"
  (unless (zerop (% (length pairs) 2))
    (signal 'wrong-number-of-arguments (list '+set (length pairs))))
  (let* ((file (macroexp-file-name))
         (theme (if file
                    ;; Map copied autoload forms back to the source theme.
                    (intern (replace-regexp-in-string
                             "-autoloads\\'" "" (file-name-base file)))
                  'user)))
    ;; Apply settings now without enabling the theme.
    `(let ((custom--inhibit-theme-enable nil))
       (unless (custom-theme-p ',theme)
         (custom-declare-theme ',theme nil))
       (custom-theme-set-variables
        ',theme
        ,@(mapcar (lambda (pair)
                    `(list ',(car pair) (list 'quote ,(cadr pair))))
                  (seq-split pairs 2))))))

(provide 'plus)
;;; plus.el ends here
