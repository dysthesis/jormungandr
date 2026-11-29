;;; plus.el --- Module helpers  -*- lexical-binding: t -*-

;; Version: 0
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:

;; `+set' is `setopt' plus provenance.  Each file owns a hidden Custom
;; theme named after it (`+base.el' owns `+base'), so the core's own
;; theme bookkeeping records which module set which option:
;;
;;   (get 'fill-column 'theme-value)  ;=> ((+base 80))
;;
;; The themes are never in `custom-enabled-themes', so theme switchers
;; that disable every enabled theme leave them alone.

;;; Code:

;;;###autoload
(defmacro +set (&rest pairs)
  "Set each OPTION to VALUE in PAIRS, like `setopt', owned by this file.
PAIRS is OPTION VALUE...; each VALUE is evaluated in place.  The
settings go to the Custom theme named after the file being compiled
or loaded, or to the `user' theme when there is none (e.g. when
evaluating interactively).  An option that is not yet defined is
set when its `defcustom' runs.

\(fn [OPTION VALUE]...)"
  (unless (zerop (% (length pairs) 2))
    (signal 'wrong-number-of-arguments (list '+set (length pairs))))
  (let* ((file (macroexp-file-name))
         (theme (if file
                    ;; An ;;;###autoload'ed call is copied into
                    ;; FILE-autoloads.el; it still belongs to FILE.
                    (intern (replace-regexp-in-string
                             "-autoloads\\'" "" (file-name-base file)))
                  'user)))
    ;; Binding `custom--inhibit-theme-enable' applies the settings now,
    ;; without enabling the theme; `use-package' :custom does the same.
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
