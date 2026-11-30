;;; tangle.el --- Turn a module's README.org into a package  -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the module directory:
;;
;;   emacs -Q --batch -l tangle.el NAME "PACKAGES"
;;
;; PACKAGES comes from emacs-overlay's use-package parser.  Nix uses
;; the same list for build inputs and the generated Package-Requires.
;; Lisp blocks go into +NAME.el unless a block sets :tangle explicitly.

;;; Code:

(require 'org)
(require 'ob-tangle)

(pcase-let* ((`(,name ,packages) command-line-args-left)
             (file (concat "+" name ".el"))
             (keywords (with-temp-buffer
                         (insert-file-contents "README.org")
                         (org-mode)
                         (org-collect-keywords '("TITLE" "NEEDS"))))
             (title (mapconcat #'identity (cdr (assoc "TITLE" keywords)) " "))
             (needs (split-string packages)))
  (setq command-line-args-left nil)
  (when (string-empty-p title)
    (error "%s: README.org needs a #+title:" name))
  (when (assoc "NEEDS" keywords)
    (error "%s: replace #+needs: with use-package declarations" name))
  (setf (alist-get :tangle org-babel-default-header-args) "yes"
        (alist-get :comments org-babel-default-header-args) "link")
  (org-babel-tangle-file "README.org" file "emacs-lisp")
  (with-temp-file file
    (when (file-exists-p file)
      (insert-file-contents file))
    (goto-char (point-min))
    (insert (format ";;; %s --- %s  -*- lexical-binding: t -*-\n" file title)
            ";; Version: 0\n"
            (format ";; Package-Requires: %S\n"
                    (mapcar (lambda (pkg) (list (intern pkg) "0"))
                            (cons "plus" needs)))
            ";;; Code:\n"
            "(eval-when-compile\n"
            "  (require 'use-package)\n"
            "  (use-package plus :demand t))\n")
    ;; Module dependencies must also be available to the byte compiler.
    (dolist (package needs)
      (when (string-prefix-p "+" package)
        (insert (format "(require '%s)\n" package))))
    (goto-char (point-max))
    (insert (format "\n(provide '+%s)\n;;; %s ends here\n" name file))))

;;; tangle.el ends here
