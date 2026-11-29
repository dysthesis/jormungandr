;;; tangle.el --- Turn a module's README.org into a package  -*- lexical-binding: t -*-

;;; Commentary:

;; Run in a module directory:
;;
;;   emacs -Q --batch -l tangle.el NAME "NEEDS"
;;
;; NEEDS is `#+needs:' as Nix read it; it must equal what Org reads, so
;; the two parsers cannot drift apart.  Every emacs-lisp block tangles
;; to +NAME.el unless it says otherwise (`:tangle no', `:tangle FILE').

;;; Code:

(require 'org)
(require 'ob-tangle)

(pcase-let* ((`(,name ,expected) command-line-args-left)
             (file (concat "+" name ".el"))
             (keywords (with-temp-buffer
                         (insert-file-contents "README.org")
                         (org-mode)
                         (org-collect-keywords '("TITLE" "NEEDS"))))
             (title (mapconcat #'identity (cdr (assoc "TITLE" keywords)) " "))
             (needs (mapcan #'split-string (cdr (assoc "NEEDS" keywords)))))
  (setq command-line-args-left nil)
  (when (string-empty-p title)
    (error "%s: README.org needs a #+title:" name))
  (unless (equal needs (split-string expected))
    (error "%s: Org reads #+needs: %S, Nix reads %S"
           name needs (split-string expected)))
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
            "(eval-when-compile (require 'plus))\n")
    (dolist (pkg needs)
      (when (string-prefix-p "+" pkg)
        (insert (format "(require '%s)\n" pkg))))
    (goto-char (point-max))
    (insert (format "\n(provide '+%s)\n;;; %s ends here\n" name file))))

;;; tangle.el ends here
