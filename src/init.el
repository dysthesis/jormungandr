;;; init.el --- Load every module  -*- lexical-binding: t -*-

;;; Commentary:

;; A module is an Emacs package named `+NAME'.  Nix chooses which ones
;; are installed; the package system has already activated them.
;; `require' loads their dependencies first.

;;; Code:

(dolist (pkg (reverse package-activated-list))
  (when (string-prefix-p "+" (symbol-name pkg))
    (require pkg)))

;;; init.el ends here
