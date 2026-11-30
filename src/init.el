;;; init.el --- Load every module  -*- lexical-binding: t -*-

;;; Commentary:

;; The wrapper supplies the packages. Requiring each activated module
;; also loads its module dependencies if needed.

;;; Code:

(dolist (pkg (reverse package-activated-list))
  (when (string-prefix-p "+" (symbol-name pkg))
    (require pkg)))

;;; init.el ends here
