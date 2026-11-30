;;; init.el --- Load every module  -*- lexical-binding: t -*-

;;; Commentary:

;; The wrapper supplies the packages. Load modules in name order so
;; startup does not depend on package activation order. Each module
;; requires its own module dependencies first. The order check sets
;; JORMUNGANDR_REVERSE to load them in reverse to show that the result
;; does not depend on this order.

;;; Code:

(dolist (pkg (sort (seq-filter (lambda (pkg) (string-prefix-p "+" (symbol-name pkg)))
                               package-activated-list)
                   (if (getenv "JORMUNGANDR_REVERSE")
                       (lambda (a b) (string< b a))
                     #'string<)))
  (require pkg))

;;; init.el ends here
