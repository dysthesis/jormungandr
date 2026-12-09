;;; init.el --- Load every module  -*- lexical-binding: t -*-

;;; Commentary:

;; Load in name order, not package activation order.  The order check
;; sets JORMUNGANDR_REVERSE to show that the result does not depend on it.

;;; Code:

(dolist (pkg (sort (seq-filter (lambda (pkg) (string-prefix-p "+" (symbol-name pkg)))
                               package-activated-list)
                   :lessp #'string< :reverse (getenv "JORMUNGANDR_REVERSE")))
  (require pkg))

;;; init.el ends here
