;;; early-init.el --- Before packages and the first frame  -*- lexical-binding: t -*-

;;; Commentary:

;; The init files live in the read-only Nix store. Redirect writable
;; state before Emacs activates packages.

;;; Code:

;; Startup allocates tens of megabytes of short-lived data. Defer garbage
;; collection until init finishes; `+base' then sets the runtime policy.
(setq gc-cons-threshold most-positive-fixnum)

;; Each `load' during init matches every candidate file name against
;; `file-name-handler-alist'.  The packages ship compiled files, so
;; no handler applies.  Without the handlers, init takes 130 ms, not
;; 160 ms.  Restore them first after init, together with any handler
;; that init added.
(let ((handlers file-name-handler-alist))
  (setq file-name-handler-alist nil)
  (add-hook 'after-init-hook
            (lambda ()
              (setq file-name-handler-alist
                    (delete-dups (append file-name-handler-alist handlers))))
            -100))

(require 'xdg)
(setq user-emacs-directory
      (file-name-as-directory (expand-file-name "jormungandr" (xdg-state-home))))

;; Emacs computed these paths before we changed `user-emacs-directory'.
(mapc #'custom-reevaluate-setting
      '(abbrev-file-name
        auto-save-list-file-prefix
        custom-theme-directory
        package-user-dir))
;; Nix generates the quickstart file next to this one.
(setq package-quickstart-file
      (expand-file-name "package-quickstart.el" (file-name-directory load-file-name)))
(when (native-comp-available-p)
  (startup-redirect-eln-cache "eln-cache"))

;; Customize can save settings, but startup does not load them.
(setq custom-file (locate-user-emacs-file "custom.el"))

;;; early-init.el ends here
