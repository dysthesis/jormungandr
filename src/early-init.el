;;; early-init.el --- Before packages and the first frame  -*- lexical-binding: t -*-

;;; Commentary:

;; The init files live in the read-only Nix store. Redirect writable
;; state before Emacs activates packages.

;;; Code:

;; Startup allocates tens of megabytes of short-lived data. Defer garbage
;; collection until init finishes; `+base' then sets the runtime policy.
(setq gc-cons-threshold most-positive-fixnum)

(require 'xdg)
(setq user-emacs-directory
      (file-name-as-directory (expand-file-name "jormungandr" (xdg-state-home))))

;; Emacs computed these paths before we changed `user-emacs-directory'.
(mapc #'custom-reevaluate-setting
      '(abbrev-file-name
        auto-save-list-file-prefix
        custom-theme-directory
        package-quickstart-file
        package-user-dir))
(when (native-comp-available-p)
  (startup-redirect-eln-cache "eln-cache"))

;; Customize can save settings, but startup does not load them.
(setq custom-file (locate-user-emacs-file "custom.el"))

;;; early-init.el ends here
