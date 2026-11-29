;;; early-init.el --- Before packages and the first frame  -*- lexical-binding: t -*-

;;; Commentary:

;; The configuration is read-only (it lives in the Nix store), so
;; move writable state to $XDG_STATE_HOME/jormungandr/.  Everything
;; else belongs in a module: autoload files are loaded before the
;; first frame, so a module's ;;;###autoload forms run early enough
;; for frame parameters.

;;; Code:

(require 'xdg)
(setq user-emacs-directory
      (file-name-as-directory (expand-file-name "jormungandr" (xdg-state-home))))

;; Options whose initial value derives from `user-emacs-directory' were
;; set before this file ran; set them again from the new value.
(mapc #'custom-reevaluate-setting
      '(abbrev-file-name
        auto-save-list-file-prefix
        custom-theme-directory
        package-quickstart-file
        package-user-dir))
(when (native-comp-available-p)
  (startup-redirect-eln-cache "eln-cache"))

;; Settings live in modules.  Customize may still save, but the file
;; is not loaded, so experiments last one session.
(setq custom-file (locate-user-emacs-file "custom.el"))

;;; early-init.el ends here
