;;; early-init.el --- Before packages and the first frame  -*- lexical-binding: t -*-

;;; Commentary:

;; The init files live in the read-only Nix store.

;;; Code:

;; `+base' sets the runtime policy.
(setq gc-cons-threshold most-positive-fixnum)

;; The handlers do not apply to compiled package files and cost 30 ms
;; of init.  Restore them, with any that init added, first after init.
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

;; Emacs computed these before `user-emacs-directory' changed.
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

(setq custom-file (locate-user-emacs-file "custom.el"))

;;; early-init.el ends here
