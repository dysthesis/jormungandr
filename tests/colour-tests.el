;;; colour-tests.el --- Colour regression tests -*- lexical-binding: t -*-

(require 'ert)
(require 'colour)
(require 'solaire-mode)

(ert-deftest colour-first-frame-follows-palette ()
  "Package activation sets the same main colours as the runtime palette."
  (let ((roles (colour-resolved-roles)))
    (should (equal (alist-get 'background-color initial-frame-alist)
                   (cadr (assq 'bg roles))))
    (should (equal (alist-get 'foreground-color initial-frame-alist)
                   (cadr (assq 'fg roles))))))

(ert-deftest colour-first-frame-resolves-literals-and-blends ()
  "Resolve literals and blends before installing the runtime palette."
  (let* ((palette '((black "#000000") (white "#ffffff")))
         (roles '((bg "#121212") (fg (blend black white 0.5))))
         (initial-frame-alist nil))
    (colour-set-initial-frame palette roles)
    (should (equal (alist-get 'background-color initial-frame-alist) "#121212"))
    (should (equal (alist-get 'foreground-color initial-frame-alist) "#808080"))))

(ert-deftest colour-box-colour-resolves ()
  "Resolve a role in a :box :color, and leave the other box keys alone."
  (should (equal (colour--attributes '(:box (:line-width 2 :color red))
                                     '((red "#ff0000")))
                 '(:box (:line-width 2 :color "#ff0000"))))
  (should (equal (colour--attributes '(:box t) nil) '(:box t))))

(ert-deftest colour-surface-policy ()
  "Keep file and non-file buffers black and the mode line lighter."
  (let* ((roles (colour-resolved-roles))
         (bg (cadr (assq 'bg roles)))
         (alt (cadr (assq 'bg-alt roles)))
         (bar (cadr (assq 'bg-mode-line roles))))
    (should (equal bg "#000000"))
    (should (equal (cadr (assq 'fg roles)) "#ffffff"))
    (should (equal alt "#000000"))
    (should (equal bar "#222222"))
    (should (equal (face-attribute 'solaire-default-face :background) alt))))

(ert-deftest colour-solaire-buffer-selection ()
  "Solaire remaps non-file buffers, not file buffers."
  (should solaire-global-mode)
  (with-temp-buffer
    (fundamental-mode)
    (should solaire-mode)
    (should (assq 'default face-remapping-alist)))
  (with-temp-buffer
    (setq buffer-file-name "/tmp/colour-regression.txt")
    (fundamental-mode)
    (should-not solaire-mode)))

(ert-deftest colour-solaire-after-theme-reload ()
  "Reloading the theme preserves Solaire support and its surface."
  (load-theme 'modus-vivendi t)
  (with-temp-buffer
    (fundamental-mode)
    (should solaire-mode)
    (should (equal (face-attribute 'solaire-default-face :background)
                   "#000000"))))

(ert-deftest colour-registered-faces-follow-policy ()
  "Changing one role also updates package faces registered later."
  (let ((original colour-roles))
    (unwind-protect
        (progn
          (customize-set-variable
           'colour-roles
           (cons '(bg-alt "#121212")
                 (assq-delete-all 'bg-alt (copy-tree original))))
          (should (equal (face-attribute 'solaire-default-face :background)
                         "#121212")))
      (customize-set-variable 'colour-roles original))))

;;; colour-tests.el ends here
