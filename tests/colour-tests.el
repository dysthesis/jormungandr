;;; colour-tests.el --- Colour regression tests -*- lexical-binding: t -*-

(require 'ert)
(require 'colour)
(require 'solaire-mode)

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
