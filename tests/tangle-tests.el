;;; tangle-tests.el --- Module packaging tests  -*- lexical-binding: t -*-

(require 'ert)
(require 'lisp-mnt)
(require 'cl-lib)

(defconst tangle-tests--script
  (or (getenv "TANGLE_SCRIPT")
      (expand-file-name "../nix/tangle.el" (file-name-directory load-file-name))))

(defun tangle-tests--run (source packages test)
  "Tangle SOURCE with PACKAGES, then call TEST in the generated buffer."
  (let* ((default-directory (make-temp-file "jormungandr-tangle-" t))
         (command-line-args-left (list "sample" packages)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "README.org")
            (insert source))
          (load tangle-tests--script nil t)
          (with-temp-buffer
            (insert-file-contents (expand-file-name "+sample.el"))
            (funcall test)))
      (delete-directory default-directory t))))

(ert-deftest tangle-package-requirements ()
  (tangle-tests--run
   "#+title: Sample\n#+begin_src emacs-lisp\n(use-package +base :demand t)\n(use-package consult :defer t)\n#+end_src\n#+begin_src emacs-lisp :tangle no\n(error \"example\")\n#+end_src\n"
   "+base consult"
   (lambda ()
     (should (equal (car (read-from-string (lm-header "Package-Requires")))
                    '((plus "0") (+base "0") (consult "0"))))
     (should (search-forward "(use-package plus :demand t)" nil t))
     (should (search-forward "(use-package +base :demand t)" nil t))
     (should-not (search-forward "(error" nil t))
     (goto-char (point-min))
     (check-parens))))

(ert-deftest tangle-rejects-legacy-needs ()
  (should (string-match-p
           "replace #\\+needs:"
           (error-message-string
            (should-error
             (tangle-tests--run "#+title: Legacy\n#+needs: consult\n" "" #'ignore))))))

(ert-deftest tangle-requires-title ()
  (should (string-match-p
           "needs a #\\+title:"
           (error-message-string
            (should-error
             (tangle-tests--run "#+begin_src emacs-lisp\n(message \"test\")\n#+end_src\n"
                                "" #'ignore))))))

(ert-deftest tangle-empty-module ()
  (tangle-tests--run
   "#+title: Empty\n" ""
   (lambda ()
     (should (equal (car (read-from-string (lm-header "Package-Requires")))
                    '((plus "0"))))
     (should (search-forward "(provide '+sample)" nil t)))))

;;; tangle-tests.el ends here
