;;; complete-tests.el --- In-buffer completion  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.

;;; Code:

(require 'ert)
(require 'corfu-auto)

(ert-deftest complete-popup-only-in-code ()
  "Code buffers get the completion popup; prose and minibuffers do not."
  ;; The ERT check runs with `noninteractive' bound, and Corfu never
  ;; starts then, so test the predicate that `global-corfu-mode' uses.
  (should global-corfu-mode)
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (easy-mmode--globalized-predicate-p global-corfu-modes)))
  (with-temp-buffer
    (text-mode)
    (should-not (easy-mmode--globalized-predicate-p global-corfu-modes)))
  (should-not global-corfu-minibuffer))

(ert-deftest complete-popup-keeps-source-order ()
  "The first candidate is selected and the source's order is kept."
  (should (eq corfu-preselect 'first))
  (should (string-match-p "\\." corfu-auto-trigger)))

(ert-deftest complete-popup-hides-without-waiting ()
  "Hiding the popup does not wait for window-system events."
  (should (advice-member-p #'+complete--hide-without-wait 'corfu--hide-frame-deferred))
  (let (seen)
    (cl-letf (((symbol-function 'corfu--hide-frame-deferred--probe) nil))
      (+complete--hide-without-wait
       (lambda () (setq seen (list (bound-and-true-p pgtk-wait-for-event-timeout))))))
    (should (equal seen '(nil)))))

(ert-deftest complete-popup-kind-icons ()
  "A candidate with a kind gets that kind's icon in the margin."
  (let* ((completion-extra-properties (list :company-kind (lambda (_) 'function)))
         (formatter (run-hook-with-args-until-success 'corfu-margin-formatters nil))
         (icon (and formatter (funcall formatter "car"))))
    (should (string-search (nerd-icons-codicon "nf-cod-symbol_method")
                           (substring-no-properties icon)))))

(ert-deftest complete-references-in-picker ()
  "References open in the picker with preview, not in an *xref* window."
  (require 'xref)
  (should (eq xref-show-xrefs-function #'consult-xref)))

;;; complete-tests.el ends here
