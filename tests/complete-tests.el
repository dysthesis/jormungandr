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

(defun complete-tests--matches (input candidates annotations)
  "Return the CANDIDATES that INPUT matches in a minibuffer.
ANNOTATIONS is an alist from candidate to annotation."
  (let ((table (lambda (string pred action)
                 (if (eq action 'metadata)
                     `(metadata (annotation-function
                                 . ,(lambda (cand) (alist-get cand annotations nil nil #'equal))))
                   (complete-with-action action candidates string pred)))))
    ;; Orderless reads the annotations only in a minibuffer.
    (with-current-buffer (window-buffer (minibuffer-window))
      (setq-local minibuffer-completion-table table
                  minibuffer-completion-predicate nil)
      (unwind-protect
          (progn
            (insert input)
            (let ((matches (completion-all-completions input table nil (length input))))
              (when matches (setcdr (last matches) nil))
              (mapcar #'substring-no-properties matches)))
        (erase-buffer)
        (kill-local-variable 'minibuffer-completion-table)))))

(ert-deftest complete-query-affixes ()
  "An affix character changes how one part of a query matches."
  (require 'orderless)
  (let ((candidates '("delete-other-windows" "split-window-below" "make-frame"))
        (annotations '(("delete-other-windows" . "Make WINDOW fill its frame.")
                       ("split-window-below" . "Split WINDOW-TO-SPLIT in two.")
                       ("make-frame" . "Return a newly created frame."))))
    (should (equal (complete-tests--matches "window @frame" candidates annotations)
                   '("delete-other-windows")))
    (should (equal (complete-tests--matches "window frame@" candidates annotations)
                   '("delete-other-windows")))
    (should (equal (complete-tests--matches "`swb" candidates annotations)
                   '("split-window-below")))
    (should (equal (complete-tests--matches "window !other" candidates annotations)
                   '("split-window-below")))
    (should (equal (complete-tests--matches "^make" candidates annotations)
                   '("make-frame")))))

(ert-deftest complete-search-splits-at-comma ()
  "The text before the first comma goes to the search program."
  (require 'consult)
  (let* ((style (alist-get consult-async-split-style consult-async-split-styles-alist))
         (input "error,handler !test")
         (split (funcall (plist-get style :function) input style)))
    (should (equal (substring-no-properties (car split)) "error"))
    (should (equal (substring input (cadr split)) "handler !test"))))

(ert-deftest complete-search-programs ()
  "Searches find ripgrep and fd, and Xref searches files with ripgrep."
  (should (executable-find "rg"))
  (should (executable-find "fd"))
  (require 'xref)
  (should (eq xref-search-program 'ripgrep))
  (let* ((dir (make-temp-file "complete-rg" t))
         (file (expand-file-name "a.txt" dir)))
    (with-temp-file file (insert "one\nneedle two\n"))
    (let ((xrefs (xref-matches-in-files "needle" (list file))))
      (should (= (length xrefs) 1))
      (should (= (xref-location-line (xref-item-location (car xrefs))) 2)))))

(ert-deftest complete-sorting-by-use ()
  "Prescient sorts candidates by use; Orderless still filters them."
  (should (and vertico-prescient-mode corfu-prescient-mode prescient-persist-mode))
  (should (eq vertico-sort-function #'prescient-completion-sort))
  (should (eq corfu-sort-function #'prescient-completion-sort))
  (should (equal completion-styles '(orderless basic)))
  (should-not (keymapp (keymap-lookup vertico-map "M-s")))
  (prescient-remember "zzz-complete-tests")
  (should (equal (prescient-completion-sort (list "a" "zzz-complete-tests"))
                 '("zzz-complete-tests" "a"))))

(ert-deftest complete-words-only-in-code ()
  "Words from other buffers complete in code, not in comments."
  (should (memq #'cape-file (default-value 'completion-at-point-functions)))
  (should (memq #'+complete-dabbrev-in-code
                (default-value 'completion-at-point-functions)))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(setq complete-tests-word 1)\n;; complete-tests-w")
    (should-not (+complete-dabbrev-in-code))
    (insert "\n(complete-tests-w")
    (pcase-let ((`(,beg ,end ,table . ,_) (+complete-dabbrev-in-code)))
      (should (member "complete-tests-word"
                      (all-completions (buffer-substring beg end) table))))))

(ert-deftest complete-picker-keys ()
  "Prompts have keys for quick selection, mass actions and export."
  (should (eq (keymap-lookup vertico-map "C-'") #'vertico-quick-jump))
  (should (eq (keymap-lookup vertico-map "C-\"") #'+complete-quick-act))
  (should (eq (keymap-lookup vertico-map "C->") #'embark-act-all))
  (should (eq (keymap-lookup vertico-map "C-c C-o") #'embark-export))
  (should (memq #'vertico-repeat-save minibuffer-setup-hook))
  (should (eq (keymap-lookup global-map "M-s d") #'consult-fd))
  (should (eq (keymap-lookup global-map "M-s L") #'consult-line-multi))
  (should (eq (keymap-lookup global-map "C-c i") #'consult-info))
  (should (eq (keymap-lookup global-map "C-c m") #'consult-man)))

;;; complete-tests.el ends here
