;;; check.el --- Fail the build on a bad configuration  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with `emacs --fg-daemon -l check.el'.
;; Fail on startup errors or warnings, modules that did not load,
;; invalid `+set' options or values, shared option or key ownership,
;; keys that another active keymap hides, options that modules change
;; without `+set', work on every keystroke or redisplay that is not
;; reviewed, and short repeating timers.

;;; Code:

(require 'help-fns)
(require 'wid-edit)
;; Defines Custom types such as `hook'.
(require 'cus-edit)
;; Modules bind keys in these when they load.
(require 'grep)
(require 'xref)
(require 'nael)

(defun check--module-p (symbol)
  "Return non-nil if SYMBOL uses the module prefix."
  (string-prefix-p "+" (symbol-name symbol)))

(defun check--modules ()
  "Return the Custom themes that record module settings."
  (seq-filter #'check--module-p custom-known-themes))

(defun check--option (theme option expr)
  "Return a diagnostic if EXPR is not a valid setting for OPTION in THEME."
  (unless (custom-variable-p option)
    ;; Use the same lazy lookup as `describe-variable'.
    (help--load-prefixes
     (radix-tree-prefixes (help-definition-prefixes) (symbol-name option))))
  (custom-load-symbol option)
  (let ((type (get option 'custom-type)))
    (cond ((not (custom-variable-p option))
           (format "%s: `%s' is not a user option" theme option))
          ((and type (not (widget-apply (widget-convert type)
                                        :match (eval expr t))))
           (format "%s: `%s' is not of type %S" theme option type)))))

;;;; Startup

(defun check--startup ()
  "Report startup errors, warnings and modules that did not load."
  (let (problems)
    (when init-file-had-error
      (push "startup: init file signalled an error" problems))
    (dolist (pkg package-activated-list)
      (when (and (check--module-p pkg) (not (featurep pkg)))
        (push (format "%s: installed but not loaded" pkg) problems)))
    (with-current-buffer "*Messages*"
      (goto-char (point-min))
      (while (re-search-forward "^\\(?:Error\\|Warning\\).*$" nil t)
        (push (concat "startup: " (match-string 0)) problems)))
    ;; early-init.el removes the handlers during init only.
    (unless (rassq 'jka-compr-handler file-name-handler-alist)
      (push "startup: file name handlers not restored" problems))
    (let* ((file (expand-file-name "x" temporary-file-directory))
           (auto-save (with-temp-buffer
                        (setq buffer-file-name file)
                        (make-auto-save-file-name))))
      (dolist (name (list auto-save (make-lock-file-name file)))
        (unless (and (file-in-directory-p name user-emacs-directory)
                     (file-directory-p (file-name-directory name)))
          (push (format "files: %s is not in an existing state directory" name)
                problems))))
    (when-let* ((warnings (get-buffer "*Warnings*")))
      (push (concat "startup: " (with-current-buffer warnings (buffer-string)))
            problems))
    ;; Data directories on `load-path' slow every later load.  Add .nosearch.
    (when (> (length load-path) 150)
      (push (format "startup: load-path has %d directories; hide data directories with .nosearch"
                    (length load-path))
            problems))
    (nreverse problems)))

;;;; Options

(defun check--settings ()
  "Report invalid `+set' options and options set by two modules."
  (let (problems)
    (dolist (theme (check--modules))
      (pcase-dolist (`(,prop ,symbol ,_ ,expr) (get theme 'theme-settings))
        (let ((owners (seq-filter (lambda (owner) (memq owner (check--modules)))
                                  (mapcar #'car (get symbol prop)))))
          (when (and (cdr owners) (eq theme (car (last owners))))
            (push (format "`%s' is set by %s" symbol
                          (mapconcat #'symbol-name owners ", "))
                  problems)))
        (when (eq prop 'theme-value)
          (when-let* ((problem (check--option theme symbol expr)))
            (push problem problems))
          ;; Code other than `+set' changed an owned option.
          (when (and (eq theme (caar (get symbol 'theme-value)))
                     (default-boundp symbol)
                     (not (equal (eval expr t) (default-value symbol))))
            (push (format "`%s' differs from the value %s set" symbol theme)
                  problems)))))
    (nreverse problems)))

(defconst check-unowned-options
  '(;; Emacs sets these from the environment at startup.
    charset-map-path keyboard-coding-system shell-file-name
    ;; Startup and the Nix wrapper.
    custom-enabled-themes custom-file gc-cons-threshold
    package-quickstart-file treesit-extra-load-path user-lisp-directory
    ;; Autoload forms run before `+set' is defined.
    initial-frame-alist default-frame-alist
    ;; Packages adjust these when their modes start.
    echo-keystrokes make-cursor-line-fully-visible major-mode-remap-alist
    ;; Org registers built-in link handlers as their libraries load.
    org-link-parameters
    savehist-additional-variables
    ;; envrc adds its menu to this keymap option when it loads.
    envrc-command-map
    ;; Ghostel loads Tramp, which reads these from the host.
    tramp-completion-multi-hop-methods tramp-default-host-alist
    tramp-default-method-alist tramp-default-user-alist tramp-remote-path
    ;; nael registers Lean's encoding and Org source blocks when it loads.
    file-coding-system-alist org-src-lang-modes
    ;; evil-ghostel sets the initial state of terminals when it loads.
    evil-insert-state-modes
    ;; evil-collection-magit and Majutsu set the initial states of their
    ;; buffers when they load.
    evil-emacs-state-modes
    ;; Magit and Majutsu exclude their message files when they load.
    recentf-exclude
    ;; doom-modeline replaces the mode line and Flymake's lighter when
    ;; it starts.
    mode-line-format flymake-mode-line-format)
  "Options that may differ from their standard value without an owner.
Emacs, the wrapper or a package sets each one.")

(defun check--unowned ()
  "Report options whose value differs from the standard without an owner.
Without this check, a `setq' on an option hides it from the
ownership checks.  Hooks are exempt because modes add to them."
  (let (problems)
    (mapatoms
     (lambda (symbol)
       (when (and (custom-variable-p symbol)
                  (default-boundp symbol)
                  (eq (indirect-variable symbol) symbol)
                  ;; Options autoloaded but not yet defined have no
                  ;; standard value to compare with.
                  (get symbol 'standard-value)
                  (not (get symbol 'theme-value))
                  (not (memq symbol check-unowned-options))
                  (not (string-match-p "-\\(?:hook\\|functions\\)\\'"
                                       (symbol-name symbol))))
         (pcase (condition-case nil
                    (list (eval (car (get symbol 'standard-value)) t))
                  (error nil))
           (`(,standard)
            (unless (equal standard (default-value symbol))
              (push (format "`%s' changed without `+set'" symbol)
                    problems)))))))
    (sort problems #'string<)))

;;;; Keys

(defconst check-key-contexts
  '((global-map)
    (evil-normal-state-map evil-normal-state)
    (evil-visual-state-map evil-visual-state)
    (evil-insert-state-map evil-insert-state)
    (vertico-map minibuffer)
    (y-or-n-p-map y-or-n-p)
    (evil-motion-state-map evil-normal-state)
    (evil-motion-state-map evil-visual-state)
    (evil-outer-text-objects-map check--outer-objects)
    (evil-inner-text-objects-map check--inner-objects)
    (org-mode-map check--org-normal)
    (org-mode-map check--org-visual)
    (org-mode-map check--org-insert)
    (+org-evil-normal-map check--org-normal)
    (+org-evil-visual-map check--org-visual)
    (+org-evil-insert-map check--org-insert)
    (+org-evil-agenda-map check--org-agenda)
    (evil-ghostel-mode-map check--ghostel-insert)
    (magit-mode-map check--magit-normal)
    (magit-diff-mode-map check--magit-diff-normal)
    (magit-blame-read-only-mode-map check--magit-blame-normal)
    (git-rebase-mode-map check--git-rebase-normal)
    (+vc-magit-normal-map check--magit-normal)
    (+vc-magit-visual-map check--magit-visual)
    (+vc-majutsu-normal-map check--majutsu-normal)
    (+vc-majutsu-visual-map check--majutsu-visual)
    (+evil-grep-normal-map check--grep-normal)
    (+evil-grep-edit-normal-map check--grep-edit-normal)
    (+evil-xref-normal-map check--xref-normal)
    (+evil-xref-edit-normal-map check--xref-edit-normal)
    (typst-ts-mode-map check--typst-normal)
    (typst-ts-mode-map check--typst-insert)
    (nael-mode-map check--lean-normal)
    (nael-mode-map check--lean-insert))
  "Where to look up a key bound in a keymap, as (KEYMAP ENTER).
ENTER is a function that makes KEYMAP active in a text buffer, or
`minibuffer' for maps active during completion.  A global key is
checked in each Evil state.")

(defun check--outer-objects ()
  "Make the outer text objects map the only active map but the global one.
Evil's state maps reach it through the `a' prefix, which they all share."
  (evil-local-mode -1)
  (use-local-map evil-outer-text-objects-map))
(defun check--inner-objects ()
  "Make the inner text objects map the only active map but the global one."
  (evil-local-mode -1)
  (use-local-map evil-inner-text-objects-map))
(defun check--org-normal ()
  "Enter Org's Normal state for binding checks."
  (org-mode)
  (evil-normal-state))
(defun check--org-visual ()
  "Enter Org's Visual state for binding checks."
  (org-mode)
  (evil-visual-state))
(defun check--org-insert ()
  "Enter Org's Insert state for binding checks."
  (org-mode)
  (evil-insert-state))
(defun check--org-agenda ()
  "Enter Agenda's Motion state for binding checks."
  (org-agenda-mode)
  (evil-motion-state))
(defun check--ghostel-insert ()
  "Enter a ghostel terminal's Insert state for binding checks."
  (require 'ghostel)
  (ghostel-mode)
  (evil-insert-state))
(defun check--typst-normal ()
  "Enter a Typst buffer's Normal state for binding checks."
  (typst-ts-mode)
  (evil-normal-state))
(defun check--typst-insert ()
  "Enter a Typst buffer's Insert state for binding checks."
  (typst-ts-mode)
  (evil-insert-state))
(defun check--lean-normal ()
  "Enter a Lean buffer's Normal state for binding checks."
  (nael-mode)
  (evil-normal-state))
(defun check--lean-insert ()
  "Enter a Lean buffer's Insert state for binding checks."
  (nael-mode)
  (evil-insert-state))
(defun check--magit-normal ()
  "Enter a Magit buffer's Normal state for binding checks."
  (magit-mode)
  (evil-normal-state))
(defun check--magit-visual ()
  "Enter a Magit buffer's Visual state for binding checks."
  (magit-mode)
  (evil-visual-state))
(defun check--magit-diff-normal ()
  "Enter a Magit diff buffer's Normal state for binding checks."
  (magit-diff-mode)
  (evil-normal-state))
(defun check--magit-blame-normal ()
  "Enter Normal state in a file that Magit blames, for binding checks."
  (magit-blame-read-only-mode)
  (evil-normal-state))
(defun check--git-rebase-normal ()
  "Enter a rebase list's Normal state for binding checks."
  (git-rebase-mode)
  (evil-normal-state))
(defun check--majutsu-normal ()
  "Enter a Majutsu buffer's Normal state for binding checks."
  (majutsu-mode)
  (evil-normal-state))
(defun check--majutsu-visual ()
  "Enter a Majutsu buffer's Visual state for binding checks."
  (majutsu-mode)
  (evil-visual-state))
(defun check--grep-normal ()
  "Enter a Grep buffer's Normal state for binding checks."
  (grep-mode)
  (evil-normal-state))
(defun check--grep-edit-normal ()
  "Edit a Grep buffer in Normal state for binding checks."
  (grep-mode)
  (grep-change-to-grep-edit-mode)
  (evil-normal-state))
(defun check--xref-normal ()
  "Enter an Xref buffer's Normal state for binding checks."
  (xref--xref-buffer-mode)
  (evil-normal-state))
(defun check--xref-edit-normal ()
  "Edit an Xref buffer in Normal state for binding checks."
  (xref--xref-buffer-mode)
  (xref-change-to-xref-edit-mode)
  (evil-normal-state))
(defun check--lookup (key enter)
  "Return the effective binding of KEY after calling ENTER.
Start in a fresh `text-mode' buffer.  For `minibuffer', use
Vertico's local map in a buffer with the minibuffer's minor modes,
because a daemon without a frame cannot read from the minibuffer.
For `y-or-n-p', use the map that `y-or-n-p' reads with."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (pcase enter
      ('minibuffer
       ;; Evil is off in the minibuffer unless `evil-want-minibuffer'.
       (when (and (fboundp 'evil-local-mode)
                  (not (bound-and-true-p evil-want-minibuffer)))
         (evil-local-mode -1))
       (use-local-map vertico-map))
      ;; The map that `y-or-n-p' reads its answer with.
      ('y-or-n-p
       (when (fboundp 'evil-local-mode) (evil-local-mode -1))
       (use-local-map (make-composed-keymap y-or-n-p-map query-replace-map)))
      (_ (text-mode)
         (when enter (funcall enter))))
    (key-binding (key-parse key))))

(defconst check-hidden-keys
  '((global-map "C-." evil-normal-state))
  "Module keys that another keymap hides on purpose, as (KEYMAP KEY ENTER).
Document each one in the module that binds the key.")

(defun check--contexts (keymap)
  "Return the (KEYMAP ENTER) contexts in which to check KEYMAP.
Check a global key in each Evil state, where state maps can hide it."
  (if (eq keymap 'global-map)
      (seq-filter (lambda (context) (memq (cadr context)
                                          '(evil-normal-state evil-insert-state)))
                  check-key-contexts)
    (seq-filter (lambda (context) (eq (car context) keymap))
                check-key-contexts)))

(defun check--same-prefix-p (expected actual)
  "Return non-nil if prefix keymap ACTUAL binds each key in EXPECTED alike."
  (catch 'differ
    (map-keymap (lambda (event def)
                  (let ((found (lookup-key actual (vector event))))
                    (unless (or (equal found def)
                                (and (keymapp def) (keymapp found)
                                     (check--same-prefix-p def found)))
                      (throw 'differ nil))))
                expected)
    t))

(defun check--keys ()
  "Report keys that two modules bind and keys that another map hides."
  (let (problems seen)
    (pcase-dolist (`(,owner ,keymap ,key ,def) (reverse plus-bindings))
      (let ((other (alist-get (cons keymap key) seen nil nil #'equal)))
        (when (and other (not (eq other owner)))
          (push (format "`%s' in `%s' is bound by %s and %s"
                        key keymap other owner)
                problems)))
      (push (cons (cons keymap key) owner) seen)
      (let ((contexts (check--contexts keymap)))
        (unless contexts
          (push (format "%s: add `%s' to `check-key-contexts'" owner keymap)
                problems))
        (pcase-dolist (`(,_ ,enter) contexts)
          (let ((actual (check--lookup key enter)))
            (unless (or (equal actual def)
                        (member (list keymap key enter) check-hidden-keys)
                        ;; Emacs merges prefix maps from several keymaps.
                        (and (keymapp def) (keymapp actual)
                             (check--same-prefix-p def actual)))
              (push (format "%s: `%s' in `%s' is hidden by `%s'%s"
                            owner key keymap
                            (if (symbolp actual) actual "a keymap or lambda")
                            (if enter (format " in %s" enter) ""))
                    problems))))))
    (nreverse problems)))

;;;; Responsiveness

(defconst check-per-command-functions
  '(;; Emacs
    tooltip-hide global-hl-line-window-redisplay
    redisplay--update-region-highlight window--adjust-process-windows
    ;; Packages
    evil-repeat-pre-hook evil-repeat-post-hook evil-refresh-cursor
    evil-insert-repeat-hook evil-maybe-remove-spaces
    which-key--hide-popup repeat-post-hook
    gcmh-set-high-threshold gcmh-register-idle-gc
    ;; Magit: one `setq'.
    magit-pre-command-hook
    ;; doom-modeline: one `setq', an idle timer, window parameters.
    doom-modeline-refresh-bars doom-modeline-invalidate-huds
    doom-modeline-refresh-buffer-file-state-icon
    ;; Framework
    latency--pre-command latency--post-command)
  "Functions reviewed to run on every command or redisplay.
Each must take far less than 1 ms.  A function added here runs on
every key press, so it must not scan buffers, call processes or
read files.")

(defconst check-per-command-hooks
  '(pre-command-hook post-command-hook pre-redisplay-functions
    window-configuration-change-hook)
  "Hooks that run on every command, redisplay or window change.")

(defun check--responsiveness ()
  "Report unreviewed per-command functions and short repeating timers."
  (let (problems)
    (dolist (hook check-per-command-hooks)
      (dolist (fn (default-value hook))
        (unless (or (eq fn t) (memq fn check-per-command-functions))
          (push (format "`%s' runs on `%s'; defer the work with an idle timer, or review it and add it to `check-per-command-functions'"
                        fn hook)
                problems))))
    (dolist (timer timer-list)
      (let ((repeat (timer--repeat-delay timer)))
        (when (and (numberp repeat) (< repeat 1))
          (push (format "`%s' repeats every %ss" (timer--function timer) repeat)
                problems))))
    (nreverse problems)))

;;;; Dependencies

(defvar check-indirect-needs
  '((+complete embark-consult)
    (+vc vc-jj) (+vc git-modes) (+evil evil-anzu))
  "Dependencies a module needs only for their side effects, as
\(MODULE PACKAGE).  No symbol in the module names them:
`embark-consult' integrates Embark with Consult when both load;
`vc-jj' registers a VC backend from its autoloads; `git-modes'
registers file modes from its autoloads; `evil-anzu' advises Evil's
search commands when it loads.")

(defun check--symbols (file)
  "Return a hash table of every symbol read from FILE."
  (let ((symbols (make-hash-table :test 'eq)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (cl-labels ((walk (form)
                    (cond ((symbolp form) (puthash form t symbols))
                          ((eq (car-safe form) 'use-package)
                       ;; A declaration alone is not evidence of use.
                       (walk (cddr form)))
                      ((consp form) (walk (car form)) (walk (cdr form)))
                          ((vectorp form) (seq-doseq (x form) (walk x))))))
        (condition-case nil
            (while t (walk (read (current-buffer))))
          (end-of-file nil))))
    symbols))

(defun check--unused-needs ()
  "Report packages in a module's package requirements that its code never names.
A package counts as used if the module mentions its feature or a
symbol with its prefix.  This is a heuristic."
  (require 'lisp-mnt)
  (let (problems)
    (dolist (module (seq-filter #'check--module-p package-activated-list))
      (when-let* ((file (locate-library (format "%s.el" module))))
        (let ((symbols (check--symbols file))
              (needs (with-temp-buffer
                       (insert-file-contents file)
                       (mapcar #'car (car (read-from-string
                                           (or (lm-header "Package-Requires") "nil")))))))
          (dolist (package needs)
            (unless (or (memq package '(plus emacs))
                        (check--module-p package)
                        (member (list module package) check-indirect-needs))
              (let ((prefix (concat (symbol-name package) "-"))
                    used)
                (maphash (lambda (symbol _)
                           (when (or (eq symbol package)
                                     (string-prefix-p prefix (symbol-name symbol)))
                             (setq used t)))
                         symbols)
                (unless used
                  (push (format "%s: needs `%s' but never uses it" module package)
                        problems))))))))
    (nreverse problems)))

;;;; Report

(let ((problems (append (check--startup) (check--settings) (check--unowned)
                        (check--keys) (check--responsiveness)
                        (check--unused-needs))))
  (dolist (problem problems)
    (message "check: %s" problem))
  (message "check: %d modules, %d problems"
           (seq-count #'check--module-p package-activated-list)
           (length problems))
  (kill-emacs (if problems 1 0)))

;;; check.el ends here
