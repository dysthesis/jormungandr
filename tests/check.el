;;; check.el --- Fail the build on a bad configuration  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with `emacs --fg-daemon -l check.el'.
;; Fail on startup errors or warnings, modules that did not load,
;; invalid `+set' options or values, and shared option ownership.

;;; Code:

(require 'help-fns)
(require 'wid-edit)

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

(defun check--problems ()
  "Collect startup and module configuration diagnostics."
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
    (when-let* ((warnings (get-buffer "*Warnings*")))
      (push (concat "startup: " (with-current-buffer warnings (buffer-string)))
            problems))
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
            (push problem problems)))))
    (nreverse problems)))

(let ((problems (check--problems)))
  (dolist (problem problems)
    (message "check: %s" problem))
  (message "check: %d modules, %d problems"
           (seq-count #'check--module-p package-activated-list)
           (length problems))
  (kill-emacs (if problems 1 0)))

;;; check.el ends here
