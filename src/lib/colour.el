;;; colour.el --- Colours by role  -*- lexical-binding: t -*-

;;; Commentary:

;; `+palette' supplies named colours and assigns them to roles.
;; Register package faces with `colour-add-faces', and attach language
;; queries with `colour-treesit-add'.  A theme bridge such as `+ui' maps
;; roles to theme entries and reloads the theme on `colour-update-hook'.
;;
;; Surface and text roles:
;;   bg, fg                         Main background and text
;;   bg-alt                         Non-file buffers
;;   bg-dim, fg-dim                  Subdued surfaces and secondary text
;;   fg-faint, fg-active             Inactive and active line numbers
;;   bg-active, bg-inactive          Active controls and inactive surfaces
;;   bg-hl, bg-selection             Current line and selected candidate
;;   bg-region, fg-region            Region
;;   border, cursor, accent          Borders, cursor, prompts and links
;;   match, heading                  Completion matches and headings
;;   bg-mode-line, fg-mode-line      Selected window's mode line
;;   bg-mode-line-inactive, fg-mode-line-inactive
;;                                   Other windows' mode lines
;;   bg-search, fg-search            Current search match
;;   bg-search-lazy                   Other search matches
;;
;; Semantic roles:
;;   error, warning, info            Diagnostics
;;   added, changed, removed         Diffs
;;   definition                     Names that identify a definition or implementation
;;   binding                        Local bindings and parameters
;;   constant, string                Literals
;;   comment, comment-dim            Comments and the hashbang line
;;   punctuation                     Operators and delimiters
;;   control-structure               Branches, loops and handlers
;;   control-transfer                Return, break and raise
;;
;; The hue roles (red, orange, yellow, green, blue, magenta, cyan)
;; are for uses without a semantic role, such as terminal colours.
;;
;; A colour table contains (NAME VALUE) entries.  A value can be a
;; colour string, the symbol `unspecified', a name in the base table,
;; or (blend A B AMOUNT).  In a blend, 1 gives A and 0 gives B.

;;; Code:

(require 'treesit)

(defgroup colour nil
  "Colours by role."
  :group 'faces)

;;;; Colour tables

;;;###autoload
(defun colour-blend (a b amount)
  "Mix colours A and B.  AMOUNT is the fraction of A, from 0 to 1.
Return a hex colour with each 8-bit RGB channel rounded to the
nearest integer."
  (apply #'format "#%02x%02x%02x"
         (seq-mapn (lambda (x y)
                     (floor (+ (* (/ x 257.0) amount)
                               (* (/ y 257.0) (- 1 amount))
                               0.5)))
                   (colour--values a)
                   (colour--values b))))

(defun colour--values (colour)
  "Return 16-bit RGB values for COLOUR, or signal an error."
  (or (and (stringp colour) (color-values-from-color-spec colour))
      (error "Not a colour: %S" colour)))

(defun colour--value (value base)
  "Resolve VALUE using the already resolved table BASE."
  (pcase value
    ((pred stringp) (colour--values value) value)
    ('unspecified value)
    (`(blend ,a ,b ,(and (pred numberp) amount))
     (colour-blend (colour--value a base) (colour--value b base) amount))
    ((pred symbolp)
     (if-let* ((entry (assq value base)))
         (cadr entry)
       (error "Unknown colour name: %s" value)))
    (_ (error "Not a colour value: %S" value))))

;;;###autoload
(defun colour-resolve (table &optional base)
  "Resolve the values in TABLE using the optional resolved table BASE.
Each entry is (NAME VALUE).  References are looked up only in BASE.
Signal an error for duplicate names or invalid values."
  (let (seen)
    (mapcar (pcase-lambda (`(,name ,value))
              (when (memq name seen)
                (error "Colour name twice: %s" name))
              (push name seen)
              (list name (colour--value value base)))
            table)))

;;;; Roles

(defvar colour-palette)
(defvar colour-roles)

(defvar colour-update-hook nil
  "Hook run by `colour-refresh' after applying face roles.
Use it to refresh theme entries when the palette or roles change.
Functions must handle nil `colour-roles'.")

;;;###autoload
(defun colour-resolved-roles ()
  "Resolve `colour-roles' against the resolved palette."
  (colour-resolve colour-roles (colour-resolve colour-palette)))

;;;###autoload
(defun colour-set-initial-frame (palette roles)
  "Set initial frame colours from PALETTE and ROLES.
Leave a frame parameter unchanged if its role has no colour."
  (let* ((colour-palette palette)
         (colour-roles roles)
         (resolved (colour-resolved-roles)))
    (dolist (entry '((bg . background-color) (fg . foreground-color)))
      (let ((value (cadr (assq (car entry) resolved))))
        (when (stringp value)
          (setf (alist-get (cdr entry) initial-frame-alist) value))))))

;;;; Code faces

(defface colour-base '((t))
  "Code without a more specific face."
  :group 'colour)
(defface colour-definition '((t :inherit font-lock-function-name-face))
  "Emphasise names that identify a definition or implementation."
  :group 'colour)
(defface colour-binding '((t :inherit font-lock-variable-name-face))
  "Names introduced by local bindings, including parameters."
  :group 'colour)
(defface colour-constant '((t :inherit font-lock-constant-face))
  "Constants: numbers, symbols, keywords and booleans."
  :group 'colour)
(defface colour-string '((t :inherit font-lock-string-face))
  "Strings."
  :group 'colour)
(defface colour-comment '((t :inherit font-lock-comment-face))
  "Comments."
  :group 'colour)
(defface colour-hashbang '((t :inherit font-lock-comment-face))
  "The hashbang line."
  :group 'colour)
(defface colour-punctuation '((t :inherit font-lock-punctuation-face))
  "Operators and delimiters."
  :group 'colour)
(defface colour-control-structure '((t :inherit font-lock-keyword-face))
  "Keywords that shape control flow, such as branches and loops."
  :group 'colour)
(defface colour-control-transfer '((t :inherit font-lock-keyword-face))
  "Keywords that transfer control, such as return and break."
  :group 'colour)

(defvar colour-faces
  '((colour-base :foreground fg)
    (colour-definition :foreground definition)
    (colour-binding :foreground binding)
    (colour-constant :foreground constant)
    (colour-string :foreground string)
    (colour-comment :foreground comment)
    (colour-hashbang :foreground comment-dim)
    (colour-punctuation :foreground punctuation)
    (colour-control-structure :foreground control-structure :weight bold)
    (colour-control-transfer :foreground control-transfer))
  "Face specifications of the form (FACE ATTRIBUTE VALUE ...).
Resolve foreground, background and distant foreground values, and a
:box :color, as colours.  Pass other attributes through unchanged.
Register specifications with `colour-add-faces'.")

(defun colour--attributes (attributes roles)
  "Resolve the colour values in ATTRIBUTES against ROLES.
This includes the :color of a :box plist."
  (seq-mapcat (pcase-lambda (`(,attribute ,value))
                (list attribute
                      (cond ((memq attribute '(:foreground :background
                                               :distant-foreground))
                             (colour--value value roles))
                            ((and (eq attribute :box) (consp value)
                                  (plist-member value :color))
                             (plist-put (copy-sequence value) :color
                                        (colour--value (plist-get value :color)
                                                       roles)))
                            (t value))))
              (seq-split attributes 2)))

(defun colour--apply (specs roles)
  "Apply face SPECS using resolved ROLES."
  (pcase-dolist (`(,face . ,attributes) specs)
    (face-spec-set face `((t ,@(colour--attributes attributes roles))))))

;;;###autoload
(defun colour-refresh ()
  "Apply the current roles to faces, then run `colour-update-hook'.
During startup, defer to `after-init-hook' so that theme bridges
reload their theme once, however many modules change colours."
  (if (not after-init-time)
      (add-hook 'after-init-hook #'colour-refresh)
    (when (bound-and-true-p colour-roles)
      (colour--apply colour-faces (colour-resolved-roles)))
    (run-hooks 'colour-update-hook)))

;;;###autoload
(defun colour-add-faces (&rest specs)
  "Register SPECS and apply them if roles are available.
Each spec has the form (FACE ATTRIBUTE VALUE ...).
A new spec replaces the existing spec for that face."
  (dolist (spec specs)
    (setf (alist-get (car spec) colour-faces) (cdr spec)))
  (when (bound-and-true-p colour-roles)
    (colour--apply specs (colour-resolved-roles))))

(defvar colour--updating nil
  "Non-nil while the colour setter applies roles.
Prevent a theme reload from triggering another update.")

(defun colour--set (symbol value)
  "Set the default value of SYMBOL to VALUE and refresh faces."
  (set-default-toplevel-value symbol value)
  (when (and (boundp 'colour-palette) (boundp 'colour-roles)
             (not colour--updating))
    (let ((colour--updating t))
      (colour-refresh))))

(defcustom colour-palette nil
  "Named colours used by `colour-roles'.
This table has no base, so its values cannot refer to other names."
  :type '(repeat (list symbol sexp))
  :set #'colour--set
  :group 'colour)

(defcustom colour-roles nil
  "Colour values for roles, resolved against `colour-palette'.
When nil, do not apply role colours.  See the commentary in
colour.el for the role list."
  :type '(repeat (list symbol sexp))
  :set #'colour--set
  :set-after '(colour-palette)
  :group 'colour)

;;;; Tree-sitter

(defvar colour-treesit-queries nil
  "Tree-sitter queries grouped as (LANGUAGE QUERY ...).
Use face names from `colour-faces' as capture names.")

;;;###autoload
(defun colour-treesit-add (language &rest queries)
  "Append QUERIES to the rules registered for LANGUAGE."
  (setf (alist-get language colour-treesit-queries)
        (append (alist-get language colour-treesit-queries) queries)))

;;;###autoload
(defun colour-treesit-setup ()
  "Add registered rules for the buffer's active Tree-sitter parsers.
The rules can override the major mode's highlighting.
For use in `after-change-major-mode-hook'."
  (when-let* (((bound-and-true-p treesit-font-lock-settings))
              ((not (memq 'colour (car treesit-font-lock-feature-list))))
              (rules (mapcan
                      (pcase-lambda (`(,language . ,queries))
                        (when (treesit-parser-list nil language)
                          (mapcan (lambda (query)
                                    (list :language language
                                          :feature 'colour
                                          :override t
                                          query))
                                  queries)))
                      colour-treesit-queries)))
    (treesit-add-font-lock-rules (apply #'treesit-font-lock-rules rules))
    ;; Enable role faces at the lowest font-lock level.  The feature also
    ;; marks the buffer as done, so a second call adds no rules.
    (setq-local treesit-font-lock-feature-list
                (cons (cons 'colour (car treesit-font-lock-feature-list))
                      (cdr treesit-font-lock-feature-list)))
    (treesit-font-lock-recompute-features)))

(provide 'colour)
;;; colour.el ends here
