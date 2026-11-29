;;; colour.el --- Colours by role  -*- lexical-binding: t -*-

;;; Commentary:

;; Policy and mechanism are kept apart.
;;
;; Policy says which colours to use.  `colour-palette' names the
;; colours, and `colour-roles' says which colour each role is.  A
;; module such as `+palette' sets both, and nothing else.
;;
;; Mechanism says where each role goes.  It does not name colours:
;;
;; - `colour-faces' puts roles into faces.  It starts with one face for
;;   each class of code (definitions, bindings, control flow ...); a
;;   module adds the faces of a package with `colour-add-faces'.
;; - `colour-treesit-add' puts tree-sitter nodes into those faces, for
;;   one language at a time.
;; - A theme bridge puts roles into a theme; `+ui' does this for Modus.
;;   A bridge runs from `colour-update-hook', so it sees each change.
;;
;; The roles, which mechanism uses and policy must give:
;;
;;   bg fg                      main background and text
;;   bg-alt                     buffers that do not visit a file
;;   bg-dim fg-dim              popups and headers; secondary text
;;   fg-faint fg-active         line numbers; text that is active
;;   bg-active bg-inactive      buttons, hover; inactive areas
;;   bg-hl bg-selection         current line; selected candidate
;;   bg-region fg-region        the region
;;   border cursor accent       borders; the cursor; prompts, links
;;   match heading              completion matches; headings
;;   bg-mode-line fg-mode-line  the mode line, and the same with
;;   bg-mode-line-inactive      -inactive for other windows
;;   fg-mode-line-inactive
;;   bg-search fg-search        the current search match
;;   bg-search-lazy             the other search matches
;;   error warning info         diagnostics
;;   added changed removed      diffs
;;   red orange yellow green    hues, for what has no role of its
;;   blue magenta cyan          own (terminals, calendars ...)
;;
;;   definition binding         global definitions; local names
;;   constant string            literals
;;   comment comment-dim        comments; the hashbang line
;;   punctuation                operators and delimiters
;;   control-structure          if, loops, exception handlers
;;   control-transfer           return, break, raise
;;
;; A colour table is a list of (NAME VALUE).  A VALUE is one of:
;;
;;   "#7788aa"           a colour
;;   unspecified         no colour; faces accept this symbol
;;   NAME                the colour of NAME in the table below
;;   (blend A B AMOUNT)  A mixed into B; AMOUNT 1 is A, 0 is B
;;
;; `colour-resolve' turns a table into one whose values are colours.

;;; Code:

(require 'treesit)

(defgroup colour nil
  "Colours by role."
  :group 'faces)

;;;; Colour tables

;;;###autoload
(defun colour-blend (a b amount)
  "Return colour A mixed into colour B by AMOUNT, from 0 to 1.
Each 8-bit channel is rounded to the nearest integer, as Neovim colour
schemes usually do."
  (apply #'format "#%02x%02x%02x"
         (seq-mapn (lambda (x y)
                     (floor (+ (* (/ x 257.0) amount)
                               (* (/ y 257.0) (- 1 amount))
                               0.5)))
                   (colour--values a)
                   (colour--values b))))

(defun colour--values (colour)
  "Return the RGB values of COLOUR, or signal an error."
  (or (and (stringp colour) (color-values-from-color-spec colour))
      (error "Not a colour: %S" colour)))

(defun colour--value (value base)
  "Return VALUE as a colour, with names from the resolved table BASE."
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
  "Return TABLE with each value resolved to a colour.
TABLE is a list of (NAME VALUE); see the commentary for VALUE.  A name
in a VALUE is an entry of BASE, a table that is already resolved.
Signal an error for a name that is not in BASE, a name that TABLE
has twice, or a value that is not a colour."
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
  "Hook run after `colour-palette' or `colour-roles' changes.
A theme bridge adds itself here; see `colour-resolved-roles'.")

;;;###autoload
(defun colour-resolved-roles ()
  "Return `colour-roles' with each role resolved to a colour."
  (colour-resolve colour-roles (colour-resolve colour-palette)))

;;;; Faces for classes of code

(defface colour-base '((t))
  "Code that has no class of its own."
  :group 'colour)
(defface colour-definition '((t :inherit font-lock-function-name-face))
  "Names that a global definition introduces."
  :group 'colour)
(defface colour-binding '((t :inherit font-lock-variable-name-face))
  "Names that a local binding introduces, such as parameters."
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
  "Keywords that shape control flow: branches, loops, handlers."
  :group 'colour)
(defface colour-control-transfer '((t :inherit font-lock-keyword-face))
  "Keywords that transfer control: return, break, raise."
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
  "Where roles go, as a list of (FACE ATTRIBUTE VALUE...).
The value of a colour attribute is a colour value whose names are
roles; other values are as for `set-face-attribute'.  Add to this
with `colour-add-faces'.")

(defun colour--attributes (attributes roles)
  "Return ATTRIBUTES with the colours resolved from ROLES."
  (seq-mapcat (pcase-lambda (`(,attribute ,value))
                (list attribute
                      (if (memq attribute '(:foreground :background
                                            :distant-foreground))
                          (colour--value value roles)
                        value)))
              (seq-split attributes 2)))

(defun colour--apply (specs roles)
  "Put each of SPECS, entries as in `colour-faces', in place with ROLES."
  (pcase-dolist (`(,face . ,attributes) specs)
    (face-spec-set face `((t ,@(colour--attributes attributes roles))))))

(defun colour--update ()
  "Put the roles in place, if there are roles."
  (when colour-roles
    (colour--apply colour-faces (colour-resolved-roles))
    (run-hooks 'colour-update-hook)))

;;;###autoload
(defun colour-add-faces (&rest specs)
  "Add SPECS to `colour-faces', and put them in place if there are roles.
Each of SPECS is (FACE ATTRIBUTE VALUE...), as in `colour-faces'."
  (dolist (spec specs)
    (setf (alist-get (car spec) colour-faces) (cdr spec)))
  (when (bound-and-true-p colour-roles)
    (colour--apply specs (colour-resolved-roles))))

(defvar colour--updating nil
  "Non-nil while `colour--update' runs.
A theme bridge loads a theme, and loading a theme sets the options
again; this stops that from recurring.")

(defun colour--set (symbol value)
  "Set SYMBOL to VALUE, then put the roles in place."
  (set-default-toplevel-value symbol value)
  (when (and (boundp 'colour-palette) (boundp 'colour-roles)
             (not colour--updating))
    (let ((colour--updating t))
      (colour--update))))

(defcustom colour-palette nil
  "The colours, as a colour table; see `colour-resolve'.
A value can name only colours that come before it."
  :type '(repeat (list symbol sexp))
  :set #'colour--set
  :group 'colour)

(defcustom colour-roles nil
  "The colour of each role, as a colour table; see `colour-resolve'.
Names in a value are entries of `colour-palette'.  The commentary of
colour.el lists the roles.  When nil, mechanism leaves colours as
they are."
  :type '(repeat (list symbol sexp))
  :set #'colour--set
  :set-after '(colour-palette)
  :group 'colour)

;;;; Tree-sitter

(defvar colour-treesit-queries nil
  "Where code goes, for each language: a list of (LANGUAGE QUERY...).
Each QUERY is a tree-sitter query for LANGUAGE, whose capture names
are faces from `colour-faces'.")

;;;###autoload
(defun colour-treesit-add (language &rest queries)
  "Add QUERIES for LANGUAGE to `colour-treesit-queries'."
  (setf (alist-get language colour-treesit-queries)
        (append (alist-get language colour-treesit-queries) queries)))

;;;###autoload
(defun colour-treesit-setup ()
  "Add `colour-treesit-queries' to the font-lock rules of this buffer.
The rules come after those of the major mode, and override them.
For `after-change-major-mode-hook'."
  (when-let* (((bound-and-true-p treesit-font-lock-settings))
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
    ;; Level 1, so that every `treesit-font-lock-level' has it.
    (let ((features treesit-font-lock-feature-list))
      (unless (memq 'colour (car features))
        (setq-local treesit-font-lock-feature-list
                    (cons (cons 'colour (car features)) (cdr features)))))
    (treesit-font-lock-recompute-features)))

(provide 'colour)
;;; colour.el ends here
