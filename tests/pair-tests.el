;;; pair-tests.el --- Delimiter pairing and surround  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.  Each case types keys
;; into a buffer whose text marks point with |.

;;; Code:

(require 'ert)

(defun pair-tests--type (mode text keys &optional state)
  "Type KEYS in a MODE buffer holding TEXT, in Evil STATE.
STATE defaults to Insert.  | in TEXT marks point.  Return the text
with | at point afterwards."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert text)
    (funcall mode)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (funcall (or state #'evil-insert-state))
    (execute-kbd-macro (kbd keys))
    (insert "|")
    (buffer-substring-no-properties (point-min) (point-max))))

(defmacro pair-tests--should (mode &rest cases)
  "Check each (TEXT KEYS RESULT [STATE]) in CASES in a MODE buffer."
  (declare (indent 1))
  `(progn
     ,@(mapcar (pcase-lambda (`(,text ,keys ,result ,state))
                 `(should (equal (pair-tests--type ',mode ,text ,keys ,@(and state (list state)))
                                 ,result)))
               cases)))

(ert-deftest pair-brackets ()
  "Openers pair; closers, DEL and RET act on the pair."
  (pair-tests--should rust-ts-mode
    ("fn f|" "(" "fn f(|)")
    ("fn f|" "( )" "fn f()|")
    ("fn f(|)" "DEL" "fn f|")
    ("fn f() |" "{ RET" "fn f() {\n    |\n}")
    ("let v = |;" "[" "let v = [|];")
    ;; One closer is missing its opener, so the opener does not pair.
    ("f(|a))" "(" "f((|a))")))

(ert-deftest pair-not-before-text ()
  "An opener before existing text does not pair."
  (pair-tests--should rust-ts-mode
    ("|foo" "(" "(|foo")
    ("f(|x)" "(" "f((|x)")
    ("|\"s\"" "(" "(|\"s\"")
    ("|(a)" "[" "[|(a)"))
  (pair-tests--should emacs-lisp-mode
    ("|'a" "(" "(|'a")))

(ert-deftest pair-quotes ()
  "Quotes pair only where a string can start."
  (pair-tests--should rust-ts-mode
    ("let s = |;" "\"" "let s = \"|\";")
    ("fn f(x: &|" "'" "fn f(x: &'|")
    ("// don|" "'" "// don'|"))
  (pair-tests--should python-ts-mode
    ("x = |" "'" "x = '|'")
    ("x = |" "\"\"\"" "x = \"\"\"|\"\"\"")
    ("x = f|" "'" "x = f'|'")
    ("# don|" "'" "# don'|"))
  (pair-tests--should emacs-lisp-mode
    ("(quote |)" "'" "(quote '|)")
    (";; See |" "`" ";; See `|'")))

(ert-deftest pair-prose ()
  "In prose, quotes and angle brackets do not pair."
  (pair-tests--should text-mode
    ("He said |" "\"" "He said \"|")
    ("He said \"hi|" "\"" "He said \"hi\"|")
    ("A (|" "(" "A ((|)"))
  (pair-tests--should markdown-ts-mode
    ("say |" "\"" "say \"|"))
  (pair-tests--should org-mode
    ("a |" "<" "a <|")
    ("x |- y" "<" "x <|- y")
    ("say |" "\"" "say \"|")
    ("see |" "[ [" "see [[|]]")))

(ert-deftest pair-minibuffer ()
  "Pairing is off in the minibuffer, except for Lisp expressions."
  (with-temp-buffer
    (use-local-map read-expression-map)
    (+pair--minibuffer-setup)
    (should electric-pair-mode))
  (with-temp-buffer
    (use-local-map minibuffer-local-map)
    (+pair--minibuffer-setup)
    (should-not electric-pair-mode))
  (should (default-value 'electric-pair-mode)))

(ert-deftest pair-evil-repeat-and-replace ()
  "`.' repeats an insertion with pairs; Replace state does not pair."
  (pair-tests--should rust-ts-mode
    ("|a\nb\n" "A ( 1 <escape> j ." "a(1)\nb(|1)\n" #'evil-normal-state)
    ("|abc" "R ( <escape>" "|(bc" #'evil-normal-state)))

(ert-deftest pair-surround ()
  "ys, cs and ds add, change and delete delimiters."
  (pair-tests--should rust-ts-mode
    ("foo |bar baz" "ysiw)" "foo |(bar) baz" #'evil-normal-state)
    ("foo |bar baz" "ysiw(" "foo |( bar ) baz" #'evil-normal-state)
    ("(b|ar)" "cs)]" "|[bar]" #'evil-normal-state)
    ("\"b|ar\"" "cs\"'" "|'bar'" #'evil-normal-state)
    ("x = [b|ar];" "ds]" "x = |bar;" #'evil-normal-state)
    ("foo |bar" "viwS\"" "foo |\"bar\"" #'evil-normal-state))
  (pair-tests--should emacs-lisp-mode
    (";; see f|oo" "ysiw`" ";; see |`foo'" #'evil-normal-state)
    (";; see `f|oo'" "ds`" ";; see |foo" #'evil-normal-state)))

(ert-deftest pair-surround-function-call ()
  "dsf and csf act on the function call around point, not a definition."
  (pair-tests--should rust-ts-mode
    ("let x = Some(f|oo(1));" "dsf" "let x = Some(|1);" #'evil-normal-state)
    ("let x = So|me(foo(1));" "dsf" "let x = |foo(1);" #'evil-normal-state)
    ("let x = Some(foo(|1));" "dsf" "let x = Some(|1);" #'evil-normal-state)
    ("let x = a::b(|1);" "dsf" "let x = |1;" #'evil-normal-state)
    ("println!(\"{}\", |x);" "dsf" "|\"{}\", x;" #'evil-normal-state)
    ("let x = Some(|1);" "csffOk RET" "let x = |Ok(1);" #'evil-normal-state))
  (with-temp-buffer
    (insert "fn a() {\n    x\n}\n")
    (rust-ts-mode)
    (goto-char (point-min))
    (search-forward "x")
    (should-error (+pair--call 1) :type 'user-error)
    (search-backward "a(")
    (should (equal (+pair--call 1) (list (point) (1+ (point)) (+ (point) 3))))))

(ert-deftest pair-surround-call-count ()
  "A count selects an outer call."
  (with-temp-buffer
    (insert "f(g(h(1)))")
    (rust-ts-mode)
    (goto-char 7)
    (should (equal (car (+pair--call 1)) 5))
    (should (equal (car (+pair--call 2)) 3))
    (should (equal (car (+pair--call 3)) 1))
    (should-error (+pair--call 4) :type 'user-error)))

;;; pair-tests.el ends here

;;;; Regressions found by edge-case review

(ert-deftest pair-eval-expression-keeps-pairing ()
  "M-: reads with a child of `read-expression-map'; it still pairs."
  (with-temp-buffer
    (use-local-map read--expression-map)
    (+pair--minibuffer-setup)
    (should electric-pair-mode)))

(ert-deftest pair-org-comparison ()
  "In Org, < is not a bracket, so ) after it moves over the closer."
  (pair-tests--should org-mode
    ("#+begin_src emacs-lisp\n|\n#+end_src" "( < SPC a SPC b )"
     "#+begin_src emacs-lisp\n(< a b)|\n#+end_src")
    ("#+begin_src emacs-lisp\n(if (< a b) |x)\n#+end_src" "di(" 
     "#+begin_src emacs-lisp\n(|)\n#+end_src" #'evil-normal-state)
    ("(a < b|" ")" "(a < b)|")))

(ert-deftest pair-char-literal ()
  "An opener or quote in a Rust character literal does not pair.
Lisp's '( still does."
  (pair-tests--should rust-ts-mode
    ("x.push(|);" "' ( '" "x.push('('|);")
    ("let c = |;" "' \" '" "let c = '\"'|;"))
  (pair-tests--should emacs-lisp-mode
    ("(setq x |)" "' (" "(setq x '(|))")))

(ert-deftest pair-python-closing-triple-quote ()
  "Typing the closing triple quote moves over the inserted one."
  (pair-tests--should python-ts-mode
    ("x = |" "\" \" \" a \" \" \"" "x = \"\"\"a\"\"\"|")
    ("x = |" "' ' ' a ' ' '" "x = '''a'''|")))

(ert-deftest pair-surround-negated-call ()
  "dsf keeps a negation before the call."
  (pair-tests--should rust-ts-mode
    ("if !is_valid(|x) {}" "dsf" "if !|x {}" #'evil-normal-state)
    ("let y = a::b::c(|x);" "dsf" "let y = |x;" #'evil-normal-state)))

(ert-deftest pair-surround-elisp-in-org ()
  "In an Org emacs-lisp block ` surrounds with `...'; elsewhere with `...`."
  (pair-tests--should org-mode
    ("#+begin_src emacs-lisp\n;; See f|oo.\n#+end_src" "ysiw`"
     "#+begin_src emacs-lisp\n;; See |`foo'.\n#+end_src" #'evil-normal-state)
    ("#+begin_src emacs-lisp\n;; See `f|oo'.\n#+end_src" "ds`"
     "#+begin_src emacs-lisp\n;; See |foo.\n#+end_src" #'evil-normal-state)
    ("Run f|oo now." "ysiw`" "Run |`foo` now." #'evil-normal-state)
    ("Run `f|oo` now." "ds`" "Run |foo now." #'evil-normal-state)))

(ert-deftest pair-surround-markup ()
  "ds and cs work on Org and Markdown markup."
  (pair-tests--should org-mode
    ("some =w|ord= here" "ds=" "some |word here" #'evil-normal-state)
    ("some =w|ord= here" "cs=~" "some |~word~ here" #'evil-normal-state)
    ("some *w|ord* here" "ds*" "some |word here" #'evil-normal-state)
    ("some /w|ord/ here" "cs/_" "some |_word_ here" #'evil-normal-state))
  (pair-tests--should markdown-ts-mode
    ("some **w|ord** here" "ds*" "some *|word* here" #'evil-normal-state)))

(ert-deftest pair-surround-markup-on-delimiter ()
  "ds and cs work with point on either delimiter, whatever precedes it."
  (pair-tests--should org-mode
    ("=a= and |=b= here" "ds=" "=a= and |b here" #'evil-normal-state)
    ("=a= and |=b= here" "cs=~" "=a= and |~b~ here" #'evil-normal-state)
    ("=a= and =b|= here" "ds=" "=a= and |b here" #'evil-normal-state)
    ("* TODO fix |*bug*" "ds*" "* TODO fix |bug" #'evil-normal-state)
    ("see =word|=." "ds=" "see |word." #'evil-normal-state))
  (pair-tests--should markdown-ts-mode
    ("|see **bold** x" "wds*" "see *|bold* x" #'evil-normal-state)
    ("* item |*em* x" "ds*" "* item |em x" #'evil-normal-state)))

(ert-deftest pair-python-docstring-quotes ()
  "Quotes inside a docstring stay as typed; the closer closes it once."
  (pair-tests--should python-ts-mode
    ("def f():\n    |" "\" \" \" R e t u r n SPC \" f o o \" . \" \" \""
     "def f():\n    \"\"\"Return \"foo\".\"\"\"|")
    ("x = |" "' ' ' d o n ' t ' ' '" "x = '''don't'''|")))

(ert-deftest pair-org-quote-elsewhere ()
  "An unmatched \" elsewhere in an Org buffer does not change pairing."
  (pair-tests--should org-mode
    ("Use =\"= for strings.\n\n#+begin_src emacs-lisp\n(message |)\n#+end_src"
     "\" h i \"" "Use =\"= for strings.\n\n#+begin_src emacs-lisp\n(message \"hi\"|)\n#+end_src")
    ("A 5\" screen.\n\nShe said |" "\" h i \""
     "A 5\" screen.\n\nShe said \"hi\"|")))

(ert-deftest pair-org-source-syntax ()
  "Org source blocks pair with their language's syntax, prose as text."
  (pair-tests--should org-mode
    ;; Escaped quotes and comments, as in Emacs Lisp.
    ("#+begin_src emacs-lisp\n(insert \"\\\"\")\n(message |)\n#+end_src" "\" h i \" )"
     "#+begin_src emacs-lisp\n(insert \"\\\"\")\n(message \"hi\")|\n#+end_src")
    ("#+begin_src emacs-lisp\n;; foo (\n(f |)\n#+end_src" "( x ) )"
     "#+begin_src emacs-lisp\n;; foo (\n(f (x))|\n#+end_src")
    ;; Rust character literals.
    ("#+begin_src rust\nlet c = |\n#+end_src" "' ( ' ;"
     "#+begin_src rust\nlet c = '(';|\n#+end_src")
    ;; An unmatched quote in the same paragraph.
    ("Use =\"= and say |" "\" a \"" "Use =\"= and say \"a\"|")))

(ert-deftest pair-org-respects-narrowing ()
  "Pairing sees only the narrowed part of an Org element.
The unclosed (foo outside the narrowing does not count."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "#+begin_src emacs-lisp\n(foo\n(bar )\n#+end_src\n")
    (org-mode)
    (goto-char (point-min))
    (search-forward "(bar")
    (narrow-to-region (pos-bol) (pos-eol))
    (forward-char 1)
    (evil-insert-state)
    (execute-kbd-macro (kbd "( x ) )"))
    (insert "|")
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "(bar (x))|"))))

(ert-deftest pair-org-languages-and-lines ()
  "Org pairs ' in Python, uses nix-ts-mode for Nix, and pairs on headings
and header lines whatever follows them."
  (pair-tests--should org-mode
    ("#+begin_src python\nx = |\n#+end_src" "'" "#+begin_src python\nx = '|'\n#+end_src")
    ("#+begin_src nix\nx = \"a\\\"b\";\ny = |\n#+end_src" "\" c \" ;"
     "#+begin_src nix\nx = \"a\\\"b\";\ny = \"c\";|\n#+end_src")
    ("* Notes |\n1) a\n2) b" "(" "* Notes (|)\n1) a\n2) b")
    ("A 5\" screen.\n#+begin_src emacs-lisp :var s=|\n(a)\n#+end_src" "\" x \""
     "A 5\" screen.\n#+begin_src emacs-lisp :var s=\"x\"|\n(a)\n#+end_src")))

(ert-deftest pair-org-language-quietly ()
  "Reading a language's syntax table prints nothing."
  (clrhash +pair--syntax-tables)
  (let ((before (with-current-buffer "*Messages*" (buffer-size))))
    (should (syntax-table-p (+pair--language-syntax-table "sh")))
    (should (= before (with-current-buffer "*Messages*" (buffer-size))))))

(ert-deftest pair-org-text-objects ()
  "In Org, quote objects, ds\" and dsf see only the element, with its syntax."
  (pair-tests--should org-mode
    ("A 5\" screen.\n\nSay \"h|i\" now." "ds\"" "A 5\" screen.\n\nSay |hi now." #'evil-normal-state)
    ("#+begin_src emacs-lisp\n(insert \"\\\"\")\n(message \"h|i\")\n#+end_src" "ds\""
     "#+begin_src emacs-lisp\n(insert \"\\\"\")\n(message |hi)\n#+end_src" #'evil-normal-state)
    ("#+begin_src emacs-lisp\n(message \"a \\\"b\\\" c|\")\n#+end_src" "ds\""
     "#+begin_src emacs-lisp\n(message |a \\\"b\\\" c)\n#+end_src" #'evil-normal-state)
    ("#+begin_src rust\nlet q = '\"';\nlet s = \"h|i\";\n#+end_src" "ci\"x <escape>"
     "#+begin_src rust\nlet q = '\"';\nlet s = \"|x\";\n#+end_src" #'evil-normal-state)
    ("#+begin_src rust\nlet q = '\"';\nlet x = Some(|1);\n#+end_src" "dsf"
     "#+begin_src rust\nlet q = '\"';\nlet x = |1;\n#+end_src" #'evil-normal-state)))
