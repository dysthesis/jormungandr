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
  (clrhash +pair--languages)
  (let ((before (with-current-buffer "*Messages*" (buffer-size))))
    (should (syntax-table-p (car (+pair--language "sh"))))
    (should (= before (with-current-buffer "*Messages*" (buffer-size))))))

(ert-deftest pair-org-text-objects ()
  "In Org, quote objects, ds\" and dsf see only the element, with its syntax."
  (pair-tests--should org-mode
    ("A 5\" screen.\n\nSay \"h|i\" now." "ds\"" "A 5\" screen.\n\nSay |hi now." #'evil-normal-state)
    ("#+begin_src emacs-lisp\n(insert \"\\\"\")\n(message \"h|i\")\n#+end_src" "ds\""
     "#+begin_src emacs-lisp\n(insert \"\\\"\")\n(message |hi)\n#+end_src" #'evil-normal-state)
    ("#+begin_src emacs-lisp\n(message \"a \\\"b\\\" c|\")\n#+end_src" "ds\""
     "#+begin_src emacs-lisp\n(message |a \\\"b\\\" c)\n#+end_src" #'evil-normal-state)
    ("A 5\" screen.\n\n#+begin_src rust\nlet s = \"h|i\";\n#+end_src" "ci\"x <escape>"
     "A 5\" screen.\n\n#+begin_src rust\nlet s = \"|x\";\n#+end_src" #'evil-normal-state)
    ("A 5\" screen.\n\n#+begin_src rust\nlet x = Some(|1);\n#+end_src" "dsf"
     "A 5\" screen.\n\n#+begin_src rust\nlet x = |1;\n#+end_src" #'evil-normal-state)))

(ert-deftest pair-org-jump-nested-and-affiliated ()
  "% uses the block's syntax; objects cross into sub-items and skip
affiliated keywords."
  (pair-tests--should org-mode
    ("#+begin_src emacs-lisp\n|(defun f ()\n  ;; see g)\n  (g))\n#+end_src" "%"
     "#+begin_src emacs-lisp\n(defun f ()\n  ;; see g)\n  (g)|)\n#+end_src" #'evil-normal-state)
    ;; A ( in a string in an earlier item's block does not count.
    ("- Find it:\n  #+begin_src emacs-lisp\n  (re-search-forward \"\\\\(foo\")\n  #+end_src\n- Then call it |"
     "( x )"
     "- Find it:\n  #+begin_src emacs-lisp\n  (re-search-forward \"\\\\(foo\")\n  #+end_src\n- Then call it (x)|")
    ;; With a count, % goes to a percentage of the whole buffer.
    ("|a\n\nb\n\nc\n\nd\n\ne\n" "50%" "a\n\nb\n\n|c\n\nd\n\ne\n" #'evil-normal-state)
    ("#+name: demo\n#+caption: The \"main\n#+begin_src emacs-lisp\n(setq s \"a |b\")\n#+end_src"
     "ci\"X <escape>"
     "#+name: demo\n#+caption: The \"main\n#+begin_src emacs-lisp\n(setq s \"|X\")\n#+end_src"
     #'evil-normal-state)))

(ert-deftest pair-review-pass-8 ()
  "Openers before text, language settings in Org, paragraph scope in
text, and markup outside a span."
  ;; An opener before a quote, code or a sign wraps it.
  (pair-tests--should org-mode
    ("see |\"foo\" now" "(" "see (|\"foo\" now")
    ("see |~code~ now" "(" "see (|~code~ now"))
  (pair-tests--should rust-ts-mode
    ("let y = |-x;" "(" "let y = (|-x;")
    ("let s = \"a|\";" "(" "let s = \"a(|)\";"))
  ;; Emacs Lisp settings apply in Org blocks.
  (pair-tests--should org-mode
    ("#+begin_src emacs-lisp\n;; See |\n#+end_src" "`"
     "#+begin_src emacs-lisp\n;; See `|'\n#+end_src")
    ("#+begin_src bash\necho |\n#+end_src" "\" $ ("
     "#+begin_src bash\necho \"$(|)\"\n#+end_src"))
  (let ((variables (cdr (+pair--language "emacs-lisp"))))
    (should (eq (alist-get 'electric-pair-skip-whitespace variables) 'chomp))
    (should (assq 'electric-pair-open-newline-between-pairs variables))
    (should-not (alist-get 'electric-pair-open-newline-between-pairs variables)))
  ;; Text and Markdown look only at the paragraph.
  (pair-tests--should text-mode
    ("Note (unclosed\n\nAnd |" "( x ) y" "Note (unclosed\n\nAnd (x)y|"))
  (pair-tests--should markdown-ts-mode
    ("A 5\" screen.\n\nHe said \"he|llo\" now" "ci\"X <escape>"
     "A 5\" screen.\n\nHe said \"|X\" now" #'evil-normal-state))
  ;; Markup surround leaves non-markup alone.
  (dolist (text '("Use =foo= and b|ar and =baz= now." "Set x = 1 and y| = 2"))
    (should-error (pair-tests--type 'org-mode text "ds=" #'evil-normal-state)
                  :type 'user-error))
  (should-error (pair-tests--type 'markdown-ts-mode "* it|em and *baz* x" "ds*"
                                  #'evil-normal-state)
                :type 'user-error))

(ert-deftest pair-review-pass-9 ()
  "Closing quotes in shell and Python, DEL in Org blocks, code in
Markdown fences and TOML, and Markdown emphasis after punctuation."
  (pair-tests--should bash-ts-mode
    ("echo |" "\" $ (" "echo \"$(|)\""))
  (pair-tests--should python-ts-mode
    ("def f():\n    \"\"\"Return x |\"\"\"" "(" "def f():\n    \"\"\"Return x (|)\"\"\"")
    ("x = \"in |'a'\"" "(" "x = \"in (|'a'\""))
  (pair-tests--should org-mode
    ("#+begin_src python\nx = |\n#+end_src" "' DEL" "#+begin_src python\nx = |\n#+end_src"))
  (pair-tests--should markdown-ts-mode
    ("```rust\nfn f() {\n    let x = 1;\n\n    |x\n}\n```\n" "di{"
     "```rust\nfn f() {\n|}\n```\n" #'evil-normal-state)
    ("[**bo|ld**](u)" "ds*" "[*|bold*](u)" #'evil-normal-state))
  (pair-tests--should toml-ts-mode
    ("a = [\n  1,\n\n  |2,\n]\n" "di[" "a = [\n|]\n" #'evil-normal-state)))

(ert-deftest pair-org-element-cache-intact ()
  "Pairing in a source block leaves Org's parse of the block intact."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "#+begin_src python\nx = \n#+end_src\n")
    (org-mode)
    (goto-char (point-min))
    (forward-line 1)
    (end-of-line)
    (evil-insert-state)
    (execute-kbd-macro (kbd "' ( [ \""))
    (should (equal (org-element-property :language (org-element-at-point)) "python"))
    (should (eq (org-element-type (org-element-at-point)) 'src-block))))

(ert-deftest pair-review-pass-10 ()
  "Code in Text-derived modes and Markdown blocks is not prose; Org
export blocks pair with their backend's syntax."
  (pair-tests--should latex-mode
    ("\\x{%\n  a\n\n  |b}" "di{" "\\x{|}" #'evil-normal-state))
  (pair-tests--should markdown-ts-mode
    ("Para.\n\n    f(\n        a,\n\n        |b)\n" "di(" "Para.\n\n    f(\n|)\n" #'evil-normal-state))
  (pair-tests--should org-mode
    ("#+begin_export html\n<a href=|>\n#+end_export" "\""
     "#+begin_export html\n<a href=\"|\">\n#+end_export")))

(ert-deftest pair-review-pass-11 ()
  "Quote objects in one-line Org blocks, quotes inside other strings,
Markdown list items, and backquotes for an upper-case language."
  (pair-tests--should org-mode
    ("#+begin_src rust\nprintln!(\"a|b\");\n#+end_src" "da\""
     "#+begin_src rust\nprintln!(|);\n#+end_src" #'evil-normal-state)
    ("#+begin_src rust\nprintln!(\"a|b\");\n#+end_src" "ds\""
     "#+begin_src rust\nprintln!(|ab);\n#+end_src" #'evil-normal-state)
    ("#+begin_src python\nprint('a|b')\n#+end_src" "ds'"
     "#+begin_src python\nprint(|ab)\n#+end_src" #'evil-normal-state)
    ("#+BEGIN_SRC Emacs-Lisp\n;; see f|oo\n#+END_SRC" "ysiw`"
     "#+BEGIN_SRC Emacs-Lisp\n;; see |`foo'\n#+END_SRC" #'evil-normal-state))
  (pair-tests--should python-ts-mode
    ("print('say |')" "\" h i \"" "print('say \"hi\"|')")
    ("x = f'{d[|]}'" "\" k \"" "x = f'{d[\"k\"|]}'"))
  (pair-tests--should markdown-ts-mode
    ("1) first |\n2) second\n" "(" "1) first (|)\n2) second\n")))

(ert-deftest pair-a-quote-spaces ()
  "a\" takes only spaces on the line, also without any after the string."
  (pair-tests--should rust-ts-mode
    ("g();\nf(\"a|b\");\n" "da\"" "g();\nf(|);\n" #'evil-normal-state)
    ("f(x, \"a|b\");\n" "da\"" "f(x,|);\n" #'evil-normal-state)
    ("let s = \"a|b\" ;\n" "da\"" "let s = |;\n" #'evil-normal-state)))
