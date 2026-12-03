;;; rust-tests.el --- Rust connection policy without live tools  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup.  $RUST_FIXTURE names the read-only fixture
;; workspace.  These tests replace `executable-find' and the idle queue,
;; so they never start rust-analyzer.  tests/rust-session.el covers the
;; live server.

;;; Code:

(require 'ert)

(defvar rust-tests--fixture (getenv "RUST_FIXTURE"))

(defun rust-tests--copy ()
  "Return a writable copy of the fixture workspace."
  (let ((dir (expand-file-name "ws/" (make-temp-file "rust-tests" t))))
    ;; The fixture is read-only in the Nix store.
    (should (zerop (call-process "cp" nil nil nil "-RT" rust-tests--fixture dir)))
    (should (zerop (call-process "chmod" nil nil nil "-R" "u+w" dir)))
    dir))

(defmacro rust-tests--with (tools &rest body)
  "Run BODY with TOOLS on PATH, an empty attempt list and a stub queue.
Bind `queued' to the deferred work and `messages' to the messages."
  (declare (indent 1))
  `(let ((+rust--attempted nil) queued messages)
     (cl-letf (((symbol-function 'executable-find)
                (lambda (name &rest _) (and (member name ,tools) name)))
               ((symbol-function 'plus-defer-function)
                (lambda (_owner name function &optional atomic)
                  (push (list name function atomic) queued)))
               ((symbol-function 'message)
                (lambda (format &rest args)
                  (push (apply #'format-message format args) messages))))
       ,@body)))

(defun rust-tests--visit (file)
  "Visit FILE, run its mode hooks and return the buffer."
  (let ((buffer (find-file-noselect file)))
    (with-current-buffer buffer
      (should (eq major-mode 'rust-ts-mode)))
    buffer))

(ert-deftest rust-workspace-root ()
  "Member crates resolve to the workspace root, not their own manifest."
  (let ((root (file-name-as-directory rust-tests--fixture)))
    (should (equal (+rust-workspace-root (expand-file-name "demo/src/" root)) root))
    (should (equal (+rust-workspace-root (expand-file-name "model/" root)) root))
    (should-not (+rust-workspace-root temporary-file-directory))))

(ert-deftest rust-workspace-root-single-crate ()
  "A crate without a workspace is its own root."
  (let ((dir (file-name-as-directory (make-temp-file "crate" t))))
    (with-temp-file (expand-file-name "Cargo.toml" dir)
      (insert "[package]\nname = \"solo\"\n"))
    (make-directory (expand-file-name "src" dir))
    (should (equal (+rust-workspace-root (expand-file-name "src/" dir)) dir))))

(ert-deftest rust-project-only-for-eglot ()
  "Project commands keep their root; Eglot sees the Cargo workspace."
  (let ((dir (expand-file-name "demo/src/" rust-tests--fixture)))
    (let ((eglot-lsp-context nil))
      (should-not (+rust-project dir)))
    (let ((eglot-lsp-context t))
      (should (equal (project-root (+rust-project dir))
                     (file-name-as-directory rust-tests--fixture)))
      (should (equal (project-root (project-current nil dir))
                     (file-name-as-directory rust-tests--fixture))))))

(ert-deftest rust-missing-tools ()
  "Without rust-analyzer, a workspace reports once and queues nothing."
  (let ((dir (rust-tests--copy)))
    (rust-tests--with '("cargo")
      (let ((a (rust-tests--visit (expand-file-name "demo/src/main.rs" dir)))
            (b (rust-tests--visit (expand-file-name "model/src/lib.rs" dir))))
        (should-not queued)
        (should (= 1 (seq-count (lambda (m) (string-match-p "no rust-analyzer" m))
                                messages)))
        (dolist (buffer (list a b))
          (with-current-buffer buffer
            (should-not (bound-and-true-p eglot--managed-mode))
            (insert "// still editable\n")
            (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest rust-connect-once-per-workspace ()
  "Two files in one workspace queue one deferred connection to its root."
  ;; Load Eglot first, or the step's `require' replaces the stub.
  (require 'eglot)
  (let ((dir (rust-tests--copy)) started)
    (rust-tests--with '("cargo" "rust-analyzer")
      (let ((a (rust-tests--visit (expand-file-name "demo/src/main.rs" dir)))
            (b (rust-tests--visit (expand-file-name "model/src/counter.rs" dir))))
        (should (= 1 (length queued)))
        (pcase-let ((`(,name ,function ,atomic) (car queued)))
          (should (eq name 'connect-rust-analyzer))
          (should atomic)
          (cl-letf (((symbol-function 'eglot)
                     (lambda (modes project class contact ids &rest _)
                       (setq started (list modes (project-root project)
                                           class contact ids)))))
            (funcall function)))
        (should (equal started
                       (list '(rust-ts-mode rust-mode) dir 'eglot-lsp-server
                             '("rust-analyzer") '("rust" "rust"))))
        (mapc #'kill-buffer (list a b))))))

(ert-deftest rust-connect-failure-is-a-message ()
  "A server that cannot start leaves a message and no process.
The check has no rust-analyzer, so the real start fails."
  (let ((dir (rust-tests--copy)))
    (rust-tests--with '("cargo" "rust-analyzer")
      (let ((buffer (rust-tests--visit (expand-file-name "demo/src/main.rs" dir))))
        (funcall (nth 1 (car queued)))
        (should (seq-find (lambda (m) (string-match-p "rust-analyzer did not start" m))
                          messages))
        (should-not (seq-filter #'process-live-p (process-list)))
        (with-current-buffer buffer
          (should-not (eglot-managed-p)))
        (kill-buffer buffer)))))

(ert-deftest rust-skips-read-only-and-cargo-home ()
  "Library sources that Xref opens never start a server."
  (rust-tests--with '("cargo" "rust-analyzer")
    (let ((buffer (rust-tests--visit
                   (expand-file-name "demo/src/main.rs" rust-tests--fixture))))
      (should-not queued)
      (kill-buffer buffer))
    (let* ((home (make-temp-file "cargo-home" t))
           (process-environment (cons (concat "CARGO_HOME=" home)
                                      process-environment))
           (crate (expand-file-name "registry/src/dep/" home)))
      (make-directory (expand-file-name "src" crate) t)
      (with-temp-file (expand-file-name "Cargo.toml" crate) (insert "[package]\n"))
      (with-temp-file (expand-file-name "src/lib.rs" crate) (insert "fn f() {}\n"))
      (kill-buffer (rust-tests--visit (expand-file-name "src/lib.rs" crate)))
      (should-not queued))))

(ert-deftest rust-hover-echo ()
  "The echo area gets the signature block, not the module path."
  (should (equal (+rust-hover-echo
                  "ide_model::counter::Counter\n\npub fn add(&mut self, amount: u32)")
                 "pub fn add(&mut self, amount: u32)"))
  (should (equal (+rust-hover-echo
                  "ide_model::counter::Counter\n\nimpl Default for Counter\npub fn default() -> Self\n\n---\n\nDocs.")
                 "impl Default for Counter\npub fn default() -> Self"))
  (should (equal (+rust-hover-echo "let mut counter: Counter\n\n\nsize = 4, align = 0x4")
                 "let mut counter: Counter"))
  (should (equal (+rust-hover-echo "ide_model") "ide_model"))
  (let ((hidden (concat (propertize "```rust\n" 'invisible t)
                        "ide_model\n\nfn f()")))
    (should (equal (+rust-hover-echo hidden) "fn f()"))))

(defun rust-tests--diag (beg end source code type)
  "Make an Eglot-style Flymake diagnostic from SOURCE with CODE."
  (flymake-make-diagnostic (current-buffer) beg end type (format "%s %s" source code)
                           `((eglot-lsp-diag :source ,source :code ,code))))

(ert-deftest rust-drops-rustc-duplicates ()
  "A rustc diagnostic that repeats rust-analyzer's is dropped; others stay."
  (require 'eglot)
  (with-temp-buffer
    (insert "fn main() {\n    let _bad: u32 = 1.5;\n}\n")
    (let* ((ra (rust-tests--diag 33 36 "rust-analyzer" "E0308" :error))
           (rustc (rust-tests--diag 33 36 "rustc" "E0308" :error))
           (note (rust-tests--diag 27 30 "rustc" "E0308" :note))
           (other (rust-tests--diag 33 36 "rustc" "E0599" :error))
           reports)
      (cl-letf (((symbol-function 'eglot-flymake-backend)
                 (lambda (report &rest _)
                   (funcall report (list ra) :region (cons (point-min) (point-max)))
                   (funcall report (list rustc note other) :region (cons (point-min) (point-min)))))
                ((symbol-function 'flymake-diagnostics) (lambda (&rest _) (list ra))))
        (+rust-flymake-backend (lambda (diags &rest plist) (push (cons diags plist) reports))))
      (setq reports (nreverse reports))
      ;; The replacing report passes through unchanged.
      (should (equal (car (nth 0 reports)) (list ra)))
      ;; The added report loses only the overlapping rustc E0308.
      (should (equal (car (nth 1 reports)) (list note other)))
      (should (equal (plist-get (cdr (nth 1 reports)) :region)
                     (cons (point-min) (point-min)))))))

(defun rust-tests--type (text)
  "Insert TEXT one character at a time, as typing does."
  (dolist (char (string-to-list text))
    (if (eq char ?\n)
        (newline nil t)
      (let ((last-command-event char))
        (self-insert-command 1)))))

(defmacro rust-tests--typing (before keys after)
  "Check that typing KEYS at the end of BEFORE gives AFTER, with | at point.
A closing brace follows BEFORE when it opens a block, so Tree-sitter
indents as in real code."
  `(with-temp-buffer
     (rust-ts-mode)
     (insert ,before)
     (save-excursion (when (string-suffix-p "{\n    " ,before) (insert "\n}\n")))
     (rust-tests--type ,keys)
     (insert "|")
     (should (equal (buffer-substring-no-properties
                     (line-beginning-position (- 1 (cl-count ?\n ,keys)))
                     (line-end-position))
                    ,after))))

(ert-deftest rust-typing-angle-brackets ()
  "`<' closes where a generic list is likely, and `>' steps over it."
  (rust-tests--typing "fn f() {\n    let v: " "Vec<" "    let v: Vec<|>")
  (rust-tests--typing "fn f() {\n    let v: " "Vec<u32>" "    let v: Vec<u32>|")
  (rust-tests--typing "fn f() {\n    " "iter.collect::<" "    iter.collect::<|>")
  ;; Each `>' of nested lists steps over its own closer.
  (rust-tests--typing "fn f() {\n    " "let x: Option<Vec<u8>> = None;"
                      "    let x: Option<Vec<u8>> = None;|")
  (rust-tests--typing "" "fn f<T: Into<String>>(x: T) {}" "fn f<T: Into<String>>(x: T) {}|")
  (rust-tests--typing "" "impl<" "impl<|>")
  (rust-tests--typing "" "fn map<" "fn map<|>")
  (rust-tests--typing "" "struct Wrap<" "struct Wrap<|>")
  (rust-tests--typing "fn f() {\n    " "T<" "    T<|>")
  ;; Comparisons, constants and strings stay as typed.
  (rust-tests--typing "fn f() {\n    " "if a <" "    if a <|")
  (rust-tests--typing "fn f() {\n    " "if count<" "    if count<|")
  (rust-tests--typing "fn f() {\n    " "x < MAX<" "    x < MAX<|")
  ;; +pair closes the string, not the bracket.
  (rust-tests--typing "fn f() {\n    " "\"Vec<" "    \"Vec<|\"")
  ;; An existing closing bracket is not doubled.
  (with-temp-buffer
    (rust-ts-mode)
    (insert "fn f(v: Vec>) {}")
    (goto-char 12)
    (rust-tests--type "<")
    (should (equal (buffer-string) "fn f(v: Vec<>) {}"))))

(ert-deftest rust-typing-comment-continuation ()
  "RET at the end of a line comment continues it; an empty one ends it."
  (rust-tests--typing "fn f() {\n    " "// note\nmore" "    // note\n    // more|")
  (rust-tests--typing "" "/// Docs\n" "/// Docs\n/// |")
  (rust-tests--typing "" "//! Crate\n" "//! Crate\n//! |")
  (rust-tests--typing "" "//\n" "//\n|")
  (rust-tests--typing "fn f() {\n    " "let x = 1; // note\n" "    let x = 1; // note\n    |")
  (rust-tests--typing "" "let s = \"// no\n" "let s = \"// no\n|\""))

(defconst rust-tests--runnables
  '((:label "test-mod counter::tests" :kind "cargo"
     :location (:targetUri "file:///ws/model/src/counter.rs"
                :targetRange (:start (:line 23 :character 0) :end (:line 33 :character 1)))
     :args (:cwd "/ws" :workspaceRoot "/ws"
            :cargoArgs ["test" "--package" "ide-model" "--lib"]
            :executableArgs ["counter::tests" "--nocapture"]))
    (:label "test counter::tests::adds_values" :kind "cargo"
     :location (:targetUri "file:///ws/model/src/counter.rs"
                :targetRange (:start (:line 27 :character 4) :end (:line 32 :character 5)))
     :args (:cwd "/ws" :workspaceRoot "/ws"
            :cargoArgs ["test" "--package" "ide-model" "--lib"]
            :executableArgs ["counter::tests::adds_values" "--exact" "--nocapture"]
            :environment (:RUST_BACKTRACE "short")))
    (:label "cargo check -p ide-model --all-targets" :kind "cargo"
     :args (:cwd "/ws" :workspaceRoot "/ws"
            :cargoArgs ["check" "--package" "ide-model" "--all-targets"] :executableArgs []))
    (:label "cargo test -p ide-model --all-targets" :kind "cargo"
     :args (:cwd "/ws" :workspaceRoot "/ws"
            :cargoArgs ["test" "--package" "ide-model" "--all-targets"] :executableArgs [])))
  "A recorded `experimental/runnables' reply for model/src/counter.rs.")

(defmacro rust-tests--in-counter (&rest body)
  "Run BODY in a buffer laid out like counter.rs, with ranges as recorded."
  `(with-temp-buffer
     (dotimes (i 40) (insert (format "line %d\n" i)))
     (setq buffer-file-name "/ws/model/src/counter.rs")
     (cl-letf (((symbol-function 'eglot-uri-to-path)
                (lambda (uri) (string-remove-prefix "file://" uri)))
               ((symbol-function 'eglot-range-region)
                (lambda (range)
                  (cl-flet ((pos (p) (save-excursion
                                       (goto-char (point-min))
                                       (forward-line (plist-get p :line))
                                       (+ (point) (plist-get p :character)))))
                    (cons (pos (plist-get range :start)) (pos (plist-get range :end)))))))
       (unwind-protect (progn ,@body)
         (setq buffer-file-name nil)))))

(defun rust-tests--goto-line (n)
  "Go to the start of zero-based line N."
  (goto-char (point-min))
  (forward-line n))

(ert-deftest rust-runnable-at-point ()
  "The innermost runnable around point wins; then the one above; then the package."
  (require 'eglot)
  (rust-tests--in-counter
   (rust-tests--goto-line 30)
   (should (equal (plist-get (+rust--runnable-at-point rust-tests--runnables) :label)
                  "test counter::tests::adds_values"))
   (rust-tests--goto-line 25)
   (should (equal (plist-get (+rust--runnable-at-point rust-tests--runnables) :label)
                  "test-mod counter::tests"))
   (rust-tests--goto-line 36)
   (should (equal (plist-get (+rust--runnable-at-point rust-tests--runnables) :label)
                  "test counter::tests::adds_values"))
   (rust-tests--goto-line 2)
   (should (equal (plist-get (+rust--runnable-at-point rust-tests--runnables) :label)
                  "cargo test -p ide-model --all-targets"))))

(ert-deftest rust-runnable-command ()
  "The command is cargo, the Cargo arguments, -- and the test arguments."
  (should (equal (+rust--command (nth 1 rust-tests--runnables))
                 '("cargo test --package ide-model --lib -- counter::tests::adds_values --exact --nocapture"
                   "/ws/" ("RUST_BACKTRACE=short") "/ws/")))
  (should (equal (car (+rust--command (nth 2 rust-tests--runnables)))
                 "cargo check --package ide-model --all-targets"))
  ;; Arguments the shell would change are quoted.
  (should (equal (+rust--quote "a b") "a\\ b"))
  (should (equal (+rust--quote "$HOME") "\\$HOME")))

(ert-deftest rust-run-keeps-shared-environment ()
  "A run adds the runnable's variables to the shared compilation environment."
  (let (seen)
    (cl-letf (((symbol-function 'compilation-start)
               (lambda (&rest _) (setq seen compilation-environment)
                 (get-buffer-create " *rust-tests-run*")))
              ((symbol-function 'save-some-buffers) #'ignore))
      (let ((+rust-run-history nil) (+rust--last-run nil) (+rust--last-buffer nil))
        (+rust--start "cargo test" "/ws/" '("RUST_BACKTRACE=short") "/ws/")))
    (kill-buffer " *rust-tests-run*")
    (should (equal (car seen) "RUST_BACKTRACE=short"))
    (should (member "NO_COLOR=1" seen))))

(ert-deftest rust-test-result ()
  "Totals add up over test binaries; failed tests are named."
  (with-temp-buffer
    (insert "running 2 tests\n"
            "test counter::tests::adds_values ... ok\n"
            "test counter::tests::wrong ... FAILED\n"
            "test result: FAILED. 1 passed; 1 failed; 0 ignored; 0 measured; 0 filtered out\n"
            "running 1 test\n"
            "test describes_counter ... ignored\n"
            "test result: ok. 0 passed; 0 failed; 1 ignored; 0 measured; 0 filtered out\n")
    (should (equal (+rust--test-result)
                   '(:passed 1 :failed 1 :ignored 1 :failures ("counter::tests::wrong")))))
  (with-temp-buffer
    (insert "    Finished dev profile\n     Running target/debug/ide-demo\ncount: 3\n")
    (should-not (+rust--test-result))))

(ert-deftest rust-failed-command ()
  "Re-running failures keeps the Cargo part and selects the names exactly."
  (should (equal (+rust--failed-command
                  "cargo test --package ide-model --lib -- counter::tests --nocapture"
                  '("counter::tests::a" "counter::tests::b"))
                 "cargo test --package ide-model --lib -- counter::tests::a counter::tests::b --exact"))
  (should (equal (+rust--failed-command "cargo test --package ide-demo --all-targets"
                                        '("describes_counter"))
                 "cargo test --package ide-demo --all-targets -- describes_counter --exact"))
  (let ((+rust--last-run '("cargo test" "/ws/" nil)) (+rust-last-result nil))
    (should-error (+rust-run-failed) :type 'user-error)))

(ert-deftest rust-debug-build-and-config ()
  "Debugging builds without running, then launches the built executable."
  (should (equal (+rust--debug-cargo-args (nth 1 rust-tests--runnables))
                 '("test" "--no-run" "--package" "ide-model" "--lib")))
  (should (equal (+rust--debug-cargo-args
                  '(:args (:cargoArgs ["run" "--package" "ide-demo" "--bin" "ide-demo"])))
                 '("build" "--package" "ide-demo" "--bin" "ide-demo")))
  (should-not (+rust--debug-cargo-args (nth 2 rust-tests--runnables)))
  (let ((file (make-temp-file "cargo" nil ".json")))
    (with-temp-file file
      (insert "{\"reason\":\"compiler-artifact\",\"executable\":null}\n"
              "{\"reason\":\"build-script-executed\"}\n"
              "{\"reason\":\"compiler-artifact\",\"executable\":\"/ws/target/debug/deps/ide_model-1\"}\n"
              "{\"reason\":\"build-finished\",\"success\":true}\n"))
    (should (equal (+rust--artifacts file) '("/ws/target/debug/deps/ide_model-1")))
    (delete-file file))
  (cl-letf (((symbol-function '+rust--formatters) (lambda (_) "command script import \"x\"")))
    (let ((config (+rust--debug-config "/ws/target/debug/deps/ide_model-1"
                                       (nth 1 rust-tests--runnables))))
      (should (equal (plist-get config 'command) "lldb-dap"))
      (should (equal (plist-get config :program) "/ws/target/debug/deps/ide_model-1"))
      (should (equal (plist-get config :args)
                     ["counter::tests::adds_values" "--exact" "--nocapture"]))
      (should (equal (plist-get config :cwd) "/ws/"))
      (should (equal (plist-get config :env) ["RUST_BACKTRACE=short"]))
      (should (equal (plist-get config :initCommands) ["command script import \"x\""])))))

(ert-deftest rust-debug-without-lldb ()
  "Without lldb-dap, debugging explains and does nothing."
  (cl-letf (((symbol-function 'executable-find) #'ignore))
    (should-error (+rust-debug-at-point) :type 'user-error)))

(ert-deftest rust-runnables-without-server ()
  "Without a server the run commands explain and do nothing."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/x.rs")
    (unwind-protect
        (progn
          (should-error (+rust-run-at-point) :type 'user-error)
          (should-error (+rust-run-pick) :type 'user-error))
      (setq buffer-file-name nil)))
  (let ((+rust--last-run nil))
    (should-error (+rust-run-last) :type 'user-error)))

(ert-deftest rust-workspace-files-skip-single-file-checker ()
  "Only a Rust file outside a Cargo workspace keeps rust-ts-mode's checker."
  (let ((loose (expand-file-name "loose.rs" (make-temp-file "rust-loose" t)))
        (member (expand-file-name "model/src/lib.rs" rust-tests--fixture)))
    (dolist (case `((,loose t) (,member nil)))
      (with-temp-buffer
        (setq buffer-file-name (car case))
        (rust-ts-mode)
        (should (eq (and (memq #'rust-ts-flymake
                               (bound-and-true-p flymake-diagnostic-functions))
                         t)
                    (cadr case)))
        (set-buffer-modified-p nil)))))

(ert-deftest rust-format-on-save-follows-eglot ()
  "Only a Rust buffer that Eglot manages formats before saving."
  (with-temp-buffer
    (rust-ts-mode)
    (let ((eglot--managed-mode t))
      (+rust--use-format-on-save))
    (should (memq #'+rust--format-before-save before-save-hook))
    (let ((eglot--managed-mode nil))
      (+rust--use-format-on-save))
    (should-not (memq #'+rust--format-before-save before-save-hook)))
  (with-temp-buffer
    (let ((eglot--managed-mode t))
      (+rust--use-format-on-save))
    (should-not (memq #'+rust--format-before-save before-save-hook))))

(ert-deftest rust-format-failure-does-not-stop-save ()
  "A failed format is a message, and the option turns formatting off."
  (rust-tests--with nil
    (let ((calls 0))
      (cl-letf (((symbol-function 'eglot-format-buffer)
                 (lambda ()
                   (setq calls (1+ calls))
                   (signal 'jsonrpc-error
                           '("request id=3 failed:" (jsonrpc-error-code . -32603)
                             (jsonrpc-error-message . "Failed to spawn rustfmt"))))))
        (with-temp-buffer
          (+rust--format-before-save)
          (should (equal messages '("rust: not formatted: Failed to spawn rustfmt")))
          (setq-local +rust-format-on-save nil)
          (+rust--format-before-save)
          (should (= calls 1)))))))

(ert-deftest rust-eglot-policy ()
  "Shared Eglot settings keep Tree-sitter faces, the index and fast keys."
  (require 'eglot)
  (should-not eglot-sync-connect)
  (should-not eglot-autoshutdown)
  (dolist (capability '(:semanticTokensProvider :documentOnTypeFormattingProvider))
    (should (memq capability eglot-ignored-server-capabilities)))
  (should-not (memq :inlayHintProvider eglot-ignored-server-capabilities))
  (should (memq 'imenu eglot-stay-out-of)))

;;; rust-tests.el ends here
