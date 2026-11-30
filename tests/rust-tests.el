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

(ert-deftest rust-eglot-policy ()
  "Shared Eglot settings keep Tree-sitter faces, the index and fast keys."
  (require 'eglot)
  (should-not eglot-sync-connect)
  (should-not eglot-autoshutdown)
  (dolist (capability '(:semanticTokensProvider
                        :documentOnTypeFormattingProvider :inlayHintProvider))
    (should (memq capability eglot-ignored-server-capabilities)))
  (should (memq 'imenu eglot-stay-out-of)))

;;; rust-tests.el ends here
