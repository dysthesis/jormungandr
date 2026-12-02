;;; claude-tests.el --- Claude Code integration  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules.  The session test runs a
;; stub `claude' in a ghostel terminal, so it needs no network or account.

;;; Code:

(require 'ert)
(require 'claude-code-ide)
(require 'ghostel)
(require 'evil-ghostel)

(defun claude-tests--tool-names ()
  "Return the names of the tools that Claude can call."
  (mapcar (lambda (tool) (plist-get tool :name)) claude-code-ide-mcp-server-tools))

(defun claude-tests--flag (args flag)
  "Return the value after FLAG in ARGS, parsed as JSON."
  (json-parse-string (cadr (member flag args)) :object-type 'alist))

(ert-deftest claude-package-tools-registered-once ()
  "claude-code-ide's own tools are registered, each once, with an owner."
  (let ((names (claude-tests--tool-names)))
    (should (member "claude-code-ide-mcp-xref-find-references" names))
    (should (member "claude-code-ide-mcp-treesit-info" names))
    (should (equal names (seq-uniq names))))
  (should (eq (caar (get 'claude-code-ide-mcp-server-tools 'theme-value)) '+claude)))

(ert-deftest claude-define-tool-replaces-by-name ()
  "Defining a tool twice keeps one copy, the newer one."
  (let ((+claude-tools +claude-tools)
        (before (length +claude-tools)))
    (unwind-protect
        (progn
          (+claude-define-tool :name "claude_test" :function #'ignore :description "one")
          (+claude-define-tool :name "claude_test" :function #'ignore :description "two")
          (should (= (length claude-code-ide-mcp-server-tools) (1+ before)))
          (should (equal (plist-get (car (last claude-code-ide-mcp-server-tools)) :description)
                         "two"))
          (should-error (+claude-define-tool :name "claude_test" :function #'ignore)))
      (setq +claude-tools (seq-remove (lambda (tool) (equal (plist-get tool :name) "claude_test"))
                                      +claude-tools))
      (+claude--publish-tools))))

(ert-deftest claude-command-routes-through-headroom ()
  "The Claude command sends API requests and MCP retrieval to Headroom.
Parse it as the ghostel backend does."
  (let* ((args (split-string-shell-command (claude-code-ide--build-claude-command)))
         (settings (claude-tests--flag args "--settings"))
         (servers (alist-get 'mcpServers (claude-tests--flag args "--mcp-config")))
         (headroom (alist-get 'headroom servers)))
    (should (equal (alist-get 'ANTHROPIC_BASE_URL (alist-get 'env settings))
                   "http://127.0.0.1:8787"))
    (should (equal (alist-get 'command headroom) "headroom"))
    (should (equal (alist-get 'args headroom)
                   ["mcp" "serve" "--proxy-url" "http://127.0.0.1:8787"]))
    ;; The Emacs tools server is a second, separate MCP configuration.
    (should (= (seq-count (lambda (arg) (equal arg "--mcp-config")) args) 2))))

(ert-deftest claude-leader-keys ()
  (with-temp-buffer
    (text-mode)
    (evil-normal-state)
    (should (eq (key-binding (kbd "SPC c c")) #'claude-code-ide))
    (should (eq (key-binding (kbd "SPC c t")) #'claude-code-ide-toggle))
    (should (eq (key-binding (kbd "SPC c m")) #'claude-code-ide-menu))
    (evil-visual-state)
    (should (eq (key-binding (kbd "SPC c i")) #'claude-code-ide-insert-at-mentioned))))

(ert-deftest claude-terminal-keys-and-ligatures ()
  "A ghostel terminal starts in Insert state, ESC enters Normal state,
C-c ESC goes to the program, and code operators ligate."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (ghostel-mode)
    (should evil-ghostel-mode)
    (should (evil-insert-state-p))
    (should (eq evil-ghostel--escape-mode 'evil))
    (should (eq (key-binding (kbd "C-c <escape>")) #'+claude-send-escape))
    (evil-normal-state)
    (should (eq (key-binding (kbd "SPC c c")) #'claude-code-ide))
    (should ligature-mode)
    (dolist (operator '("->" "=>" "::" "!=" "|>" "</>"))
      (should (aref composition-function-table (aref operator 0))))))

(ert-deftest claude-session-in-ghostel ()
  "A session runs the CLI in ghostel with the Headroom flags and the IDE port."
  (let* ((dir (file-name-as-directory (make-temp-file "claude-project" t)))
         (bin (make-temp-file "claude-bin" t))
         (log (expand-file-name "argv" dir))
         (stub (expand-file-name "claude" bin)))
    (with-temp-file stub
      (insert "#!/bin/sh\n"
              "[ \"$1\" = --version ] && exit 0\n"
              "{ printf '%s\\n' \"$@\"; echo \"PORT=$CLAUDE_CODE_SSE_PORT\"; } > " log "\n"
              "exec sleep 30\n"))
    (set-file-modes stub #o755)
    (with-temp-file (expand-file-name "file.txt" dir) (insert "text\n"))
    (let* ((exec-path (cons bin exec-path))
           (process-environment (cons (concat "PATH=" bin ":" (getenv "PATH"))
                                      process-environment))
           (default-directory dir)
           (claude-code-ide--cli-available nil))
      (save-window-excursion
        (claude-code-ide)
        (let ((buffer (seq-find (lambda (b) (with-current-buffer b
                                              (bound-and-true-p claude-code-ide--session)))
                                (buffer-list))))
          (unwind-protect
              (progn
                (should buffer)
                (with-current-buffer buffer (should (derived-mode-p 'ghostel-mode)))
                (with-timeout (5 (ert-fail "the stub CLI did not start"))
                  (while (not (file-exists-p log)) (accept-process-output nil 0.05)))
                (accept-process-output nil 0.2)
                (let ((argv (with-temp-buffer
                              (insert-file-contents log)
                              (split-string (buffer-string) "\n" t))))
                  (should (equal (alist-get 'ANTHROPIC_BASE_URL
                                            (alist-get 'env (claude-tests--flag argv "--settings")))
                                 "http://127.0.0.1:8787"))
                  (should (seq-find (lambda (line) (string-match-p "\\`PORT=[0-9]+\\'" line))
                                    argv))))
            (when (buffer-live-p buffer)
              (let ((kill-buffer-query-functions nil))
                (kill-buffer buffer)))))))))

;;; claude-tests.el ends here
