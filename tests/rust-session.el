;;; rust-session.el --- Type Rust sessions with a live rust-analyzer  -*- lexical-binding: t -*-

;;; Commentary:

;; Load before session.el, in a graphical frame, with rust-analyzer,
;; Cargo and rustc on PATH and $RUST_FIXTURE naming the fixture:
;;
;;   emacs -l rust-session.el -l session.el
;;
;; The cold connection, including loading Eglot, is the deferred step
;; `connect-rust-analyzer'.  At the end, fail if a server process is alive.

;;; Code:

(defvar rust-session--root
  (let ((dir (expand-file-name "ws/" (make-temp-file "rust-session" t))))
    (unless (and (zerop (call-process "cp" nil nil nil "-RT" (getenv "RUST_FIXTURE") dir))
                 (zerop (call-process "chmod" nil nil nil "-R" "u+w" dir)))
      (error "Cannot copy the fixture"))
    dir)
  "Writable copy of the fixture workspace.")

(defun rust-session--file (name)
  "Return NAME in the fixture copy."
  (expand-file-name name rust-session--root))

(defun rust-session--at (text)
  "Move point to the start of the first TEXT in the buffer."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0)))

(defun rust-session--definition-file ()
  "Return the file that the server gives as `Counter''s definition."
  (and (eglot-managed-p)
       (save-excursion
         (rust-session--at "Counter::default")
         (when-let* ((items (xref-backend-definitions
                             'eglot (xref-backend-identifier-at-point 'eglot))))
           (xref-location-group (xref-item-location (car items)))))))

(defun rust-session--codes ()
  "Return the diagnostic codes Flymake shows in the buffer."
  (mapcar (lambda (d) (flymake-diagnostic-text d)) (flymake-diagnostics)))

(defun rust-session--references ()
  "Return the files that refer to `Counter' from its definition."
  (save-excursion
    (rust-session--at "Counter {")
    (delete-dups
     (mapcar (lambda (item) (file-name-nondirectory
                             (xref-location-group (xref-item-location item))))
             (xref-backend-references 'eglot (xref-backend-identifier-at-point 'eglot))))))

(defun rust-session--completions ()
  "Return the server's completions after `counter.'."
  (save-excursion
    (goto-char (point-min))
    (search-forward "counter.add")
    (goto-char (- (point) 3))
    (pcase-let ((`(,_ ,_ ,table . ,_) (eglot-completion-at-point)))
      (all-completions "" table))))

(defvar rust-session--echoes nil
  "Echo-area texts that ElDoc displayed during the session.")
(advice-add 'eldoc-display-in-echo-area :after
            (lambda (&rest _)
              (when-let* ((text (current-message)))
                (push (substring-no-properties text) rust-session--echoes))))

(defvar rust-session--prompts nil
  "Minibuffer prompts seen during the session.")
(add-hook 'minibuffer-setup-hook
          (lambda () (push (minibuffer-prompt) rust-session--prompts)))

(defvar session-scripts
  (list
   ;; Cold start: wait for the deferred connection and indexing, type an
   ;; error, save, and wait for the compiler's diagnostic.
   (list (rust-session--file "demo/src/main.rs")
         "j j j o let SPC _bad: SPC u32 SPC = SPC 1.5; <escape> | : w <return> | j j"
         :ready (lambda ()
                  (equal (rust-session--definition-file)
                         (rust-session--file "model/src/counter.rs")))
         :check (lambda ()
                  ;; After the save, cargo check has reported too, but
                  ;; the type error is listed once.
                  (and (seq-find (lambda (d) (equal (plist-get (alist-get 'eglot-lsp-diag (flymake-diagnostic-data d)) :source)
                                                    "rustc"))
                                 (flymake-diagnostics))
                       (= 1 (seq-count (lambda (d) (and (eq (flymake-diagnostic-type d) 'eglot-error)
                                                        (string-match-p "E0308" (flymake-diagnostic-text d))))
                                       (flymake-diagnostics))))))
   ;; Documentation at point: the echo area shows the signature.
   (list (rust-session--file "demo/src/main.rs")
         "g g / a d d ( <return> l h |"
         :check (lambda ()
                  (seq-find (lambda (text)
                              (string-match-p "pub fn add(&mut self, amount: u32)" text))
                            rust-session--echoes)))
   ;; Code actions on the error, then cancel the picker.
   (list (rust-session--file "demo/src/main.rs")
         "5 G f 1 SPC a | C-g"
         :check (lambda ()
                  (seq-find (lambda (p) (string-match-p "Pick an action" p))
                            rust-session--prompts)))
   ;; Undo the error, then jump to the definition with Evil's gd.
   (list (rust-session--file "demo/src/main.rs")
         "g g j j j j d d : w <return> | g g f C g d"
         :check (lambda ()
                  (and (equal buffer-file-name (rust-session--file "model/src/counter.rs"))
                       (looking-at "Counter"))))
   ;; References cross crates; completion comes from the server.
   (list (rust-session--file "model/src/counter.rs")
         "j j k k"
         :check (lambda ()
                  (let ((files (rust-session--references)))
                    (and (member "main.rs" files) (member "counter.rs" files)))))
   (list (rust-session--file "demo/src/main.rs")
         "G k k"
         :check (lambda ()
                  (let ((names (rust-session--completions)))
                    (and (member "add" names) (member "value" names))))))

  "Rust scripts that need a live server.")

(defvar rust-session--popup nil
  "Candidates of the first completion popup shown, in display order.")
(with-eval-after-load 'corfu
  (advice-add 'corfu--exhibit :after
              (lambda (&rest _)
                (unless rust-session--popup
                  (setq rust-session--popup
                        (and (bound-and-true-p corfu--frame)
                             (frame-visible-p corfu--frame)
                             (mapcar #'substring-no-properties
                                     (seq-take corfu--candidates 4))))))))

;; Inlay hints show the inferred type and the parameter name.
(defun rust-session--hints ()
  "Return the inlay hint texts in the buffer, in buffer order.
Eglot paints a hint made of several label parts as several overlays at
one position; join them as they appear."
  (let ((groups nil))
    (dolist (o (seq-filter (lambda (o) (overlay-get o 'eglot--inlay-hint))
                           (overlays-in (point-min) (point-max))))
      (push o (alist-get (overlay-start o) groups)))
    (mapcar (lambda (group)
              (string-trim
               (mapconcat (lambda (o) (substring-no-properties
                                       (or (overlay-get o 'before-string)
                                           (overlay-get o 'after-string))))
                          ;; Eglot numbers the parts I = 0, 1, ... and sets the
                          ;; priority to I for `before-string' overlays and to
                          ;; N - I for `after-string' ones; restore order I.
                          (sort (cdr group)
                                (lambda (a b)
                                  (if (overlay-get a 'before-string)
                                      (< (overlay-get a 'priority) (overlay-get b 'priority))
                                    (> (overlay-get a 'priority) (overlay-get b 'priority)))))
                          "")))
            (sort groups (lambda (a b) (< (car a) (car b)))))))
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "demo/src/main.rs")
                          "g g j j j |"
                          :check (lambda ()
                                   (let ((hints (rust-session--hints)))
                                     (setq rust-session--hint-state
                                           (list hints (bound-and-true-p eglot-inlay-hints-mode)
                                                 (ignore-errors (eglot-server-capable :inlayHintProvider))
                                                 (and (memq 'eglot--update-hints jit-lock-functions) t)))
                                     (and (member ": Counter" hints)
                                          (member "amount:" hints))))))))
(defvar rust-session--hint-state nil
  "Last hint state seen by the inlay hint check.")


;; SPC x x runs the test at point; SPC x l runs it again; SPC x x on
;; fn main runs the program.
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "model/src/counter.rs")
                          "g g / a d d s _ v a l u e s <return> SPC x x |"
                          :ready (lambda () (setq +rust-last-result nil) t)
                          :check (lambda ()
                                   (and +rust-last-result
                                        (equal (plist-get +rust-last-result :passed) 1)
                                        (equal (plist-get +rust-last-result :failed) 0)
                                        (string-match-p "--exact" (car +rust-run-history)))))
                    (list (rust-session--file "model/src/counter.rs")
                          "SPC x l |"
                          :ready (lambda () (setq +rust-last-result nil) t)
                          :check (lambda () (equal (plist-get +rust-last-result :passed) 1)))
                    (list (rust-session--file "demo/src/main.rs")
                          "g g / f n SPC m a i n <return> SPC x x |"
                          :check (lambda ()
                                   (when-let* ((buffer +rust--last-buffer))
                                     (with-current-buffer buffer
                                       (and (not (get-buffer-process buffer))
                                            (save-excursion
                                              (goto-char (point-min))
                                              (search-forward "count: " nil t))))))))))

;; A failing test: SPC x x reports it, next-error jumps to the panic,
;; and after the fix SPC x r runs only that test.
(defun rust-session--add-failing-test ()
  "Add a failing test to counter.rs and save it."
  (with-current-buffer (find-file-noselect (rust-session--file "model/src/counter.rs"))
    (goto-char (point-max))
    (insert "\n#[cfg(test)]\nmod more {\n    #[test]\n    fn fails() {\n        assert_eq!(1 + 1, 3);\n    }\n}\n")
    (save-buffer)
    t))
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "model/src/counter.rs")
                          "G k k k SPC x x |"
                          :ready (lambda () (setq +rust-last-result nil)
                                   (rust-session--add-failing-test))
                          :check (lambda ()
                                   (equal (plist-get +rust-last-result :failures)
                                          '("counter::more::fails"))))
                    ;; M-g n goes to the panic location, as for compiler errors.
                    (list (rust-session--file "model/src/counter.rs")
                          "g g M-g n |"
                          :check (lambda ()
                                   (and (equal buffer-file-name
                                               (rust-session--file "model/src/counter.rs"))
                                        (save-excursion
                                          (beginning-of-line)
                                          (looking-at-p "[ \t]*assert_eq!(1 \\+ 1, 3)")))))
                    (list (rust-session--file "model/src/counter.rs")
                          ": % s / , SPC 3 ) / , SPC 2 ) / <return> : w <return> SPC x r |"
                          :ready (lambda () (setq rust-session--failed-command nil) t)
                          :check (lambda ()
                                   (and (equal (plist-get +rust-last-result :passed) 1)
                                        (equal (plist-get +rust-last-result :failed) 0)
                                        (string-match-p "-- counter::more::fails --exact\\'"
                                                        (car +rust-run-history))))))))
(defvar rust-session--failed-command nil)

;; SPC x b sets a breakpoint, SPC x d builds and debugs the test, the
;; session stops there with Rust types, and C-x C-a q quits.
(defvar dape--connections)
(declare-function dape--live-connection "dape")
(declare-function dape--current-stack-frame "dape")
(defun rust-session--debug-stop ()
  "Return the stopped frame of the debug session, or nil."
  (when-let* (((fboundp 'dape--live-connection))
              (conn (dape--live-connection 'stopped t)))
    (dape--current-stack-frame conn)))
(defun rust-session--scope-text ()
  "Return the text of dape's scope window, or nil."
  (when-let* ((buffer (get-buffer "*dape-info Scope*")))
    (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max)))))
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "model/src/counter.rs")
                          "g g / a s s e r t _ e q ! ( c o u n t e r <return> SPC x b SPC x d |"
                          :check (lambda ()
                                   (when-let* ((frame (rust-session--debug-stop)))
                                     (and (equal (plist-get frame :name)
                                                 "ide_model::counter::tests::adds_values")
                                          (equal (plist-get frame :line) 32)
                                          (string-match-p "Counter" (or (rust-session--scope-text) ""))))))
                    (list (rust-session--file "model/src/counter.rs")
                          "C-x C-a q |"
                          :check (lambda ()
                                   (and (null dape--connections)
                                        (not (seq-find (lambda (p) (string-match-p "lldb\\|ide_model"
                                                                                  (or (car (process-command p)) "")))
                                                       (seq-filter #'process-live-p (process-list))))))))))

;; SPC r lists references in the picker, sorted, and RET jumps.
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "model/src/counter.rs")
                          "g g / s t r u c t SPC C <return> w SPC r | <return> |"
                          :ready (lambda () (setq rust-session--prompts nil) t)
                          :check (lambda ()
                                   (and (seq-find (lambda (p) (string-match-p "Go to xref" p))
                                                  rust-session--prompts)
                                        (not (get-buffer-window "*xref*"))
                                        ;; Sorted: the first is demo/src/main.rs line 1.
                                        (equal (file-name-nondirectory buffer-file-name) "main.rs")
                                        (= (line-number-at-pos) 1)))))))

;; gd into the standard library, then gd again there: the std file
;; uses the same server, so the second jump works.
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "demo/src/main.rs")
                          "g g / p r i n t l n <return> l g d |"
                          :check (lambda ()
                                   (and buffer-file-name
                                        (not (file-in-directory-p buffer-file-name rust-session--root))
                                        (eglot-managed-p)
                                        (= 1 (length (delete-dups (apply #'append (hash-table-values eglot--servers-by-project)))))
                                        ;; A further jump from here has a backend.
                                        (eq (xref-find-backend) 'eglot)
                                        (xref-backend-definitions
                                         'eglot (xref-backend-identifier-at-point 'eglot))))))))
(defvar eglot--servers-by-project)

;; SPC S asks the server for workspace symbols across crates.
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "demo/src/main.rs")
                          "g g SPC S | d e s c r i b | <return> |"
                          :check (lambda ()
                                   (and (equal (file-name-nondirectory buffer-file-name) "lib.rs")
                                        (looking-at "describe")))))))

;; Typing helpers: `<' closes in a type, `>' steps over it, and RET
;; continues a line comment.
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "model/src/lib.rs")
                          "G o / / SPC n o t e <return> x <escape> o l e t SPC v : SPC V e c < u 3 2 > SPC = SPC V e c : : n e w ( ) ; <escape>"
                          :check (lambda ()
                                   (save-excursion
                                     (goto-char (point-max))
                                     (and (re-search-backward "^// note\n// x$" nil t)
                                          (re-search-forward "^let v: Vec<u32> = Vec::new();$" nil t))))))))

;; Typing `counter.' opens the popup by itself.  rust-analyzer ranks the
;; inherent methods first, and RET inserts the selected candidate.
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "demo/src/main.rs")
                          "g g / a d d ( <return> o c o u n t e r . | <return> <escape>"
                          :ready (lambda () (setq rust-session--popup nil) t)
                          :check (lambda ()
                                   (and (equal (sort (seq-take rust-session--popup 2) #'string<)
                                               '("add" "value"))
                                        (not (frame-visible-p corfu--frame))
                                        (save-excursion
                                          (goto-char (point-min))
                                          ;; The new line, not the existing call.
                                          (forward-line 5)
                                          (looking-at-p
                                           (concat "[ \t]*counter\\."
                                                   (regexp-quote (car rust-session--popup))
                                                   "$")))))))))

;; :w formats through rust-analyzer after writing and writes again, so
;; the file on disk ends formatted.
(defvar apheleia-formatter)
(setq session-scripts
      (append session-scripts
              (list (list (rust-session--file "demo/tests/labels.rs")
                          "G o p u b SPC f n SPC s p a c e d ( ) - > u 8 { 1 } <escape> : w <return> |"
                          :check (lambda ()
                                   (and (eq apheleia-formatter 'eglot)
                                        (not (buffer-modified-p))
                                        (with-temp-buffer
                                          (insert-file-contents (rust-session--file "demo/tests/labels.rs"))
                                          (search-forward "pub fn spaced() -> u8 {\n    1\n}" nil t))))))))

(defvar session--problems)
(defun rust-session--cleanup ()
  "Stop every server and record any process that survives."
  (when (fboundp 'eglot-shutdown-all)
    (eglot-shutdown-all))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and buffer-file-name (buffer-modified-p))
        (set-buffer-modified-p nil))))
  (when session--problems
    ;; Show why the server did not answer.
    (dolist (buffer (buffer-list))
      (when (string-match-p "\\*Messages\\*\\|stderr\\|EGLOT" (buffer-name buffer))
        (princ (format "session: --- %s\n%s\n" (buffer-name buffer)
                       (with-current-buffer buffer
                         (buffer-substring-no-properties
                          (max (point-min) (- (point-max) 4000)) (point-max))))
               #'external-debugging-output))))
  (when-let* ((buf (find-buffer-visiting (rust-session--file "demo/src/main.rs"))))
    (princ (format "session: hints %S\n" (car rust-session--hint-state))
           #'external-debugging-output))
  (princ (format "session: popup %S visible=%S line=%S\n" rust-session--popup
                 (and (boundp 'corfu--frame) (frame-live-p corfu--frame) (frame-visible-p corfu--frame))
                 (with-current-buffer (find-buffer-visiting (rust-session--file "demo/src/main.rs"))
                   (save-excursion (goto-char (point-min)) (forward-line 5)
                                   (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))
         #'external-debugging-output)
  (let ((live (seq-filter #'process-live-p (process-list))))
    (princ (format "session: %d live processes after shutdown\n" (length live))
           #'external-debugging-output)
    (when live
      (push (format "live processes: %S" (mapcar #'process-name live))
            session--problems))))

(add-hook 'session-before-report-hook #'rust-session--cleanup)

;;; rust-session.el ends here
