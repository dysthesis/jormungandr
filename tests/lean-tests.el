;;; lean-tests.el --- Lean with a live server  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with Lean and Lake on PATH.  The command loop
;; does not run here, so idle timers do not either: each test runs its
;; queued steps itself and asks ElDoc as its idle timer would.

;;; Code:

(require 'ert)

(defconst lean-tests--proof
  "theorem swap (a b : Nat) (h : a = b) : b = a := by\n  subst h\n  rfl\n"
  "A Lean file with a short tactic proof.")

(defun lean-tests--wait (predicate &optional seconds)
  "Wait up to SECONDS, or 60, for PREDICATE to return non-nil, and return it.
Waiting stands for a pause, so Emacs counts as idle meanwhile."
  (let ((end (+ (float-time) (or seconds 60))))
    (cl-letf (((symbol-function 'current-idle-time) (lambda () 10)))
      (while (and (not (funcall predicate)) (< (float-time) end))
        (accept-process-output nil 0.05)))
    (funcall predicate)))

(defun lean-tests--visit (text)
  "Visit Main.lean with TEXT in a new Lake package, connect it, and return it."
  (let* ((dir (make-temp-file "lean-tests" t))
         (file (expand-file-name "Main.lean" dir))
         queued)
    (with-temp-file (expand-file-name "lakefile.toml" dir)
      (insert "name = \"demo\"\n"))
    (with-temp-file file (insert text))
    (cl-letf (((symbol-function 'plus-defer-function)
               (lambda (_owner _name function &optional _atomic)
                 (push function queued))))
      (with-current-buffer (find-file-noselect file)
        (mapc #'funcall (reverse queued))
        (should (lean-tests--wait #'eglot-managed-p))
        ;; Eglot reports diagnostics once Flymake, on its timer, asks.
        (flymake-start)
        (current-buffer)))))

(defun lean-tests--state ()
  "Return the text of the state window's buffer."
  (with-current-buffer +lean-state-buffer
    (buffer-substring-no-properties (point-min) (point-max))))

(defun lean-tests--ask ()
  "Ask ElDoc about point, as its idle timer would after a command."
  (eldoc-print-current-symbol-info))

(defun lean-tests--done (buffer)
  "Hide the state window, stop BUFFER's server and kill BUFFER."
  (when-let* ((window (get-buffer-window +lean-state-buffer)))
    (delete-window window))
  ;; A re-ask can wait for a pause, which never comes outside the
  ;; command loop.
  (when (timerp +lean--state-timer)
    (cancel-timer +lean--state-timer))
  (setq +lean--state-asked nil)
  (with-current-buffer buffer
    (eglot-shutdown (eglot-current-server))
    (set-buffer-modified-p nil)
    (kill-buffer)))

(ert-deftest lean-state-follows-point ()
  "The state window shows the goals at point, and follows point and edits."
  (let ((buffer (lean-tests--visit lean-tests--proof)))
    (unwind-protect
        (with-current-buffer buffer
          (delete-other-windows)
          (set-window-buffer nil buffer)
          ;; Before a tactic, its goals.
          (goto-char (point-min))
          (re-search-forward "^  subst")
          (back-to-indentation)
          (+lean-toggle-state)
          (let ((window (get-buffer-window +lean-state-buffer)))
            (should window)
            (should (eq (window-parameter window 'window-side) 'right))
            ;; It stays as the other windows go.
            (delete-other-windows)
            (should (window-live-p window)))
          (should (lean-tests--wait
                   (lambda () (string-search "⊢ b = a" (lean-tests--state)))))
          (should (string-search "h : a = b" (lean-tests--state)))
          ;; After the substitution, the hypothesis has gone.
          (re-search-forward "^  rfl")
          (back-to-indentation)
          (lean-tests--ask)
          (should (lean-tests--wait
                   (lambda () (string-search "⊢ a = a" (lean-tests--state)))))
          ;; Hover documentation stays out.
          (should-not (string-search "rfl" (lean-tests--state)))
          ;; After the last tactic, no goals remain.
          (end-of-line)
          (lean-tests--ask)
          (should (lean-tests--wait
                   (lambda () (string-search "No goals" (lean-tests--state)))))
          ;; A new command's message shows on its line once checked,
          ;; after ElDoc has asked, without another command, also while
          ;; you read the state window.
          (goto-char (point-max))
          (insert "#eval 6 * 7")
          (eglot--signal-textDocument/didChange)
          (lean-tests--ask)
          (select-window (get-buffer-window +lean-state-buffer))
          (should (lean-tests--wait
                   (lambda () (string-search "42" (lean-tests--state)))))
          ;; The selected state window shows the new state from its top.
          (should (= (window-point) 1))
          ;; A report that changes nothing leaves the text, so the
          ;; window stays scrolled where it was.
          (let ((tick (buffer-modified-tick (get-buffer +lean-state-buffer))))
            (+lean--ask-state buffer)
            (lean-tests--wait (lambda () nil) 1)
            (should (= tick (buffer-modified-tick (get-buffer +lean-state-buffer)))))
          (select-window (get-buffer-window buffer))
          ;; Hidden, it no longer changes.
          (+lean-toggle-state)
          (should-not (get-buffer-window +lean-state-buffer))
          (let ((before (lean-tests--state)))
            (goto-char (point-min))
            (search-forward "subst")
            (lean-tests--ask)
            (lean-tests--wait (lambda () nil) 1)
            (should (equal (lean-tests--state) before))))
      (lean-tests--done buffer))))

(ert-deftest lean-state-sees-latest-edit ()
  "The state is for the text with your latest edits, before Eglot sends them."
  (let ((buffer (lean-tests--visit lean-tests--proof)))
    (unwind-protect
        (with-current-buffer buffer
          (set-window-buffer nil buffer)
          (goto-char (point-min))
          (re-search-forward "^  subst")
          (back-to-indentation)
          (+lean-toggle-state)
          (should (lean-tests--wait
                   (lambda () (string-search "h : a = b" (lean-tests--state)))))
          ;; Eglot sends this edit only on its idle timer.  In the text
          ;; before it, point's line is the next tactic's.
          (save-excursion
            (forward-line 0)
            (insert "  have c : Nat := 0\n"))
          (lean-tests--ask)
          (let ((before (lean-tests--state)))
            (should (lean-tests--wait
                     (lambda () (not (equal before (lean-tests--state)))))))
          (should (string-search "c : Nat" (lean-tests--state)))
          (should (string-search "h : a = b" (lean-tests--state))))
      (lean-tests--done buffer))))

(ert-deftest lean-state-asks-for-itself ()
  "The window asks for itself, once you pause, and leaves the echo area."
  (let ((buffer (lean-tests--visit lean-tests--proof))
        (asked 0))
    (unwind-protect
        (with-current-buffer buffer
          (set-window-buffer nil buffer)
          (goto-char (point-min))
          (re-search-forward "^  subst")
          (back-to-indentation)
          (+lean-toggle-state)
          (should (lean-tests--wait
                   (lambda () (string-search "h : a = b" (lean-tests--state)))))
          (message nil)
          (with-current-buffer +lean-state-buffer
            (let ((inhibit-read-only t)) (erase-buffer)))
          (+lean--ask-state buffer)
          (should (lean-tests--wait
                   (lambda () (string-search "h : a = b" (lean-tests--state)))))
          (should-not (current-message))
          (cl-letf (((symbol-function 'nael-eglot-eldoc-goal)
                     (lambda (&rest _) (cl-incf asked) t)))
            ;; Asking again waits until you pause, also when you work
            ;; in another buffer.  Only its timer asks again otherwise.
            (when (timerp +lean--state-timer)
              (cancel-timer +lean--state-timer))
            (cl-letf (((symbol-function 'current-idle-time) (lambda () 0.1)))
              (+lean--ask-again))
            (should (= asked 0))
            (should (memq +lean--state-timer timer-idle-list))
            ;; At the pause, ElDoc asks in the source itself.
            (+lean--ask-after-pause)
            (should (= asked 0))
            (with-temp-buffer
              (set-window-buffer nil (current-buffer))
              (timer-event-handler +lean--state-timer))
            (set-window-buffer nil buffer)
            (should (= asked 1))
            ;; The stub never answers; take that question as answered.
            (setq asked 0 +lean--state-asked nil)
            (cl-letf (((symbol-function 'current-idle-time) (lambda () 10)))
              (+lean--ask-again)
              (should (= asked 1))
              ;; While that question is unanswered, it tries later.
              (+lean--ask-again)
              (should (= asked 1))
              (should (memq +lean--state-timer timer-list))
              (cancel-timer +lean--state-timer)
              ;; It gives up waiting when jsonrpc would.
              (setq +lean--state-asked 0)
              (+lean--ask-again)
              (should (= asked 2))
              (setq asked 1))
            ;; Reverting the state window asks again too.
            (with-selected-window (get-buffer-window +lean-state-buffer)
              (revert-buffer))
            (should (= asked 2))
            ;; Hidden, it asks nothing.
            (+lean-toggle-state)
            (+lean--ask-state buffer)
            (should (= asked 2))))
      (lean-tests--done buffer))))

(ert-deftest lean-state-beside-other-side-windows ()
  "The state shows and hides beside windows at the right, as Claude's."
  (let ((others (mapcar (lambda (slot)
                          (display-buffer-in-side-window
                           (get-buffer-create (format "*side %d*" slot))
                           `((side . right) (slot . ,slot))))
                        '(0 1))))
    (unwind-protect
        (with-temp-buffer
          (nael-mode)
          (+lean-toggle-state)
          (should (get-buffer-window +lean-state-buffer))
          (should (equal (mapcar #'window-buffer others)
                         (mapcar #'get-buffer '("*side 0*" "*side 1*"))))
          (+lean-toggle-state)
          (should-not (get-buffer-window +lean-state-buffer))
          (should (seq-every-p #'window-live-p others))
          ;; From another buffer, it keeps showing the Lean buffer.
          (let ((lean (current-buffer)))
            (with-temp-buffer
              (+lean-toggle-state)
              (should (eq +lean--state-source lean))
              (+lean-toggle-state))))
      (dolist (window others)
        (kill-buffer (window-buffer window))))))

(ert-deftest lean-state-after-reconnect ()
  "A new connection forgets the window's open question."
  (let ((buffer (lean-tests--visit lean-tests--proof)))
    (unwind-protect
        (with-current-buffer buffer
          ;; Eglot's own function stays.
          (should (memq #'eglot-signal-didChangeConfiguration eglot-connect-hook))
          (setq +lean--state-asked (float-time))
          (should (+lean--state-asking-p))
          (eglot-reconnect (eglot-current-server))
          (should (lean-tests--wait (lambda () (not (+lean--state-asking-p))) 30)))
      (lean-tests--done buffer))))

(ert-deftest lean-state-after-tab-switch ()
  "The window asks again when a tab brings it back."
  (let ((buffer (lean-tests--visit lean-tests--proof)))
    (unwind-protect
        (with-current-buffer buffer
          (delete-other-windows)
          (set-window-buffer nil buffer)
          (goto-char (point-min))
          (re-search-forward "^  subst")
          (+lean-toggle-state)
          (should (lean-tests--wait (lambda () (string-search "⊢" (lean-tests--state)))))
          (tab-bar-new-tab)
          (with-current-buffer +lean-state-buffer
            (let ((inhibit-read-only t)) (erase-buffer)))
          (tab-bar-close-tab)
          ;; Redisplay runs this as the tab brings the window back.
          (with-current-buffer +lean-state-buffer
            (run-hook-with-args 'window-buffer-change-functions
                                (get-buffer-window +lean-state-buffer)))
          (should (lean-tests--wait (lambda () (string-search "⊢" (lean-tests--state))))))
      (tab-bar-mode -1)
      (lean-tests--done buffer))))

(ert-deftest lean-state-older-answer-keeps-newer-question ()
  "An answer to an older question leaves a newer one open."
  (let ((buffer (lean-tests--visit lean-tests--proof))
        callbacks)
    (cl-letf (((symbol-function 'nael-eglot-eldoc-goal)
               (lambda (callback &rest _) (push callback callbacks) t))
              ((symbol-function 'nael-eglot-eldoc-term-goal)
               (lambda (callback &rest _) (push callback callbacks) t)))
      (unwind-protect
          (with-current-buffer buffer
            (set-window-buffer nil buffer)
            (+lean-toggle-state)
            (+lean--ask-state buffer)
            (mapc (lambda (callback) (funcall callback nil)) (last callbacks 2))
            (should (+lean--state-asking-p))
            (mapc (lambda (callback) (funcall callback nil)) (take 2 callbacks))
            (should-not (+lean--state-asking-p)))
        (lean-tests--done buffer)))))

(ert-deftest lean-state-without-server ()
  "The state window opens and asks without error once the server stops."
  (let ((buffer (lean-tests--visit lean-tests--proof)))
    (unwind-protect
        (with-current-buffer buffer
          (set-window-buffer nil buffer)
          (+lean-toggle-state)
          (eglot-shutdown (eglot-current-server))
          (+lean-toggle-state)
          (+lean-toggle-state)
          (should (get-buffer-window +lean-state-buffer))
          (+lean--ask-state buffer))
      (when-let* ((window (get-buffer-window +lean-state-buffer)))
        (delete-window window))
      (with-current-buffer buffer
        (set-buffer-modified-p nil)
        (kill-buffer)))))

;;; lean-tests.el ends here
