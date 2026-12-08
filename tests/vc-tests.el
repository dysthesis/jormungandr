;;; vc-tests.el --- Git and Jujutsu integration  -*- lexical-binding: t -*-

;;; Commentary:

;; Run after startup with the default modules, with `git' and `jj' on
;; PATH.  Each test makes its repositories in a temporary directory.

;;; Code:

(require 'ert)
(require 'magit)
(require 'majutsu)
(require 'diff-hl)

(setenv "GIT_CONFIG_GLOBAL" "/dev/null")
(setenv "GIT_CONFIG_NOSYSTEM" "1")
;; Keep the host's jj configuration out.
(setenv "JJ_CONFIG" (make-temp-file "vc-jj-config" nil ".toml"))
(dolist (variable '("GIT_AUTHOR_NAME" "GIT_COMMITTER_NAME" "JJ_USER"))
  (setenv variable "Test"))
(dolist (variable '("GIT_AUTHOR_EMAIL" "GIT_COMMITTER_EMAIL" "JJ_EMAIL"))
  (setenv variable "test@example.org"))

;; Run the work that modules queued for idle time, such as turning on
;; the change gutter, as a long idle period would.
(cl-letf (((symbol-function 'current-idle-time) (lambda () (seconds-to-time 60))))
  (dotimes (_ 100)
    (when plus--queue (plus--run-queue))))

(defun vc-tests--run (directory program &rest args)
  "Run PROGRAM with ARGS in DIRECTORY and fail the test if it fails."
  (let ((default-directory directory))
    (with-temp-buffer
      (unless (zerop (apply #'process-file program nil t nil args))
        (ert-fail (list program args (buffer-string)))))))

(defun vc-tests--directory (name)
  "Return a new temporary directory whose name starts with NAME."
  (file-name-as-directory (make-temp-file name t)))

(defun vc-tests--git (&optional directory)
  "Make a Git repository with one committed file, in DIRECTORY or a new one."
  (let ((dir (or directory (vc-tests--directory "vc-git"))))
    (vc-tests--run dir "git" "init" "--quiet" "--initial-branch=main")
    (with-temp-file (expand-file-name "file.txt" dir) (insert "one\ntwo\nthree\nfour\nfive\n"))
    (vc-tests--run dir "git" "add" "file.txt")
    (vc-tests--run dir "git" "commit" "--quiet" "--message=Add file")
    dir))

(defun vc-tests--jj (&optional colocate)
  "Make a Jujutsu workspace with one file.
If COLOCATE is non-nil, colocate it with its Git repository."
  (let ((dir (vc-tests--directory "vc-jj")))
    (vc-tests--run dir "jj" "git" "init" (if colocate "--colocate" "--no-colocate"))
    (with-temp-file (expand-file-name "file.txt" dir) (insert "one\ntwo\nthree\nfour\nfive\n"))
    (vc-tests--run dir "jj" "commit" "--message=Add file")
    dir))

(defmacro vc-tests--visiting (file &rest body)
  "Visit FILE, run BODY there, then kill the buffer."
  (declare (indent 1))
  `(let ((buffer (find-file-noselect ,file)))
     (unwind-protect
         (with-current-buffer buffer
           (switch-to-buffer buffer)
           ,@body)
       (with-current-buffer buffer (set-buffer-modified-p nil))
       (kill-buffer buffer))))

(defun vc-tests--kill-buffers (mode)
  "Kill every buffer whose major mode derives from MODE."
  (dolist (buffer (buffer-list))
    (when (provided-mode-derived-p (buffer-local-value 'major-mode buffer) mode)
      (kill-buffer buffer))))

;;;; Repositories

(ert-deftest vc-repository-kind ()
  "The nearest root decides, and colocated workspaces are Jujutsu."
  (let* ((root (vc-tests--directory "vc-kind"))
         (sub (lambda (&rest names)
                (let ((dir (file-name-as-directory
                            (expand-file-name (string-join names "/") root))))
                  (make-directory dir t)
                  dir))))
    (funcall sub "git" ".git")
    (funcall sub "jj" ".jj")
    (funcall sub "both" ".git")
    (funcall sub "both" ".jj")
    (funcall sub "jj" "inner" ".git")
    (should-not (+vc-jj-p (funcall sub "git" "src")))
    (should (+vc-jj-p (funcall sub "jj" "src")))
    (should (+vc-jj-p (funcall sub "both" "src")))
    (should-not (+vc-jj-p (funcall sub "jj" "inner" "src")))
    (should-not (+vc-jj-p root))
    (let ((exec-path nil))
      (should-not (+vc-jj-p (funcall sub "jj" "src"))))))

(ert-deftest vc-commands-pick-the-system ()
  "Each shared command calls Majutsu for Jujutsu and Magit for Git."
  (let ((git (vc-tests--git))
        (jj (vc-tests--jj))
        called)
    (cl-letf (((symbol-function 'majutsu-log) (lambda () (interactive) (push 'majutsu called)))
              ((symbol-function 'magit-status) (lambda () (interactive) (push 'magit called))))
      (let ((default-directory jj)) (+vc-status))
      (let ((default-directory git)) (+vc-status))
      (let ((default-directory jj)) (+vc-project-status)))
    (should (equal called '(majutsu magit majutsu)))))

(ert-deftest vc-forge-keys-quietly ()
  "Forge's Evil keys work, and setting them up says nothing."
  (with-temp-buffer
    (magit-mode)
    (evil-normal-state)
    (should (eq (key-binding "@") 'forge-dispatch)))
  (should (transient-get-suffix 'magit-dispatch "N"))
  (with-current-buffer "*Messages*"
    (should-not (string-search "forge-add-default-bindings" (buffer-string)))))

;;;; Built-in VC and projects

(ert-deftest vc-backends ()
  "Jujutsu-only workspaces use vc-jj; colocated ones keep Git."
  (let ((jj (vc-tests--jj))
        (colocated (vc-tests--jj t))
        (git (vc-tests--git)))
    (should (eq (vc-responsible-backend jj) 'JJ))
    (should (eq (vc-responsible-backend colocated) 'Git))
    (should (eq (vc-responsible-backend git) 'Git))
    (let ((project (project-current nil jj)))
      (should (equal (expand-file-name (project-root project)) jj))
      (should (equal (project-files project) (list (expand-file-name "file.txt" jj)))))
    (should (equal (car (alist-get '+vc-project-status project-switch-commands))
                   "Version control"))))

(defun vc-tests--fringe-marks ()
  "Return the change gutter's marks as (LINE BITMAP FACE), top first."
  (sort (delq nil
              (mapcar (lambda (ov)
                        ;; The display is ((left-fringe BITMAP FACE)).
                        (when-let* ((string (overlay-get ov 'before-string))
                                    (spec (car (get-text-property 0 'display string))))
                          (list (line-number-at-pos (overlay-start ov))
                                (nth 1 spec) (nth 2 spec))))
                      (seq-filter (lambda (ov) (overlay-get ov 'diff-hl))
                                  (overlays-in (point-min) (point-max)))))
        (lambda (a b) (< (car a) (car b)))))

(ert-deftest vc-gutter-marks-changes ()
  "diff-hl marks unsaved changes in Git and Jujutsu files as Doom does:
thin bars for added and changed lines, a wedge after deleted ones.
The test daemon has no graphical frame, where diff-hl would use the
margin, so pretend it has one; the session test uses a real frame."
  (dolist (dir (list (vc-tests--git) (vc-tests--jj)))
    (vc-tests--visiting (expand-file-name "file.txt" dir)
      (should diff-hl-mode)
      ;; Change "one", delete "three", add a last line.  Unchanged lines
      ;; between them keep the three hunks apart.
      (erase-buffer)
      (insert "ONE\ntwo\nfour\nfive\nadded\n")
      (cl-letf (((symbol-function 'display-graphic-p) #'always))
        (let ((diff-hl-update-async nil))
          (diff-hl-update)))
      (should (equal (vc-tests--fringe-marks)
                     '((1 +vc-gutter-bar diff-hl-change)
                       (3 +vc-gutter-wedge diff-hl-delete)
                       (5 +vc-gutter-bar diff-hl-insert))))))
  ;; Only the mark is coloured, in the palette's diff colours.
  (pcase-dolist (`(,face . ,role) '((diff-hl-insert . added) (diff-hl-change . changed)
                                    (diff-hl-delete . removed)))
    (should-not (face-background face nil t))
    (should (equal (face-foreground face nil t)
                   (cadr (assq role (colour-resolved-roles)))))))

(ert-deftest vc-jj-conflicts ()
  "A file with Jujutsu conflict markers starts conflict resolution."
  (let* ((dir (vc-tests--jj))
         (default-directory dir))
    (vc-tests--run dir "jj" "describe" "--message=left")
    (with-temp-file "file.txt" (insert "one\nleft\nthree\n"))
    (vc-tests--run dir "jj" "bookmark" "create" "left" "--revision=@")
    (vc-tests--run dir "jj" "new" "--message=right" "@-")
    (with-temp-file "file.txt" (insert "one\nright\nthree\n"))
    (vc-tests--run dir "jj" "bookmark" "create" "right" "--revision=@")
    (vc-tests--run dir "jj" "new" "left" "right")
    (vc-tests--visiting (expand-file-name "file.txt" dir)
      (should (save-excursion (goto-char (point-min)) (search-forward "<<<<<<<" nil t)))
      (should (bound-and-true-p majutsu-conflict-mode)))))

(ert-deftest vc-majutsu-ignores-jj-warnings ()
  "A jj warning on stderr does not become part of the workspace root."
  (let* ((dir (vc-tests--jj))
         (config (make-temp-file "vc-jj-config" nil ".toml"
                                 "[git]\nsign-on-push = true\n"))
         (process-environment (cons (concat "JJ_CONFIG=" config) process-environment)))
    (with-temp-buffer
      (let ((default-directory dir))
        (process-file "jj" nil t nil "workspace" "root")
        (should (string-match-p "^Warning: " (buffer-string)))
        (should (equal (majutsu-toplevel) dir))))))

(ert-deftest vc-preload-matches-the-system ()
  "Opening a file queues its system's porcelain once, in idle steps."
  (let ((git (vc-tests--git))
        (jj (vc-tests--jj))
        queued)
    (cl-letf (((symbol-function '+vc--preload)
               (lambda (&rest features) (push features queued))))
      (vc-tests--visiting (expand-file-name "file.txt" git))
      (vc-tests--visiting (expand-file-name "file.txt" jj)))
    (should (equal queued '((majutsu-core majutsu) (magit-core magit)))))
  (let ((+vc--preloading nil)
        (plus--queue nil)
        (plus--timer nil))
    (+vc--preload 'vc-tests-absent 'vc-tests-absent 'magit)
    (should (equal +vc--preloading '(vc-tests-absent)))
    (should (= (length plus--queue) 1))
    (when plus--timer (cancel-timer plus--timer))))

;;;; Porcelains

(ert-deftest vc-magit-status-keys ()
  "Magit's status uses Normal state, keeps the leader and window keys."
  (let ((default-directory (vc-tests--git)))
    (save-window-excursion
      (unwind-protect
          (progn
            (magit-status-setup-buffer default-directory)
            (should (derived-mode-p 'magit-status-mode))
            (should (evil-normal-state-p))
            (should (eq (key-binding (kbd "SPC g g")) #'+vc-status))
            (should (eq (key-binding (kbd "C-j")) #'windmove-down))
            (should (eq (key-binding (kbd "C-k")) #'windmove-up))
            (should (eq (key-binding (kbd "g j")) #'magit-section-forward-sibling))
            (should (eq (key-binding (kbd "s")) #'magit-stage-files))
            (should (eq (key-binding (kbd "c")) #'magit-commit))
            (should magit-todos-mode)
            ;; Forge's entry survives evil-collection's changes to the menu.
            (should (ignore-errors (transient-get-suffix 'magit-dispatch 'forge-dispatch))))
        (vc-tests--kill-buffers 'magit-mode)))))

(ert-deftest vc-majutsu-log-keys ()
  "Majutsu's log uses Normal state, keeps the leader and window keys."
  (let* ((root (vc-tests--jj))
         (default-directory (expand-file-name "sub/" root)))
    (make-directory default-directory)
    (save-window-excursion
      (unwind-protect
          (progn
            (majutsu-log)
            (with-current-buffer (window-buffer (selected-window))
              (should (derived-mode-p 'majutsu-log-mode))
              ;; The gutter refresh relies on this.
              (should (equal default-directory root))
              (should (evil-normal-state-p))
              (should (eq (key-binding (kbd "SPC g g")) #'+vc-status))
              (should (eq (key-binding (kbd "C-j")) #'windmove-down))
              (should (eq (key-binding (kbd "C-l")) #'windmove-right))
              (should (eq (key-binding (kbd "c")) #'majutsu-describe))
              (should (save-excursion
                        (goto-char (point-min))
                        (search-forward "Add file" nil t)))))
        (vc-tests--kill-buffers 'majutsu-mode)))))

(ert-deftest vc-opens-beside-the-file ()
  "From a file in the only window, the status opens in a split.
The file stays visible."
  (pcase-dolist (`(,dir ,mode) `((,(vc-tests--git) magit-status-mode)
                                 (,(vc-tests--jj) majutsu-log-mode)))
    (save-window-excursion
      (delete-other-windows)
      (vc-tests--visiting (expand-file-name "file.txt" dir)
        (unwind-protect
            (let ((file (current-buffer)))
              (+vc-status)
              (should (= (length (window-list)) 2))
              (should (get-buffer-window file))
              (should (seq-find (lambda (window)
                                  (with-current-buffer (window-buffer window)
                                    (derived-mode-p mode)))
                                (window-list))))
          (vc-tests--kill-buffers 'magit-mode)
          (vc-tests--kill-buffers 'majutsu-mode))))))

(ert-deftest vc-commit-message-state ()
  "A new message starts in Insert state; an existing one does not."
  (dolist (case '(("\n# Comment\n" . insert) ("Subject\n\n# Comment\n" . normal)))
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (insert (car case))
      (goto-char (point-min))
      (evil-normal-state)
      (+vc-insert-if-empty)
      (should (eq evil-state (cdr case))))))

;;;; Keys

(ert-deftest vc-leader-keys ()
  (with-temp-buffer
    (text-mode)
    (evil-normal-state)
    (should (eq (key-binding (kbd "SPC g g")) #'+vc-status))
    (should (eq (key-binding (kbd "SPC g G")) #'magit-status))
    (should (eq (key-binding (kbd "SPC g ?")) #'+vc-dispatch))
    (should (eq (key-binding (kbd "SPC g d")) #'vc-diff))
    (should (eq (key-binding (kbd "SPC g b")) #'+vc-blame))
    (should (eq (key-binding (kbd "SPC g f")) #'+vc-find-file))
    (should (eq (key-binding (kbd "SPC g h")) #'diff-hl-show-hunk))
    (should (eq (key-binding (kbd "SPC g r")) #'diff-hl-revert-hunk))
    (should (eq (key-binding (kbd "SPC g y")) #'git-link))
    (should (eq (key-binding (kbd "] h")) #'diff-hl-next-hunk))
    (should (eq (key-binding (kbd "[ h")) #'diff-hl-previous-hunk))
    (evil-visual-state)
    (should (eq (key-binding (kbd "SPC g b")) #'+vc-blame))))

;;; vc-tests.el ends here
