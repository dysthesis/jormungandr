;;; latency-tests.el --- Keep interactions under 100 ms  -*- lexical-binding: t -*-

;;; Commentary:

;; Budgets are well below 100 ms to leave room for redisplay and slower
;; machines.  Each test reports the best of several runs.  The file tests
;; use 5,000 lines so that they measure what modules add, not the parser.

;;; Code:

(require 'ert)

(defconst latency-tests-budget 0.05
  "Seconds an interaction may take on the build machine.")

(defun latency-tests--best (thunk &optional runs)
  "Return the shortest time in seconds over RUNS calls of THUNK."
  (let ((best most-positive-fixnum))
    (dotimes (_ (or runs 5) best)
      (garbage-collect)
      (let ((start (float-time)))
        (funcall thunk)
        (setq best (min best (- (float-time) start)))))))

(defun latency-tests--file (name lines line)
  "Write LINES copies of LINE to a temporary file NAME and return its path."
  (let ((file (expand-file-name name (make-temp-file "latency" t))))
    (with-temp-file file
      (dotimes (i lines) (insert (format line i i))))
    file))

(defmacro latency-tests--should (form)
  "Assert that FORM, a call to `latency-tests--best', is within budget."
  `(let ((seconds ,form))
     (message "latency: %5.1f ms" (* 1000 seconds))
     (should (< seconds latency-tests-budget))))

(defun latency-tests--visit (file)
  "Visit FILE, fontify the first screen and kill the buffer."
  (with-current-buffer (find-file-noselect file)
    (font-lock-ensure (point-min) (min (point-max) 4000))
    (kill-buffer)))

(ert-deftest latency-open-python ()
  "Opening a 5,000-line Python file stays within budget."
  (let ((file (latency-tests--file "big.py" 1250
                                   "def f%d(x):\n    if x > %d:\n        return x\n    return x\n")))
    (latency-tests--visit file)
    (latency-tests--should (latency-tests--best (lambda () (latency-tests--visit file))))))

(ert-deftest latency-open-rust ()
  "Opening a 5,000-line Rust file stays within budget."
  (let ((file (latency-tests--file "big.rs" 1250
                                   "fn f%d(x: i32) -> i32 {\n    if x > %d { return x; }\n    x\n}\n")))
    (latency-tests--visit file)
    (latency-tests--should (latency-tests--best (lambda () (latency-tests--visit file))))))

(ert-deftest latency-open-markdown ()
  "Opening a 5,000-line Markdown file stays within budget."
  (let ((file (latency-tests--file "big.md" 1250
                                   "## Section %d\n\nProse with *emphasis* and a [link](https://x/%d).\n\n")))
    (latency-tests--visit file)
    (latency-tests--should (latency-tests--best (lambda () (latency-tests--visit file))))))

(ert-deftest latency-edit-rust ()
  "Typing a character and refontifying stays within budget."
  (let ((file (latency-tests--file "edit.rs" 5000
                                   "fn f%d(x: i32) -> i32 {\n    if x > %d { return x; }\n    x\n}\n")))
    (with-current-buffer (find-file-noselect file)
      (font-lock-ensure)
      (goto-char (/ (point-max) 2))
      (latency-tests--should
       (latency-tests--best (lambda ()
                              (insert "x")
                              (font-lock-ensure (- (point) 2000) (+ (point) 2000)))))
      (set-buffer-modified-p nil)
      (kill-buffer))))

(ert-deftest latency-text-object-rust ()
  "Selecting a function in a 10,000-line Rust file stays within budget."
  (let ((file (latency-tests--file "objects.rs" 2500
                                   "fn f%d(x: i32) -> i32 {\n    if x > %d { return x; }\n    x\n}\n")))
    (with-current-buffer (find-file-noselect file)
      (goto-char (/ (point-max) 2))
      (latency-tests--should
       (latency-tests--best (lambda () (+evil-a-function 1))))
      (should (equal (seq-take (+evil-a-function 1) 2) '(78869 78932)))
      (kill-buffer))))

(ert-deftest latency-fold-rust ()
  "TAB and zm on a function in a 10,000-line Rust file stay within budget."
  (let ((file (latency-tests--file "fold.rs" 2500
                                   "fn f%d(x: i32) -> i32 {\n    if x > %d { return x; }\n    x\n}\n")))
    (with-current-buffer (find-file-noselect file)
      (goto-char (/ (point-max) 2))
      (beginning-of-line)
      (latency-tests--should
       (latency-tests--best (lambda () (kirigami-toggle-fold) (kirigami-toggle-fold))))
      ;; zm closes every fold at once; zr opens them.
      (latency-tests--should
       (latency-tests--best (lambda () (kirigami-close-folds) (kirigami-open-folds)) 3))
      (kill-buffer))))

(ert-deftest latency-gc-pause ()
  "A collection after `gc-cons-threshold' bytes of garbage is within budget.
This is the longest pause that can interrupt a command."
  (let ((threshold gc-cons-threshold)
        (best most-positive-fixnum))
    (dotimes (_ 3)
      (garbage-collect)
      (let ((gc-cons-threshold most-positive-fixnum))
        ;; A cons and a 16-byte string take about 48 bytes.
        (dotimes (_ (/ threshold 48))
          (cons (make-string 16 ?x) nil)))
      (let ((start (float-time)))
        (garbage-collect)
        (setq best (min best (- (float-time) start)))))
    (message "latency: %5.1f ms" (* 1000 best))
    (should (< best latency-tests-budget))))

(ert-deftest latency-completion ()
  "Filtering 50,000 candidates with the configured styles stays within budget."
  (let ((candidates (let (list)
                      (dotimes (i 50000 list)
                        (push (format "src/module-%d/file-%d.el" (% i 97) i) list)))))
    (latency-tests--should
     (latency-tests--best (lambda () (completion-all-completions "mod fi 12" candidates nil 9))))))

(ert-deftest latency-prompt-exit-owns-the-rest ()
  "The key that leaves a prompt is measured until the result shows.
Thinking time in the prompt is not counted, and a finish scheduled
before the prompt read its input does not end that measurement."
  (let ((latency--start nil) (latency--waiting 0.0) (latency--command nil)
        (latency-input-time-function nil)
        records)
    (let ((latency-functions (list (lambda (command seconds)
                                     (push (cons command seconds) records)))))
      (let ((this-command 'open)) (latency--pre-command))
      (let ((open latency--start))
        (latency--input-advice (lambda ()
                                 (sleep-for 0.1)
                                 (let ((this-command 'exit)) (latency--pre-command))))
        (latency--finish open))
      (sleep-for 0.05)
      (latency--finish latency--start))
    (should (equal (mapcar #'car records) '(exit)))
    (should (<= 0.05 (cdar records) 0.1))))

;;; latency-tests.el ends here
