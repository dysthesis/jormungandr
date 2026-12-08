;;; a.el --- A small fixture

(defconst little-limit 4
  "Number of items to keep.")

(defun little-label (items)
  "Return a label for ITEMS."
  (let ((head (car items))
        (status "READY"))
    (if head
        (format "[%s] %s" status head)
      "empty")))

(defun little-example ()
  "Return a sample list."
  (list "lower" "UPPER" [1 2 3] '(left right)))

;; Half-written edits below.
(defun little-unfinished ()
  (list "loose" [1 2

"
