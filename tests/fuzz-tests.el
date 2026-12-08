;;; fuzz-tests.el --- Fuzz action generation tests -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'ert)

(ert-deftest fuzz-motions-omit-universal-argument ()
  (should-not (member "C-u" fuzz--motions)))

(ert-deftest fuzz-motion-omits-count-before-zero ()
  (cl-letf (((symbol-function 'fuzz--roll) (lambda (_) 0)))
    (let ((fuzz--motions '("0")))
      (should (equal (fuzz--motion) "0")))
    (let ((fuzz--motions '("w")))
      (should (equal (fuzz--motion) "1 w")))))

;;; fuzz-tests.el ends here
