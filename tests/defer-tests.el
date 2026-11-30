;;; defer-tests.el --- Background work stays off the critical path  -*- lexical-binding: t -*-

;;; Commentary:

;; Unit tests for `+defer' and `+defer-steps'.  They call the queue
;; runner directly, with `input-pending-p' and `current-idle-time'
;; replaced, so they do not depend on timers.

;;; Code:

(require 'ert)
(require 'plus)

(defmacro defer-tests--with-queue (&rest body)
  "Run BODY with an empty background queue and no idle timer."
  `(let ((plus--queue nil) (plus--timer nil) (plus-deferred-log nil))
     (cl-letf (((symbol-function 'run-with-idle-timer) #'ignore))
       ,@body)))

(ert-deftest defer-runs-later-not-now ()
  "`+defer' queues its body instead of running it."
  (defer-tests--with-queue
   (let (ran)
     (+defer test (setq ran t))
     (should-not ran)
     (cl-letf (((symbol-function 'input-pending-p) #'ignore))
       (plus--run-queue))
     (should ran))))

(ert-deftest defer-yields-to-input ()
  "After one step, pending input stops the queue."
  (defer-tests--with-queue
   (let ((count 0))
     (+defer-steps test (lambda () (cl-incf count) (< count 10)))
     (cl-letf (((symbol-function 'input-pending-p) (lambda () t)))
       (plus--run-queue))
     (should (= count 1))
     (should plus--queue)
     (cl-letf (((symbol-function 'input-pending-p) #'ignore))
       (plus--run-queue))
     (should (= count 10))
     (should-not plus--queue))))

(ert-deftest defer-atomic-waits-for-idle ()
  "`:atomic' work waits for `plus-atomic-idle-delay' of idle time."
  (defer-tests--with-queue
   (let (ran)
     (+defer test :atomic (setq ran t))
     (cl-letf (((symbol-function 'input-pending-p) #'ignore)
               ((symbol-function 'current-idle-time) (lambda () 0.2)))
       (plus--run-queue))
     (should-not ran)
     (cl-letf (((symbol-function 'input-pending-p) #'ignore)
               ((symbol-function 'current-idle-time)
                (lambda () (+ plus-atomic-idle-delay 0.1))))
       (plus--run-queue))
     (should ran))))

(ert-deftest defer-records-owner-and-time ()
  "Each step is logged with the module that queued it."
  (defer-tests--with-queue
   (+defer test nil)
   (cl-letf (((symbol-function 'input-pending-p) #'ignore))
     (plus--run-queue))
   (pcase-let ((`(,owner ,name ,seconds ,atomic) (car plus-deferred-log)))
     ;; The owner is named after the file that queued the work.
     (should (string-suffix-p "defer-tests" (symbol-name owner)))
     (should (eq name 'test))
     (should (numberp seconds))
     (should-not atomic))))

(ert-deftest defer-error-does-not-stop-queue ()
  "A failing step is reported and later work still runs."
  (defer-tests--with-queue
   (let (ran)
     (+defer broken (error "Boom"))
     (+defer fine (setq ran t))
     (cl-letf (((symbol-function 'input-pending-p) #'ignore)
               ((symbol-function 'message) #'ignore))
       (plus--run-queue))
     (should ran))))

;;; defer-tests.el ends here
