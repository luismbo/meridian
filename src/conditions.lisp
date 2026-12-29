;;;; conditions.lisp --- Every failure is a condition first; printing is a policy.

(in-package #:meridian)

(define-condition test-failure (condition)
  ((form        :initarg :form        :initform nil :reader failure-form)
   (location    :initarg :location    :initform nil :reader failure-location)
   (values      :initarg :values      :initform nil :reader failure-values)
   (description :initarg :description :initform nil :reader failure-description))
  (:documentation
   "Base class for a check that did not pass.

Deliberately a CONDITION and not an ERROR.  A failed check is signalled, not
thrown: if it were an ERROR, the runner's SERIOUS-CONDITION handler would
catch it and abandon the test after the first failure.  Genuine errors in the
code under test are what SERIOUS-CONDITION is for."))

(define-condition assertion-failed (test-failure) ()
  (:report
   (lambda (c stream)
     (format stream "~@[~a~2%~]Assertion failed~@[ at ~a~]:~2%    ~a~%"
             (failure-description c)
             (location-string (failure-location c))
             (printed-representation (failure-form c) :column 4))
     (print-value-table (failure-values c) stream))))

;;; Signalled by SKIP.  An error, so that it unwinds the test, and handled
;;; ahead of SERIOUS-CONDITION by the runner so it marks the test :SKIPPED --
;;; which both JUnit and TAP represent distinctly from a failure.
(define-condition test-timed-out (error)
  ((seconds :initarg :seconds :initform nil :reader timeout-seconds))
  (:report (lambda (c stream)
             (format stream "Test exceeded its ~a second timeout."
                     (timeout-seconds c)))))

(define-condition test-skip (error)
  ((reason :initarg :reason :initform "No reason given." :reader skip-reason))
  (:report (lambda (c stream)
             (format stream "Test skipped: ~a" (skip-reason c)))))
