;;;; report.lisp --- Reporters run *during* a run and must work incrementally.
;;;; Exporters (export.lisp) consume a finished tree.  That is why they are
;;;; separate protocols.

(in-package #:meridian)

(defvar *reporter* nil
  "How to report: :DOTS, :VERBOSE, :QUIET, a reporter class name, a REPORTER
instance, or NIL for the default.  This is a *designator*, not the live
reporter -- RUN instantiates it afresh each time, so a nested run gets its own
reporter bound to its own stream instead of hijacking the outer one.")

(defvar *current-reporter* nil
  "The REPORTER instance for the run in progress.  Internal.")

(defvar *report-lock-function* nil
  "Set by the MERIDIAN/PARALLEL system to a function of one thunk that calls
it while holding a lock.  Every reporter callback goes through
CALL-SERIALIZED, so parallel progress output does not interleave.")

(defun call-serialized (thunk)
  (if *report-lock-function*
      (funcall *report-lock-function* thunk)
      (funcall thunk)))

(defun status-character (status)
  (ecase status
    (:passed #\.) (:failed #\F) (:errored #\E) (:skipped #\s)
    (:expected-failure #\x) (:unexpected-pass #\U) (:timed-out #\T)))

(defun suite-package (name)
  "The package a suite's forms should be printed in, so symbols read back
the way they were written rather than fully qualified."
  (or (and name (find-package name)) *package*))

(defun qualified-name (test-result)
  (format nil "~a::~{~a~^ / ~}" (result-suite-name test-result)
          (result-path test-result)))

;;; ------------------------------------------------------------------

(defclass reporter ()
  ((stream :initarg :stream :initform nil :accessor reporter-stream))
  (:documentation "Base reporter.  Its stream is captured before any test
output capture is installed, so it always reaches the real terminal."))

(defgeneric begin-run   (reporter run))
(defgeneric end-run     (reporter run))
(defgeneric begin-suite (reporter suite))
(defgeneric end-suite   (reporter suite))
(defgeneric begin-test  (reporter test))
(defgeneric end-test    (reporter test-result))
(defgeneric report-check (reporter assertion))

(defmethod begin-run    ((r reporter) run) (declare (ignore run)))
(defmethod end-run      ((r reporter) run) (declare (ignore run)))
(defmethod begin-suite  ((r reporter) s)   (declare (ignore s)))
(defmethod end-suite    ((r reporter) s)   (declare (ignore s)))
(defmethod begin-test   ((r reporter) t_)  (declare (ignore t_)))
(defmethod end-test     ((r reporter) t_)  (declare (ignore t_)))
(defmethod report-check ((r reporter) a)   (declare (ignore a)))

;;; ------------------------------------------------------------------
;;; Shared tail: the detail blocks and the summary line.

(defun print-captured (test-result stream)
  (when (show-capture-p (result-status test-result))
    (let ((name (qualified-name test-result)))
      (when (result-captured-output test-result)
        (format stream "~&---- ~a stdout ----~%~a~&~%" name
                (result-captured-output test-result)))
      (when (result-captured-error test-result)
        (format stream "~&---- ~a stderr ----~%~a~&~%" name
                (result-captured-error test-result))))))

(defvar *backtrace-length* 10
  "How many frames of an error's backtrace a report shows.  NIL shows all that
were kept, which RESULT-BACKTRACE has too.")

(defun print-backtrace (test-result stream &optional (length *backtrace-length*))
  (let* ((frames (result-backtrace test-result))
         (more (and length (> (length frames) length) (- (length frames) length))))
    (when frames
      (format stream "~%  backtrace:~%~{    ~a~%~}~@[    ... ~d more~%~]"
              (if more (subseq frames 0 length) frames)
              more))))

(defun assertion-heading (assertion)
  (if (eq (result-status assertion) :unexpected-pass)
      "unexpected pass"
      "assertion failed"))

(defun print-failure-detail (test-result stream)
  "Print what went wrong in TEST-RESULT and in its subtests."
  (dolist (result (with-subtests test-result))
    (when (failed-itself-p result)
      (print-own-failure-detail result stream))))

(defun print-own-failure-detail (test-result stream)
  (format stream "~&---- ~a ----~%" (qualified-name test-result))
  (let ((*package* (suite-package (result-suite-name test-result))))
    (when (member (result-status test-result) '(:errored :timed-out))
      (let ((condition (result-condition test-result)))
        (format stream "unhandled ~a~@[ at ~a~]:~2%    ~a~%"
                (type-of condition)
                (location-string (result-location test-result))
                (result-condition-text test-result))
        (print-backtrace test-result stream)
        (terpri stream)))
    ;; Also for an error: what failed before it is often the reason for it.
    (dolist (assertion (result-assertions test-result))
      (when (bad-status-p (result-status assertion))
        (format stream "~@[~a~2%~]~a~@[ at ~a~]:~2%    ~a~%"
                (result-description assertion)
                (assertion-heading assertion)
                (location-string (result-location assertion))
                (printed-representation (result-form assertion) :column 4))
        (print-text-table (result-printed-values assertion) stream)
        (terpri stream))))
  (terpri stream))

(defun print-report (run stream)
  "Print the failure detail blocks and the summary lines for RUN.
Exported because it is what a custom reporter's END-RUN usually wants."
  (dolist (test-result (all-test-results run))
    (print-captured test-result stream)
    (when (bad-status-p (result-status test-result))
      (print-failure-detail test-result stream)))
  (let* ((tests (all-test-results run))
         (failed (count-of run :failed))
         (errored (count-of run :errored))
         (skipped (count-of run :skipped)))
    (format stream "~&test result: ~a. ~d passed; ~d failed; ~d errored; ~
                    ~d skipped~@[; ~d timed out~]~@[; ~d expected failure~:p~]~
                    ~@[; ~d unexpected pass~:*~[~;~:;es~]~]; ~
                    finished in ~,3fs~%"
            (if (passed-p run) "ok" "FAILED")
            (count-of run :passed) failed errored skipped
            (plusp-or-nil (count-of run :timed-out))
            (plusp-or-nil (count-of run :expected-failure))
            (plusp-or-nil (count-of run :unexpected-pass))
            (result-duration run))
    (format stream "~&~d check~:p in ~d test~:p~@[ with ~d subtest~:p~]~@[ · rerun with :seed ~d~]~%"
            (reduce #'+ tests :key #'check-count)
            (length tests)
            (plusp-or-nil (reduce #'+ tests
                                  :key (lambda (r) (1- (length (with-subtests r))))))
            (and (result-seed run) (not (passed-p run)) (result-seed run)))
    (print-vacuous-warnings tests stream)))

(defun print-vacuous-warnings (tests stream)
  "Point out success that means nothing: no tests, or tests with no checks."
  (let ((unchecked (remove-if-not (lambda (test)
                                    (and (eq (result-status test) :passed)
                                         (null (result-children test))))
                                  (mapcan #'with-subtests (copy-list tests)))))
    (when (null tests)
      (format stream "~&warning: no tests were selected~%"))
    (when unchecked
      (format stream "~&warning: ~d test~:p passed without checking anything:~%~
                      ~{  ~a~%~}"
              (length unchecked) (mapcar #'qualified-name unchecked)))))

;;; ------------------------------------------------------------------
;;; DOTS -- the default.  One line per suite, one character per test.

(defclass dots-reporter (reporter) ())

(defmethod begin-run ((r dots-reporter) run)
  (format (reporter-stream r) "~&running ~d test~:p in ~d suite~:p~@[ (seed ~d)~]~2%"
          (result-planned run) (length (result-suites run)) (result-seed run)))

(defmethod begin-suite ((r dots-reporter) suite)
  (format (reporter-stream r) "~&~a " (result-name suite))
  (finish-output (reporter-stream r)))

(defmethod end-suite ((r dots-reporter) suite)
  (declare (ignore suite))
  (terpri (reporter-stream r)))

(defmethod end-test ((r dots-reporter) test-result)
  (write-char (status-character (result-status test-result)) (reporter-stream r))
  (finish-output (reporter-stream r)))

(defmethod end-run ((r dots-reporter) run)
  (terpri (reporter-stream r))
  (print-report run (reporter-stream r)))

;;; ------------------------------------------------------------------
;;; VERBOSE -- one line per test, with timings.

(defclass verbose-reporter (reporter) ())

(defmethod begin-run ((r verbose-reporter) run)
  (format (reporter-stream r) "~&running ~d test~:p~@[ (seed ~d)~]~2%"
          (result-planned run) (result-seed run)))

(defmethod end-test ((r verbose-reporter) test-result)
  (format (reporter-stream r) "~&test ~a ... ~a (~,3fs)~%"
          (qualified-name test-result)
          (string-downcase (symbol-name (result-status test-result)))
          (result-duration test-result))
  (dolist (subtest (rest (with-subtests test-result)))
    (format (reporter-stream r) "~vt~a ... ~a (~,3fs)~%"
            (* 2 (length (rest (result-path subtest))))
            (result-name subtest)
            (string-downcase (symbol-name (result-status subtest)))
            (result-duration subtest)))
  (finish-output (reporter-stream r)))

(defmethod end-run ((r verbose-reporter) run)
  (terpri (reporter-stream r))
  (print-report run (reporter-stream r)))

;;; ------------------------------------------------------------------
;;; QUIET -- nothing until the end.

(defclass quiet-reporter (reporter) ())

(defmethod end-run ((r quiet-reporter) run)
  (print-report run (reporter-stream r)))
