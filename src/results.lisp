;;;; results.lisp --- The spine.  A run produces an object graph; printing
;;;; and exporting are both consumers of it, never producers.

(in-package #:meridian)

(deftype test-status ()
  '(member :passed :failed :errored :skipped
    :expected-failure :unexpected-pass :timed-out))

(defclass result ()
  ((name       :initarg :name       :initform nil     :accessor result-name)
   (status     :initarg :status     :initform :passed :accessor result-status)
   (start-time :initarg :start-time :initform nil     :accessor result-start-time)
   (duration   :initarg :duration   :initform 0       :accessor result-duration)))

(defclass run-result (result)
  ((suites  :initform nil :accessor result-suites)
   (seed    :initarg :seed :initform nil :accessor result-seed)
   ;; How many tests were selected, known before the first one runs.
   (planned :initform 0 :accessor result-planned)))

(defclass suite-result (result)
  ((tests :initform nil :accessor result-tests)))

(defclass test-result (result)
  ((suite-name      :initarg :suite-name :initform nil :accessor result-suite-name)
   (location        :initarg :location   :initform nil :accessor result-location)
   (assertions      :initform nil :accessor result-assertions)
   (condition       :initform nil :accessor result-condition)
   ;; Its message, printed when it was signalled.
   (condition-text  :initform nil :writer (setf result-condition-text))
   ;; Strings, innermost frame first.
   (backtrace       :initform nil :accessor result-backtrace)
   (captured-output :initform nil :accessor result-captured-output)
   (captured-error  :initform nil :accessor result-captured-error)))

(defclass assertion-result (result)
  ((form        :initarg :form        :initform nil :accessor result-form)
   (location    :initarg :location    :initform nil :accessor result-location)
   ;; An alist of (form . value).  The values themselves: later changes show.
   (values      :initarg :values      :initform nil :accessor result-values)
   ;; The same as strings, printed when the check failed.
   (printed-values :initarg :printed-values :initform nil)
   (description :initarg :description :initform nil :accessor result-description)))

(defun result-printed-values (assertion)
  "What the check saw, as an alist of (form . value), both strings.
A check that passed did not keep that, so its values are printed as they are now."
  (or (slot-value assertion 'printed-values)
      (print-values (result-values assertion))))

(defun result-condition-text (test-result)
  "The message of the condition that ended the test, or NIL if none did."
  (or (slot-value test-result 'condition-text)
      (and (result-condition test-result)
           (printed-representation (result-condition test-result) :escape nil))))

(defgeneric result-children (result)
  (:documentation "The next level down of the result graph."))

(defmethod result-children ((r run-result))       (result-suites r))
(defmethod result-children ((r suite-result))     (result-tests r))
(defmethod result-children ((r test-result))      (result-assertions r))
(defmethod result-children ((r assertion-result)) nil)

(defun all-test-results (run)
  (loop for suite in (result-suites run) append (result-tests suite)))

(defun count-of (run status)
  (count status (all-test-results run) :key #'result-status))

(defun plusp-or-nil (count)
  "COUNT when it is positive, else NIL -- for ~@[ in a summary line."
  (and (plusp count) count))

(defun bad-status-p (status)
  (member status '(:failed :errored :timed-out :unexpected-pass)))

(defun passed-p (result)
  "True when RESULT contains nothing a CI system should fail the build over."
  (etypecase result
    (run-result (notany (lambda (r) (bad-status-p (result-status r)))
                        (all-test-results result)))
    (result (not (bad-status-p (result-status result))))))

(defun roll-up-status (child-statuses)
  "The status a parent takes from its children."
  (cond ((member :errored child-statuses) :errored)
        ((member :failed child-statuses) :failed)
        ((member :timed-out child-statuses) :timed-out)
        ((member :unexpected-pass child-statuses) :unexpected-pass)
        ((and child-statuses (every (lambda (s) (eq s :skipped)) child-statuses)) :skipped)
        (t :passed)))

;;; ------------------------------------------------------------------
;;; Suite names.  These live here, ahead of the registry and the fixtures,
;;; because both need them and neither needs the other.  MY-LIB/TEST selects
;;; itself and MY-LIB/TEST/PARSER, so the package-inferred-system naming
;;; convention doubles as the test hierarchy -- and an explicit hierarchy
;;; (stefil's, 5am's) can be expressed as the same kind of name.

(defun suite-designator (suite)
  (etypecase suite
    (string suite)
    (package (package-name suite))
    (symbol (string suite))))

(defun suite-match-p (suite-name pattern)
  (let ((name (string-upcase suite-name))
        (pattern (string-upcase pattern)))
    (or (string= name pattern)
        (and (> (length name) (length pattern))
             (string= pattern name :end2 (length pattern))
             (char= (char name (length pattern)) #\/)))))

;;; Wall-clock in seconds, as a double, which is what JUnit and TAP want.
(defun now ()
  (/ (float (get-internal-real-time) 1d0) internal-time-units-per-second))
