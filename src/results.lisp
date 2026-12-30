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
   (planned :initform 0 :accessor result-planned)
   ;; Test name -> its result, once it has one.  See ENSURE-TEST.
   (by-name :initform (make-hash-table :test 'eq) :reader run-by-name)
   (selected :initform nil :accessor run-selected)
   ;; Results of tests that ran before their turn, and of those that were not
   ;; going to have one.
   (early :initform nil :accessor run-early)
   (extra :initform nil :accessor run-extra)))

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
   (captured-error  :initform nil :accessor result-captured-error)
   (subtests        :initform nil :accessor result-subtests)
   ;; Every label used so far, to tell apart subtests that share one.
   (labels          :initform nil :accessor result-labels)
   ;; The subtests to run, each a list of labels leading to it; NIL for all.
   (only            :initarg :only :initform nil :accessor result-only)))

(defclass subtest-result (test-result)
  ((parent :initarg :parent :initform nil :reader result-parent))
  (:documentation "Part of a test, made by SUBTEST.  Its name is a string."))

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
(defmethod result-children ((r test-result))
  (append (result-assertions r) (result-subtests r)))
(defmethod result-children ((r assertion-result)) nil)

(defun all-test-results (run)
  "The result of every test in RUN.  Subtests are part of those."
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

(defun failed-itself-p (test-result)
  "True when more is wrong with TEST-RESULT than that a subtest failed."
  (or (member (result-status test-result) '(:errored :timed-out))
      (some (lambda (assertion) (bad-status-p (result-status assertion)))
            (result-assertions test-result))))

(defun with-subtests (test-result)
  "TEST-RESULT followed by its subtests, theirs, and so on."
  (cons test-result (mapcan #'with-subtests (copy-list (result-subtests test-result)))))

(defun check-count (test-result)
  "How many checks TEST-RESULT has, including those in subtests."
  (reduce #'+ (with-subtests test-result)
          :key (lambda (result) (length (result-assertions result)))))

(defun note-status (test-result status)
  "Let a check or a subtest that ended with STATUS affect TEST-RESULT."
  (let ((old (result-status test-result)))
    (ecase status
      ((:passed :skipped))
      (:expected-failure
       (when (eq old :passed)
         (setf (result-status test-result) status)))
      (:unexpected-pass
       (when (member old '(:passed :expected-failure))
         (setf (result-status test-result) status)))
      ;; That a subtest had an error does not mean that its test had one.
      ((:failed :errored :timed-out)
       (when (member old '(:passed :expected-failure :unexpected-pass))
         (setf (result-status test-result) :failed))))))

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
