;;;; compat/rt.lisp --- The MIT regression tester's surface, on meridian.
;;;;
;;;; RT has no suites and no assertions: a test is a form plus the values it
;;;; should return, compared with EQUALP-WITH-CASE.  That makes it the best
;;;; stress test of MERIDIAN:RECORD-CHECK, which takes an already-computed
;;;; boolean precisely so a layer can bring its own predicate.
;;;;
;;;; Not covered: DEFNOTE / DISABLE-NOTE, *COMPILE-TESTS*, *EXPANDED-EVAL*.
;;;; Test names must be symbols.

(defpackage #:regression-test
  (:nicknames #:rtest #:rt)
  (:use #:cl)
  (:export #:*test* #:*do-tests-when-defined* #:*expected-failures*
           #:deftest #:do-test #:do-tests #:get-test #:pending-tests
           #:rem-all-tests #:rem-test #:continue-testing))

(in-package #:regression-test)

(defvar *test* nil "Current test name.")
(defvar *do-tests-when-defined* nil)
(defvar *expected-failures* nil
  "A list of test names that are expected to fail.")

(defvar *entries* '() "Test names, most recently defined first.")
(defvar *definitions* (make-hash-table :test 'eq) "Name -> the DEFTEST form.")
(defvar *pending* (make-hash-table :test 'eq) "Name -> whether it still needs to pass.")

(defun equalp-with-case (x y)
  "Like EQUALP, but without case conversion of characters.  RT's own
comparison, reproduced so existing suites keep their exact semantics."
  (cond ((eq x y) t)
        ((consp x) (and (consp y)
                        (equalp-with-case (car x) (car y))
                        (equalp-with-case (cdr x) (cdr y))))
        ((and (typep x 'array) (zerop (array-rank x)))
         (and (typep y 'array) (zerop (array-rank y))
              (equalp-with-case (aref x) (aref y))))
        ((typep x 'vector)
         (and (typep y 'vector)
              (eql (length x) (length y))
              (loop for i from 0 below (length x)
                    always (equalp-with-case (aref x i) (aref y i)))))
        ((and (typep x 'array) (typep y 'array)
              (not (equal (array-dimensions x) (array-dimensions y))))
         nil)
        ((typep x 'array)
         (and (typep y 'array)
              (loop for i from 0 below (array-total-size x)
                    always (equalp-with-case (row-major-aref x i)
                                             (row-major-aref y i)))))
        (t (eql x y))))

(defun %check (form actual expected location)
  (meridian:record-check (equalp-with-case actual expected)
                         form location
                         (list (cons :expected expected)
                               (cons :actual actual))
                         nil nil))

(defmacro deftest (name &rest body)
  "(deftest name [keyword value]* form &rest expected-values)"
  (let ((rest body)
        (properties '()))
    (loop while (keywordp (first rest))
          do (unless (rest rest)
               (error "Poorly formed deftest: ~a" (list* 'deftest name body)))
             (setf properties (list* (first rest) (second rest) properties))
             (setf rest (cddr rest)))
    (let ((form (first rest))
          (expected (rest rest)))
      (unless (symbolp name)
        (error "meridian/rt supports symbol test names only; got ~s." name))
      `(progn
         (meridian:register-test
          ',name
          :tags ',(loop for (key nil) on properties by #'cddr collect key)
          :location (meridian:here)
          :function (lambda ()
                      (%check ',form (multiple-value-list ,form) ',expected
                              (meridian:here))))
         (%add-entry ',name '(deftest ,name ,@body))
         (when *do-tests-when-defined* (do-test ',name))
         (setf *test* ',name)))))

(defun %add-entry (name definition)
  (pushnew name *entries*)
  (setf (gethash name *definitions*) definition
        (gethash name *pending*) t)
  name)

(defun %names () (reverse *entries*))

(defun pending-tests ()
  (loop for name in (%names) when (gethash name *pending*) collect name))

(defun rem-all-tests ()
  (dolist (name (%names)) (meridian:remove-test name))
  (setf *entries* '())
  (clrhash *definitions*)
  (clrhash *pending*)
  nil)

(defun rem-test (&optional (name *test*))
  (when (gethash name *definitions*)
    (meridian:remove-test name)
    (setf *entries* (delete name *entries*))
    (remhash name *definitions*)
    (remhash name *pending*)
    name))

(defun get-test (&optional (name *test*))
  (or (gethash name *definitions*)
      (error "No test with name ~:@(~s~)." name)))

;;; RT's report, which is test-level only: no check counts, no debugger.

(defclass reporter (meridian:reporter) ())

(defun %report-failure (stream result)
  (format stream "~&Test ~:@(~s~) failed~%" (meridian:result-name result))
  (let ((check (first (meridian:result-assertions result))))
    (cond ((null check)
           (format stream "Error: ~a~%" (or (meridian:result-condition result) "")))
          (t
           (let ((expected (cdr (assoc :expected (meridian:result-values check))))
                 (actual (cdr (assoc :actual (meridian:result-values check)))))
             (format stream "Form: ~s~%" (meridian:result-form check))
             (format stream "Expected value~p: ~{~s~^~%~17t~}~%"
                     (length expected) expected)
             (handler-case
                 (format stream "Actual value~p: ~{~s~^~%~15t~}.~%"
                         (length actual) actual)
               (error ()
                 (format stream "Actual value: #<error during printing>~%"))))))))

(defmethod meridian:end-test ((r reporter) result)
  (let ((stream (meridian:reporter-stream r)))
    (if (meridian:passed-p result)
        (format stream " ~s" (meridian:result-name result))
        (%report-failure stream result))
    (finish-output stream)))

(defun %run (names stream)
  (format stream "~&Doing ~a pending test~:p of ~a tests total.~%"
          (length names) (length (%names)))
  (finish-output stream)
  (let ((run (let ((*standard-output* stream))
               (meridian:run names
                             :shuffle nil
                             :on-failure :continue
                             :reporter 'reporter))))
    (dolist (result (meridian:all-test-results run))
      (setf (gethash (meridian:result-name result) *pending*)
            (not (meridian:passed-p result))))
    (terpri stream)
    (let* ((pending (pending-tests))
           (unexpected (set-difference pending *expected-failures*)))
      (if (null pending)
          (format stream "~&No tests failed.")
          (progn
            (format stream "~&~a out of ~a total tests failed: ~:@(~{~s~^, ~}~)."
                    (length pending) (length (%names)) pending)
            (if (null unexpected)
                (format stream "~&No unexpected failures.")
                (when *expected-failures*
                  (format stream "~&~a unexpected failures: ~:@(~{~s~^, ~}~)."
                          (length unexpected) unexpected)))))
      (terpri stream)
      (finish-output stream)
      (null pending))))

(defun %with-output (out thunk)
  (if (streamp out)
      (funcall thunk out)
      (with-open-file (stream out :direction :output :if-exists :supersede
                                  :if-does-not-exist :create)
        (funcall thunk stream))))

(defun do-test (&optional (name *test*))
  (setf *test* name)
  (get-test name)
  (and (%run (list name) *standard-output*) name))

(defun do-tests (&optional (out *standard-output*))
  "Run every test.  Returns true when they all passed."
  (dolist (name (%names)) (setf (gethash name *pending*) t))
  (%with-output out (lambda (stream) (%run (%names) stream))))

(defun continue-testing ()
  "Run the tests that have not yet passed."
  (%run (pending-tests) *standard-output*))
