;;;; subtest.lisp --- Tests for SUBTEST.

(defpackage #:mr-subtest
  (:use #:cl #:meridian))

(in-package #:mr-subtest)

(defvar *trace* '())

(deftest in-a-loop ()
  (dolist (n '(1 2 3 4 5))
    (subtest ("number ~d" n)
      (push n *trace*)
      (case n
        (2 (is (= n 1)))
        (3 (error "broken on purpose"))
        (4 (skip "not today"))
        (t (is (= n n)))))))

(deftest nested ()
  (subtest "outer"
    (subtest :inner (is (= 1 2)))
    (subtest "other" (push :other *trace*) (is t))))

(deftest same-label ()
  (loop repeat 3 do (subtest "same" (is t))))

(deftest returns-values ()
  (is (equal '(1 2) (multiple-value-list (subtest "two values" (is t) (values 1 2)))))
  (is (null (subtest "none" (skip "nothing")))))

(deftest expected ()
  (with-expected-failures
    (subtest "fails" (is (= 1 2)))))

(deftest checks-nothing-in-a-subtest ()
  (subtest "idle"))

(deftest hangs (:timeout 0.2)
  (subtest "quick" (is t))
  (subtest "slow" (sleep 30))
  (subtest "never" (is t)))

(deftest fails-in-threads ()
  (subtest "without context"
    (mr-integrity::in-thread (lambda () (is (= 1 2)))))
  (subtest "with context"
    (mr-integrity::in-thread (test-lambda () (is (= 1 2)))))
  (mr-integrity::in-thread
   (test-lambda ()
     (subtest "made there" (error "broken on purpose")))))

(deftest has-an-awkward-label ()
  (subtest (format nil "# 1~%<&> %") (is (= 1 2))))

(deftest draws-in-subtests ()
  (dolist (label '("a" "b"))
    (subtest label (push (random 1000000) *trace*) (pass))))

;;; ------------------------------------------------------------------

(in-package #:meridian/test)

(defun subtests (name &rest arguments)
  "Run a test above, or part of it.  Returns its result, what it left in
*TRACE*, oldest first, and the report."
  (let ((names (if (consp name) name (list name))))
    (setf mr-subtest::*trace* '())
    (multiple-value-bind (run report)
        (apply #'run-quietly
               (list (let ((symbol (find-symbol (string (first names)) :mr-subtest)))
                       (if (rest names) (cons symbol (rest names)) symbol)))
               arguments)
      (values (only-test run) (reverse mr-subtest::*trace*) report run))))

(defun outcomes (result)
  (loop for subtest in (meridian:result-subtests result)
        collect (list (meridian:result-name subtest)
                      (meridian:result-status subtest))))

(deftest a-subtest-does-not-stop-the-others ()
  (skip-in-a-worker)
  (multiple-value-bind (result trace report run) (subtests 'in-a-loop)
    (is (equal '(1 2 3 4 5) trace))
    (is (equal '(("number 1" :passed) ("number 2" :failed) ("number 3" :errored)
                 ("number 4" :skipped) ("number 5" :passed))
               (outcomes result)))
    (is (eq :failed (meridian:result-status result)))
    (is-not (meridian:passed-p run))
    (is (= 1 (meridian:count-of run :failed)))
    (is (search "::IN-A-LOOP / number 2 ----" report))
    (is (search "::IN-A-LOOP / number 3 ----" report))
    (is-not (search "::IN-A-LOOP ----" report))
    (is (search "3 checks in 1 test with 5 subtests" report))))

(deftest subtests-nest ()
  (skip-in-a-worker)
  (multiple-value-bind (result trace report) (subtests 'nested)
    (declare (ignore trace))
    (is (equal '(("outer" :failed)) (outcomes result)))
    (is (equal '(("INNER" :failed) ("other" :passed))
               (outcomes (first (meridian:result-subtests result)))))
    (is (search "::NESTED / outer / INNER ----" report))))

(deftest one-subtest-can-be-run ()
  (skip-in-a-worker)
  (is (equal '(5) (nth-value 1 (subtests '(in-a-loop "number 5")))))
  (is (eq :passed (meridian:result-status (subtests '(in-a-loop "number 5")))))
  (is (equal '(:other) (nth-value 1 (subtests '(nested "outer" "other")))))
  (is (eq :failed (meridian:result-status (subtests '(nested "outer")))))
  (is (equal '(("same #2" :passed)) (outcomes (subtests '(same-label "same #2")))))
  ;; Several at once, and without the enclosing list.
  (flet ((run-both (designator)
           (outcomes (only-test (run-quietly designator)))))
    (is (equal '(("number 1" :passed) ("number 5" :passed))
               (run-both '((mr-subtest::in-a-loop "number 1")
                           (mr-subtest::in-a-loop "number 5")))))
    (is (= 1 (length (run-both '(mr-subtest::in-a-loop "number 1")))))
    ;; Naming the whole test as well means all of it.
    (is (= 5 (length (run-both '((mr-subtest::in-a-loop "number 1")
                                 mr-subtest::in-a-loop)))))))

(deftest a-missing-subtest-is-an-error ()
  (skip-in-a-worker)
  (dolist (path '((in-a-loop "number 6") (nested "outer" "nonesuch")))
    (multiple-value-bind (result trace report run) (subtests path)
      (declare (ignore result trace))
      (is-not (meridian:passed-p run))
      (is (search "There was no subtest" report)))))

(deftest subtests-with-the-same-label-are-numbered ()
  (skip-in-a-worker)
  (is (equal '("same" "same #2" "same #3")
             (mapcar #'first (outcomes (subtests 'same-label))))))

(deftest a-subtest-returns-the-values-of-its-body ()
  (skip-in-a-worker)
  (is (eq :passed (meridian:result-status (subtests 'returns-values)))))

(deftest an-expected-failure-may-be-in-a-subtest ()
  (skip-in-a-worker)
  (is (eq :expected-failure (meridian:result-status (subtests 'expected)))))

(deftest a-subtest-without-checks-is-pointed-out ()
  (skip-in-a-worker)
  (let ((report (nth-value 2 (subtests 'checks-nothing-in-a-subtest))))
    (is (search "without checking anything" report))
    (is (search "/ idle" report))))

(deftest a-timeout-in-a-subtest-ends-the-test ()
  (needs-timeouts)
  (skip-in-a-worker)
  (multiple-value-bind (result trace report) (subtests 'hangs)
    (declare (ignore trace))
    (is (eq :timed-out (meridian:result-status result)))
    (is (equal '(("quick" :passed) ("slow" :timed-out)) (outcomes result)))
    (is (search "/ slow ----" report))
    (is (search "exceeded its 0.2 second" report))))

(deftest subtests-and-threads-mix ()
  (skip-in-a-worker)
  (needs-threads)
  (let ((result (subtests 'fails-in-threads)))
    (is (equal '(("without context" :failed) ("with context" :failed)
                 ("made there" :errored))
               (outcomes result)))
    (is (null (meridian:result-assertions result)))))

(deftest every-format-shows-subtests ()
  (skip-in-a-worker)
  (flet ((export-of (name format)
           (let ((run (nth-value 3 (subtests name))))
             (with-output-to-string (stream)
               (meridian:write-results run format stream)))))
    (let ((junit (export-of 'in-a-loop :junit)))
      (is (search "tests=\"6\" failures=\"1\" errors=\"1\" skipped=\"1\"" junit))
      (is (search "name=\"IN-A-LOOP / number 2\"" junit)))
    (let ((tap (export-of 'in-a-loop :tap)))
      (is (search (format nil "~%    not ok 2 - number 2~%") tap))
      (is (search (format nil "~%    1..5~%not ok 1 - ") tap)))
    (let ((github (export-of 'in-a-loop :github)))
      (is (= 2 (count #\Newline github)))
      (is (search "IN-A-LOOP / number 3::" github)))
    (is (search ":NAME \"number 2\"" (export-of 'in-a-loop :sexp)))
    ;; A label may contain what is special to a format.
    (is (search "- \\# 1 <&> %" (export-of 'has-an-awkward-label :tap)))
    (is (search "# 1 &lt;&amp;&gt; %" (export-of 'has-an-awkward-label :junit)))
    (is (= 1 (count #\Newline (export-of 'has-an-awkward-label :github))))))

(deftest a-subtest-run-alone-draws-the-same-numbers ()
  (skip-in-a-worker)
  (let ((both (nth-value 1 (subtests 'draws-in-subtests :seed 42))))
    (is (= 2 (length (remove-duplicates both))))
    (is (equal (rest both)
               (nth-value 1 (subtests '(draws-in-subtests "b") :seed 42))))))
