;;;; compat.lisp --- Tests for the compatibility layers.
;;;;
;;;; Each layer's fixture tests live in their own package, named so that none
;;;; is a child of MERIDIAN/TEST -- otherwise the suite-hierarchy rule would
;;;; pull them into our own run.

;;; ------------------------------------------------------------------- RT

(defpackage #:mc-rt (:use #:cl #:rt))
(in-package #:mc-rt)

(deftest add.1 (+ 1 2) 3)
(deftest values.1 (floor 7 2) 3 1)
(deftest downcase.1 (string-downcase "ABC") "ABC")  ; fails: case matters

;;; --------------------------------------------------------------- fiasco

(fiasco:define-test-package #:mc-fiasco)
(in-package #:mc-fiasco)

(deftest passes () (is (= 1 1)))
(deftest fails () (is (eq :a :b)))
(deftest expected () (with-expected-failures (is (= 1 2))))
(deftest expected-in-vain () (with-expected-failures (is (= 1 1))))
(deftest skipped () (skip-unless nil) (is nil))
(deftest parameterised (n &optional (m 1)) (is (= n m)))

(fiasco:define-test-package #:mc-fiasco-nesting)
(in-package #:mc-fiasco-nesting)

(deftest same (n &key (as 1)) (is (= n as)) :returned)
(deftest breaks () (error "broken on purpose"))
(deftest calls-others ()
  (is (eq :returned (same 1)))
  (same 2)
  (breaks)
  (same 3 :as 3))

;;; --------------------------------------------------------------- stefil

(defpackage #:mc-stefil (:use #:cl #:stefil))
(in-package #:mc-stefil)

(defsuite* (outer :in root-suite))
(defsuite (inner :in outer))

(deftest at-outer () (is t))

(in-suite inner)
(deftest at-inner () (is t))

(defixture bound-to-seven
  (let ((*seven* 7))
    (declare (special *seven*))
    (-body-)))

(in-suite outer)
(deftest uses-fixture ()
  (with-fixture bound-to-seven
    (locally (declare (special *seven*))
      (is (= 7 *seven*)))))

;;; ------------------------------------------------------------------ 5am

(defpackage #:mc-5am (:use #:cl #:5am))
(in-package #:mc-5am)

(def-suite* mc-arith)
(def-suite mc-nums :in mc-arith)

(test mc-adds (is (= 3 (+ 1 2))))
(test (mc-in-nums :suite mc-nums) (is t))

(def-fixture with-seven ()
  (let ((seven 7))
    (&body)))

(test mc-fixture
  (with-fixture with-seven ()
    (is (= 7 seven))))

(def-fixture with-number (number &key (plus 0))
  (let ((total (+ number plus)))
    (&body)))

(defvar *three* 3)

(test (mc-named-fixture :fixture with-seven)
  (is (= 7 seven)))

(test (mc-fixture-arguments :fixture (with-number *three* :plus 1))
  (is (= 4 total)))

(def-test mc-def-test-fixture (:fixture (with-number 5))
  (is (= 5 total)))

(test mc-property
  (for-all ((x (gen-integer :min 0 :max 10)))
    (is (<= 0 x 10))))

(test mc-guarded
  (for-all ((x (gen-integer :min -10 :max 10) (plusp x)))
    (is (plusp x))))

(test mc-signals
  (signals error (error "one"))
  (signals (error "wanted ~d error" 1) (error "one"))
  (signals (error "wanted ~d error" 1) :none))

;;; Dependencies

(defvar *trace* '())
(defmacro noting (name &body body) `(progn (push ',name *trace*) ,@body))

(def-suite* mc-dependencies)
(test (on-later :depends-on later) (noting on-later (pass)))
(test later (noting later (pass)))
(test good (noting good (pass)))
(test bad (noting bad (fail)))
(test skips (skip "not today"))
(test (on-good :depends-on good) (noting on-good (pass)))
(def-test on-bad (:depends-on bad) (noting on-bad (pass)))
(def-test on-on-bad (:depends-on on-bad) (noting on-on-bad (pass)))
(def-test on-not-bad (:depends-on (not bad)) (noting on-not-bad (pass)))
(def-test on-not-on-bad (:depends-on (not on-bad)) (noting on-not-on-bad (pass)))
(def-test on-skips (:depends-on skips) (noting on-skips (pass)))
(def-test on-and (:depends-on (and good bad)) (noting on-and (pass)))
(def-test on-and-lazily (:depends-on (and bad good)) (noting on-and-lazily (pass)))
(def-test on-or (:depends-on (or bad good)) (noting on-or (pass)))
(def-test on-or-lazily (:depends-on (or good bad)) (noting on-or-lazily (pass)))
(def-test on-nested (:depends-on (and good (not (and good bad))))
  (noting on-nested (pass)))
(def-test after-good (:depends-on (:before good later)) (noting after-good (pass)))
(def-test after-bad (:depends-on (:before bad)) (noting after-bad (pass)))
(def-test after-on-bad (:depends-on (:before on-bad)) (noting after-on-bad (pass)))

(def-suite* mc-bad-dependencies)
(def-test circular-1 (:depends-on circular-2) (noting never (pass)))
(def-test circular-2 (:depends-on circular-1) (noting never (pass)))
(def-test on-missing (:depends-on no-such-test) (noting never (pass)))
(def-test on-nonsense (:depends-on (xor good bad)) (noting never (pass)))

;;; ------------------------------------------------------------------
;;; IN-SUITE and DEF-SUITE* set a global, exactly as they do in the
;;; originals.  Reset it before defining our own tests, or they would land
;;; in whichever suite was named last above.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setf meridian:*suite* nil))

(in-package #:meridian/test)

(defun call-quietly (thunk)
  (let ((output (make-string-output-stream)))
    (let ((*standard-output* output)
          (fiveam:*test-dribble* output))
      (values (funcall thunk) (get-output-stream-string output)))))

(defmacro quietly (&body body)
  "Run BODY with every framework's progress output diverted to a string.
Returns (values result text)."
  `(call-quietly (lambda () ,@body)))

;;; ------------------------------------------------------------------- RT

(deftest rt-compares-values-case-sensitively ()
  "RT's own predicate is EQUALP-WITH-CASE, so a case difference fails where
plain EQUALP would pass.  Getting this wrong would silently change the
meaning of every existing RT suite."
  (is (regression-test::equalp-with-case "ABC" "ABC"))
  (is-not (regression-test::equalp-with-case "abc" "ABC"))
  (is (equalp "abc" "ABC"))
  (is (regression-test::equalp-with-case '(1 #(2 3)) '(1 #(2 3)))))

(deftest rt-do-tests-returns-nil-when-anything-fails ()
  (is-not (quietly (rt:do-tests))))

(deftest rt-pending-tests-names-the-failures ()
  (quietly (rt:do-tests))
  (is (equal '(mc-rt::downcase.1) (rt:pending-tests))))

(deftest rt-continue-testing-reruns-only-what-is-pending ()
  (quietly (rt:do-tests))
  (multiple-value-bind (result text) (quietly (rt:continue-testing))
    (is-not result)
    (is (search "Doing 1 pending test" text))))

(deftest rt-get-test-returns-the-definition ()
  (is (equal (list (find-symbol "DEFTEST" :regression-test)
                   'mc-rt::add.1 '(+ 1 2) 3)
             (rt:get-test 'mc-rt::add.1))))

(deftest rt-multiple-values-are-compared ()
  (quietly (rt:do-tests))
  (is-not (member 'mc-rt::values.1 (rt:pending-tests))))

;;; --------------------------------------------------------------- fiasco

(deftest fiasco-define-test-package-is-a-suite ()
  (is (find-package "MC-FIASCO"))
  (is (member "MC-FIASCO" (meridian:all-suites) :test #'string=)))

(deftest fiasco-expected-failures-do-not-fail-the-run ()
  (let ((run (quietly (fiasco:run-tests '(mc-fiasco::expected)))))
    (is (meridian:passed-p run))
    (is (= 1 (meridian:count-of run :expected-failure)))))

(deftest fiasco-skip-unless-skips ()
  (let* ((run (quietly (fiasco:run-tests '(mc-fiasco::skipped))))
         (result (first (meridian:all-test-results run))))
    (is (eq :skipped (meridian:result-status result)))))

(deftest fiasco-parameterised-tests-are-functions-but-unregistered ()
  "A test with required parameters cannot be called by the runner, so it is
defined as a function and left out of the registry."
  (is (fboundp 'mc-fiasco::parameterised))
  (is-not (meridian:find-test 'mc-fiasco::parameterised))
  (is (mc-fiasco::parameterised 1 1)))

(deftest fiasco-tests-called-from-a-test-are-subtests ()
  (let* ((run (quietly (fiasco:run-tests '(mc-fiasco-nesting::calls-others))))
         (result (only-test run)))
    (is (equal '("(SAME 1 1)" "(SAME 2 1)" "BREAKS" "(SAME 3 3)")
               (mapcar #'meridian:result-name (meridian:result-subtests result))))
    (is (equal '(:passed :failed :errored :passed)
               (mapcar #'meridian:result-status (meridian:result-subtests result))))
    (is (= 1 (length (meridian:result-assertions result))))
    (is (= 4 (getf (fiasco:extract-test-run-statistics) :assertion-count)))))

(deftest fiasco-statistics-are-a-plist ()
  (quietly (fiasco:run-tests '(mc-fiasco::passes mc-fiasco::expected)))
  (let ((statistics (fiasco:extract-test-run-statistics)))
    (is (= 2 (getf statistics :test-count)))
    (is (= 1 (getf statistics :expected-failure-count)))))

(deftest fiasco-run-failed-tests-reruns-only-the-failures ()
  (quietly (fiasco:run-tests '(mc-fiasco::passes mc-fiasco::fails)))
  (let* ((run (quietly (fiasco:run-failed-tests)))
         (results (meridian:all-test-results run)))
    (is (= 1 (length results)))
    (is (eq 'mc-fiasco::fails (meridian:result-name (first results))))))

(deftest fiasco-run-package-tests-takes-a-package ()
  (let ((run (quietly (fiasco:run-package-tests :package :mc-fiasco))))
    (is (= 5 (length (meridian:all-test-results run))))))

;;; --------------------------------------------------------------- stefil

(deftest stefil-explicit-suites-become-slash-separated-names ()
  "Stefil's hierarchy is explicit, not package-based.  Expressing it as a
path reuses the suite matching meridian already has."
  (is (member "OUTER" (meridian:all-suites) :test #'string=))
  (is (member "OUTER/INNER" (meridian:all-suites) :test #'string=)))

(deftest stefil-a-parent-suite-selects-its-children ()
  (let ((run (quietly (stefil:run-suite-tests 'mc-stefil::outer))))
    (is (= 3 (length (meridian:all-test-results run))))
    (is (meridian:passed-p run))))

(deftest stefil-fixtures-wrap-the-body ()
  (is (meridian:passed-p (quietly (stefil:run-suite-tests 'mc-stefil::outer))))
  (is (stefil:runs-without-failure? 'mc-stefil::uses-fixture)))

(deftest stefil-tests-are-callable ()
  (is (fboundp 'mc-stefil::at-outer)))

;;; ------------------------------------------------------------------ 5am

(deftest 5am-suites-nest-by-name ()
  (is (member "MC-ARITH" (meridian:all-suites) :test #'string=))
  (is (member "MC-ARITH/MC-NUMS" (meridian:all-suites) :test #'string=)))

(deftest 5am-tests-are-not-functions ()
  "Unlike stefil, 5am's tests are not funcallable -- which is
meridian's own default."
  (is (meridian:find-test 'mc-5am::mc-adds))
  (is-not (fboundp 'mc-5am::mc-adds)))

(deftest 5am-fixtures-are-lexically-visible ()
  "5am inlines the fixture body at the call site, so a LET in the fixture is
visible to the test.  A closure-based fixture would not be -- stefil's are
closures, 5am's are not, and the two layers differ accordingly."
  (is (meridian:passed-p (quietly (5am:run '(mc-5am::mc-fixture))))))

(deftest 5am-fixture-option-takes-arguments ()
  "They are evaluated, when the test runs."
  (let ((run (quietly (5am:run '(mc-5am::mc-named-fixture
                                 mc-5am::mc-fixture-arguments
                                 mc-5am::mc-def-test-fixture)))))
    (is (meridian:passed-p run))
    (is (= 3 (meridian:count-of run :passed)))))

(deftest 5am-for-all-runs-num-trials-checks ()
  (let* ((fiveam:*num-trials* 7)
         (run (quietly (5am:run '(mc-5am::mc-property))))
         (result (first (meridian:all-test-results run))))
    (is (= 7 (length (meridian:result-assertions result))))
    (is (meridian:passed-p run))))

(deftest 5am-for-all-guards-discard-trials ()
  (let ((fiveam:*num-trials* 20))
    (is (meridian:passed-p (quietly (5am:run '(mc-5am::mc-guarded)))))))

(deftest 5am-signals-takes-a-reason ()
  (let* ((run (quietly (5am:run '(mc-5am::mc-signals))))
         (checks (meridian:result-assertions (first (meridian:all-test-results run)))))
    (is (equal '(:passed :passed :failed) (mapcar #'meridian:result-status checks)))
    (is (string= "wanted 1 error" (meridian:result-description (third checks))))))

(deftest layers-tolerate-an-expected-failure-that-passes ()
  "The frameworks they stand for do."
  (is (meridian:passed-p (quietly (meridian:run '(mc-fiasco::expected-in-vain))))))

(deftest 5am-generators-produce-their-types ()
  (is (integerp (funcall (5am:gen-integer :min 0 :max 5))))
  (is (floatp (funcall (5am:gen-float))))
  (is (characterp (funcall (5am:gen-character :alphanumericp t))))
  (is (= 4 (length (funcall (5am:gen-string
                             :length (5am:gen-integer :min 4 :max 4))))))
  (is (= 4 (length (funcall (5am:gen-list
                             :length (5am:gen-integer :min 4 :max 4))))))
  (is (typep (funcall (5am:gen-buffer)) '(vector (unsigned-byte 8))))
  (is (member (funcall (5am:gen-one-element :a :b)) '(:a :b))))

(deftest 5am-run-collects-and-explain-reports ()
  "In 5am, RUN is quiet about results and EXPLAIN prints them -- so the
layer's progress reporter must not print the tail twice."
  (let ((run (quietly (5am:run '(mc-5am::mc-adds)))))
    (is (5am:results-status run))
    (multiple-value-bind (ignored text) (quietly (5am:explain run))
      (declare (ignore ignored))
      (is (search "test result: ok" text)))))

(deftest 5am-run-bang-returns-a-boolean ()
  (is (eq t (quietly (5am:run! '(mc-5am::mc-adds)))))
  (is (eq nil (quietly (5am:run! '(mc-fiasco::fails))))))

(defun run-5am-dependent (name)
  "Returns the status of the test NAME, and what ran in order."
  (setf mc-5am::*trace* '())
  (let ((run (quietly (5am:run name))))
    (values (meridian:result-status
             (find name (meridian:all-test-results run) :key #'meridian:result-name))
            (reverse mc-5am::*trace*)
            run)))

(deftest 5am-dependencies ()
  (skip-in-a-worker)
  (loop for (name status . trace)
          in '((mc-5am::on-later :passed mc-5am::later mc-5am::on-later)
               (mc-5am::on-good :passed mc-5am::good mc-5am::on-good)
               (mc-5am::on-bad :skipped mc-5am::bad)
               (mc-5am::on-on-bad :skipped mc-5am::bad)
               (mc-5am::on-not-bad :passed mc-5am::bad mc-5am::on-not-bad)
               (mc-5am::on-not-on-bad :passed mc-5am::bad mc-5am::on-not-on-bad)
               (mc-5am::on-skips :passed mc-5am::on-skips)
               (mc-5am::on-and :skipped mc-5am::good mc-5am::bad)
               (mc-5am::on-and-lazily :skipped mc-5am::bad)
               (mc-5am::on-or :passed mc-5am::bad mc-5am::good mc-5am::on-or)
               (mc-5am::on-or-lazily :passed mc-5am::good mc-5am::on-or-lazily)
               (mc-5am::on-nested :passed
                mc-5am::good mc-5am::bad mc-5am::on-nested)
               (mc-5am::after-good :passed
                mc-5am::good mc-5am::later mc-5am::after-good)
               (mc-5am::after-bad :skipped mc-5am::bad)
               (mc-5am::after-on-bad :passed mc-5am::bad mc-5am::after-on-bad))
        do (subtest name
             (multiple-value-bind (actual-status actual-trace) (run-5am-dependent name)
               (is (eq status actual-status))
               (is (equal trace actual-trace)))))
  ;; What it depends on is part of the run.
  (is-not (5am:results-status (nth-value 2 (run-5am-dependent 'mc-5am::on-bad)))))

(deftest 5am-impossible-dependencies ()
  (skip-in-a-worker)
  (dolist (name '(mc-5am::circular-1 mc-5am::on-missing mc-5am::on-nonsense))
    (subtest name
      (multiple-value-bind (status trace run) (run-5am-dependent name)
        (declare (ignore status))
        (is-not (meridian:passed-p run))
        (is-not (member 'mc-5am::never trace)))))
  (is (search "CIRCULAR-1 depends on itself"
              (with-output-to-string (stream)
                (meridian:print-report
                 (nth-value 2 (run-5am-dependent 'mc-5am::circular-1)) stream)))))

(deftest 5am-dependencies-in-a-suite ()
  "Each test runs once, whatever the order, and :JOBS does not interfere."
  (skip-in-a-worker)
  (loop for seed from 1 to 5
        do (subtest seed
             (setf mc-5am::*trace* '())
             (let ((names (mapcar #'meridian:result-name
                                  (meridian:all-test-results
                                   (run-quietly "MC-DEPENDENCIES"
                                                :seed seed :shuffle t :jobs 4))))
                   (trace (reverse mc-5am::*trace*)))
               (is (= 19 (length names) (length (remove-duplicates names))))
               (is (= 13 (length trace) (length (remove-duplicates trace))))
               (is (< (position 'mc-5am::later trace)
                      (position 'mc-5am::on-later trace)))))))
