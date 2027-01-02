;;;; rove.lisp --- Tests for the Rove layer, and for what the core has for it.

(defpackage #:mc-rove (:use #:cl #:rove))
(in-package #:mc-rove)

(defvar *trace* '())
(defvar *around* nil)
(defun note (what) (push what *trace*) t)

(deftest checks
  (ok (= 1 1))
  (ok (= 1 2) "100% wrong")
  (ng (= 2 1))
  (ng (= 2 2))
  (fail "Oops.")
  (pass "Fine."))

(deftest returns-values
  (ok (eql 3 (ok (+ 1 2))))
  (ok (null (ng (= 1 2)))))

(deftest goes-on-after-errors
  (ok (error "in ~a" 'ok))
  (ng (error "in ng"))
  (ok t))

(deftest predicates
  (ok (signals (error "x")))
  (ok (signals (signal 'warning) 'warning))
  (ng (signals (signal 'warning) 'error))
  (ng (signals nil))
  (ok (outputs (princ "a") "a"))
  (ok (expands '(when a b) (macroexpand-1 '(when a b))))
  (ok (matches (list :status 'ok) "(:STATUS OK)"))
  (ok (matches "text" "text")))

(deftest blocks
  (testing "passes" (ok t))
  (testing "breaks" (error "broken on purpose"))
  (testing (format nil "fails ~d" 1) (testing "inside" (ok nil))))

(deftest skips-and-checks (skip "later") (ok t))
(deftest only-skips (skip "later"))
(deftest skips-in-a-block (testing "a" (skip "later")))

(deftest planned-right (plan 3) (ok t) (testing "a" (ok t) (ok t)) (skip "b"))
(deftest planned-wrong (plan 3) (ok t))

(deftest (marked :marks (:slow :db) :timeout 60) (ok t))
(deftest (marked-once :marks :slow) (ok t))

;;; What Rove's own tests say about FAILING.

(defmacro define-failing (&rest cases)
  `(progn ,@(loop for (name body) in cases
                  collect `(deftest ,name (failing "outer" ,body)))))

(define-failing
  (failing-bad-1 (testing "n" (ok t) (ok nil)))
  (failing-bad-2 (testing "n" (testing "deep" (ok t) (ok nil))))
  (failing-bad-3 (progn (ok nil) (testing "n" (ok t))))
  (failing-bad-4 (testing "n" (plan 2) (ok t)))
  (failing-bad-5 (failing "inner" (ok nil)))
  (failing-bad-6 (progn (ok t) (testing "n" (ok nil))))
  (failing-good-1 (testing "n" (ok nil) (ok nil)))
  (failing-good-2 (testing "n" (plan 2) (ok nil) (ok nil)))
  (failing-good-3 (testing "n" (plan 0)))
  (failing-good-4 (failing "inner" (ok t)))
  (failing-good-5 (testing "n"))
  (failing-good-6 (testing "n" (skip "later")))
  (failing-good-7 (progn))
  (failing-good-8 (skip "later"))
  (failing-good-9 (testing "n" (error "broken on purpose")))
  (failing-good-10 (ok (error "broken on purpose"))))

;;; Hooks

(defpackage #:mc-rove-hooks (:use #:cl #:rove)
  (:import-from #:mc-rove #:note #:*around*))
(in-package #:mc-rove-hooks)

(setup (note :setup))
(teardown (note :teardown))
(suite-around (run) (note :suite-in) (let ((*around* :suite)) (funcall run)) (note :suite-out))
(each-around (run) (note :each-in) (funcall run) (note :each-out))
(each-setup (note :each-setup))
(each-teardown (note :each-teardown))
(defhook first-hook :before (note :before-1))
(defhook :before (note :before-2))
(defhook last-hook :after (note :after))

(deftest one (ok (eq *around* :suite)) (note 'one))
(deftest two (ok (eq *package* (find-package '#:mc-rove-hooks))) (note 'two) (error "x"))

(defpackage #:mc-rove-hooks/child (:use #:cl #:rove))
(in-package #:mc-rove-hooks/child)
(deftest in-child (ok t))

(defpackage #:mc-rove-broken-setup (:use #:cl #:rove))
(in-package #:mc-rove-broken-setup)
(setup (error "no database"))
(teardown (error "nothing to close"))
(deftest one (ok t))
(deftest two (ok t))

(defpackage #:mc-rove-broken-teardown (:use #:cl #:rove))
(in-package #:mc-rove-broken-teardown)
(teardown (error "still open"))
(deftest one (ok t))

(defpackage #:mc-rove-forgetful (:use #:cl #:rove))
(in-package #:mc-rove-forgetful)
(suite-around (run) (list run))
(deftest one (ok t))

;;; ------------------------------------------------------------------

(in-package #:meridian/test)

(defun rove-result (name)
  (only-test (nth-value 1 (call-quietly-2 (lambda () (rove:run-test name))))))

(defun call-quietly-2 (thunk)
  "The values of THUNK, whose output is dropped."
  (let ((*standard-output* (make-broadcast-stream))
        (meridian:*state-file* nil))
    (funcall thunk)))

(defun rove-suite (name)
  (nth-value 1 (call-quietly-2 (lambda () (rove:run-suite name)))))

(defun check-statuses (result)
  (mapcar #'meridian:result-status (meridian:result-assertions result)))

(deftest rove-checks ()
  (let ((result (rove-result 'mc-rove::checks)))
    (is (equal '(:passed :failed :passed :failed :failed :passed)
               (check-statuses result)))
    (let ((failure (second (meridian:result-assertions result))))
      (is (string= "100% wrong" (meridian:result-description failure)))
      (is (equal '((1 . 1) (2 . 2)) (meridian:result-values failure)))))
  (is (eq :passed (meridian:result-status (rove-result 'mc-rove::returns-values))))
  (is (eq :passed (meridian:result-status (rove-result 'mc-rove::predicates)))))

(deftest rove-checks-know-their-line ()
  (let ((lines (mapcar (lambda (check)
                         (let ((location (meridian:result-location check)))
                           (and location
                                (meridian:location-line
                                 (meridian:resolve-location location)))))
                       (meridian:result-assertions (rove-result 'mc-rove::checks)))))
    (is (every #'integerp (subseq lines 0 4)))
    ;; FAIL is a function with a compiler macro, which some do not expand.
    (is (equal (if (fifth lines) '(0 1 2 3 4) '(0 1 2 3))
               (loop for line in (butlast lines)
                     when line collect (- line (first lines)))))))

(deftest rove-goes-on-after-an-error-in-a-check ()
  (let ((result (rove-result 'mc-rove::goes-on-after-errors)))
    (is (eq :failed (meridian:result-status result)))
    (is (equal '(:failed :failed :passed) (check-statuses result)))
    (is (equal "in OK" (cdr (assoc :message (meridian:result-values
                                             (first (meridian:result-assertions
                                                     result)))))))))

(deftest rove-testing-blocks-are-subtests ()
  (let ((result (rove-result 'mc-rove::blocks)))
    (is (equal '(("passes" :passed) ("breaks" :errored) ("fails 1" :failed))
               (loop for part in (meridian:result-subtests result)
                     collect (list (meridian:result-name part)
                                   (meridian:result-status part)))))))

(deftest rove-skips-and-plans ()
  (flet ((status (name) (meridian:result-status (rove-result name))))
    (is (eq :passed (status 'mc-rove::skips-and-checks)))
    (is (eq :skipped (status 'mc-rove::only-skips)))
    (is (eq :skipped (status 'mc-rove::skips-in-a-block)))
    (is (eq :passed (status 'mc-rove::planned-right)))
    (is (eq :failed (status 'mc-rove::planned-wrong)))))

(deftest rove-failing ()
  (loop for test in (meridian:all-tests "MC-ROVE")
        for name = (meridian:test-name test)
        for passed = (cond ((search "FAILING-GOOD" (string name)) t)
                           ((search "FAILING-BAD" (string name)) nil)
                           (t :other))
        unless (eq passed :other)
          do (subtest name
               (is (eq passed (meridian:passed-p (rove-result name)))))))

(deftest rove-marks-and-timeouts ()
  (is (equal '(:slow :db) (meridian:test-tags (meridian:find-test 'mc-rove::marked))))
  (is (equal '(:slow) (meridian:test-tags (meridian:find-test 'mc-rove::marked-once))))
  (is (eql 60 (meridian:test-timeout (meridian:find-test 'mc-rove::marked))))
  (flet ((match (expression) (and (rove::marks-match-p expression '(:slow :db)) t)))
    (is (match nil))
    (is (match '(and :slow (not :net))))
    (is (match '(or :net :db)))
    (is-not (match '(not :slow)))
    (signals error (match '(xor :slow :db)))))

(deftest rove-hooks-run-in-order ()
  (skip-in-a-worker)
  (setf mc-rove::*trace* '())
  (let* ((meridian:*shuffle* nil)
         (run (rove-suite '#:mc-rove-hooks)))
    (is (= 1 (meridian:check-count
              (second (meridian:all-test-results run)))))
    (is (notany (lambda (line) (search "CALL-RECORDING" line))
                (meridian:result-backtrace
                 (second (meridian:all-test-results run)))))
    ;; A child package has its own hooks and is not part of the suite.
    (is (equal '(:passed :errored)
               (mapcar #'meridian:result-status (meridian:all-test-results run))))
    (is (equal '(:suite-in :setup
                 :each-in :before-1 :before-2 :each-setup mc-rove-hooks::one
                 :each-teardown :after :each-out
                 :each-in :before-1 :before-2 :each-setup mc-rove-hooks::two
                 :each-teardown :after :each-out
                 :teardown :suite-out)
               (reverse mc-rove::*trace*)))))

(deftest a-failing-setup-fails-every-test ()
  (multiple-value-bind (passed run)
      (call-quietly-2 (lambda () (rove:run-suite '#:mc-rove-broken-setup)))
    (is-not passed)
    (is (equal '(mc-rove-broken-setup::one mc-rove-broken-setup::two)
               (sort (meridian:failed-names run) #'string<)))
    (is (search "no database"
                (with-output-to-string (stream) (meridian:print-report run stream)))))
  (is-not (meridian:passed-p (rove-suite '#:mc-rove-forgetful))))

(deftest a-failing-teardown-fails-the-run ()
  (let ((run (rove-suite '#:mc-rove-broken-teardown)))
    (is-not (meridian:passed-p run))
    (is (equal '(:passed :errored)
               (mapcar #'meridian:result-status (meridian:all-test-results run))))))

;;; ------------------------------------------------------------------

(defun call-with-rove-project (function)
  "Call FUNCTION with a directory that has two systems with Rove tests: one
ordinary, and one package-inferred that has them in a dependency."
  (let ((directory (uiop:ensure-directory-pathname (temp-path "mc-rove"))))
    (flet ((file (name &rest lines)
             (let ((path (merge-pathnames name directory)))
               (ensure-directories-exist path)
               (with-open-file (stream path :direction :output)
                 (format stream "~{~a~%~}" lines)))))
      (unwind-protect
           (let ((asdf:*central-registry* (cons directory asdf:*central-registry*)))
             (file "mc-rove-plain.asd"
                   "(defsystem \"mc-rove-plain\" :components ((:file \"plain\")))"
                   "(defsystem \"mc-rove-plain/none\")")
             (file "plain.lisp"
                   "(defpackage #:mc-rove-plain-tests (:use #:cl #:rove))"
                   "(in-package #:mc-rove-plain-tests)"
                   "(deftest adds (ok (= 2 (+ 1 1))))"
                   "(deftest (env :marks :env) (ok (equal \"yes\" (uiop:getenv \"MC_ROVE\"))))")
             (file "mc-rove-inferred.asd"
                   "(defsystem \"mc-rove-inferred\" :class :package-inferred-system"
                   "  :depends-on (\"mc-rove-inferred/tests/a\"))")
             (file "tests/a.lisp"
                   "(defpackage #:mc-rove-inferred/tests/a (:use #:cl #:rove))"
                   "(in-package #:mc-rove-inferred/tests/a)"
                   "(deftest inferred (ok t))")
             (funcall function))
        (dolist (test (append (meridian:all-tests "MC-ROVE-PLAIN-TESTS")
                              (meridian:all-tests "MC-ROVE-INFERRED")))
          (meridian:remove-test (meridian:test-name test)))
        (dolist (name '("mc-rove-plain" "mc-rove-plain/none" "mc-rove-inferred"
                        "mc-rove-inferred/tests/a"))
          (asdf:clear-system name))
        (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))

(deftest rove-runs-systems ()
  (skip-in-a-worker)
  (call-with-rove-project
   (lambda ()
     (flet ((names (run)
              (sort (mapcar (lambda (result) (string (meridian:result-name result)))
                            (and run (meridian:all-test-results run)))
                    #'string<))
            (run (&rest arguments)
              (handler-bind ((style-warning #'muffle-warning))
                (call-quietly-2 (lambda () (apply #'rove:run arguments))))))
       ;; ABCL cannot change the environment.
       #-abcl
       (multiple-value-bind (passed run)
           (run "mc-rove-plain" :env '(("MC_ROVE" . "yes")))
         (is passed)
         (is (equal '("ADDS" "ENV") (names run))))
       (is-not (run :mc-rove-plain :style :dot))
       (is (equal '("ADDS") (names (nth-value 1 (run "mc-rove-plain"
                                                     :marks '(not :env))))))
       (is (equal '("INFERRED") (names (nth-value 1 (run "mc-rove-inferred")))))
       (is (equal '("ADDS" "ENV" "INFERRED")
                  (names (nth-value 1 (run '("mc-rove-plain" "mc-rove-inferred"))))))
       (is (search "<testsuite" (with-output-to-string (*standard-output*)
                                  (let ((meridian:*state-file* nil))
                                    (rove:run "mc-rove-plain" :style :junit)))))
       ;; Not to be taken for success.
       (signals warning (run "mc-rove-plain/none"))
       (is-not (handler-bind ((warning #'muffle-warning)) (run "mc-rove-plain/none")))
       (is (equal '("ADDS" "ENV")
                  (names (nth-value 1 (call-quietly-2
                                       (lambda () (rove:run* "mc-rove-plain*")))))))))))
