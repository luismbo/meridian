;;;; running.lisp --- Tests for fixtures, timeouts, rerun-failed and
;;;; parallel execution: everything about *how* a test gets run.
;;;;
;;;; The fixture packages are MR-* rather than MERIDIAN-FIXTURES/* on
;;;; purpose: the latter would make them children of MERIDIAN-FIXTURES, and
;;;; every existing run of that suite would then drag in a test that sleeps
;;;; for thirty seconds.

(defpackage #:mr-running
  (:use #:cl #:meridian))

(in-package #:mr-running)

(defvar *trace* '()
  "Fixture events, most recent first.")

(defvar *db* nil)
(defvar *prefix* nil)

(define-fixture opens-db ()
  "Bind *DB*, and drop it afterwards whatever happens."
  (let ((*db* (list :db)))
    (push :db-open *trace*)
    (unwind-protect (call-next) (push :db-closed *trace*))))

(define-fixture opens-dir (&key (prefix "default"))
  (let ((*prefix* prefix))
    (push (list :dir-open prefix) *trace*)
    (unwind-protect (call-next) (push :dir-closed *trace*))))

(deftest two-fixtures (:fixtures (opens-db (opens-dir :prefix "given")))
  (push :body *trace*)
  (is (equal '(:db) *db*))
  (is (string= "given" *prefix*)))

(deftest fixture-then-failure (:fixtures (opens-db))
  (is (eq :a :b)))

(deftest runtime-fixture-argument (:fixtures ((opens-dir :prefix (format nil "~a-~a" :a :b))))
  (is (string= "A-B" *prefix*)))

(deftest is-looked-at-in-the-debugger (:timeout 0.3)
  (is (= 1 2))
  (is (= 1 1)))

(deftest breaks-for-a-while (:timeout 0.3)
  (break "Have a look.")
  (is (= 1 1)))

(deftest hangs-after-the-debugger (:timeout 0.3)
  (is (= 1 2))
  (sleep 10))

(deftest waits-for-a-thread-in-the-debugger (:timeout 0.3)
  (mr-threads:join-thread
   (mr-threads:make-thread
    (test-lambda () (with-simple-restart (continue "Go on.") (error "Look at this.")))))
  (is (= 1 1)))

(deftest hits-its-timeout (:timeout 0.2)
  (sleep 30)
  (is t))

(deftest plain-and-quick ()
  (is t))

;;; A child suite, to check that suite fixtures are inherited downwards.

(defpackage #:mr-running/child
  (:use #:cl #:meridian))

(in-package #:mr-running/child)

(deftest inherits-the-parent-suite-fixture ()
  (is (equal '(:db) mr-running::*db*)))

;;; Tests that sleep, for the parallel comparison.

(defpackage #:mr-sleepers
  (:use #:cl #:meridian))

(in-package #:mr-sleepers)

(macrolet ((define-sleepers (count)
             `(progn
                ,@(loop for i below count
                        collect `(deftest ,(intern (format nil "SLEEPS-~d" i)) ()
                                   (sleep 0.1)
                                   (is t))))))
  (define-sleepers 8))

;;; ------------------------------------------------------------------

(in-package #:meridian/test)

(defun fixture-trace () (reverse mr-running::*trace*))

;;; The traced fixtures all push onto one global, which tests running at once
;;; under :JOBS would share.
(define-fixture own-trace ()
  "Give each test a private fixture trace."
  (let ((mr-running::*trace* '()))
    (call-next)))

(setf (meridian:suite-fixtures "MERIDIAN/TEST") '(own-trace))

(defun run-fixture-test (name &rest arguments)
  (setf mr-running::*trace* '())
  (apply #'run-quietly (list (find-symbol (string name)
                                          :mr-running))
         arguments))

(defun run-with-state (designator path &rest arguments)
  "Like RUN-QUIETLY, but with the state file enabled and pointed at PATH."
  (let ((output (make-string-output-stream)))
    (let ((*standard-output* output)
          (meridian:*state-file* path))
      (apply #'meridian:run designator
             (append arguments '(:shuffle nil :on-failure :continue))))))

(defvar *temp-suffix* (random (expt 36 8) (make-random-state t))
  "Several Lisps may be testing at once.")

(defun temp-path (name)
  (merge-pathnames (format nil "~a-~36r" name *temp-suffix*)
                   (uiop:temporary-directory)))

;;; ------------------------------------------------------------------
;;; Fixtures

(deftest fixtures-nest-in-the-order-written ()
  "The first spec is outermost, and teardown unwinds in reverse."
  (run-fixture-test 'two-fixtures)
  (is (equal '(:db-open (:dir-open "given") :body :dir-closed :db-closed)
             (fixture-trace))))

(deftest fixture-teardown-survives-a-failing-test ()
  "This is the whole reason a fixture is an around-function: UNWIND-PROTECT
in the fixture body covers the test body."
  (let ((run (run-fixture-test 'fixture-then-failure)))
    (is-not (meridian:passed-p run))
    (is (equal '(:db-open :db-closed) (fixture-trace)))))

(deftest fixture-arguments-are-evaluated-at-run-time ()
  (is (meridian:passed-p (run-fixture-test 'runtime-fixture-argument))))

(deftest suite-fixtures-are-inherited-by-child-suites ()
  (let ((meridian:*suite-fixtures* (make-hash-table :test 'equal)))
    (setf (meridian:suite-fixtures "MR-RUNNING")
          '(mr-running::opens-db))
    (is (meridian:passed-p
         (run-quietly "mr-running/child")))))

(deftest suite-fixtures-apply-outside-the-test-s-own ()
  (let ((meridian:*suite-fixtures* (make-hash-table :test 'equal)))
    (setf (meridian:suite-fixtures "MR-RUNNING")
          '((mr-running::opens-dir :prefix "suite")))
    (run-fixture-test 'two-fixtures)
    (is (equal '((:dir-open "suite")
                 :db-open (:dir-open "given") :body :dir-closed :db-closed
                 :dir-closed)
               (fixture-trace)))))

(deftest suite-fixtures-order-shortest-prefix-first ()
  (let ((meridian:*suite-fixtures* (make-hash-table :test 'equal)))
    (setf (meridian:suite-fixtures "A") '(one)
          (meridian:suite-fixtures "A/B/C") '(three)
          (meridian:suite-fixtures "A/B") '(two))
    (is (equal '(one two three) (meridian:fixtures-for-suite "A/B/C")))
    (is (equal '(one two) (meridian:fixtures-for-suite "A/B")))
    (is (equal '() (meridian:fixtures-for-suite "D")))))

(deftest once-fixtures-wrap-the-suite-but-not-its-children ()
  (let ((meridian:*suite-once-fixtures* (make-hash-table :test 'equal)))
    (setf (meridian:suite-once-fixtures "MR-RUNNING")
          '((mr-running::opens-dir :prefix "once")))
    (setf mr-running::*trace* '())
    (is (meridian:passed-p
         (run-quietly '(mr-running::two-fixtures mr-running::plain-and-quick))))
    (is (equal '((:dir-open "once")
                 :db-open (:dir-open "given") :body :dir-closed :db-closed
                 :dir-closed)
               (fixture-trace)))
    (setf mr-running::*trace* '())
    (run-quietly "mr-running/child")
    (is-not (member '(:dir-open "once") (fixture-trace) :test #'equal))))

(deftest with-fixtures-works-outside-a-test ()
  (setf mr-running::*trace* '())
  (meridian:with-fixtures ((mr-running::opens-dir :prefix "ad-hoc"))
    (is (string= "ad-hoc" mr-running::*prefix*)))
  (is (equal '((:dir-open "ad-hoc") :dir-closed) (fixture-trace))))

(deftest an-empty-fixture-list-just-runs-the-body ()
  (is (eq :ok (meridian:call-with-fixtures '() (lambda () :ok)))))

(deftest a-missing-fixture-is-an-error ()
  (signals error (meridian:call-with-fixtures '(no-such-fixture)
                                              (lambda () :unreachable))))

(deftest fixtures-can-be-found-and-removed ()
  (meridian:define-fixture scratch-fixture () (call-next))
  (is (meridian:find-fixture 'scratch-fixture))
  (is (typep (meridian:find-fixture 'scratch-fixture) 'meridian:fixture))
  (is (eq 'scratch-fixture
          (meridian:fixture-name (meridian:find-fixture 'scratch-fixture))))
  (meridian:remove-fixture 'scratch-fixture)
  (is-not (meridian:find-fixture 'scratch-fixture)))

(deftest a-test-records-its-fixture-specs ()
  (is (equal '(mr-running::opens-db
               (mr-running::opens-dir :prefix "given"))
             (meridian:test-fixtures
              (meridian:find-test 'mr-running::two-fixtures)))))

;;; ------------------------------------------------------------------
;;; Timeouts

(deftest a-slow-test-times-out-rather-than-hanging ()
  (needs-timeouts)
  (let* ((run (run-fixture-test 'hits-its-timeout))
         (result (only-test run)))
    (is (eq :timed-out (meridian:result-status result)))
    (is-not (meridian:passed-p run))
    (is (< (meridian:result-duration result) 5))))

(deftest a-timeout-is-reported-with-a-reason ()
  "A timed-out test has no failed assertion, so the report has to fall back
to the condition -- it printed an empty block once."
  (needs-timeouts)
  (let ((run (run-fixture-test 'hits-its-timeout)))
    (let ((text (with-output-to-string (stream)
                  (meridian:print-failure-detail (only-test run) stream))))
      (is (search "timeout" (string-downcase text))))))

(deftest a-timeout-counts-in-the-summary ()
  (needs-timeouts)
  (let* ((run (run-fixture-test 'hits-its-timeout))
         (text (with-output-to-string (stream)
                 (meridian:print-report run stream))))
    (is (search "1 timed out" text))))

(deftest a-timeout-is-a-junit-error ()
  (needs-timeouts)
  (let* ((run (run-fixture-test 'hits-its-timeout))
         (xml (with-output-to-string (stream)
                (meridian:write-results run :junit stream))))
    (is (search "<error" xml))))

(defun look-for-a-while (condition hook)
  "A debugger hook that takes longer than the tests may, and then goes on."
  (declare (ignore hook))
  (sleep 0.4)
  (continue condition))

(defmacro with-debugger-hooks-in-use (&body body)
  "With --batch, CCL exits instead of calling a hook."
  #+ccl `(let ((batch ccl::*batch-flag*))
           (setf ccl::*batch-flag* nil)
           (unwind-protect (progn ,@body)
             (setf ccl::*batch-flag* batch)))
  #-ccl `(progn ,@body))

(defun run-while-looking (name)
  (with-debugger-hooks-in-use
    (only-test
     (progv (list meridian::*hook-variable*) (list 'look-for-a-while)
       (run-fixture-test name :on-failure :debug)))))

(deftest the-clock-stops-in-the-debugger ()
  (needs-timeouts)
  (let ((result (run-while-looking 'is-looked-at-in-the-debugger)))
    (is (eq :failed (meridian:result-status result)))
    (is (= 2 (length (meridian:result-assertions result)))))
  ;; There BREAK does not call a hook.
  #-ccl (is (eq :passed (meridian:result-status
                         (run-while-looking 'breaks-for-a-while)))))

(deftest the-clock-restarts-after-the-debugger ()
  (needs-timeouts)
  (let ((result (run-while-looking 'hangs-after-the-debugger)))
    (is (eq :timed-out (meridian:result-status result)))
    (is (< (meridian:result-duration result) 5))))

(deftest the-clock-stops-for-a-thread-in-the-debugger ()
  "The error is recorded; what matters is that the test got to its check."
  (needs-timeouts)
  (skip-in-a-worker)
  (let ((old #-ccl meridian::*previous-hook* #+ccl *debugger-hook*))
    (unwind-protect
         (with-debugger-hooks-in-use
           (setf #-ccl meridian::*previous-hook* #+ccl *debugger-hook*
                 'look-for-a-while)
           (let ((result (only-test
                          (run-fixture-test 'waits-for-a-thread-in-the-debugger
                                            :on-failure :debug))))
             (is (eq :errored (meridian:result-status result)))
             (is (= 1 (length (meridian:result-assertions result))))))
      (setf #-ccl meridian::*previous-hook* #+ccl *debugger-hook* old))))

(deftest the-debugger-is-still-known-to-be-disabled-under-a-timeout ()
  (needs-timeouts)
  (let ((outside (meridian::underlying-hook)))
    (is (eq outside (meridian::call-with-timeout 10 #'meridian::underlying-hook)))
    (is (eq outside (meridian::call-with-timeout
                     10 (lambda ()
                          (meridian::call-with-timeout
                           10 #'meridian::underlying-hook)))))))

(deftest tests-without-a-timeout-are-untouched ()
  (is (null (meridian:test-timeout
             (meridian:find-test 'mr-running::plain-and-quick))))
  (is (meridian:passed-p (run-fixture-test 'plain-and-quick))))

;;; ------------------------------------------------------------------
;;; The state file and (RUN :FAILED)

(deftest the-state-file-records-the-seed-and-the-failures ()
  (let ((path (temp-path "meridian-state-record")))
    (unwind-protect
         (let* ((run (run-with-state "meridian-fixtures" path :seed 99 :shuffle t))
                (state (let ((meridian:*state-file* path)) (meridian:load-state))))
           (is (= 99 (getf state :seed)))
           (is (equal (meridian:failed-names run) (getf state :failed)))
           (is (member 'meridian-fixtures::known-line (getf state :failed))))
      (ignore-errors (delete-file path)))))

(deftest failed-reruns-exactly-the-previous-failures-from-the-file ()
  "The point of the file is that a fresh image can rerun what CI failed on,
so the names must round-trip package-qualified."
  (let ((path (temp-path "meridian-state-rerun")))
    (unwind-protect
         (let* ((first-run (run-with-state "meridian-fixtures" path))
                (expected (sort (copy-list (meridian:failed-names first-run))
                                #'string< :key #'symbol-name))
                ;; NIL so the selection has to come from the file, not memory.
                (rerun (let ((meridian:*last-run* nil))
                         (run-with-state :failed path)))
                (actual (sort (mapcar #'meridian:result-name
                                      (meridian:all-test-results rerun))
                              #'string< :key #'symbol-name)))
           (is (plusp (length expected)))
           (is (equal expected actual)))
      (ignore-errors (delete-file path)))))

(deftest failed-with-nothing-failing-is-an-empty-run-not-an-error ()
  (let ((path (temp-path "meridian-state-empty")))
    (unwind-protect
         (progn
           (run-with-state '(meridian-fixtures::three-passing-checks) path)
           (let ((run (let ((meridian:*last-run* nil))
                        (run-with-state :failed path))))
             (is (null (meridian:all-test-results run)))
             (is (meridian:passed-p run))))
      (ignore-errors (delete-file path)))))

(deftest all-selects-everything ()
  "Checked through selection rather than by running them: a run of every
test would include this one.  Tests that are part of others run with those."
  (let ((whole (count nil (meridian:all-tests) :key #'meridian:test-part-of)))
    (is (= whole (length (meridian::select-tests :all))))
    (is (= whole (length (meridian::select-tests nil))))))

(deftest a-nested-run-cannot-re-enter-its-own-test ()
  "Without a guard this recurses until the stack runs out, silently."
  (let* ((run (run-quietly '(meridian/test::a-nested-run-cannot-re-enter-its-own-test)))
         (result (only-test run)))
    (is (eq :errored (meridian:result-status result)))
    (is (search "already running"
                (princ-to-string (meridian:result-condition result))))))

(deftest an-unreadable-state-file-is-ignored ()
  (let ((path (temp-path "meridian-state-garbage")))
    (unwind-protect
         (progn
           (with-open-file (stream path :direction :output :if-exists :supersede)
             (write-string "#<not readable" stream))
           (let ((meridian:*state-file* path))
             (is (null (meridian:load-state)))))
      (ignore-errors (delete-file path)))))

(deftest a-nil-state-file-writes-nothing ()
  (let ((meridian:*state-file* nil))
    (is (null (meridian:load-state)))
    (finishes (run-quietly '(meridian-fixtures::three-passing-checks)))))

;;; ------------------------------------------------------------------
;;; Parallel execution

(defun parallel-available-p () (and meridian:*parallel-map* t))

(deftest parallel-is-installed-as-a-hook ()
  (if (parallel-available-p)
      (is (functionp meridian:*parallel-map*))
      (is (null meridian:*parallel-map*))))

(deftest parallel-gives-the-same-results-in-the-same-order ()
  (unless (parallel-available-p) (skip "meridian/parallel is not loaded"))
  (let ((sequential (run-quietly "meridian-fixtures" :jobs 1))
        (parallel (run-quietly "meridian-fixtures" :jobs 4)))
    (flet ((names (run) (mapcar #'meridian:result-name
                                (meridian:all-test-results run)))
           (statuses (run) (mapcar #'meridian:result-status
                                   (meridian:all-test-results run))))
      (is (equal (names sequential) (names parallel)))
      (is (equal (statuses sequential) (statuses parallel))))))

(deftest parallel-keeps-each-test-s-output-to-itself ()
  "Capture is per-test, which is exactly what makes parallel output sane --
the two features are the same one twice."
  (unless (parallel-available-p) (skip "meridian/parallel is not loaded"))
  (let ((results (meridian:all-test-results
                  (run-quietly "meridian-fixtures" :jobs 4 :capture t))))
    (flet ((result (name) (find name results :key #'meridian:result-name)))
      (is (search "this went to stdout"
                  (meridian:result-captured-output
                   (result 'meridian-fixtures::chatty-and-failing))))
      (is (search "this went to stderr"
                  (meridian:result-captured-error
                   (result 'meridian-fixtures::chatty-and-failing))))
      (is (null (meridian:result-captured-output
                 (result 'meridian-fixtures::known-line)))))))

(deftest parallel-actually-overlaps ()
  "Self-calibrating against the sequential time measured here, so it does
not depend on how fast this machine is."
  (unless (parallel-available-p) (skip "meridian/parallel is not loaded"))
  (flet ((wall (jobs)
           (let ((start (get-internal-real-time)))
             (run-quietly "mr-sleepers" :jobs jobs)
             (/ (float (- (get-internal-real-time) start))
                internal-time-units-per-second))))
    (let ((sequential (wall 1))
          (parallel (wall 4)))
      (is (< parallel (* 0.7 sequential))))))

(deftest parallel-forces-continue-over-the-debugger ()
  "A debugger entry from a worker thread is unusable, so a parallel run
carries on instead -- and must still record the failure."
  (unless (parallel-available-p) (skip "meridian/parallel is not loaded"))
  (let ((run (run-quietly '(meridian-fixtures::known-line)
                          :jobs 4 :on-failure :debug)))
    (is-not (meridian:passed-p run))
    (is (eq :failed (meridian:result-status (only-test run))))))
