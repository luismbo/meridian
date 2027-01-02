;;;; run.lisp --- The runner.

(in-package #:meridian)

(defvar *shuffle* t
  "Shuffle test order, so unintentional dependencies between tests
show up as failures instead of hiding.  Tests are shuffled within each suite
and the suite order is shuffled too, which keeps per-suite output legible.")

(defvar *seed* nil
  "Fix the seed for shuffling and for RANDOM.  NIL picks a fresh one and prints
it.")

(defvar *jobs* 1
  "How many tests to run at once within a suite.  Above 1 requires the
MERIDIAN/PARALLEL system to be loaded; without it the run stays sequential.")

(defvar *parallel-map* nil
  "Set by the MERIDIAN/PARALLEL system to a function of (jobs function list)
that applies FUNCTION to each element, at most JOBS at a time, returning the
results in order.")

(defvar *last-run* nil
  "The RUN-RESULT of the most recent run in this image.")

(defvar *state-file* #p".meridian-state"
  "Where RUN records the last run's seed and failing tests, so (RUN :FAILED)
works in a fresh image.  Relative to *DEFAULT-PATHNAME-DEFAULTS*; NIL
disables it.")

(defun failed-names (run)
  (loop for result in (all-test-results run)
        unless (passed-p result)
          collect (result-name result)))

;;; The state file is printed with *PACKAGE* bound to COMMON-LISP so every
;;; test name comes out package-qualified and reads back in any package.

(defun save-state (run)
  (when *state-file*
    (ignore-errors
     (with-open-file (stream *state-file* :direction :output
                                          :if-exists :supersede
                                          :if-does-not-exist :create)
       (let ((*package* (find-package '#:common-lisp))
             (*print-readably* nil)
             (*print-pretty* nil))
         (prin1 (list :seed (result-seed run) :failed (failed-names run)) stream)
         (terpri stream)))))
  run)

(defun load-state ()
  "The saved state plist, or NIL when there is none or it is unreadable."
  (when *state-file*
    (ignore-errors
     (with-open-file (stream *state-file* :if-does-not-exist nil)
       (when stream
         (let ((*package* (find-package '#:common-lisp))
               (*read-eval* nil))
           (read stream nil nil)))))))

(defun previously-failed-names ()
  "Names that failed in this image's last run, or failing that, in the
state file."
  (or (and *last-run* (failed-names *last-run*))
      (getf (load-state) :failed)))

;;; A tiny xorshift64 generator rather than *RANDOM-STATE*, because a plain
;;; integer seed can be printed in a CI log and replayed on another
;;; implementation.  CL offers no portable way to seed *RANDOM-STATE*.

(defun make-prng (seed)
  (let ((state (let ((s (logand seed #xFFFFFFFFFFFFFFFF)))
                 (if (zerop s) 88172645463325252 s))))
    (lambda (limit)
      (setf state (logand (logxor state (ash state 13)) #xFFFFFFFFFFFFFFFF))
      (setf state (logxor state (ash state -7)))
      (setf state (logand (logxor state (ash state 17)) #xFFFFFFFFFFFFFFFF))
      (mod state limit))))

(defun test-random-state (result)
  "The *RANDOM-STATE* for a test: it depends on the seed of the run and on the
test's name, but not on what ran before, so running it alone changes nothing."
  (let* ((run (and *test-context* (context-run *test-context*)))
         (seed (and run (result-seed run)))
         ;; FNV-1a, since SXHASH differs between Lisps.
         (hash #xCBF29CE484222325))
    (flet ((add (name)
             (loop for character across (if (symbolp name)
                                            (symbol-name name)
                                            (princ-to-string name))
                   do (setf hash (ldb (byte 64 0)
                                      (* (logxor hash (char-code character))
                                         #x100000001B3))))))
      (when seed
        (add (result-suite-name result))
        (dolist (name (result-path result))
          (add "::")
          (add name))
        (seeded-random-state (logxor hash (ldb (byte 64 0) seed)))))))

(defun fresh-seed ()
  (random (expt 2 48) (make-random-state t)))

;;; Adapted from Alexandria's SHUFFLE (public domain), drawing from the seeded
;;; generator above and leaving its argument alone.

(defun shuffle (list random)
  "A fresh list of LIST's elements, permuted by RANDOM, a function of (limit)."
  (let* ((vector (coerce list 'simple-vector))
         (end (length vector)))
    (loop for i from 0 below end
          do (rotatef (aref vector i)
                      (aref vector (+ i (funcall random (- end i))))))
    (coerce vector 'list)))

;;; ------------------------------------------------------------------

(defun make-reporter (designator stream)
  (etypecase designator
    (null (make-instance 'dots-reporter :stream stream))
    (keyword (make-instance (ecase designator
                              (:dots 'dots-reporter)
                              (:verbose 'verbose-reporter)
                              (:quiet 'quiet-reporter))
                            :stream stream))
    (symbol (make-instance designator :stream stream))
    (reporter (unless (reporter-stream designator)
                (setf (reporter-stream designator) stream))
              designator)))

(defun group-by-suite (tests)
  "((suite-name test ...) ...) in first-definition order."
  (let ((groups '()))
    (dolist (test tests)
      (let ((entry (assoc (test-suite-name test) groups :test #'string=)))
        (if entry
            (push test (cdr entry))
            (push (list (test-suite-name test) test) groups))))
    (loop for (name . tests) in (nreverse groups)
          collect (cons name (nreverse tests)))))

(defvar *running-tests* '()
  "Names of the tests on the stack, so a nested run cannot re-enter one.")

(defun call-recording-outcome (result enclosing thunk)
  "Call THUNK, crediting to RESULT its checks and however it ends.  Returns what
THUNK does, or nothing if it does not return.  ENCLOSING is the result of the
test we are in, if any."
  (with-result-lock
    (push (cons result enclosing) *active-results*))
  (unwind-protect
       (let ((*random-state* (or (test-random-state result) *random-state*))
             (*test-context* (make-test-context :result result)))
         (catch 'abort-test
           (block nil
             (handler-bind
                 ((test-skip
                    (lambda (condition)
                      ;; Skipping abandons the rest of the test; it does not
                      ;; excuse a check that already failed.
                      (with-result-lock
                        (unless (bad-status-p (result-status result))
                          (setf (result-status result) :skipped
                                (result-condition result) condition)))
                      (return (values))))
                  (test-timed-out
                    (lambda (condition)
                      (record-timeout result condition)
                      (return (values))))
                  (serious-condition
                    (lambda (condition)
                      (cond ((and (typep result 'subtest-result)
                                  (timeout-p condition))
                             ;; This is not ours to handle: the time was up for
                             ;; something that we are only a part of.
                             (record-timeout
                              result
                              (if *timeout*
                                  (make-condition 'test-timed-out
                                                  :seconds *timeout*)
                                  condition)))
                            (t
                             (error-with-backtrace result condition)
                             (return (values)))))))
               (return-from call-recording-outcome (funcall thunk))))
           (values)))
    ;; Closing the result and retiring it are one step, so a straggling
    ;; thread cannot add to a list that has already been reversed.
    (with-result-lock
      (setf *active-results* (delete result *active-results* :key #'car)
            (result-assertions result) (nreverse (result-assertions result))
            (result-subtests result) (nreverse (result-subtests result)))
      (note-missing-subtests result))))

(defun call-recording-errors (thunk)
  "Call THUNK in a test.  An error in it that nothing handles is recorded as if
it had ended the test, but only ends THUNK.  For compatibility layers."
  (let ((result (current-test-result)))
    (block nil
      (handler-bind ((serious-condition
                       (lambda (condition)
                         (unless (or (null result)
                                     (typep condition '(or test-skip test-timed-out))
                                     (timeout-p condition))
                           (error-with-backtrace result condition)
                           (return (values))))))
        (funcall thunk)))))

(defun record-timeout (result condition)
  ;; A thread that died may be why it hung.
  (with-result-lock
    (unless (eq (result-status result) :errored)
      (setf (result-status result) :timed-out
            (result-condition result) condition))))

(defun run-test (test)
  "Run TEST and return its TEST-RESULT.  The only shared state it touches is
behind WITH-RESULT-LOCK, so a parallel runner can call it from several
threads at once."
  (let* ((result (make-instance 'test-result
                                :name (test-name test)
                                :suite-name (test-suite-name test)
                                :location (test-location test)
                                :only (test-only test)
                                :start-time (get-universal-time)))
         (capture (make-capture))
         ;; Suite fixtures wrap the test's own, which DEFTEST already put
         ;; inside TEST-FUNCTION so a direct call gets them too.
         (fixtures (fixtures-for-suite (test-suite-name test)))
         (start (now)))
    (call-serialized (lambda () (begin-test *current-reporter* test)))
    (when (member (test-name test) *running-tests*)
      ;; (RUN) or (RUN :ALL) from inside a test selects that test again.
      ;; Without this it recurses until the stack or the clock runs out,
      ;; with nothing printed to say why.
      (setf (result-status result) :errored
            (result-condition result)
            (make-condition 'simple-error
                            :format-control
                            "~s is already running: a nested run selected the ~
                             test it is inside, which would recurse forever."
                            :format-arguments (list (test-name test))))
      (call-serialized (lambda () (end-test *current-reporter* result)))
      (return-from run-test result))
    (call-recording-outcome
     result (current-test-result)
     (lambda ()
       (let ((*in-test-thread* t)
             (*load-pathname-outside-test* *load-pathname*)
             (*running-tests* (cons (test-name test) *running-tests*)))
         (call-with-capture
          capture
          (lambda ()
            (call-with-timeout
             (test-timeout test)
             (lambda ()
               (call-with-fixtures fixtures (test-function test)))))))))
    (finish-capture capture)
    (setf (result-duration result) (- (now) start)
          (result-captured-output result) (capture-out-text capture)
          (result-captured-error result) (capture-err-text capture))
    (call-serialized (lambda () (end-test *current-reporter* result)))
    result))

;;; ------------------------------------------------------------------
;;; Tests that others depend on.

(defun current-run ()
  (and *test-context* (context-run *test-context*)))

(defun find-result (name)
  "The result in the current run of the test NAME, or NIL if it has not finished.
For compatibility layers, as is setting it for a test that ran as a subtest."
  (let ((run (current-run)))
    (when run
      (with-result-lock (values (gethash name (run-by-name run)))))))

(defun (setf find-result) (result name)
  (let ((run (current-run)))
    (when run
      (with-result-lock (setf (gethash name (run-by-name run)) result)))
    result))

(defun ensure-test (name)
  "Return the result of the test NAME, running it now unless the current run
already has.  Returns NIL if it is what we are in.  For compatibility layers
that have dependencies between tests; with :JOBS, it is an error if another
thread is running the test."
  (let ((test (find-test name t))
        (run (current-run)))
    (cond ((find-result name))
          ((member name *running-tests*) nil)
          ((null run) (run-test test))
          ((member name *active-results*
                   :key (lambda (entry) (result-name (car entry))))
           (error "~s is running in another thread.  Tests that depend on each ~
                   other cannot run with :JOBS." name))
          (t
           (let ((result (run-test test)))
             (setf (find-result name) result)
             (with-result-lock
               (if (member name (run-selected run))
                   (push result (run-early run))
                   (push result (run-extra run))))
             result)))))

(defun take-early-result (test)
  "The result of TEST if it ran before its turn."
  (let ((run (current-run)))
    (when run
      (with-result-lock
        (let ((result (find (test-name test) (run-early run) :key #'result-name)))
          (when result
            (setf (run-early run) (remove result (run-early run)))
            result))))))

(defun take-extra-results (run)
  (with-result-lock
    (shiftf (run-extra run) '())))

(defun run-in-turn (test)
  (or (take-early-result test)
      (setf (find-result (test-name test)) (run-test test))))

;;; ------------------------------------------------------------------

(defun error-with-backtrace (result condition)
  "Record an unhandled error in the test's own thread, after offering it to the
debugger if :ON-FAILURE says so.  Taking a restart there other than ABORT-TEST,
such as the CONTINUE of a CERROR, resumes the test and records nothing."
  (let ((text (condition-text condition))
        (backtrace
          ;; No room for that when the stack or the heap has run out.
          (unless (typep condition 'storage-condition)
            (backtrace-lines))))
    (when (eq (if *in-test-thread*
                  (effective-on-failure)
                  (context-on-failure *test-context*))
              :debug)
      (restart-case (enter-debugger condition)
        (abort-test ()
          :report "Give up on the rest of this test.")))
    (record-error result condition text backtrace)))

(defun call-with-once-fixtures (suite-result tests thunk)
  "Call THUNK, which runs TESTS, inside the SUITE-ONCE-FIXTURES.  If those keep
it from running, every test has their error, so that none looks as if it had
passed and all are among the :FAILED.  An error after that is a result of its
own."
  (let ((fixtures (suite-once-fixtures (result-name suite-result)))
        (state :before)
        (failure nil))
    (flet ((failed (condition)
             (setf failure (make-instance 'test-result
                                          :name 'suite-once-fixtures
                                          :suite-name (result-name suite-result)
                                          :start-time (get-universal-time)))
             (error-with-backtrace failure condition))
           (run-tests ()
             (unless (eq state :before)
               (error "A fixture of ~a called CALL-NEXT more than once."
                      (result-name suite-result)))
             (setf state :during)
             (funcall thunk)
             (setf state :after)))
      (if (null fixtures)
          (funcall thunk)
          (block nil
            (handler-bind ((error (lambda (condition)
                                    ;; Tests handle their own, so one that
                                    ;; gets here is not about the fixtures.
                                    (unless (eq state :during)
                                      ;; Another may follow as we unwind.
                                      (unless failure
                                        (failed condition))
                                      (return)))))
              (call-with-fixtures fixtures #'run-tests)
              (when (eq state :before)
                (error "A fixture of ~a did not call CALL-NEXT, so no test ran."
                       (result-name suite-result)))))))
    (when failure
      (setf (result-tests suite-result)
            (if (eq state :before)
                (loop for test in tests
                      collect (or (take-early-result test)
                                  (setf (find-result (test-name test))
                                        (report-unrun-test test failure))))
                (append (result-tests suite-result) (list failure))))
      (when (eq state :after)
        (call-serialized (lambda () (end-test *current-reporter* failure)))))))

(defun report-unrun-test (test failure)
  "A result for TEST, which could not run because of FAILURE, another result."
  (let ((result (make-instance 'test-result
                               :name (test-name test)
                               :suite-name (test-suite-name test)
                               :location (test-location test)
                               :start-time (get-universal-time))))
    (record-error result (result-condition failure)
                  (result-condition-text failure) (result-backtrace failure))
    (call-serialized (lambda ()
                       (begin-test *current-reporter* test)
                       (end-test *current-reporter* result)))
    result))

(defun run-suite (suite-result tests jobs)
  (call-serialized (lambda () (begin-suite *current-reporter* suite-result)))
  (setf (result-start-time suite-result) (get-universal-time))
  (let ((start (now)))
    (call-with-once-fixtures
     suite-result tests
     (lambda ()
       (setf (result-tests suite-result)
             (if (and (> jobs 1) *parallel-map* (rest tests))
                 (funcall *parallel-map* jobs #'run-in-turn tests)
                 (mapcar #'run-in-turn tests)))))
    (let ((extra (orphan-results (result-name suite-result)
                                 (context-run *test-context*))))
      (dolist (result extra)
        (call-serialized (lambda () (end-test *current-reporter* result))))
      (setf (result-tests suite-result)
            (append (result-tests suite-result)
                    (reverse (take-extra-results (context-run *test-context*)))
                    extra)))
    (setf (result-duration suite-result) (- (now) start)
          (result-status suite-result)
          (roll-up-status (mapcar #'result-status (result-tests suite-result)))))
  (call-serialized (lambda () (end-suite *current-reporter* suite-result)))
  suite-result)

(defun run (&rest arguments)
  "Run tests and return a RUN-RESULT.

    (run)                        everything
    (run 'my-lib/test)           a suite, and its MY-LIB/TEST/... children
    (run 'parse-nested)          one test
    (run '(a b c))               those tests
    (run '(a \"label\"))         one subtest of a test, and what is around it
    (run :failed)                whatever failed last, this image or not
    (run 'my-lib/test :exclude-tags '(:slow) :reporter :verbose)

Keywords: :TAGS :EXCLUDE-TAGS :SEED :SHUFFLE :REPORTER :CAPTURE :ON-FAILURE
:JOBS.  A keyword in first position is read as an option unless it is :FAILED
or :ALL, so name a suite with a string or a package if its name would
collide.

The result is data -- pass it to EXPORT-RESULTS for JUnit XML, TAP, or
anything else."
  (let ((designator nil))
    (when (and arguments
               (or (not (keywordp (first arguments)))
                   (member (first arguments) '(:failed :all))))
      (setf designator (pop arguments)))
    (apply #'%run designator arguments)))

(defun %run (designator
             &key tags exclude-tags
                  (seed nil) (shuffle *shuffle*)
                  (reporter *reporter*) (capture *capture*)
                  (on-failure *on-failure*) (jobs *jobs*))
  (let* ((tests (select-tests designator :tags tags :exclude-tags exclude-tags))
         (seed (or seed *seed* (fresh-seed)))
         (random (make-prng seed))
         ;; Grabbed before any capture binding is installed, so the reporter
         ;; always writes to the real stream.
         (stream *standard-output*)
         (*current-reporter* (make-reporter reporter stream))
         (*capture* capture)
         ;; A debugger entry from a worker thread is unusable, so a parallel
         ;; run always carries on instead.
         (*on-failure* (if (and (> jobs 1) *parallel-map*) :continue on-failure))
         (run (make-instance 'run-result
                             :name "meridian"
                             :seed seed
                             :start-time (get-universal-time)))
         (groups (group-by-suite tests)))
    (setf (result-planned run) (length tests)
          (run-selected run) (mapcar #'test-name tests))
    (when shuffle
      (setf groups (shuffle groups random))
      (setf groups (loop for (name . suite-tests) in groups
                         collect (cons name (shuffle suite-tests random)))))
    (setf (result-suites run)
          (loop for (name . nil) in groups
                collect (make-instance 'suite-result :name name)))
    (begin-run *current-reporter* run)
    (let ((start (now)))
      (note-run-started run)
      (unwind-protect
           (let ((*test-context* (make-test-context
                                  :run run :on-failure (effective-on-failure)))
                 (*in-run-thread* t))
             (loop for (nil . suite-tests) in groups
                   for suite-result in (result-suites run)
                   do (run-suite suite-result suite-tests jobs)))
        ;; Whatever arrived since the last suite closed.
        (note-run-finished run)
        (mapc #'warn-of-orphan (take-orphans run)))
      (setf (result-duration run) (- (now) start)))
    (setf (result-status run)
          (roll-up-status (mapcar #'result-status (all-test-results run))))
    (end-run *current-reporter* run)
    (setf *last-run* run)
    (save-state run)
    run))

(defun run-or-error (&rest arguments)
  "Run, then signal an error if anything failed.  This is the shape ASDF's
TEST-OP wants: a non-local exit is how a build gets failed.

Selecting no tests is an error too, since a gate that checked nothing should
not open -- except for (RUN-OR-ERROR :FAILED), where nothing left to rerun is
good news."
  (let* ((run (apply #'run arguments))
         (tests (all-test-results run)))
    (cond ((not (passed-p run))
           (error "meridian: ~d of ~d test~:p did not pass."
                  (length (failed-names run)) (length tests)))
          ((and (null tests) (not (eq (first arguments) :failed)))
           (error "meridian: no tests were selected, so nothing was checked."))
          (t run))))
