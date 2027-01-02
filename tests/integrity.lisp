;;;; integrity.lisp --- A failed check must never end up as a pass.

(defpackage #:mr-integrity
  (:use #:cl #:meridian))

(in-package #:mr-integrity)

(defun in-thread (function)
  (mr-threads:join-thread (mr-threads:make-thread function)))

(defun in-thread-with-warnings (function)
  "Run FUNCTION in a thread, and signal here any warning it signalled there."
  (let ((warning (in-thread (lambda ()
                              (handler-case (progn (funcall function) nil)
                                (warning (condition) condition))))))
    (when warning (warn warning))))

(deftest fails-then-skips ()
  (is (= 1 2))
  (skip "too late to be excused"))

(deftest fails-in-a-thread ()
  (in-thread (lambda () (is (= 1 2)))))

(deftest passes-in-a-thread ()
  (in-thread (lambda () (is (= 1 1)))))

(deftest checks-nothing ())

(deftest checks-something (:tags (:something))
  (is t))

(defpackage #:mr-duplicates
  (:use #:cl #:meridian))

;;; ------------------------------------------------------------------

(in-package #:meridian/test)

(defun integrity (name &rest arguments)
  (apply #'run-quietly (list (find-symbol (string name) :mr-integrity)) arguments))

(defun skip-in-a-worker ()
  "For tests that cannot share the image with others running at once: those of
attribution without a context, and those that change the test registry."
  (when (mr-threads:in-worker-p)
    (skip "needs to be the only test running")))

(deftest skipping-does-not-excuse-an-earlier-failure ()
  (let ((run (integrity 'fails-then-skips)))
    (is (eq :failed (meridian:result-status (only-test run))))
    (is-not (meridian:passed-p run))))

(deftest a-failure-in-a-spawned-thread-fails-its-test ()
  (needs-threads)
  (skip-in-a-worker)
  (let ((result (only-test (integrity 'fails-in-a-thread))))
    (is (eq :failed (meridian:result-status result)))
    (is (= 1 (length (meridian:result-assertions result))))))

(deftest a-pass-in-a-spawned-thread-is-counted ()
  (needs-threads)
  (skip-in-a-worker)
  (let ((result (only-test (integrity 'passes-in-a-thread))))
    (is (eq :passed (meridian:result-status result)))
    (is (= 1 (length (meridian:result-assertions result))))))

(deftest an-ambiguous-thread-failure-still-fails-the-run ()
  "With two tests running, a foreign thread's failure cannot be pinned on
either, and becomes a result of its own."
  (skip-in-a-worker)
  (unless (parallel-available-p) (skip "meridian/parallel is not loaded"))
  (let* ((started 0)
         (signalled 0)
         (lock (mr-threads:make-lock))
         (names '(mr-integrity::overlaps-1 mr-integrity::overlaps-2)))
    (labels ((incf-signalled ()
             (mr-threads:with-lock-held (lock) (incf signalled)))
           (body ()
             (mr-threads:with-lock-held (lock) (incf started))
             ;; Neither test checks anything until both are running.
             (loop repeat 500 until (>= started 2) do (sleep 0.01))
             (mr-integrity::in-thread
              (lambda ()
                (handler-case (is (= 1 2))
                  (meridian:unattributed-check () (incf-signalled)))))
             (mr-threads:with-lock-held (lock) (incf started))
             (loop repeat 500 until (>= started 4) do (sleep 0.01))))
      (unwind-protect
           (progn
             (dolist (name names)
               (meridian:register-test name :function #'body))
             (let* ((run (run-quietly names :jobs 2))
                    (extra (find 'meridian::unattributed-checks
                                 (meridian:all-test-results run)
                                 :key #'meridian:result-name)))
               (is-not (meridian:passed-p run))
               (is (= 2 signalled))
               (is extra)
               (is (= 2 (length (meridian:result-assertions extra))))
               (is (search "TEST-LAMBDA" (princ-to-string
                                          (meridian:result-condition extra))))
               (is (search "<error" (with-output-to-string (stream)
                                        (meridian:write-results run :junit stream))))))
        (mapc #'meridian:remove-test names)))))

(deftest a-test-without-checks-is-pointed-out ()
  (let ((text (nth-value 1 (integrity 'checks-nothing))))
    (is (search "without checking anything" text))
    (is (search "CHECKS-NOTHING" text)))
  (is-not (search "warning:" (nth-value 1 (integrity 'checks-something)))))

(deftest an-empty-selection-is-pointed-out ()
  (is (search "no tests were selected"
              (nth-value 1 (run-quietly "mr-integrity" :tags '(:no-such-tag))))))

(defun gate (&rest arguments)
  "RUN-OR-ERROR, quietly."
  (let ((*standard-output* (make-broadcast-stream))
        (meridian:*state-file* nil)
        (meridian:*last-run* nil))
    (apply #'meridian:run-or-error (append arguments '(:on-failure :continue)))))

(deftest run-or-error-rejects-an-empty-selection ()
  (signals error (gate "mr-integrity" :tags '(:no-such-tag)))
  (finishes (gate "mr-integrity" :tags '(:something)))
  (finishes (gate :failed)))

(deftest run-or-error-counts-timeouts ()
  (needs-timeouts)
  (let ((message (handler-case (gate '(mr-running::hits-its-timeout))
                   (error (condition) (princ-to-string condition)))))
    (is (search "1 of 1 test did not pass" message))))

(deftest misspelled-options-are-rejected ()
  (signals error (macroexpand-1 '(deftest typo (:tag (:slow)) (is t))))
  (signals error (macroexpand-1 '(deftest odd (:tags) (is t))))
  (signals error (macroexpand-1 '(deftest atom :tags (is t))))
  (finishes (macroexpand-1 '(deftest fine (:tags (:slow) :timeout 1) (is t)))))

;;; Redefinition: a second test of the same name is reported, a reload is not.

(defun warnings-from-loading (path)
  (let ((count 0))
    (handler-bind ((warning (lambda (condition)
                              (when (search "of the same name"
                                            (princ-to-string condition))
                                (incf count))
                              (muffle-warning condition))))
      (load path))
    count))

(defun call-with-test-file (name forms function)
  (skip-in-a-worker)
  (let ((path (temp-path name)))
    (unwind-protect
         (progn
           (with-open-file (stream path :direction :output :if-exists :supersede)
             (format stream "(in-package #:mr-duplicates)~%~{~a~%~}" forms))
           (funcall function path))
      (meridian:remove-all-tests "MR-DUPLICATES")
      (ignore-errors (delete-file path)))))

(deftest reloading-a-file-is-not-a-redefinition ()
  (call-with-test-file
   "meridian-reload.lisp" '("(deftest once-only () (is t))")
   (lambda (path)
     (is (= 0 (warnings-from-loading path)))
     (is (= 0 (warnings-from-loading path))))))

;; Others do not know where a test is that is loaded from source.
#+(or sbcl ecl miser)
(deftest two-tests-of-one-name-in-a-file-are-reported ()
  (call-with-test-file
   "meridian-twice.lisp"
   '("(deftest twice () (is (= 1 2)))" "(deftest twice () (is t))")
   (lambda (path) (is (= 1 (warnings-from-loading path))))))

(deftest tests-of-one-name-in-two-files-are-reported ()
  (call-with-test-file
   "meridian-file-a.lisp" '("(deftest shared () (is t))")
   (lambda (a)
     (call-with-test-file
      "meridian-file-b.lisp" '("(deftest shared () (is t))")
      (lambda (b)
        (is (= 0 (warnings-from-loading a)))
        (is (= 1 (warnings-from-loading b))))))))

;;; ------------------------------------------------------------------
;;; *TEST-CONTEXT*: with it, attribution is exact however many tests run.

(in-package #:mr-integrity)

(deftest context-by-test-lambda ()
  (in-thread (test-lambda () (is (= 1 2)))))

#-(or miser clisp)
(deftest context-by-default-bindings ()
  (let ((bordeaux-threads:*default-special-bindings*
          (acons 'meridian:*test-context* meridian:*test-context*
                 bordeaux-threads:*default-special-bindings*)))
    (in-thread (lambda () (is (= 1 2))))))

#-(or miser clisp)
(deftest context-by-default-bindings-2 ()
  (let ((bordeaux-threads-2:*default-special-bindings*
          (acons 'meridian:*test-context* meridian:*test-context*
                 bordeaux-threads-2:*default-special-bindings*)))
    (bordeaux-threads-2:join-thread
     (bordeaux-threads-2:make-thread (lambda () (is (= 1 2)))))))

(deftest context-carries-expected-failures ()
  (with-expected-failures
    (in-thread (test-lambda () (is (= 1 2))))))

(deftest context-is-restored-after-expected-failures ()
  (with-expected-failures (is (= 1 2)))
  (in-thread (test-lambda () (is (= 3 4)))))

(in-package #:meridian/test)

(deftest a-passed-on-context-attributes-exactly ()
  "Including under :JOBS, where these run at once."
  #+(or miser clisp) (skip "needs bordeaux-threads")
  (let* ((names '(mr-integrity::context-by-test-lambda
                  mr-integrity::context-by-default-bindings
                  mr-integrity::context-by-default-bindings-2
                  mr-integrity::checks-something))
         (results (meridian:all-test-results (run-quietly names :jobs 4))))
    (is (equal '(:failed :failed :failed :passed)
               (mapcar #'meridian:result-status results)))
    (is (equal '(1 1 1 1)
               (mapcar (lambda (result) (length (meridian:result-assertions result)))
                       results)))))

(deftest expected-failures-cross-threads-with-the-context ()
  (needs-threads)
  (is (eq :expected-failure
          (meridian:result-status
           (only-test (integrity 'context-carries-expected-failures)))))
  (is (eq :failed
          (meridian:result-status
           (only-test (integrity 'context-is-restored-after-expected-failures))))))

(deftest a-foreign-thread-never-enters-the-debugger ()
  (needs-threads)
  (dolist (policy '(:debug :abort-test))
    (is (eq :failed (meridian:result-status
                     (only-test (integrity 'context-by-test-lambda
                                           :on-failure policy)))))))

(deftest test-lambda-is-a-lambda ()
  (is (equal '(1 2 (3))
             (funcall (test-lambda (a &optional (b 2) &rest c)
                        "Documented."
                        (declare (type integer a))
                        (list a b c))
                      1 2 3)))
  (is (null (let ((meridian:*test-context* nil))
              (funcall (test-lambda () meridian:*test-context*))))))

(defun call-with-late-check (function)
  "Call FUNCTION with the names of two tests.  The first leaves behind a thread
whose check fails once the second is running; the second waits for it."
  (skip-in-a-worker)
  (let ((names '(mr-integrity::leaves-a-thread mr-integrity::outlives-it))
        (go-ahead nil)
        (thread nil))
    (unwind-protect
         (progn
           (meridian:register-test
            (first names)
            :function (lambda ()
                        (is t)
                        (setf thread
                              (mr-threads:make-thread
                               (test-lambda ()
                                 (loop repeat 1000 until go-ahead do (sleep 0.01))
                                 (handler-case (is (= 1 2))
                                   (meridian:unattributed-check () nil)))))))
           (meridian:register-test
            (second names)
            :function (lambda ()
                        (is t)
                        (setf go-ahead t)
                        ;; Only once: CCL blocks on joining a thread again.
                        (mr-threads:join-thread (shiftf thread nil))))
           (funcall function names))
      (setf go-ahead t)
      (when thread (ignore-errors (mr-threads:join-thread thread)))
      (mapc #'meridian:remove-test names))))

(deftest a-late-check-is-not-blamed-on-the-next-test ()
  (needs-threads)
  (call-with-late-check
   (lambda (names)
     (let* ((run (run-quietly names))
            (results (meridian:all-test-results run))
            (extra (third results)))
       (is-not (meridian:passed-p run))
       (is (equal '(:passed :passed :errored)
                  (mapcar #'meridian:result-status results)))
       (is (search "LEAVES-A-THREAD after that test had finished"
                   (princ-to-string (meridian:result-condition extra))))))))

(deftest a-check-after-the-run-warns ()
  (needs-threads)
  (skip-in-a-worker)
  (let ((context nil)
        (name 'mr-integrity::leaks-its-context))
    (unwind-protect
         (progn
           (meridian:register-test
            name :function (lambda () (is t) (setf context meridian:*test-context*)))
           (run-quietly (list name))
           (signals warning
             (mr-integrity::in-thread-with-warnings
              (lambda ()
                (let ((meridian:*test-context* context)) (is (= 1 2)))))))
      (meridian:remove-test name))))
;;; ------------------------------------------------------------------
;;; Unhandled errors, in the test's thread and in others.

(in-package #:mr-integrity)

(defun breaks ()
  ;; ECL's native compiler only keeps track of the stack in such code.
  #+ecl (declare (optimize (debug 3)))
  ;; Not a tail call, which would leave no trace of BREAKS on the stack.
  (list (error "broken on purpose")))

(defun in-failing-thread (function)
  "Run FUNCTION in a thread that may die, and wait without joining it."
  (let ((thread (mr-threads:make-thread function)))
    (loop repeat 500 while (mr-threads:thread-alive-p thread)
          do (sleep 0.01))))

(deftest breaks-here ()
  (is (= 1 2))
  (breaks))

(deftest breaks-in-a-joined-thread ()
  (is t)
  (in-thread (test-lambda () (breaks))))

(deftest breaks-in-a-stray-thread ()
  (is t)
  (in-failing-thread (test-lambda () (breaks))))

(deftest breaks-in-a-thread-without-context ()
  (is t)
  (in-failing-thread (lambda () (breaks))))

(deftest handles-its-own-error-in-a-thread ()
  (is (null (in-thread (test-lambda () (ignore-errors (breaks)))))))

(deftest continues-after-an-error ()
  (cerror "Go on." "correctable")
  (is t))

(in-package #:meridian/test)

(defun broken-on-purpose-p (result)
  "True when RESULT was errored by BREAKS itself, not by a failure to join."
  (and (eq :errored (meridian:result-status result))
       (string= "broken on purpose"
                (princ-to-string (meridian:result-condition result)))))

(deftest an-error-in-a-thread-errors-its-test ()
  "Joined or not, and under :JOBS too."
  (needs-threads)
  (let ((results (meridian:all-test-results
                  (run-quietly '(mr-integrity::breaks-in-a-joined-thread
                                 mr-integrity::breaks-in-a-stray-thread
                                 mr-integrity::handles-its-own-error-in-a-thread)
                               :jobs 3))))
    (is (= 3 (length results)))
    (is (broken-on-purpose-p (first results)))
    (is (broken-on-purpose-p (second results)))
    (is (eq :passed (meridian:result-status (third results))))))

(deftest an-error-in-a-thread-without-context-errors-the-only-test ()
  (needs-threads)
  (skip-in-a-worker)
  (when meridian::*someone-watching* (skip "goes to the debugger instead"))
  (is (broken-on-purpose-p
       (only-test (integrity 'breaks-in-a-thread-without-context)))))

(deftest an-ambiguous-thread-error-still-fails-the-run ()
  (needs-threads)
  (skip-in-a-worker)
  (when meridian::*someone-watching* (skip "goes to the debugger instead"))
  (let* ((run (run-quietly '(mr-integrity::breaks-in-a-thread-without-context
                             mr-sleepers::sleeps-0 mr-sleepers::sleeps-1)
                           :jobs 3))
         (results (meridian:all-test-results run)))
    ;; Whether the sleepers are still running when it breaks is up to the
    ;; scheduler, so accept either owner -- but it must have one.
    (is-not (meridian:passed-p run))
    (is (= 1 (count-if #'broken-on-purpose-p results)))))

(deftest the-debugger-hook-is-restored ()
  (skip-in-a-worker)
  (let ((before (meridian::underlying-hook)))
    (integrity 'checks-something)
    (is (eq before (meridian::underlying-hook)))))

(deftest an-error-has-a-backtrace ()
  (let* ((result (only-test (integrity 'breaks-here)))
         (frames (meridian:result-backtrace result)))
    (is (consp frames))
    (is (find-if (lambda (frame) (search "breaks" frame :test #'char-equal)) frames))
    (is-not (find-if (lambda (frame) (search "run-suite" frame :test #'char-equal))
                     frames))))

(deftest an-error-does-not-hide-an-earlier-failure ()
  (let ((text (nth-value 1 (integrity 'breaks-here))))
    (is (search "broken on purpose" text))
    (is (search "(= 1 2)" text))))

(defun debugging (name restart)
  "Run a test with :ON-FAILURE :DEBUG and a debugger that picks RESTART.
Returns the result and the conditions debugged."
  (let ((seen '()))
    (progv (list meridian::*hook-variable*)
        (list (lambda (condition hook)
                (declare (ignore hook))
                (push (type-of condition) seen)
                (invoke-restart restart)))
      (values (only-test (integrity name :on-failure :debug))
              (reverse seen)))))

(deftest debug-stops-at-errors-too ()
  (multiple-value-bind (result seen) (debugging 'breaks-here 'abort-test)
    (is (eq :failed (meridian:result-status result)))
    (is (equal '(meridian:assertion-failed) seen)))
  (multiple-value-bind (result seen) (debugging 'continues-after-an-error 'abort-test)
    (is (eq :errored (meridian:result-status result)))
    (is (equal '(simple-error) seen))))

(deftest continuing-from-the-debugger-resumes-the-test ()
  (let ((result (debugging 'continues-after-an-error 'continue)))
    (is (eq :passed (meridian:result-status result)))
    (is (= 1 (length (meridian:result-assertions result))))))
