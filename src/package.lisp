;;;; package.lisp

(defpackage #:meridian
  (:nicknames #:pm)
  (:use #:cl)
  (:export
   ;; defining tests
   #:deftest
   #:test #:test-name #:test-tags #:test-location #:test-function
   #:test-documentation #:test-suite-name #:test-fixtures #:test-timeout
   #:test-part-of

   ;; fixtures
   #:define-fixture #:call-next #:with-fixtures #:call-with-fixtures
   #:find-fixture #:remove-fixture #:suite-fixtures #:fixtures-for-suite
   #:*suite-fixtures* #:suite-once-fixtures #:*suite-once-fixtures*
   #:fixture #:fixture-name #:fixture-function #:fixture-documentation
   #:find-test #:all-tests #:all-suites #:remove-test #:remove-all-tests
   #:register-test #:*suite*

   ;; assertions
   #:is #:is-not #:is-true #:is-false #:is-values
   #:signals #:not-signals #:finishes
   #:pass #:fail #:skip

   ;; the assertion protocol (for compatibility layers)
   #:here #:record-check #:with-form-values #:current-test-result
   #:call-recording-errors #:ensure-test #:find-result
   #:with-expected-failures #:call-with-expected-failures #:check-signals

   ;; subtests
   #:subtest #:call-with-subtest #:subtest-result #:result-subtests
   #:result-parent #:result-path #:check-count

   ;; checks in other threads
   #:*test-context* #:test-lambda #:unattributed-check

   ;; running
   #:run #:run-or-error #:run-test
   #:*on-failure* #:*capture* #:*reporter* #:*shuffle* #:*seed*
   #:*jobs* #:*parallel-map* #:*report-lock-function* #:call-serialized
   #:*last-run* #:*state-file* #:failed-names #:load-state #:save-state
   #:*define-test-functions*

   ;; conditions and restarts
   #:abort-test #:test-failure #:assertion-failed #:test-skip #:skip-reason
   #:test-timed-out #:timeout-seconds #:call-with-timeout
   #:failure-form #:failure-location #:failure-values #:failure-description

   ;; results
   #:run-result #:suite-result #:test-result #:assertion-result
   #:result-name #:result-status #:result-duration #:result-children
   #:result-assertions #:result-condition #:result-backtrace #:result-location #:result-form
   #:result-captured-output #:result-captured-error #:result-values
   #:result-printed-values #:result-condition-text
   #:result-description #:result-seed #:result-start-time
   #:result-suite-name #:result-tests #:result-suites
   #:count-of #:passed-p #:all-test-results #:result-planned #:bad-status-p

   ;; reporting
   #:reporter #:dots-reporter #:verbose-reporter #:quiet-reporter
   #:begin-run #:end-run #:begin-suite #:end-suite
   #:begin-test #:end-test #:report-check
   #:reporter-stream #:*current-reporter*
   ;; toolkit for writing a reporter
   #:print-report #:print-failure-detail #:print-captured
   #:print-backtrace #:*backtrace-length*
   #:print-value-table #:printed-representation #:*printed-length*
   #:qualified-name #:status-character #:suite-package

   ;; export
   #:export-results #:write-results #:result-sexp

   ;; source locations
   #:location #:location-file #:location-line #:location-column
   #:resolve-location #:location-string))
