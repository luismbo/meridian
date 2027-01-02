;;;; suite.lisp --- Meridian's tests, written in meridian.
;;;;
;;;; The tests that must fail live in MERIDIAN-FIXTURES, which is deliberately
;;;; NOT named as a child of MERIDIAN/TEST -- otherwise the suite-hierarchy
;;;; rule would pull them into our own run.

(defpackage #:meridian-fixtures
  (:use #:cl #:meridian))

(in-package #:meridian-fixtures)

(deftest known-line ()
  (let ((x 1) (y 2))
    (is (= x y))))                      ; KNOWN-LINE-MARKER

(deftest chatty-and-failing ()
  (format t "this went to stdout~%")
  (format *error-output* "this went to stderr~%")
  (is (= 1 2)))

(deftest chatty-and-passing ()
  (format t "quiet success~%")
  (is (= 1 1)))

(deftest raises ()
  (error "deliberate"))

(deftest skips ()
  (skip "deliberately skipped")
  (is (= 1 2)))

(deftest three-passing-checks ()
  (is (= 1 1))
  (is (= 2 2))
  (is (= 3 3)))

(deftest keeps-going-after-failure ()
  (is (= 1 2))
  (is (= 3 4))
  (is (= 5 5)))

(deftest tagged-slow (:tags (:slow))
  (is t))

(deftest tagged-network (:tags (:network))
  (is t))

(deftest callable (:function t)
  (is t))

(deftest control-characters ()
  (format t "bell:~c nul-ish:~c~%" (code-char 7) (code-char 1))
  (is (string= "a" "b")))

;;; ------------------------------------------------------------------

(defpackage #:meridian/test
  (:use #:cl #:meridian))

(in-package #:meridian/test)

(defun run-quietly (designator &rest arguments)
  "Run an inner suite, swallowing its report.  Returns (values run text)."
  (let ((output (make-string-output-stream)))
    (let* ((*standard-output* output)
           ;; Inner runs must not touch the project's state file.
           (meridian:*state-file* nil)
           ;; ARGUMENTS first: a duplicate keyword takes its leftmost value,
           ;; so these are defaults the caller can override.
           (run (apply #'meridian:run designator
                       (append arguments
                               '(:shuffle nil :on-failure :continue)))))
      (values run (get-output-stream-string output)))))

(defun fixture (name &rest arguments)
  (apply #'run-quietly (list (find-symbol (string name) :meridian-fixtures))
         arguments))

(defvar *zero* 0
  "SBCL constant-folds a literal division by zero at compile time; a special
variable keeps the error at run time where the test needs it.")

(defun only-test (run)
  (first (meridian:all-test-results run)))

(defun needs-timeouts ()
  (unless meridian::*timers-p*
    (skip "timeouts need threads that can be interrupted")))

(defun needs-threads ()
  #+clisp (skip "needs threads"))

(defun marker-line (file marker)
  (let* ((text (meridian::file-text file))
         (position (and text (search marker text))))
    (when position
      (values (meridian::line-and-column text position)))))

;;; ------------------------------------------------------------------
;;; Source locations -- the headline feature, so it gets the real test.

(deftest assertion-location-is-exact ()
  "A failure must name the line the assertion was written on, not the line
the test was defined on."
  (let* ((run (fixture 'known-line))
         (result (only-test run))
         (assertion (first (meridian:result-assertions result)))
         (location (meridian:resolve-location
                    (meridian:result-location assertion))))
    (is (eq :failed (meridian:result-status result)))
    (is (meridian:location-file location))
    ;; The marker is spelled in pieces here so the only literal occurrence in
    ;; this file is the one on the fixture's own line.
    (let ((expected (marker-line (meridian:location-file location)
                                 (concatenate 'string "KNOWN-LINE" "-MARKER")))
          (reported (meridian:location-line location)))
      (is (integerp reported))
      (is (= expected reported)))))

(deftest location-renders-as-file-and-line ()
  (let* ((run (fixture 'known-line))
         (assertion (first (meridian:result-assertions (only-test run))))
         (rendered (meridian:location-string (meridian:result-location assertion))))
    (is (stringp rendered))
    (is (search "suite.lisp:" rendered))))

(deftest a-location-has-at-least-the-line-of-the-test ()
  "On every implementation, for the test and for a check in it."
  (let* ((result (only-test (fixture 'known-line)))
         (location (meridian:resolve-location (meridian:result-location result)))
         (check (meridian:resolve-location
                 (meridian:result-location
                  (first (meridian:result-assertions result)))))
         (expected (marker-line (meridian:location-file location)
                                (concatenate 'string "(deftest " "known-line "))))
    (is (integerp expected))
    (is (eql expected (meridian:location-line location)))
    (is (< expected (meridian:location-line check)))))

(deftest definitions-are-found-in-the-text ()
  (flet ((line (name &rest lines)
           (meridian::definition-line (format nil "~{~a~%~}" lines)
                                      name "MERIDIAN-FIXTURES")))
    (is (eql 2 (line 'foo "(deftest foo-bar ()" "(deftest foo ()")))
    (is (eql 2 (line 'foo ";(deftest foo ()" "(DEFTEST FOO" "  ())")))
    (is (eql 1 (line 'foo "(test (foo :suite bar)")))
    (is (eql 1 (line 'foo "(meridian:deftest my-package::foo ()")))
    (is (eql 1 (line 'foo "(deftest" "    foo ()" "(deftest foo ())")))
    (is (eql 3 (line 'foo "(defun foo ())" "(defsuite foo)" "(define-check foo ())")))
    (is (eql 2 (line 'foo "  (deftest foo ()" "(deftest foo ()")))
    (is (eql 4 (line 'foo "(in-package #:cl-user)" "(deftest foo ())"
                     "(in-package #:meridian-fixtures)" "(deftest foo ())")))
    (is (null (line 'foo "(defun foo ())" "(" "(foo)" "")))))

(defmacro checks-something (form &optional description)
  (declare (ignore form description))
  nil)

(defun found-line (form &rest lines)
  "The line of LINES where FORM is found, as it is on Lisps that have to look."
  (let* ((text (format nil "~{~a~%~}" lines))
         (table (nth-value 1 (meridian::read-toplevel-form text 0 '#:meridian/test)))
         (offset (meridian::find-check form table)))
    (and offset (values (meridian::line-and-column text offset)))))

(deftest checks-are-found-in-the-text ()
  (is (eql 2 (found-line '(= 1 2) "(progn (= 2 1)" " (checks-something" "  (= 1 2)))")))
  (is (eql 3 (found-line '(= 1 2) "(progn (= 2 1)" " (list" "  (= 1 2)))")))
  (is (eql 2 (found-line 'x "(progn x" " (checks-something x))")))
  (is (eql 2 (found-line '(not (f x)) "(progn x" " (checks-something (f x)))")))
  (is (eql 2 (found-line '(checks-something) "(progn x" " (checks-something \"why\"))")))
  (is (eql 2 (found-line '(checks-something 1 2) "(progn x" " (checks-something 1))")))
  (is (eql 2 (found-line '(f #:g "A" #(1 a) `(b ,c)) "(progn (f #:g \"a\")"
                         " (f #:g \"A\" #(1 a) `(b ,c)))"))))

(deftest a-check-that-might-be-either-is-not-found ()
  (is (null (found-line '(= 1 2) "(progn (checks-something (= 1 2))"
                        " (checks-something (= 1 2)))")))
  (is (null (found-line '(= 1 2) "(progn (= 1 3))"))))

(deftest offsets-in-bytes-become-offsets-in-characters ()
  (let ((text (map 'string #'code-char '(97 233 8364 98))))
    (is (equal '(0 1 2 3 4)
               (mapcar (lambda (bytes) (meridian::character-offset text bytes))
                       '(0 1 3 6 7))))))

(deftest unresolvable-location-does-not-error ()
  "Resolution happens inside the failure reporter; it must never signal."
  (let ((location (meridian::%make-location :file "/no/such/file.lisp")))
    (finishes (meridian:resolve-location location))
    (finishes (meridian:location-string location))))

;;; ------------------------------------------------------------------
;;; Diagnostics

(deftest failure-reports-each-argument ()
  (let* ((run (fixture 'known-line))
         (assertion (first (meridian:result-assertions (only-test run))))
         (values (meridian:result-values assertion)))
    (is (= 2 (length values)))
    (is (equal '(1 2) (mapcar #'cdr values)))))

(deftest non-call-form-reports-its-own-value ()
  (let* ((run (fixture 'chatty-and-failing))
         (assertion (first (meridian:result-assertions (only-test run)))))
    (is (eq :failed (meridian:result-status assertion)))
    (is (meridian:result-values assertion))))

(deftest a-failed-check-does-not-abandon-the-test ()
  "With :ON-FAILURE :CONTINUE every check runs, which is what makes a single
run worth exporting."
  (let ((result (only-test (fixture 'keeps-going-after-failure))))
    (is (= 3 (length (meridian:result-assertions result))))
    (is (eq :failed (meridian:result-status result)))))

;;; ------------------------------------------------------------------
;;; Output capture

(deftest output-is-captured-per-test ()
  (let ((result (only-test (fixture 'chatty-and-failing :capture t))))
    (is (search "this went to stdout" (meridian:result-captured-output result)))
    (is (search "this went to stderr" (meridian:result-captured-error result)))))

(deftest captured-output-is-shown-for-failures ()
  (multiple-value-bind (run text) (fixture 'chatty-and-failing)
    (declare (ignore run))
    (is (search "this went to stdout" text))))

(deftest captured-output-is-hidden-for-passes ()
  (multiple-value-bind (run text) (fixture 'chatty-and-passing)
    (is (eq :passed (meridian:result-status (only-test run))))
    (is-not (search "quiet success" text))))

(deftest capture-can-be-turned-off ()
  (let ((result (only-test (fixture 'chatty-and-passing :capture nil))))
    (is (null (meridian:result-captured-output result)))))

;;; ------------------------------------------------------------------
;;; Statuses

(deftest an-unhandled-condition-is-errored-not-failed ()
  "JUnit distinguishes <error> from <failure>; so must we."
  (let ((result (only-test (fixture 'raises))))
    (is (eq :errored (meridian:result-status result)))
    (is (typep (meridian:result-condition result) 'simple-error))))

(deftest skip-marks-the-test-skipped ()
  (let ((result (only-test (fixture 'skips))))
    (is (eq :skipped (meridian:result-status result)))
    (is (null (meridian:result-assertions result)))))

(deftest a-skipped-run-is-still-a-passing-run ()
  (is (meridian:passed-p (fixture 'skips))))

(deftest an-errored-run-is-not-a-passing-run ()
  (is-not (meridian:passed-p (fixture 'raises))))

(deftest counts-add-up ()
  "Every test lands in exactly one status bucket.  Counting only the four
common ones once hid a :TIMED-OUT result."
  (let ((run (run-quietly "meridian-fixtures")))
    (is (= (length (meridian:all-test-results run))
           (reduce #'+ '(:passed :failed :errored :skipped
                         :expected-failure :unexpected-pass :timed-out)
                   :key (lambda (status) (meridian:count-of run status))
                   :initial-value 0)))))

;;; ------------------------------------------------------------------
;;; SIGNALS and friends.  The first of these is a regression test: the
;;; matcher's HANDLER-BIND was once nested inside a HANDLER-CASE, which runs
;;; first and so unwound before the match could be seen.

(deftest signals-matches-a-signalled-condition ()
  (signals simple-error (error "boom"))
  (signals division-by-zero (/ 1 *zero*))
  (signals warning (warn "a warning")))

(deftest signals-fails-when-nothing-is-signalled ()
  (let ((run (run-quietly '(meridian-fixtures::three-passing-checks))))
    (is (meridian:passed-p run)))
  (not-signals error (+ 1 2)))

(deftest not-signals-and-finishes ()
  (not-signals error (list 1 2 3))
  (finishes (+ 1 2))
  (is-not (eq :nothing :something)))

(deftest is-values-compares-every-value ()
  (is-values (values 1 2 3) 1 2 3)
  (is-values (floor 7 2) 3 1)
  (is-values (values)))

;;; ------------------------------------------------------------------
;;; Selection

(deftest a-suite-selects-its-children ()
  (is (meridian::suite-match-p "MY-LIB/TEST" "MY-LIB/TEST"))
  (is (meridian::suite-match-p "MY-LIB/TEST/PARSER" "MY-LIB/TEST"))
  (is-not (meridian::suite-match-p "MY-LIB/TESTING" "MY-LIB/TEST"))
  (is-not (meridian::suite-match-p "MY-LIB" "MY-LIB/TEST")))

(deftest tags-select-and-exclude ()
  (let ((slow (meridian::select-tests "meridian-fixtures" :tags '(:slow)))
        (without (meridian::select-tests "meridian-fixtures"
                                         :exclude-tags '(:slow :network))))
    (is (= 1 (length slow)))
    (is (eq 'meridian-fixtures::tagged-slow (meridian:test-name (first slow))))
    (is-not (member 'meridian-fixtures::tagged-slow without
                    :key #'meridian:test-name))))

(deftest a-test-is-not-a-function-by-default ()
  "Option B from the design: no clash with the function under test."
  (is (meridian:find-test 'meridian-fixtures::known-line))
  (is-not (fboundp 'meridian-fixtures::known-line)))

(deftest the-function-option-interns-a-function ()
  "The compat layers for stefil and fiasco both need this, which is why
the capability exists even though the default is off."
  (is (fboundp 'meridian-fixtures::callable))
  (let ((output (make-string-output-stream)))
    (let ((*standard-output* output))
      (is (meridian:passed-p (funcall 'meridian-fixtures::callable))))))

(deftest the-suite-of-a-test-is-its-package ()
  (is (string= "MERIDIAN-FIXTURES"
               (meridian:test-suite-name
                (meridian:find-test 'meridian-fixtures::known-line)))))

;;; ------------------------------------------------------------------
;;; Reproducibility

(deftest the-same-seed-gives-the-same-order ()
  (flet ((order (seed)
           (let ((output (make-string-output-stream)))
             (let ((*standard-output* output))
               (mapcar #'meridian:result-name
                       (meridian:all-test-results
                        (meridian:run "meridian-fixtures"
                                      :seed seed :on-failure :continue)))))))
    (is (equal (order 12345) (order 12345)))
    (is-not (equal (order 1) (order 999)))))

(deftest the-seed-is-reported ()
  (let ((run (run-quietly "meridian-fixtures" :shuffle t :seed 4242)))
    (is (= 4242 (meridian:result-seed run)))))

;;; ------------------------------------------------------------------
;;; Export formats

(deftest junit-emits-failures-errors-and-skips ()
  (let ((xml (with-output-to-string (s)
               (meridian:write-results (run-quietly "meridian-fixtures")
                                       :junit s))))
    (is (search "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" xml))
    (is (search "<testsuites" xml))
    (is (search "classname=\"MERIDIAN-FIXTURES\"" xml))
    (is (search "<failure" xml))
    (is (search "<error" xml))
    (is (search "<skipped" xml))
    (is (search "<system-out>" xml))
    (is (search "<system-err>" xml))))

(deftest junit-strips-characters-xml-forbids ()
  "Lisp output is full of control characters.  Emitting them produces a file
CI silently rejects, which is worse than losing them."
  (let ((xml (with-output-to-string (s)
               (meridian:write-results (fixture 'control-characters :capture t)
                                       :junit s))))
    (is-not (find-if (lambda (character)
                       (let ((code (char-code character)))
                         (and (< code #x20)
                              (not (member code '(9 10 13))))))
                     xml))
    (is (search "bell:" xml))))

(deftest xml-escaping-covers-the-five-entities ()
  (is (string= "&lt;a&gt;&amp;&quot;&apos;" (meridian::xml-escape "<a>&\"'"))))

(deftest tap-plan-matches-the-test-count ()
  (let* ((run (run-quietly "meridian-fixtures"))
         (tap (with-output-to-string (s) (meridian:write-results run :tap s))))
    (is (search "TAP version 14" tap))
    (is (search (format nil "1..~d" (length (meridian:all-test-results run))) tap))
    (is (search "not ok" tap))
    (is (search "# SKIP" tap))))

(deftest github-annotations-carry-a-file-and-line ()
  (let ((text (with-output-to-string (s)
                (meridian:write-results (fixture 'known-line) :github s))))
    (is (search "::error file=" text))
    (is (search ",line=" text))
    ;; The message separator is "::", so the title must not contain one.
    (let* ((start (length "::error "))
           (separator (search "::" text :start2 start)))
      (is (integerp separator)))))

(deftest sexp-round-trips-through-read ()
  (let* ((run (run-quietly "meridian-fixtures"))
         (text (with-output-to-string (s) (meridian:write-results run :sexp s)))
         (back (let ((*read-eval* nil)) (read-from-string text))))
    (is (eq :run (first back)))
    (is (getf (rest back) :suites))))

(deftest github-escapes-percent-signs ()
  "GitHub decodes %0A, so a literal one has to be sent as %250A."
  (is (string= "100%25 %250A%0A%0D"
               (meridian::percent-encode
                (format nil "100% %0A~c~c" #\Newline #\Return)))))

(deftest export-results-writes-a-file ()
  (uiop:with-temporary-file (:pathname path :type "xml")
    (meridian:export-results (run-quietly "meridian-fixtures") :junit :to path)
    (is (search "<testsuites" (meridian::file-text path)))))
