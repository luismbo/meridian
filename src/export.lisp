;;;; export.lisp --- Exporters are pure functions of a finished result tree.
;;;; Adding a format requires no change to the runner or the reporters.

(in-package #:meridian)

(defgeneric write-results (run format stream)
  (:documentation "Write RUN to STREAM in FORMAT."))

(defun export-results (run format &key to)
  "Write RUN in FORMAT, to the file TO or to *STANDARD-OUTPUT*."
  (if to
      (with-open-file (stream to :direction :output :if-exists :supersede
                                 :if-does-not-exist :create
                                 :external-format *utf-8*)
        (write-results run format stream)
        (truename to))
      (write-results run format *standard-output*)))

;;; ------------------------------------------------------------------
;;; Shared helpers.

(defun xml-char-ok-p (code)
  "True for characters XML 1.0 actually permits."
  (or (= code 9) (= code 10) (= code 13)
      (<= #x20 code #xD7FF)
      (<= #xE000 code #xFFFD)
      (<= #x10000 code #x10FFFF)))

(defun xml-escape (object)
  "Escape OBJECT for XML, dropping characters no XML 1.0 parser will accept.
Lisp output is full of control characters; emitting them produces a file CI
silently rejects."
  (let ((string (princ-to-string (or object ""))))
    (with-output-to-string (out)
      (loop for character across string
            for code = (char-code character)
            do (cond ((not (xml-char-ok-p code)))     ; drop it
                     ((char= character #\&) (write-string "&amp;" out))
                     ((char= character #\<) (write-string "&lt;" out))
                     ((char= character #\>) (write-string "&gt;" out))
                     ((char= character #\") (write-string "&quot;" out))
                     ((char= character #\') (write-string "&apos;" out))
                     (t (write-char character out)))))))

(defun iso-8601 (universal-time)
  (if (null universal-time)
      ""
      (multiple-value-bind (second minute hour day month year)
          (decode-universal-time universal-time 0)
        (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ"
                year month day hour minute second))))

(defun failure-summary (assertion)
  "One line naming what went wrong, for formats with a message attribute."
  (format nil "~@[~a: ~]~a ~a~@[ at ~a~]"
          (result-description assertion)
          (printed-representation (result-form assertion))
          (if (eq (result-status assertion) :unexpected-pass)
              "passed unexpectedly"
              "was false")
          (location-string (result-location assertion))))

(defun failure-detail (test-result)
  "The multi-line body: the form, where it was, and the values.  Without those
of subtests."
  (with-output-to-string (out)
   (let ((*package* (suite-package (result-suite-name test-result))))
    (when (member (result-status test-result) '(:errored :timed-out))
       (format out "unhandled ~a~@[ at ~a~]:~%~a~%"
               (type-of (result-condition test-result))
               (location-string (result-location test-result))
               (result-condition-text test-result)))
    (dolist (assertion (result-assertions test-result))
      (when (bad-status-p (result-status assertion))
        (format out "~@[~a~%~]~a~@[ at ~a~]:~%    ~a~%"
                (result-description assertion)
                (assertion-heading assertion)
                (location-string (result-location assertion))
                (printed-representation (result-form assertion) :column 4))
        (print-text-table (result-printed-values assertion) out))))))

(defun failed-assertions (test-result)
  (remove-if-not (lambda (a) (bad-status-p (result-status a)))
                 (result-assertions test-result)))

;;; ------------------------------------------------------------------
;;; JUnit XML (Surefire dialect).  CLASSNAME is the suite, because that is
;;; what every CI interface groups by.

(defmethod write-results (run (format (eql :junit)) stream)
  (let ((tests (junit-cases (all-test-results run))))
    (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
    (format stream "<testsuites name=\"meridian\" tests=\"~d\" failures=\"~d\" ~
                    errors=\"~d\" skipped=\"~d\" time=\"~,3f\">~%"
            (length tests) (junit-count tests :failed :unexpected-pass)
            (junit-count tests :errored :timed-out)
            (junit-count tests :skipped) (result-duration run))
    (dolist (suite (result-suites run))
      (write-junit-suite suite stream))
    (format stream "</testsuites>~%")))

;;; Every subtest is a case of its own, since the format has no nesting that is
;;; widely supported.  So a test only fails there if something other than a
;;; subtest did, lest it be counted twice.

(defun junit-cases (tests)
  (mapcan #'with-subtests (copy-list tests)))

(defun junit-status (test)
  (let ((status (result-status test)))
    (if (and (bad-status-p status) (not (failed-itself-p test)))
        :passed
        status)))

(defun junit-count (tests &rest statuses)
  (count-if (lambda (test) (member (junit-status test) statuses)) tests))

(defun write-junit-suite (suite stream)
  (let ((tests (junit-cases (result-tests suite))))
    (format stream "  <testsuite name=\"~a\" tests=\"~d\" failures=\"~d\" ~
                    errors=\"~d\" skipped=\"~d\" time=\"~,3f\" timestamp=\"~a\">~%"
            (xml-escape (result-name suite))
            (length tests)
            (junit-count tests :failed :unexpected-pass)
            (junit-count tests :errored :timed-out)
            (junit-count tests :skipped)
            (result-duration suite)
            (iso-8601 (result-start-time suite)))
    (dolist (test tests)
      (write-junit-case test stream))
    (format stream "  </testsuite>~%")))

(defun write-junit-case (test stream)
  (let ((*package* (suite-package (result-suite-name test))))
   (format stream "    <testcase classname=\"~a\" name=\"~a\" time=\"~,3f\""
          (xml-escape (result-suite-name test))
          (xml-escape (format nil "~{~a~^ / ~}" (result-path test)))
          (result-duration test))
  (let ((status (junit-status test))
        (body (with-output-to-string (out)
                (write-string (failure-detail test) out)
                (print-backtrace test out nil))))
    (cond
      ((and (eq status :passed)
            (or (eq (result-status test) :passed)
                (not (or (result-captured-output test)
                         (result-captured-error test)))))
       (format stream "/>~%"))
      (t
       (format stream ">~%")
       (case status
         (:passed)
         ((:failed :unexpected-pass)
          (format stream "      <failure message=\"~a\" type=\"~a\">~a</failure>~%"
                  (xml-escape (failure-summary (first (failed-assertions test))))
                  (if (eq status :failed) "assertion-failed" "unexpected-pass")
                  (xml-escape body)))
         ((:errored :timed-out)
          (format stream "      <error message=\"~a\" type=\"~a\">~a</error>~%"
                  (xml-escape (result-condition-text test))
                  (xml-escape (type-of (result-condition test)))
                  (xml-escape body)))
         (:skipped
          (format stream "      <skipped message=\"~a\"/>~%"
                  (xml-escape (let ((c (result-condition test)))
                                (if c (skip-reason c) "")))))
         (:expected-failure
          (format stream "      <skipped message=\"expected failure\"/>~%"))
         (t (format stream "      <failure message=\"~a\"/>~%"
                    (xml-escape (string-downcase (symbol-name status))))))
       (when (result-captured-output test)
         (format stream "      <system-out>~a</system-out>~%"
                 (xml-escape (result-captured-output test))))
       (when (result-captured-error test)
         (format stream "      <system-err>~a</system-err>~%"
                 (xml-escape (result-captured-error test))))
       (format stream "    </testcase>~%"))))))

;;; ------------------------------------------------------------------
;;; TAP 14.

(defmethod write-results (run (format (eql :tap)) stream)
  (let ((tests (all-test-results run)))
    (format stream "TAP version 14~%1..~d~%" (length tests))
    (loop for test in tests
          for number from 1
          do (write-tap-test test number 0 stream))
    (format stream "# ~a: ~d passed, ~d failed, ~d errored, ~d skipped~%"
            (if (passed-p run) "pass" "fail")
            (count-of run :passed) (count-of run :failed)
            (count-of run :errored) (count-of run :skipped))))

(defun write-tap-test (test number depth stream)
  "Subtests come before their test, indented by four columns more."
  (let ((indent (make-string (* 4 depth) :initial-element #\Space))
        (subtests (result-subtests test)))
    (flet ((line (control &rest arguments)
             (format stream "~a~?~%" indent control arguments)))
      (when subtests
        (line "# Subtest: ~a" (tap-name test))
        (loop for subtest in subtests
              for number from 1
              do (write-tap-test subtest number (1+ depth) stream))
        (line "    1..~d" (length subtests)))
      (line "~a ~d - ~a~@[ # SKIP ~a~]"
            (if (bad-status-p (result-status test)) "not ok" "ok")
            number
            (tap-name test)
            (and (eq (result-status test) :skipped)
                 (let ((c (result-condition test)))
                   (if c (skip-reason c) "skipped"))))
      (when (failed-itself-p test)
        (line "  ---")
        (line "  severity: fail")
        (let ((assertion (first (failed-assertions test))))
          (line "  at: ~a" (or (location-string (result-location (or assertion test)))
                               "unknown")))
        (line "  detail: |")
        (dolist (text (split-lines (failure-detail test)))
          (line "    ~a" text))
        (line "  ...")))))

(defun tap-name (test)
  (if (typep test 'subtest-result)
      ;; A bare # could start a directive.
      (with-output-to-string (out)
        (loop for character across (result-name test)
              do (when (find character "#\\")
                   (write-char #\\ out))
                 (write-char character out)))
      (qualified-name test)))

(defun split-lines (string)
  (let ((lines '()) (start 0))
    (loop for position = (position #\Newline string :start start)
          do (push (subseq string start (or position (length string))) lines)
             (if position (setf start (1+ position)) (return)))
    (nreverse lines)))

;;; ------------------------------------------------------------------
;;; GitHub Actions annotations -- puts failures on the PR diff itself.

(defmethod write-results (run (format (eql :github)) stream)
  (dolist (test (mapcan #'with-subtests (all-test-results run)))
    (when (failed-itself-p test)
      (let* ((assertion (first (failed-assertions test)))
             (location (resolve-location (if assertion
                                             (result-location assertion)
                                             (result-location test)))))
        (format stream "::error~@[ file=~a~]~@[,line=~d~]~@[,col=~d~],title=~a::~a~%"
                (and location (location-file location)
                     (shorten-path (location-file location)))
                (and location (location-line location))
                (and location (location-column location))
                (percent-encode (annotation-title test))
                (percent-encode (failure-detail test)))))))

(defun annotation-title (test)
  "GitHub parses ::error <props>::<message>, and properties are
comma-separated -- so a title may contain neither a colon pair nor a comma."
  (substitute #\Space #\,
              (format nil "meridian ~a.~a"
                      (substitute #\. #\: (princ-to-string (result-suite-name test)))
                      (substitute #\. #\: (format nil "~{~a~^ / ~}"
                                                    (result-path test))))))

(defun percent-encode (string)
  "GitHub's annotation syntax is line-oriented, so newlines must be escaped --
and so must the percent sign that introduces an escape."
  (with-output-to-string (out)
    (loop for character across string
          do (case character
               (#\% (write-string "%25" out))
               (#\Newline (write-string "%0A" out))
               (#\Return (write-string "%0D" out))
               (t (write-char character out))))))

;;; ------------------------------------------------------------------
;;; S-expressions -- the tree, for your own tooling.  Names, forms and values
;;; are strings, so that READ works without the packages, and whatever the
;;; values are.

(defmethod write-results (run (format (eql :sexp)) stream)
  (let ((sexp (result-sexp run)))
    (with-standard-io-syntax
      (let ((*print-readably* nil)
            (*print-pretty* t))
        (prin1 sexp stream)
        (terpri stream)))))

(defgeneric result-sexp (result))

(defmethod result-sexp ((run run-result))
  (list :run :status (result-status run)
             :seed (result-seed run)
             :duration (result-duration run)
             :started (iso-8601 (result-start-time run))
             :suites (mapcar #'result-sexp (result-suites run))))

(defmethod result-sexp ((suite suite-result))
  (list :suite :name (result-name suite)
               :status (result-status suite)
               :duration (result-duration suite)
               :tests (mapcar #'result-sexp (result-tests suite))))

(defmethod result-sexp ((test test-result))
  (let ((*package* (suite-package (result-suite-name test))))
    (list* (if (typep test 'subtest-result) :subtest :test) :name (if (stringp (result-name test))
                         (result-name test)
                         (printed-representation (result-name test)))
                 :status (result-status test)
                 :duration (result-duration test)
                 (append
                  (when (result-captured-output test)
                    (list :stdout (result-captured-output test)))
                  (when (result-captured-error test)
                    (list :stderr (result-captured-error test)))
                  (when (result-condition test)
                    (list :condition (result-condition-text test)))
                  (when (result-backtrace test)
                    (list :backtrace (result-backtrace test)))
                  (list :checks (mapcar #'result-sexp (result-assertions test)))
                  (when (result-subtests test)
                    (list :subtests (mapcar #'result-sexp (result-subtests test))))))))

(defmethod result-sexp ((assertion assertion-result))
  (let ((location (resolve-location (result-location assertion))))
    (list :check :status (result-status assertion)
                 :form (printed-representation (result-form assertion))
                 :file (and location (location-file location)
                            (namestring (location-file location)))
                 :line (and location (location-line location))
                 :column (and location (location-column location))
                 ;; Those of a check that passed may have changed since.
                 :values (unless (eq (result-status assertion) :passed)
                           (result-printed-values assertion)))))
