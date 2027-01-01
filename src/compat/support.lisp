;;;; compat/support.lisp --- Runtime shared by the compatibility layers.
;;;;
;;;; Stefil, fiasco and 5am all have an *explicit* suite hierarchy, where
;;;; meridian's own is package-as-suite.  They are reconciled here by naming
;;;; an explicit suite with the slash-separated path to its root, which
;;;; MERIDIAN::SUITE-MATCH-P already treats as a hierarchy -- so no second
;;;; hierarchy mechanism enters the core.

(defpackage #:meridian-compat
  (:use #:cl)
  (:export #:lambda-list-runnable-p #:parse-name-with-args
           #:register-suite #:suite-path-of #:expand-define-test-package
           #:expand-deftest
           #:*last-result* #:note-result #:statistics #:describe-failures
           #:failed-test-names #:run-designator
           #:not-run #:outcome #:run-one-at-a-time))

(in-package #:meridian-compat)

(defun lambda-list-runnable-p (lambda-list)
  "True when LAMBDA-LIST can be called with no arguments.  A test with
required parameters is callable by hand but cannot be run by the runner, so
it is defined as a function and left unregistered."
  (null (loop for item in lambda-list
              until (member item '(&optional &rest &key &aux &allow-other-keys))
              collect item)))

(defun parse-name-with-args (spec)
  "SPEC is NAME or (NAME . options-plist).  Returns (values name plist)."
  (if (consp spec)
      (values (first spec) (rest spec))
      (values spec '())))

;;; ------------------------------------------------------------------
;;; Explicit suites, as slash-separated names.

(defvar *suite-paths* (make-hash-table :test 'eq)
  "Suite name symbol -> its full slash-separated path, or NIL for the root.")

(defun suite-path-of (name)
  (cond ((null name) nil)
        ((stringp name) name)
        ((packagep name) (package-name name))
        ;; Every one of these frameworks spells its hierarchy root
        ;; ROOT-SUITE, and the root contributes no path component.
        ((string-equal (string name) "ROOT-SUITE") nil)
        (t (multiple-value-bind (path presentp) (gethash name *suite-paths*)
             (if presentp path (string-upcase (string name)))))))

(defun register-suite (name parent)
  (let ((parent-path (suite-path-of parent)))
    (setf (gethash name *suite-paths*)
          (if parent-path
              (concatenate 'string parent-path "/" (string-upcase (string name)))
              (string-upcase (string name))))))

;;; ------------------------------------------------------------------
;;; Expansions.

(defvar *entering* nil
  "The name of the test that the runner is about to call.")

(defun lambda-list-variables (lambda-list)
  "The variables that LAMBDA-LIST binds, but for &AUX."
  (loop for item in lambda-list
        until (eq item '&aux)
        unless (member item lambda-list-keywords)
          collect (let ((variable (if (consp item) (first item) item)))
                    ;; &KEY allows ((:keyword variable) default).
                    (if (consp variable) (second variable) variable))))

(defun nested-label (name arguments)
  (if arguments (cons name arguments) name))

(defun expand-deftest (name-spec args body framework)
  "The stefil/fiasco DEFTEST: a test is also an ordinary function.  Called from
another test, it is a subtest of that."
  (declare (ignore framework))
  (multiple-value-bind (name options) (parse-name-with-args name-spec)
    (let ((suite (getf options :in))
          (runnable (lambda-list-runnable-p args)))
      `(progn
         (defun ,name ,args
           (flet ((,name () ,@body))
             (cond ((eq *entering* ',name)
                    (let ((*entering* nil)) (,name)))
                   ((meridian:current-test-result)
                    (meridian:subtest (nested-label
                                       ',name (list ,@(lambda-list-variables args)))
                      (,name)))
                   (t
                    ;; Calling the function outside a run starts one, which is
                    ;; how stefil behaves at the REPL.
                    ,(if runnable
                         `(meridian:run (list ',name))
                         `(,name))))))
         ,@(when runnable
             `((meridian:register-test
                ',name
                :function (lambda () (let ((*entering* ',name)) (,name)))
                :suite (or ,(when suite `(suite-path-of ',suite)) meridian:*suite*)
                :location (meridian:here))))
         ',name))))

(defun expand-define-test-package (name-spec package-options framework)
  "DEFINE-TEST-PACKAGE: a package that uses CL and the framework.  Since a
suite *is* a package in meridian, nothing else is needed."
  (let* ((name (parse-name-with-args name-spec))
         (options (copy-list package-options))
         (use (find :use options :key (lambda (option) (and (consp option) (first option))))))
    (if use
        (setf options (substitute (list* :use '#:common-lisp framework (rest use))
                                  use options))
        (setf options (cons (list :use '#:common-lisp framework) options)))
    `(progn
       (defpackage ,name ,@options)
       ',name)))

;;; ------------------------------------------------------------------
;;; Tests that depend on others.

(define-condition not-run (meridian:test-skip) ()
  (:documentation "A test is skipped before any of it has run."))

(defun not-run (control &rest arguments)
  (error 'not-run :reason (apply #'format nil control arguments)))

(defun outcome (result)
  "What RESULT means to those that depend on it: :PASSED, :FAILED, :SKIPPED, or
:UNKNOWN if there is none.  A test that ran and called SKIP has passed."
  (cond ((null result) :unknown)
        ((not (meridian:passed-p result)) :failed)
        ((and (eq (meridian:result-status result) :skipped)
              (or (not (typep result 'meridian:test-result))
                  (typep (meridian:result-condition result) 'not-run)))
         :skipped)
        (t :passed)))

(meridian:define-fixture one-at-a-time ()
  (let ((meridian:*parallel-map* nil))
    (meridian:call-next)))

(defun run-one-at-a-time (suite)
  "Keep :JOBS from running the tests of SUITE at once."
  (pushnew 'one-at-a-time (meridian:suite-once-fixtures suite)))

;;; ------------------------------------------------------------------
;;; Result bookkeeping, for *LAST-TEST-RESULT* and friends.

(defvar *last-result* nil)

(defun note-result (run)
  (setf *last-result* run)
  run)

(defun failed-test-names (&optional (run *last-result*))
  (when run
    (loop for result in (meridian:all-test-results run)
          unless (meridian:passed-p result)
            collect (meridian:result-name result))))

(defun statistics (&optional (run *last-result*))
  (if (null run)
      '()
      (let ((tests (meridian:all-test-results run)))
        (list :test-count (length tests)
              :passed-count (meridian:count-of run :passed)
              :failure-count (+ (meridian:count-of run :failed)
                                (meridian:count-of run :errored))
              :assertion-count
              (reduce #'+ tests
                      :key #'meridian:check-count)
              :expected-failure-count (meridian:count-of run :expected-failure)
              :skip-count (meridian:count-of run :skipped)
              :duration (meridian:result-duration run)))))

(defun describe-failures (&optional (run *last-result*) (stream *standard-output*))
  (cond ((null run) (format stream "~&No test run to describe.~%"))
        ((meridian:passed-p run) (format stream "~&Nothing failed.~%"))
        (t (dolist (result (meridian:all-test-results run))
             (unless (meridian:passed-p result)
               (meridian:print-failure-detail result stream)))))
  (values))

(defun run-designator (designator)
  "Accept a package, a suite symbol, a test name, a list, or NIL."
  (typecase designator
    (null nil)
    (package (package-name designator))
    (string designator)
    (cons designator)
    (symbol (if (meridian:find-test designator)
                designator
                (suite-path-of designator)))
    (t designator)))
