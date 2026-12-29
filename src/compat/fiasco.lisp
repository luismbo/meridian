;;;; compat/fiasco.lisp --- Fiasco's surface, on meridian.
;;;;
;;;; Fiasco's model -- package-as-suite, optional debugger, failures as
;;;; conditions -- is meridian's own, so this layer is mostly re-exports.
;;;;
;;;; Not covered: the test-run object protocol (*TEST-RESULT-HISTORY*,
;;;; EXTRACT-TEST-RUN-STATISTICS returns a plist rather than values),
;;;; *WARN-ABOUT-TEST-REDEFINITIONS*, *IGNORE-PACKAGE-SUITE-MISMATCH*,
;;;; and nested child-test results (a test called from a test records its
;;;; checks against the caller).

(defpackage #:fiasco
  (:use #:cl)
  (:export #:find-test #:deftest #:is #:signals #:not-signals
           #:skip #:skip-unless #:finishes #:with-expected-failures
           #:root-suite #:defsuite #:defsuite*
           #:without-debugging #:without-test-progress-printing
           #:funcall-test-with-feedback-message
           #:run-failed-tests #:extract-test-run-statistics
           #:*test-result-history* #:*last-test-result*
           #:*print-test-run-progress*
           #:*debug-on-unexpected-error* #:*debug-on-assertion-failure*
           #:all-tests #:define-test-package #:run-tests #:run-package-tests
           #:describe-failed-tests #:run-suite-tests))

(in-package #:fiasco)

(defvar root-suite nil "The root of the explicit suite hierarchy.")
(defvar *test-result-history* '())
(defvar *print-test-run-progress* t)
(defvar *debug-on-unexpected-error* nil)
(defvar *debug-on-assertion-failure* nil)

(defmacro deftest (name args &body body)
  (meridian-compat:expand-deftest name args body '#:fiasco))

(defmacro define-test-package (name &body package-options)
  (meridian-compat:expand-define-test-package name package-options '#:fiasco))

(defmacro defsuite (name-spec &optional args &body body)
  (declare (ignore args body))
  (multiple-value-bind (name options) (meridian-compat:parse-name-with-args name-spec)
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (meridian-compat:register-suite ',name ',(getf options :in)))
       ',name)))

(defmacro defsuite* (name-spec &optional args &body body)
  `(progn
     (defsuite ,name-spec ,args ,@body)
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setf meridian:*suite*
             (meridian-compat:suite-path-of
              ',(meridian-compat:parse-name-with-args name-spec))))))

;;; Assertions

(defmacro is (form &optional (message nil) &rest message-arguments)
  `(meridian:is ,form ,message ,@message-arguments))

(defmacro signals (what &body body)     `(meridian:signals ,what ,@body))
(defmacro not-signals (what &body body) `(meridian:not-signals ,what ,@body))
(defmacro finishes (&body body)         `(meridian:finishes ,@body))

(defun skip () (meridian:skip "skipped"))
(defmacro skip-unless (condition) `(unless ,condition (skip)))

(defmacro with-expected-failures (&body body)
  `(meridian:call-with-expected-failures (lambda () ,@body) :strict nil))

;;; Running

(defun find-test (name &key (otherwise :error))
  (or (meridian:find-test name)
      (when (eq otherwise :error)
        (error "There is no test named ~s." name))))

(defun all-tests () (meridian:all-tests))

(defun %on-failure ()
  (if (or *debug-on-assertion-failure* *debug-on-unexpected-error*)
      :debug
      :continue))

(defun %reporter () (if *print-test-run-progress* :dots :quiet))

(defun %run (designator)
  (let ((run (meridian:run (meridian-compat:run-designator designator)
                           :on-failure (%on-failure)
                           :reporter (%reporter))))
    (push run *test-result-history*)
    (meridian-compat:note-result run)))

(defun run-tests (testable &key &allow-other-keys) (%run testable))

(defun run-package-tests (&key (package *package*) &allow-other-keys)
  (%run (if (packagep package) package (find-package package))))

(defun run-suite-tests (suite-designator &key &allow-other-keys)
  (%run (meridian-compat:suite-path-of suite-designator)))

(defun run-failed-tests (&key &allow-other-keys)
  (let ((names (meridian-compat:failed-test-names)))
    (if (null names)
        (progn (format t "~&Nothing failed in the last run.~%") nil)
        (%run names))))

(defun funcall-test-with-feedback-message (test &rest arguments)
  (declare (ignore arguments))
  (%run (list (if (typep test 'meridian:test) (meridian:test-name test) test))))

(defun describe-failed-tests (&key (result meridian-compat:*last-result*)
                                   (stream *standard-output*))
  (meridian-compat:describe-failures result (if (eq stream t) *standard-output* stream)))

(defun extract-test-run-statistics (&optional (result meridian-compat:*last-result*))
  (meridian-compat:statistics result))

(defmacro without-debugging (&body body)
  `(let ((*debug-on-assertion-failure* nil)
         (*debug-on-unexpected-error* nil)
         (meridian:*on-failure* :continue))
     ,@body))

(defmacro without-test-progress-printing (&body body)
  `(let ((*print-test-run-progress* nil)
         (meridian:*reporter* :quiet))
     ,@body))

(define-symbol-macro *last-test-result* meridian-compat:*last-result*)
