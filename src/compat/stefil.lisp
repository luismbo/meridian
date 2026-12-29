;;;; compat/stefil.lisp --- Stefil's surface, on meridian.
;;;;
;;;; Stefil is fiasco's ancestor; the differences this layer has to carry are
;;;; IN-SUITE / IN-ROOT-SUITE (an explicit, non-package hierarchy) and the
;;;; DEFIXTURE / WITH-FIXTURE pair, which are purely syntactic in stefil and
;;;; so are implemented here rather than waiting on meridian's own composable
;;;; fixtures.
;;;;
;;;; Not covered: WITH-CAPTURED-LEXICAL-ENVIRONMENT, RUN-CHILD-TESTS,
;;;; *DISPLAY-ALL-SLOTS-IN-INSPECTOR*, and nested child-test results.

(defpackage #:stefil
  (:use #:cl)
  (:export #:find-test #:deftest #:is #:signals #:not-signals #:finishes
           #:with-expected-failures #:with-expected-failures*
           #:in-suite #:in-root-suite #:root-suite #:defsuite #:defsuite*
           #:defixture #:with-fixture #:with-fixtures #:-body-
           #:runs-without-failure? #:without-debugging
           #:without-test-progress-printing
           #:funcall-test-with-feedback-message
           #:run-failed-tests #:extract-test-run-statistics
           #:*test-result-history* #:*last-test-result*
           #:*print-test-run-progress*
           #:*debug-on-unexpected-error* #:*debug-on-assertion-failure*
           #:all-tests #:define-test-package #:run-package-tests
           #:describe-failed-tests #:run-suite-tests))

(in-package #:stefil)

(defvar root-suite nil)
(defvar *test-result-history* '())
(defvar *print-test-run-progress* t)
(defvar *debug-on-unexpected-error* nil)
(defvar *debug-on-assertion-failure* nil)

(defmacro deftest (name args &body body)
  (meridian-compat:expand-deftest name args body '#:stefil))

(defmacro define-test-package (name &body package-options)
  (meridian-compat:expand-define-test-package name package-options '#:stefil))

(defmacro defsuite (name-spec &optional args &body body)
  (declare (ignore args body))
  (multiple-value-bind (name options) (meridian-compat:parse-name-with-args name-spec)
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (meridian-compat:register-suite ',name ',(getf options :in)))
       ',name)))

(defmacro in-suite (name)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf meridian:*suite* (meridian-compat:suite-path-of ',name))))

(defmacro in-root-suite ()
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf meridian:*suite* nil)))

(defmacro defsuite* (name-spec &optional args &body body)
  (multiple-value-bind (name options) (meridian-compat:parse-name-with-args name-spec)
    (declare (ignore options))
    `(progn
       (defsuite ,name-spec ,args ,@body)
       (in-suite ,name))))

;;; Assertions

(defmacro is (form &optional (message nil) &rest message-arguments)
  `(meridian:is ,form ,message ,@message-arguments))

(defmacro signals (what &body body)     `(meridian:signals ,what ,@body))
(defmacro not-signals (what &body body) `(meridian:not-signals ,what ,@body))
(defmacro finishes (&body body)         `(meridian:finishes ,@body))

(defmacro with-expected-failures (&body body)
  `(meridian:call-with-expected-failures (lambda () ,@body) :strict nil))

(defmacro with-expected-failures* (condition &body body)
  `(if ,condition
       (meridian:call-with-expected-failures (lambda () ,@body) :strict nil)
       (progn ,@body)))

;;; Fixtures.  Stefil's are syntactic: the fixture body names where the test
;;; body goes with -BODY-.

(defvar *fixtures* (make-hash-table :test 'eq))

(defmacro defixture (name &body body)
  "Define a fixture whose body calls (-BODY-) where the test body belongs."
  `(progn
     (setf (gethash ',name *fixtures*)
           (lambda (-body-thunk-)
             (macrolet ((-body- () '(funcall -body-thunk-)))
               ,@body)))
     ',name))

(defmacro with-fixture (name &body body)
  `(funcall (or (gethash ',name *fixtures*)
                (error "There is no fixture named ~s." ',name))
            (lambda () ,@body)))

(defmacro with-fixtures (fixtures &body body)
  (if (null fixtures)
      `(progn ,@body)
      `(with-fixture ,(first fixtures)
         (with-fixtures ,(rest fixtures) ,@body))))

;;; Running

(defun find-test (name &key (otherwise :error))
  (or (meridian:find-test name)
      (when (eq otherwise :error)
        (error "There is no test named ~s." name))))

(defun all-tests () (meridian:all-tests))

(defun %on-failure ()
  (if (or *debug-on-assertion-failure* *debug-on-unexpected-error*) :debug :continue))

(defun %run (designator)
  (let ((run (meridian:run (meridian-compat:run-designator designator)
                           :on-failure (%on-failure)
                           :reporter (if *print-test-run-progress* :dots :quiet))))
    (push run *test-result-history*)
    (meridian-compat:note-result run)))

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

(defun runs-without-failure? (name)
  (meridian:passed-p (%run (list name))))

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
