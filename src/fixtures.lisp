;;;; fixtures.lisp --- Composable fixtures.
;;;;
;;;; A fixture is one thing: a function wrapped around the rest of the run.
;;;; That single concept covers setup, teardown and dynamic binding, and it
;;;; composes by nesting -- which is why a fixture list can be built at run
;;;; time, concatenated, or inherited from a suite.
;;;;
;;;; A fixture talks to its test by binding special variables.  That is the
;;;; deliberate trade: 5am's macro-inlined fixtures can share *lexical*
;;;; bindings but cannot compose a list computed at run time, and composition
;;;; is what the survey rates parachute and lisp-unit2 highest for.

(in-package #:meridian)

(defvar *fixtures* (make-hash-table :test 'eq))

(defclass fixture ()
  ((name          :initarg :name          :reader fixture-name)
   (function      :initarg :function      :reader fixture-function)
   (documentation :initarg :documentation :initform nil
                  :reader fixture-documentation)))

(defmethod print-object ((fixture fixture) stream)
  (print-unreadable-object (fixture stream :type t)
    (princ (fixture-name fixture) stream)))

(defun find-fixture (name &optional errorp)
  (or (gethash name *fixtures*)
      (when errorp (error "There is no fixture named ~s." name))))

(defun remove-fixture (name) (remhash name *fixtures*))

(defmacro define-fixture (name lambda-list &body body)
  "Define a fixture named NAME.

BODY must call (CALL-NEXT) exactly once, where the remaining fixtures and
then the test body run.  Anything before it is setup, anything after is
teardown, and UNWIND-PROTECT around it is how teardown survives a failure:

  (define-fixture temp-db ()
    (let ((*db* (make-temp-db)))
      (unwind-protect (call-next) (drop-db *db*))))

A fixture passes values to its test by binding a special variable."
  (let* ((documentation (and (stringp (first body)) (rest body) (first body)))
         (next (gensym "NEXT")))
    `(progn
       (setf (gethash ',name *fixtures*)
             (make-instance 'fixture
                            :name ',name
                            :documentation ,documentation
                            :function
                            (lambda (,next ,@lambda-list)
                              (flet ((call-next () (funcall ,next)))
                                (declare (ignorable #'call-next))
                                ,@body))))
       ',name)))

;;; ------------------------------------------------------------------
;;; A spec is NAME or (NAME . arguments).

(defun fixture-spec-name (spec) (if (consp spec) (first spec) spec))
(defun fixture-spec-arguments (spec) (if (consp spec) (rest spec) '()))

(defun call-with-fixtures (specs thunk)
  "Run THUNK inside SPECS, the first of them outermost.
Each spec is NAME or (NAME . already-evaluated-arguments)."
  (if (null specs)
      (funcall thunk)
      (let ((fixture (find-fixture (fixture-spec-name (first specs)) t)))
        (apply (fixture-function fixture)
               (lambda () (call-with-fixtures (rest specs) thunk))
               (fixture-spec-arguments (first specs))))))

(defun expand-fixture-spec (spec)
  "Build a form producing a spec whose arguments are evaluated at run time."
  (if (consp spec)
      `(list ',(first spec) ,@(rest spec))
      `(list ',spec)))

(defmacro with-fixtures (specs &body body)
  "Run BODY inside SPECS, the first outermost.
Each spec is NAME or (NAME argument...), and the arguments are evaluated."
  `(call-with-fixtures (list ,@(mapcar #'expand-fixture-spec specs))
                       (lambda () ,@body)))

;;; ------------------------------------------------------------------
;;; Suite fixtures, inherited down the suite hierarchy.

(defvar *suite-fixtures* (make-hash-table :test 'equal))

(defun suite-fixtures (suite)
  "The fixture specs applied to every test in SUITE."
  (values (gethash (string-upcase (suite-designator suite)) *suite-fixtures*)))

(defun (setf suite-fixtures) (specs suite)
  (let ((key (string-upcase (suite-designator suite))))
    (if specs
        (setf (gethash key *suite-fixtures*) specs)
        (remhash key *suite-fixtures*))
    specs))

(defun fixtures-for-suite (suite-name)
  "Every suite fixture that applies to SUITE-NAME, outermost first.
A test in A/B/C inherits A's fixtures, then A/B's, then A/B/C's -- the same
prefix matching that selects tests."
  (let ((matches '()))
    (maphash (lambda (key specs)
               (when (suite-match-p suite-name key)
                 (push (cons key specs) matches)))
             *suite-fixtures*)
    (loop for (nil . specs) in (sort matches #'< :key (lambda (m) (length (car m))))
          append specs)))

;;; ------------------------------------------------------------------
;;; Timeouts.

(defvar *timeout-warned* nil)
(defvar *timeout* nil "The seconds that the current test may take, or NIL.")

(defun call-with-timeout (seconds thunk)
  (if (null seconds)
      (funcall thunk)
      (%call-with-timeout seconds thunk)))

#+sbcl
(defun %call-with-timeout (seconds thunk)
  (handler-case (sb-ext:with-timeout seconds
                  (let ((*timeout* seconds)) (funcall thunk)))
    (sb-ext:timeout () (error 'test-timed-out :seconds seconds))))

(defun timeout-p (condition)
  "True when CONDITION says that time is up for something around the code that
was interrupted."
  #+sbcl (typep condition 'sb-ext:timeout)
  #-sbcl (progn condition nil))

#-sbcl
(defun %call-with-timeout (seconds thunk)
  (unless *timeout-warned*
    (setf *timeout-warned* t)
    (warn "meridian: :TIMEOUT is unsupported on this implementation; ignoring it."))
  (funcall thunk))
