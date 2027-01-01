;;;; compat/fiveam.lisp --- FiveAM's surface, on meridian.
;;;;
;;;; 5am brings two things the other layers do not: an explicit suite
;;;; hierarchy (handled as in stefil, via slash-separated suite names) and
;;;; property-based testing, which is implemented here because FOR-ALL and
;;;; the generators are 5am's own vocabulary rather than anything meridian
;;;; needs in its core.
;;;;
;;;; Deliberate deviations:
;;;;   * RUN returns a meridian RUN-RESULT, not a list of 5am result objects.
;;;;     RESULTS-STATUS, EXPLAIN and ! all accept it.
;;;;   * A circular dependency is an error in one of its tests, not in RUN.
;;;;   * *DEFAULT-TEST-COMPILATION-TIME* is accepted and ignored; meridian
;;;;     always compiles at definition time.

(defpackage #:fiveam
  (:nicknames #:5am)
  (:use #:cl)
  (:export #:make-suite #:def-suite #:def-suite* #:in-suite #:in-suite*
           #:test #:def-test #:get-test #:rem-test #:test-names
           #:*default-test-compilation-time*
           #:def-fixture #:with-fixture #:get-fixture #:rem-fixture
           #:is #:is-every #:is-true #:is-false #:signals #:finishes
           #:skip #:pass #:fail #:*test-dribble*
           #:for-all #:for-all* #:*num-trials* #:*max-trials*
           #:gen-integer #:gen-float #:gen-character #:gen-string
           #:gen-list #:gen-tree #:gen-buffer #:gen-one-element
           #:run #:run-all-tests #:explain #:explain! #:run! #:debug!
           #:! #:!! #:!!!
           #:*run-test-when-defined* #:*debug-on-error* #:*debug-on-failure*
           #:*on-error* #:*on-failure* #:*verbose-failures* #:*print-names*
           #:results-status #:circular-dependency))

(in-package #:fiveam)

(defvar *test-dribble* *standard-output*)
(defvar *run-test-when-defined* nil)
(defvar *debug-on-error* nil)
(defvar *debug-on-failure* nil)
(defvar *on-error* :debug)
(defvar *on-failure* :debug)
(defvar *verbose-failures* nil)
(defvar *print-names* t)
(defvar *default-test-compilation-time* :definition-time)

;;; ------------------------------------------------------------------
;;; Suites

(defun make-suite (name &key description in)
  (declare (ignore description))
  (meridian-compat:register-suite name in)
  name)

(defmacro def-suite (name &key description in)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (make-suite ',name :description ,description :in ',in)))

(defmacro in-suite (name)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf meridian:*suite* (meridian-compat:suite-path-of ',name))))

(defmacro def-suite* (name &rest arguments)
  `(progn (def-suite ,name ,@arguments) (in-suite ,name)))

(defmacro in-suite* (name &key in)
  `(progn (def-suite ,name :in ,in) (in-suite ,name)))

;;; ------------------------------------------------------------------
;;; Tests.  5am's tests are not funcallable, which is meridian's default.

(define-condition circular-dependency (error)
  ((test-case :initarg :test-case))
  (:report (lambda (condition stream)
             (format stream "~s depends on itself, through other tests."
                     (slot-value condition 'test-case)))))

(defun dependency-outcome (name)
  "Run the test NAME, unless it has run already, and tell how it ended."
  (meridian-compat:outcome (or (meridian:ensure-test name)
                               (error 'circular-dependency :test-case name))))

(defun satisfied-p (dependency)
  "DEPENDENCY is the name of a test, or (AND/OR/NOT/:BEFORE dependency...).
This runs only as many tests as it takes to know."
  (if (symbolp dependency)
      (or (null dependency)
          (eq :passed (dependency-outcome dependency)))
      (destructuring-bind (operator . dependencies) dependency
        (case operator
          (and (every #'satisfied-p dependencies))
          (or (some #'satisfied-p dependencies))
          (not (notany #'satisfied-p dependencies))
          ;; Only the order matters, unless one fails.
          (:before (notany (lambda (name) (eq :failed (dependency-outcome name)))
                           dependencies))
          (t (error "Invalid :DEPENDS-ON, which should start with AND, OR, NOT or ~
                     :BEFORE: ~s" dependency))))))

(defun call-with-dependency (dependency thunk)
  (unless (satisfied-p dependency)
    (meridian-compat:not-run "Dependencies not satisfied: ~s" dependency))
  (funcall thunk))

(defun %expand-test (name-spec body)
  (multiple-value-bind (name options) (meridian-compat:parse-name-with-args name-spec)
    (let* ((suite (getf options :suite))
           (fixture (getf options :fixture))
           (dependency (getf options :depends-on))
           (form (if fixture
                     (destructuring-bind (fixture-name &rest arguments)
                         (if (listp fixture) fixture (list fixture))
                       `(with-fixture ,fixture-name ,arguments ,@body))
                     `(progn ,@body))))
      `(progn
         (meridian:register-test
          ',name
          :suite (or ,(when suite `(meridian-compat:suite-path-of ',suite))
                     meridian:*suite*)
          :location (meridian:here)
          :function (lambda ()
                      ,(if dependency
                           `(call-with-dependency ',dependency (lambda () ,form))
                           form)))
         ,@(when dependency
             `((meridian-compat:run-one-at-a-time
                (meridian:test-suite-name (meridian:find-test ',name)))))
         (when *run-test-when-defined* (run! ',name))
         ',name))))

(defmacro test (name-spec &body body)
  (%expand-test name-spec body))

(defmacro def-test (name options &body body)
  (%expand-test (cons name options) body))

(defun get-test (name &optional default)
  (or (meridian:find-test name) default))

(defun rem-test (name) (meridian:remove-test name))

(defun test-names () (mapcar #'meridian:test-name (meridian:all-tests)))

;;; ------------------------------------------------------------------
;;; Fixtures.  5am's are *macro-level*: the fixture body is inlined at the
;;; WITH-FIXTURE site with (&body) replaced by the test body, which is why a
;;; LET in the fixture is visible to the test.  A closure would not be --
;;; stefil's fixtures work that way, 5am's do not.

(defvar *fixtures* (make-hash-table :test 'eq))

(defmacro def-fixture (name args &body body)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (gethash ',name *fixtures*) (list ',args ',body))
     ',name))

(defun get-fixture (name &optional default)
  (or (gethash name *fixtures*) default))

(defun rem-fixture (name) (remhash name *fixtures*))

(defmacro with-fixture (name args &body body)
  (let ((fixture (get-fixture name)))
    (unless fixture
      (error "There is no fixture named ~s." name))
    (destructuring-bind (fixture-args fixture-body) fixture
      `(macrolet ((&body () '(progn ,@body)))
         (destructuring-bind ,fixture-args (list ,@args)
           ,@fixture-body)))))

;;; ------------------------------------------------------------------
;;; Checks

(defmacro is (form &rest reason)
  `(meridian:is ,form ,@reason))

(defmacro is-true (form &rest reason)  `(meridian:is ,form ,@reason))
(defmacro is-false (form &rest reason) `(meridian:is-not ,form ,@reason))

(defmacro is-every (predicate &body clauses)
  "(is-every eql (1 (f x)) (2 (g y))) or (is-every evenp (a) (b))"
  `(progn
     ,@(loop for clause in clauses
             collect (if (rest clause)
                         `(meridian:is (,predicate ,(first clause) ,(second clause)))
                         `(meridian:is (,predicate ,(first clause)))))))

(defmacro signals (condition-spec &body body)
  "CONDITION-SPEC is a condition type or (type [reason-control reason-args*])."
  (destructuring-bind (type &optional reason &rest arguments)
      (if (listp condition-spec) condition-spec (list condition-spec))
    `(meridian:check-signals ',type (lambda () (block nil ,@body))
                             '(signals ,condition-spec ,@body)
                             (meridian:here)
                             :description ,reason
                             :arguments (list ,@arguments))))

(defmacro finishes (&body body) `(meridian:finishes ,@body))

(defun pass (&optional format &rest arguments)
  (apply #'meridian:pass format arguments))

(defmacro fail (&optional (format "Explicit call to FAIL.") &rest arguments)
  `(meridian:fail ,format ,@arguments))

(defun skip (&optional (format "skipped") &rest arguments)
  (apply #'meridian:skip format arguments))

;;; ------------------------------------------------------------------
;;; Property-based testing

(defvar *num-trials* 100)
(defvar *max-trials* 1000)

(defun %for-all (trial form)
  "Run TRIAL until *NUM-TRIALS* of them satisfy their guards, giving up
after *MAX-TRIALS* attempts."
  (let ((passed 0)
        (attempts 0))
    (loop while (and (< passed *num-trials*) (< attempts *max-trials*))
          do (incf attempts)
             (when (funcall trial) (incf passed)))
    (when (zerop passed)
      (meridian:record-check nil form nil
                             (list (cons :attempts attempts)
                                   (cons :trials-wanted *num-trials*))
                             "No generated value satisfied the guards." '()))
    passed))

(defmacro for-all (bindings &body body)
  "Run BODY over generated values.  Each binding is (var generator [guard])."
  `(%for-all
    (lambda ()
      (let* ,(loop for (variable generator) in bindings
                   collect `(,variable (funcall ,generator)))
        (declare (ignorable ,@(mapcar #'first bindings)))
        (if (and ,@(or (remove nil (mapcar #'third bindings)) '(t)))
            (progn ,@body t)
            nil)))
    '(for-all ,bindings)))

(defmacro for-all* (bindings &body body)
  `(for-all ,bindings ,@body))

(defun gen-integer (&key (max (1+ most-positive-fixnum))
                         (min (1- most-negative-fixnum)))
  (lambda () (+ min (random (1+ (- max min))))))

(defun gen-float (&key bound (type 'single-float) min max)
  ;; Defaulting to the full float range would overflow in (- high low),
  ;; so an unbounded request gets +/-1000 rather than +/-most-positive.
  (lambda ()
    (let* ((limit (coerce (or bound 1000) type))
           (low (coerce (or min (- limit)) type))
           (high (coerce (or max limit) type)))
      (+ low (random (- high low))))))

(defun gen-character (&key (code-limit char-code-limit) alphanumericp)
  (lambda ()
    (loop for character = (code-char (random code-limit))
          when (and character
                    (or (not alphanumericp) (alphanumericp character)))
            return character)))

(defun gen-string (&key (length (gen-integer :min 0 :max 80))
                        (elements (gen-character)))
  (lambda ()
    (let ((string (make-string (funcall length))))
      (dotimes (i (length string) string)
        (setf (char string i) (funcall elements))))))

(defun gen-list (&key (length (gen-integer :min 0 :max 10))
                      (elements (gen-integer :min -10 :max 10)))
  (lambda () (loop repeat (funcall length) collect (funcall elements))))

(defun gen-tree (&key (size 20) (elements (gen-integer :min -10 :max 10)))
  (labels ((tree (budget)
             (if (or (<= budget 1) (zerop (random 3)))
                 (funcall elements)
                 (let ((half (floor budget 2)))
                   (cons (tree half) (tree half))))))
    (lambda () (tree size))))

(defun gen-buffer (&key (length (gen-integer :min 0 :max 50))
                        (element-type '(unsigned-byte 8))
                        (elements (gen-integer :min 0 :max 255)))
  (lambda ()
    (let ((buffer (make-array (funcall length) :element-type element-type)))
      (dotimes (i (length buffer) buffer)
        (setf (aref buffer i) (funcall elements))))))

(defun gen-one-element (&rest elements)
  (lambda () (nth (random (length elements)) elements)))

;;; ------------------------------------------------------------------
;;; Running.  5am keeps a three-deep history reachable as ! !! !!!

(defvar *history* '())

;;; In 5am, RUN collects and EXPLAIN reports -- so the progress reporter must
;;; not print the tail, or RUN! would print it twice.  Subclassing a built-in
;;; reporter from a layer is the intended extension point.

(defclass progress-reporter (meridian:dots-reporter) ())

(defmethod meridian:end-run ((reporter progress-reporter) run)
  (declare (ignore run))
  (terpri (meridian:reporter-stream reporter)))

(defun %on-failure-policy ()
  "5am's RUN! reports failures; it does not stop at them.  Only DEBUG! and
the *DEBUG-ON-* flags reach the debugger -- *ON-FAILURE* / *ON-ERROR* merely
say what to do once something is being debugged."
  (if (and (or *debug-on-failure* *debug-on-error*)
           (or (eq *on-failure* :debug) (eq *on-error* :debug)))
      :debug
      :continue))

(defun run (&optional (test-spec meridian:*suite*))
  "Run TEST-SPEC and return a meridian RUN-RESULT."
  (let* ((stream (or *test-dribble* (make-broadcast-stream)))
         (run (let ((*standard-output* stream))
                (meridian:run (meridian-compat:run-designator test-spec)
                              :on-failure (%on-failure-policy)
                              :reporter (if *print-names*
                                            'progress-reporter
                                            :quiet)))))
    (push test-spec *history*)
    (setf *history* (subseq *history* 0 (min 3 (length *history*))))
    (meridian-compat:note-result run)))

(defun run-all-tests (&rest arguments)
  (declare (ignore arguments))
  (run nil))

(defun results-status (results)
  (meridian:passed-p results))

(defun explain (results &optional (stream *test-dribble*) recursive-depth)
  (declare (ignore recursive-depth))
  (meridian:print-report results (or stream *standard-output*))
  (values))

(defun explain! (results)
  (explain results)
  (results-status results))

(defun run! (&optional (test-spec meridian:*suite*))
  "Run, print the report, and return T when everything passed."
  (explain! (run test-spec)))

(defun debug! (&optional (test-spec meridian:*suite*))
  (let ((*debug-on-error* t) (*debug-on-failure* t))
    (run! test-spec)))

(defun ! () (run! (first *history*)))
(defun !! () (run! (second *history*)))
(defun !!! () (run! (third *history*)))
