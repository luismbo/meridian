;;;; threads.lisp --- Which test is this, asked from any thread.
;;;;
;;;; A test may spawn threads, and those may make checks or die of an error.
;;;; Dynamic bindings do not cross thread creation, so unless *TEST-CONTEXT* was
;;;; passed on, the owner has to be worked out from global state.  Whatever
;;;; happens, neither a failure nor an error may get lost.

(in-package #:meridian)

(defclass test-context ()
  ((run             :initarg :run             :initform nil :reader context-run)
   (result          :initarg :result          :initform nil :reader context-result)
   ;; One cell for each WITH-EXPECTED-FAILURES we are in.  Its CAR becomes
   ;; true when a check has failed.
   (expect-failures :initarg :expect-failures :initform nil
                    :reader context-expect-failures)
   ;; :ON-FAILURE as the run resolved it, because neither the variable nor
   ;; the means to resolve :DEFAULT is available in another thread.
   (on-failure      :initarg :on-failure      :initform :continue
                    :reader context-on-failure)
   ;; What measures the :TIMEOUT, if any (see timeout.lisp).
   (clock           :initarg :clock           :initform nil
                    :reader context-clock))
  (:documentation
   "Which test a check belongs to, and how to treat its failure.  Opaque.

An instance rather than a list so that it evaluates to itself: the alists that
thread libraries take initial bindings from hold forms, not values."))

(defvar *test-context* nil
  "The context of the running test, or NIL outside a run.

Dynamic bindings do not cross thread creation.  A thread that makes checks
should have this bound to the value it had in the test, by whatever means the
thread API offers; TEST-LAMBDA does it for a single function.  Treat the value
as opaque, and do not mutate it.")

(defvar *in-test-thread* nil
  "True in the thread running the test, where a check can enter the debugger or
abort the test.  Internal, and never to be passed to another thread.")

(defvar *in-run-thread* nil
  "Likewise true in the thread that called RUN, also between tests.")

(defun make-test-context (&rest initargs)
  "A context like the current one, except for INITARGS."
  (let ((old *test-context*))
    (apply #'make-instance 'test-context
           (append initargs
                   (when old
                     (list :run (context-run old)
                           :result (context-result old)
                           :expect-failures (context-expect-failures old)
                           :on-failure (context-on-failure old)
                           :clock (context-clock old)))))))

(defun current-test-result ()
  "The TEST-RESULT being filled in, or NIL outside a test."
  (and *test-context* (context-result *test-context*)))

(defmacro test-lambda (lambda-list &body body)
  "Like LAMBDA, but checks made in BODY belong to the test that created the
function, whichever thread calls it."
  (let ((function (gensym "FUNCTION"))
        (context (gensym "CONTEXT"))
        (arguments (gensym "ARGUMENTS")))
    `(let ((,function (lambda ,lambda-list ,@body))
           (,context *test-context*))
       (lambda (&rest ,arguments)
         (let ((*test-context* ,context))
           (apply ,function ,arguments))))))

;;; ------------------------------------------------------------------
;;; Finding the owner.

;;; Global on purpose: never bind these.
(defvar *active-results* '()
  "(test-result . enclosing-test-result) for every test now running.")
(defvar *runs-in-progress* '() "The RUN-RESULT of every run now going on.")

(defun sole-active-result ()
  "The one test a foreign thread can belong to, or NIL if that is ambiguous.
A test waiting on a nested run is not a candidate."
  (let ((leaves (remove-if (lambda (entry)
                             (find (car entry) *active-results* :key #'cdr))
                           *active-results*)))
    (when (and leaves (null (rest leaves)))
      (car (first leaves)))))

(defun owner-package ()
  "The package to print in on behalf of the test that is running."
  (let ((owner (with-result-lock (values (find-owner)))))
    (if owner (suite-package (result-suite-name owner)) *package*)))

(defun condition-text (condition)
  "The message of CONDITION, to be recorded with it.  NIL leaves it for later."
  ;; There may be no room to print it when the stack or the heap has run out.
  (unless (typep condition 'storage-condition)
    (let ((*package* (owner-package)))
      (printed-representation condition :escape nil))))

(defun find-owner ()
  "Returns (values test-result late-p run).  TEST-RESULT is NIL when unknown.
LATE-P means it is known but has finished; RUN is then the run it was in."
  (let* ((known (current-test-result))
         (late (and known (not (assoc known *active-results*)))))
    (values (or known (sole-active-result))
            late
            (and late (context-run *test-context*)))))

;;; ------------------------------------------------------------------
;;; What no running test can take still has to fail the run.

(define-condition unattributed-check (error)
  ((form     :initarg :form     :initform nil :reader failure-form)
   (location :initarg :location :initform nil :reader failure-location)
   (test     :initarg :test     :initform nil
             :documentation "The name of the test, if it is known but over."))
  (:documentation
   "Signalled by a check that cannot be credited to a running test.")
  (:report
   (lambda (condition stream)
     (with-slots (form location test) condition
       (format stream "~:[A check was made in a thread that does not say which ~
                       test it is for, while several were running.  Create the ~
                       thread's function with TEST-LAMBDA, or bind ~
                       *TEST-CONTEXT* in the thread.~;~:*A check was made for ~a ~
                       after that test had finished.  Join the thread before ~
                       the test returns.~]~2%    ~a~@[ at ~a~]"
               test (printed-representation form :column 4)
               (location-string location))))))

(defstruct (orphan (:constructor make-orphan (run condition &key assertion backtrace
                                                              text location)))
  "A check, or if ASSERTION is NIL an error, that belongs to no running test.
RUN is NIL when that is unknown too."
  run condition assertion backtrace text location)

(defvar *orphans* '() "Most recent first.  Global on purpose: never bind it.")

(defun take-orphans (run)
  "Remove and return, oldest first, the orphans that RUN should report."
  (with-result-lock
    (flet ((mine-p (orphan)
             (member (orphan-run orphan) (list nil run))))
      (prog1 (reverse (remove-if-not #'mine-p *orphans*))
        (setf *orphans* (remove-if #'mine-p *orphans*))))))

(defun orphan-results (suite-name run)
  "Failed TEST-RESULTs for the orphans of RUN: one for all the checks, and one
for each error.  Being ordinary results, every reporter and exporter shows them."
  (let* ((orphans (take-orphans run))
         (checks (remove nil orphans :key #'orphan-assertion))
         (errors (remove nil orphans :key #'orphan-assertion :test-not #'eq)))
    (flet ((result (name orphan assertions)
             (let ((result (make-instance 'test-result
                                          :name name
                                          :suite-name suite-name
                                          :status :errored
                                          :location (orphan-location orphan)
                                          :start-time (get-universal-time))))
               (setf (result-condition result) (orphan-condition orphan)
                     (result-condition-text result) (orphan-text orphan)
                     (result-backtrace result) (orphan-backtrace orphan)
                     (result-assertions result) assertions)
               result)))
      (append (when checks
                (list (result 'unattributed-checks (first checks)
                              (mapcar #'orphan-assertion checks))))
              (loop for orphan in errors
                    collect (result 'unattributed-error orphan '()))))))

(defun warn-of-orphan (orphan)
  (warn "This came too late to be part of any result:~%~a" (orphan-condition orphan)))

;;; ------------------------------------------------------------------
;;; Checks.

(defun attach-check (assertion)
  "File ASSERTION under the test it belongs to.  Returns whether it came from a
thread other than the test's own, and an error to signal if it has no owner."
  (let ((problem nil) (foreign nil) (stray nil))
    (with-result-lock
      (multiple-value-bind (result late run) (find-owner)
        (setf foreign (and (not *in-test-thread*)
                           (or (current-test-result) *runs-in-progress*)
                           t))
        (let ((location (result-location assertion)))
          (when location
            (setf (location-form location) (result-form assertion)))
          ;; Only a location without a line of its own needs this, which one
          ;; that is native seldom does, so do not spend time on it.
          (when (and result location
                     (not (and (location-native location)
                               (eq (result-status assertion) :passed))))
            (note-definition location (result-location result))))
        (cond
          ((and result (not late))
           (push assertion (result-assertions result))
           (note-status result (result-status assertion)))
          ;; Not in a run at all: a check evaluated by hand.
          ((not foreign))
          (t
           (setf problem (make-condition 'unattributed-check
                                         :form (result-form assertion)
                                         :location (result-location assertion)
                                         :test (and late (qualified-name result))))
           (let ((orphan (make-orphan run problem :assertion assertion)))
             (if (if run (member run *runs-in-progress*) *runs-in-progress*)
                 (push orphan *orphans*)
                 ;; The run is over, so nothing would catch the error or
                 ;; report it, and it could take the process down.
                 (setf stray orphan problem nil)))))))
    (when (and stray (eq (result-status assertion) :failed))
      (warn-of-orphan stray))
    (values foreign problem)))

;;; ------------------------------------------------------------------
;;; Errors.

(defun record-error (result condition text backtrace)
  "Mark RESULT as :ERRORED by CONDITION.  The first error wins: when a thread
dies, the failure to join it is a consequence and not the cause."
  (with-result-lock
    (unless (eq (result-status result) :errored)
      (setf (result-status result) :errored
            (result-condition result) condition
            (result-condition-text result) text
            (result-backtrace result) backtrace))))

(defun attach-error (condition text backtrace)
  "File an unhandled error in a foreign thread.  Returns true on success."
  (with-result-lock
    (multiple-value-bind (result late run) (find-owner)
      (cond ((and result (not late))
             (record-error result condition text backtrace)
             t)
            ((if run (member run *runs-in-progress*) *runs-in-progress*)
             (push (make-orphan run condition
                                :backtrace backtrace
                                :text text
                                :location (and result (result-location result)))
                   *orphans*)
             t)))))

(defvar *previous-hook* nil "The debugger hook that ours replaced.")
(defvar *hook-outside-test* nil
  "In a test with a :TIMEOUT, the debugger hook that STOP-CLOCK-HOOK replaced.")
(defvar *someone-watching* nil
  "Whether the first of the current runs was started interactively.  Global,
because a foreign thread cannot tell.")

(defun error-with-backtrace-in-thread (condition)
  "Called with an error that is about to reach the debugger, in any thread.
Returns if it should do so.  Otherwise records it and ends the thread."
  (when (and *runs-in-progress*
             (not *in-test-thread*)
             (not *in-run-thread*)
             ;; Without a context this may be a thread that has nothing to do
             ;; with the tests.  Leave it to whoever is watching, and never
             ;; abort the main thread on a guess.
             (or (current-test-result)
                 (not (or *someone-watching* (main-thread-p)))))
    (when (and (or (typep condition 'unattributed-check) ; recorded already
                   (attach-error condition (condition-text condition)
                                 (backtrace-lines)))
               (not (and *test-context*
                         (eq (context-on-failure *test-context*) :debug)))
               (find-restart 'abort))
      (abort))))

(defun thread-error-hook (condition old-hook)
  (declare (ignore old-hook))
  (error-with-backtrace-in-thread condition)
  (let ((previous *previous-hook*))
    (if (and (not *in-test-thread*) (current-clock))
        ;; The test may be waiting for this thread.
        (debug-with-clock-stopped condition previous)
        (when previous
          (funcall previous condition previous)))))

#+ccl
(defmethod ccl:application-error :around ((application ccl::application)
                                          condition error-pointer)
  (declare (ignore error-pointer))
  (error-with-backtrace-in-thread condition)
  (if (and (not *in-test-thread*) (current-clock))
      ;; The test may be waiting for this thread.
      (call-with-clock-stopped (lambda () (call-next-method)))
      (call-next-method)))

(defun underlying-hook ()
  "This thread's debugger hook, looking through our own."
  (let ((hook (symbol-value *hook-variable*)))
    (when (eq hook 'stop-clock-hook)
      (setf hook *hook-outside-test*))
    (if (eq hook 'thread-error-hook) *previous-hook* hook)))

(defun note-run-started (run)
  (with-result-lock
    (when (null *runs-in-progress*)
      (setf *someone-watching* (interactive-p))
      #-ccl
      (exchange-global-hook (lambda (old)
                              (unless (eq old 'thread-error-hook)
                                (setf *previous-hook* old))
                              'thread-error-hook)))
    (push run *runs-in-progress*)))

(defun note-run-finished (run)
  (with-result-lock
    (setf *runs-in-progress* (remove run *runs-in-progress*))
    #-ccl
    (when (null *runs-in-progress*)
      ;; If someone has installed another hook since, leave it be.
      (exchange-global-hook (lambda (old)
                              (if (eq old 'thread-error-hook) *previous-hook* old))))))
