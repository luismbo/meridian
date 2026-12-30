;;;; assertions.lisp --- Checks, and the diagnostics that make them useful.

(in-package #:meridian)

(defvar *on-failure* :default
  "What a failing check does, and an unhandled error:
  :debug        enter the debugger (restarts: CONTINUE, ABORT-TEST)
  :continue     signal ASSERTION-FAILED and carry on
  :abort-test   give up on the rest of this test
  :default      :debug when interactive, :continue otherwise
An error has nothing to carry on with, so for it only :DEBUG makes a difference.")

(defun interactive-p ()
  "True when someone is there to use the debugger."
  (and (not (debugger-disabled-p (underlying-hook)))
       (or (slime-connected-p)
           (ignore-errors (and (interactive-stream-p *terminal-io*) t)))))

(defun effective-on-failure ()
  (if (eq *on-failure* :default)
      (if (interactive-p) :debug :continue)
      *on-failure*))

(defun record-check (passed form location values description arguments)
  "Record one check against the current test.  Returns true when it passed.
This is the whole assertion protocol: a compatibility layer only needs this,
which is why it takes an already-computed boolean rather than a form -- a
layer with its own comparison predicate (RT's EQUALP-WITH-CASE, say) calls
straight into it."
  (let* ((expected (and (not passed)
                        *test-context*
                        (context-expect-failures *test-context*)))
         (assertion
           (make-instance 'assertion-result
                          :name form
                          :form form
                          :location location
                          :values values
                          ;; Now, before anything can change them.
                          :printed-values (unless passed
                                            (let ((*package* (owner-package)))
                                              (print-values values)))
                          :status (cond (passed :passed)
                                        (expected :expected-failure)
                                        (t :failed))
                          :description (when description
                                         (apply #'format nil description arguments)))))
    (dolist (cell expected)
      (setf (car cell) t))
    (multiple-value-bind (foreign problem) (attach-check assertion)
      (when *current-reporter*
        (call-serialized (lambda () (report-check *current-reporter* assertion))))
      ;; Recorded already, in case whoever runs this thread handles errors.
      (when problem
        (error problem))
      (cond (passed t)
            (expected nil)
            ;; Another thread has no test to abort and no handler of the
            ;; test's.  Even signalling would do harm there:
            ;; BT2:JOIN-THREAD reports any condition as an abnormal exit.
            (foreign nil)
            (t (note-failure assertion) nil)))))

(defmacro with-expected-failures (&body body)
  "Checks that fail in BODY are recorded :EXPECTED-FAILURE, which is not a
status that fails a build.  If BODY returns and none has failed, that is an
:UNEXPECTED-PASS, which does: whatever was broken must have been fixed."
  `(call-with-expected-failures (lambda () ,@body)
                                :form '(with-expected-failures ,@body)
                                :location (here)))

(defun call-with-expected-failures (thunk &key (strict t) location
                                            (form '(call-with-expected-failures)))
  "What WITH-EXPECTED-FAILURES does, except that no failure is fine too unless
STRICT."
  (let ((cell (list nil)))
    (multiple-value-prog1
        (let ((*test-context*
                (make-test-context
                 :expect-failures
                 (cons cell (and *test-context*
                                 (context-expect-failures *test-context*))))))
          (funcall thunk))
      (when (and strict (not (car cell)))
        (note-unexpected-pass form location)))))

(defun note-unexpected-pass (form location)
  (let ((assertion (make-instance 'assertion-result
                                  :name form
                                  :form form
                                  :location location
                                  :status :unexpected-pass
                                  :description "Expected a check to fail, but none did.")))
    (multiple-value-bind (foreign problem) (attach-check assertion)
      (declare (ignore foreign))
      (when *current-reporter*
        (call-serialized (lambda () (report-check *current-reporter* assertion))))
      (when problem
        (error problem)))))

(defun enter-debugger (condition)
  "Invoke the debugger with the real output streams.
*DEBUG-IO* is never captured, so the interactive debugger works -- but SBCL's
non-interactive debugger hook reports to *ERROR-OUTPUT*, which is captured, and
the process would die with its own diagnostic inside a string stream."
  (let* ((stream (or (and *current-reporter*
                          (reporter-stream *current-reporter*))
                     *terminal-io*))
         (*standard-output* stream)
         (*error-output* stream))
    (invoke-debugger condition)))

(defun note-failure (assertion)
  "Do what :ON-FAILURE says about a failure already recorded."
  (let ((condition (make-condition 'assertion-failed
                                   :form (result-form assertion)
                                   :location (result-location assertion)
                                   :values (result-values assertion)
                                   :description (result-description assertion))))
    (ecase (effective-on-failure)
      (:debug
       (restart-case (enter-debugger condition)
         (continue ()
           :report "Carry on with the rest of this test."
           nil)
         (abort-test ()
           :report "Give up on the rest of this test."
           (throw 'abort-test nil))))
      ;; ASSERTION-FAILED is deliberately not an ERROR, so signalling it here
      ;; cannot unwind the test through the runner's SERIOUS-CONDITION handler.
      (:continue
       (signal condition))
      (:abort-test
       (throw 'abort-test nil))))
  nil)

;;; ------------------------------------------------------------------
;;; IS instruments the asserted form so a failure can report what each
;;; argument actually evaluated to -- fiasco's trick, generalised to any
;;; function call.

(defun proper-list-p (object)
  (loop (cond ((null object) (return t))
              ((consp object) (setf object (cdr object)))
              (t (return nil)))))

(defun instrumentable-p (operator env)
  (and operator
       (symbolp operator)
       (not (keywordp operator))
       (not (special-operator-p operator))
       (not (macro-function operator env))))

(defun instrument (form env)
  "Rebuild FORM with each argument bound to a variable we can report on.
Returns (values form bindings specs)."
  (if (and (consp form)
           (instrumentable-p (first form) env)
           (proper-list-p (rest form)))
      (let ((bindings '())
            (specs '()))
        (dolist (argument (rest form))
          (let ((variable (gensym "ARG")))
            (push (list variable argument) bindings)
            (push (cons variable argument) specs)))
        (setf bindings (nreverse bindings)
              specs (nreverse specs))
        (values (cons (first form) (mapcar #'first bindings)) bindings specs))
      (values form nil nil)))

(defmacro with-form-values ((value values) form &body body &environment env)
  "Evaluate BODY with VALUE bound to that of FORM, and VALUES to an alist of the
arguments in FORM and what each evaluated to, or of just FORM if it is not a
function call.  For compatibility layers; RECORD-CHECK takes both."
  (multiple-value-bind (instrumented bindings specs) (instrument form env)
    (if specs
        `(let* (,@bindings
                (,value ,instrumented)
                (,values (list ,@(loop for (variable . subform) in specs
                                       collect `(cons ',subform ,variable)))))
           (declare (ignorable ,value ,values))
           ,@body)
        `(let* ((,value ,form)
                (,values (list (cons ',form ,value))))
           (declare (ignorable ,values))
           ,@body))))

(defmacro is (form &optional description &rest arguments)
  "Assert that FORM is true.  On failure, report where it was written and
what each of its arguments evaluated to."
  (let ((value (gensym "VALUE"))
        (values (gensym "VALUES")))
    `(with-form-values (,value ,values) ,form
       (record-check ,value ',form (here) ,values
                     ,description (list ,@arguments)))))

(defmacro is-not (form &optional description &rest arguments)
  "Assert that FORM is false."
  `(is (not ,form) ,description ,@arguments))

(defmacro is-true (form &optional description &rest arguments)
  `(is ,form ,description ,@arguments))

(defmacro is-false (form &optional description &rest arguments)
  `(is-not ,form ,description ,@arguments))

(defmacro is-values (form &rest expected)
  "Assert that FORM returns exactly the values EXPECTED, compared with EQUAL."
  `(%is-values (multiple-value-list ,form) (list ,@expected)
               '(is-values ,form ,@expected) (here)))

(defun %is-values (actual expected form location)
  (record-check (equal actual expected)
                form
                location
                (list (cons :actual actual) (cons :expected expected))
                nil nil))

;;; ------------------------------------------------------------------

(defmacro signals (condition-type &body body)
  "Assert that BODY signals a condition of type CONDITION-TYPE."
  `(check-signals ',condition-type (lambda () ,@body)
                  '(signals ,condition-type ,@body) (here)))

(defmacro not-signals (condition-type &body body)
  "Assert that BODY does not signal a condition of type CONDITION-TYPE."
  `(check-signals ',condition-type (lambda () ,@body)
                  '(not-signals ,condition-type ,@body) (here) :negated t))

(defun check-signals (type thunk form location &key negated description arguments)
  "What SIGNALS does, for compatibility layers.  DESCRIPTION and ARGUMENTS are
as for RECORD-CHECK."
  (let ((matched nil)
        (signalled nil))
    (block done
      ;; HANDLER-BIND must be innermost: handlers run most-recent-first, so an
      ;; outer HANDLER-CASE would unwind before the matcher ever saw the
      ;; condition.
      (handler-case
          (handler-bind ((condition
                           (lambda (condition)
                             (setf signalled condition)
                             (when (typep condition type)
                               (setf matched t)
                               (return-from done)))))
            (funcall thunk))
        (serious-condition (condition) (setf signalled condition))))
    (record-check (if negated (not matched) matched)
                  form location
                  (list (cons (if negated :must-not-signal :expected) type)
                        (cons :signalled (if signalled (type-of signalled) :nothing)))
                  description arguments)))

(defmacro finishes (&body body)
  "Assert that BODY returns without signalling a serious condition."
  `(%finishes (lambda () ,@body) '(finishes ,@body) (here)))

(defun %finishes (thunk form location)
  (let ((finished nil)
        (signalled nil))
    (handler-case (progn (funcall thunk) (setf finished t))
      (serious-condition (condition) (setf signalled condition)))
    (record-check finished form location
                  (list (cons :signalled (if signalled (type-of signalled) :nothing)))
                  nil nil)))

;;; ------------------------------------------------------------------

(defun pass (&optional (description nil) &rest arguments)
  "Record a check that unconditionally passes."
  (record-check t '(pass) nil nil description arguments))

(defmacro fail (&optional (description "Explicit call to FAIL.") &rest arguments)
  "Record a check that unconditionally fails."
  `(record-check nil '(fail) (here) nil ,description (list ,@arguments)))

(defun skip (&optional (reason "No reason given.") &rest arguments)
  "Abandon the current test and mark it :SKIPPED."
  (error 'test-skip :reason (apply #'format nil reason arguments)))
