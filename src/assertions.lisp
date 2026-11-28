;;;; assertions.lisp --- Checks, and the diagnostics that make them useful.

(in-package #:meridian)

(defvar *current-test-result* nil
  "The TEST-RESULT being filled in, or NIL outside a run.")

(defun current-test-result () *current-test-result*)

(defvar *expect-failures* nil
  "When true, a failing check is recorded :EXPECTED-FAILURE and does not fail
its test.  Bind it with WITH-EXPECTED-FAILURES.")

(defvar *on-failure* :default
  "What a failing check does:
  :debug        enter the debugger (restarts: CONTINUE, ABORT-TEST)
  :continue     signal CHECK-FAILED and carry on
  :abort-test   give up on the rest of this test
  :default      :debug when interactive, :continue otherwise")

(defun interactive-p ()
  #+sbcl (and (null sb-ext:*invoke-debugger-hook*)
              (ignore-errors (and (interactive-stream-p *terminal-io*) t)))
  #-sbcl (ignore-errors (and (interactive-stream-p *terminal-io*) t)))

(defun effective-on-failure ()
  (if (eq *on-failure* :default)
      (if (interactive-p) :debug :continue)
      *on-failure*))

;;; ------------------------------------------------------------------

(defun record-check (passed form location values description arguments)
  "Record one check against the current test.  Returns true when it passed.
This is the whole assertion protocol: a compatibility layer only needs this,
which is why it takes an already-computed boolean rather than a form -- a
layer with its own comparison predicate (RT's EQUALP-WITH-CASE, say) calls
straight into it."
  (let* ((expected (and (not passed) *expect-failures*))
         (assertion
           (make-instance 'assertion-result
                          :name form
                          :form form
                          :location location
                          :values values
                          :status (cond (passed :passed)
                                        (expected :expected-failure)
                                        (t :failed))
                          :description (when description
                                         (apply #'format nil description arguments))))
         (result *current-test-result*))
    (when result
      (push assertion (result-assertions result)))
    (when *current-reporter*
      (call-serialized (lambda () (report-check *current-reporter* assertion))))
    (cond (passed t)
          (expected
           (when (and result (eq (result-status result) :passed))
             (setf (result-status result) :expected-failure))
           nil)
          (t (note-failure assertion result) nil))))

(defmacro with-expected-failures (&body body)
  "Checks that fail in BODY are recorded :EXPECTED-FAILURE, which is not a
status that fails a build."
  `(call-with-expected-failures (lambda () ,@body)))

(defun call-with-expected-failures (thunk)
  (let ((*expect-failures* t))
    (funcall thunk)))

(defun note-failure (assertion result)
  (when result
    (setf (result-status result) :failed))
  (let ((condition (make-condition 'assertion-failed
                                   :form (result-form assertion)
                                   :location (result-location assertion)
                                   :values (result-values assertion)
                                   :description (result-description assertion))))
    (ecase (effective-on-failure)
      (:debug
       ;; *DEBUG-IO* is never captured, so the interactive debugger works --
       ;; but SBCL's non-interactive debugger hook reports to *ERROR-OUTPUT*,
       ;; which is captured.  Restore the real streams for the entry, or the
       ;; process dies with its own diagnostic inside a string stream.
       (let* ((stream (or (and *current-reporter*
                               (reporter-stream *current-reporter*))
                          *terminal-io*))
              (*standard-output* stream)
              (*error-output* stream))
         (restart-case (invoke-debugger condition)
           (continue ()
             :report "Carry on with the rest of this test."
             nil)
           (abort-test ()
             :report "Give up on the rest of this test."
             (throw 'abort-test nil)))))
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

(defmacro is (form &optional description &rest arguments &environment env)
  "Assert that FORM is true.  On failure, report where it was written and
what each of its arguments evaluated to."
  (multiple-value-bind (instrumented bindings specs) (instrument form env)
    (if specs
        `(let* ,bindings
           (record-check ,instrumented ',form (here)
                         (list ,@(loop for (variable . subform) in specs
                                       collect `(cons ',subform ,variable)))
                         ,description (list ,@arguments)))
        (let ((value (gensym "VALUE")))
          `(let ((,value ,form))
             (record-check ,value ',form (here)
                           (list (cons ',form ,value))
                           ,description (list ,@arguments)))))))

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
  `(%signals ',condition-type (lambda () ,@body)
             '(signals ,condition-type ,@body) (here) nil))

(defmacro not-signals (condition-type &body body)
  "Assert that BODY does not signal a condition of type CONDITION-TYPE."
  `(%signals ',condition-type (lambda () ,@body)
             '(not-signals ,condition-type ,@body) (here) t))

(defun %signals (type thunk form location negated)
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
                  nil nil)))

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
