;;;; compat/rove.lisp --- Rove's surface, on meridian.
;;;;
;;;; A TESTING block is a subtest.  Rove goes on after an error in OK or NG,
;;;; which is a failed check, and after SKIP; meridian does neither, so that is
;;;; done here.
;;;;
;;;; Deliberate deviations:
;;;;   * The second value of RUN and friends is a meridian RUN-RESULT.
;;;;   * *DEBUG-ON-ERROR* enters the debugger for failed checks too.
;;;;   * A SKIP next to checks is printed rather than counted.  Where there is
;;;;     nothing else, the test or TESTING block is skipped.
;;;;   * :COMPILE-AT is accepted and ignored.
;;;;   * An error in the hooks of a package fails its tests, not the whole run.
;;;;   * No system hooks, no rewriting of snapshots, and none of :BAIL, :LIST,
;;;;     :RERUN, :FAILED-FILE, :DURATIONS, :SHARD and :SHARDS.

(defpackage #:rove
  (:nicknames #:rove/main)
  (:use #:cl)
  (:export #:deftest #:testing #:failing
           #:ok #:ng #:assert-ok #:assert-ng #:pass #:fail #:skip #:plan
           #:signals #:outputs #:output-of #:expands #:matches #:diag
           #:setup #:teardown #:suite-around
           #:each-around #:each-setup #:each-teardown #:defhook
           #:*before-test-hooks* #:*after-test-hooks*
           #:run #:run* #:run-test #:run-tests #:run-suite
           #:get-test #:remove-test
           #:with-local-envs #:*default-env* #:*default-reporter*
           #:*default-test-timeout* #:*default-test-compilation-time*
           #:*debug-on-error* #:*enable-colors*))

(in-package #:rove)

;;; A package-inferred system whose packages use ROVE would otherwise depend on
;;; the system of that name.
(eval-when (:load-toplevel :execute)
  (asdf:register-system-packages "meridian/rove" '(#:rove)))

(defvar *debug-on-error* nil)
(defvar *default-reporter* :auto)
(defvar *default-env* '())
(defvar *default-test-timeout* nil)
(defvar *default-test-compilation-time* :definition-time)
(defvar *enable-colors* nil "Ignored.")

;;; ------------------------------------------------------------------
;;; Blocks: what SKIP, PLAN and FAILING need to know about the innermost
;;; DEFTEST, TESTING or FAILING.  Threads do not see it.

(defstruct (frame (:conc-name nil))
  (skip-reasons '())
  (planned nil)
  ;; In FAILING, a cons whose car becomes true when something did not fail, and
  ;; whose cdr is the same for the FAILING around that, or NIL.
  (expectation nil))

(defvar *frame* nil)

(defun call-in-frame (expectation thunk)
  "Call THUNK as the body of a block, and settle its SKIPs and its PLAN."
  (let* ((frame (make-frame :expectation expectation))
         (*frame* frame))
    (multiple-value-prog1 (funcall thunk)
      (let* ((result (meridian:current-test-result))
             (skipped (reverse (skip-reasons frame)))
             (parts (if result
                        (+ (length (meridian:result-assertions result))
                           (length (meridian:result-subtests result)))
                        0))
             (count (+ parts (length skipped)))
             (planned (planned frame)))
        (when (and planned result (/= planned count))
          (record nil `(plan ,planned) nil
                  (list (cons :planned planned) (cons :found count))
                  "The number of checks is not the planned one."))
        (cond ((or (null result) (plusp (meridian:check-count result)))
               (mapc #'note-skip skipped))
              (skipped
               (meridian:skip "~{~a~^; ~}" skipped))
              ((find :skipped (meridian:result-subtests result)
                     :key #'meridian:result-status)
               (meridian:skip "Everything in it was skipped.")))))))

(defun note-skip (reason)
  (format t "~&Skipped: ~a~%" reason))

;;; ------------------------------------------------------------------
;;; Checks

(defun record (passed form location values description)
  "Record a check, whose sense FAILING inverts."
  (let ((expectation (and *frame* (expectation *frame*))))
    (flet ((record-as (passed description)
             (meridian:record-check passed form location values
                                    (and description "~a") (list description))))
      (cond ((null expectation) (record-as passed description))
            (passed (note-unexpected expectation form location description))
            (t (expect-failure (lambda () (record-as nil description))))))))

(defun expect-failure (thunk)
  (meridian:call-with-expected-failures thunk :strict nil))

(defun note-unexpected (expectation form location description)
  "Something in a FAILING block did not fail.  In nested ones, that is what the
outer block expects."
  (setf (car expectation) t)
  (flet ((record-failure ()
           (meridian:record-check nil form location '()
                                  "Expected to fail~@[: ~a~]" (list description))))
    (if (cdr expectation)
        (expect-failure #'record-failure)
        (record-failure))))

(defun call-check (thunk form location positive description)
  "Do what OK does, or if not POSITIVE, NG.  THUNK returns the value of FORM and
the alist of its arguments.  Returns that value, or NIL after an error."
  (let ((form (if positive form `(not ,form))))
    (multiple-value-bind (value values)
        (handler-bind
            ((error (lambda (condition)
                      (unless *debug-on-error*
                        (record nil form location (condition-values condition)
                                (funcall description))
                        (return-from call-check nil)))))
          (funcall thunk))
      (record (if positive value (not value))
              form location values (funcall description))
      value)))

(defun condition-values (condition)
  (list (cons :signalled (type-of condition))
        (cons :message (meridian:printed-representation condition :escape nil))))

(defmacro %check (form description positive)
  `(call-check (lambda ()
                 (meridian:with-form-values (value values) ,form
                   (values value values)))
               ',form (meridian:here) ,positive (lambda () ,description)))

(defmacro ok (form &optional desc) `(%check ,form ,desc t))
(defmacro ng (form &optional desc) `(%check ,form ,desc nil))

(defmacro assert-ok (form &optional desc class-fn)
  (declare (ignore class-fn))
  `(ok ,form ,desc))

(defmacro assert-ng (form &optional desc class-fn)
  (declare (ignore class-fn))
  `(ng ,form ,desc))

(defun pass (desc)
  (record t '(pass) nil '() desc)
  t)

(defun %fail (desc location)
  (record nil '(fail) location '() desc)
  nil)

(defun fail (desc) (%fail desc nil))

;;; A function in Rove, but a call can say where it is.
(define-compiler-macro fail (desc)
  `(%fail ,desc (meridian:here)))

(defun skip (desc)
  "Note that something is not checked.  Unlike MERIDIAN:SKIP, this returns."
  (if *frame*
      (push desc (skip-reasons *frame*))
      (note-skip desc))
  t)

(defun plan (count)
  "Insist that the current block has COUNT checks, blocks and skips."
  (when *frame*
    (setf (planned *frame*) count)))

(defun diag (desc &rest arguments)
  (format t "~&~a~%" (if arguments (apply #'format nil desc arguments) desc)))

;;; ------------------------------------------------------------------
;;; What goes inside OK and NG

(defmacro signals (form &optional (condition ''error))
  "True if FORM signals a condition of the type that CONDITION evaluates to."
  (let ((type (gensym "TYPE"))
        (signalled (gensym "CONDITION")))
    `(let ((,type ,condition))
       (block nil
         (handler-bind ((condition (lambda (,signalled)
                                     (when (typep ,signalled ,type)
                                       (return t)))))
           ,form
           nil)))))

(defmacro output-of (form &optional (stream '*standard-output*))
  `(with-output-to-string (,stream) ,form))

(defmacro outputs (form content &optional (stream '*standard-output*))
  `(equal (output-of ,form ,stream) ,content))

(defun expansion-equal (x y)
  (tree-equal x y :test (lambda (x y)
                          (or (equal x y)
                              (and (symbolp x) (symbolp y)
                                   (null (symbol-package x))
                                   (null (symbol-package y)))))))

(defmacro expands (form expanded-form &optional env)
  `(expansion-equal (macroexpand-1 ,form ,env) ,expanded-form))

(defun snapshot-text (value package)
  (if (stringp value)
      value
      (with-standard-io-syntax
        (let ((*print-readably* nil)
              (*print-pretty* t)
              (*print-right-margin* 80)
              (*package* (find-package package)))
          (write-to-string value)))))

(defmacro matches (value literal)
  (check-type literal string)
  `(string= (snapshot-text ,value ,(package-name *package*)) ,literal))

;;; ------------------------------------------------------------------
;;; Hooks

(defvar *before-test-hooks* '())
(defvar *after-test-hooks* '())

(defvar *hooks* (make-hash-table :test 'equal)
  "Package name -> plist of the hooks defined there.")

(defun hook (package kind)
  (getf (gethash package *hooks*) kind))

(defun (setf hook) (new package kind)
  (setf (meridian:suite-once-fixtures package) `((package-hooks ,package))
        (getf (gethash package *hooks*) kind) new))

(defmacro define-hook-forms (&rest names)
  `(progn
     ,@(loop for name in names
             collect `(defmacro ,name (&body body)
                        `(progn (setf (hook ,(package-name *package*)
                                            ,,(intern (string name) :keyword))
                                      (lambda () ,@body))
                                (values))))))

(define-hook-forms setup teardown each-setup each-teardown)

(defmacro suite-around ((run) &body body)
  `(progn (setf (hook ,(package-name *package*) :suite-around)
                (lambda (,run) ,@body))
          (values)))

(defmacro each-around ((run) &body body)
  `(progn (setf (hook ,(package-name *package*) :each-around)
                (lambda (,run) ,@body))
          (values)))

(defmacro defhook (name &optional mode &body body)
  "(defhook name :before form...) or (defhook :before form...)"
  (destructuring-bind (name mode &rest body)
      (if (member name '(:before :after))
          (list* nil name (and mode (cons mode body)))
          (list* name mode body))
    (check-type mode (member :before :after))
    `(progn (add-hook ,(package-name *package*) ,mode ',name (lambda () ,@body))
            (values))))

(defun add-hook (package mode name function)
  (let ((old (assoc name (hook package mode))))
    (if old
        (setf (cdr old) function)
        (setf (hook package mode)
              (append (hook package mode) (list (cons name function)))))))

(defun run-hook (package kind)
  (let ((function (hook package kind)))
    (when function (funcall function))))

(defun call-around (package kind thunk)
  "Call THUNK, inside the hook KIND if there is one, which must call it once."
  (let ((around (hook package kind))
        (calls 0))
    (if (null around)
        (funcall thunk)
        (progn
          (funcall around (lambda ()
                            (when (< 1 (incf calls))
                              (error "~a in ~a called its argument twice."
                                     kind package))
                            (funcall thunk)))
          (when (zerop calls)
            (error "~a in ~a did not call its argument." kind package))))))

(meridian:define-fixture package-hooks (package)
  (let ((*package* (find-package package)))
    (call-around package :suite-around
                 (lambda ()
                   (unwind-protect
                        (progn (run-hook package :setup)
                               (meridian:call-next))
                     (run-hook package :teardown))))))

(defun call-with-test-hooks (package thunk)
  (call-around package :each-around
               (lambda ()
                 (unwind-protect
                      (progn
                        (mapc #'funcall (reverse *before-test-hooks*))
                        (loop for (nil . function) in (hook package :before)
                              do (funcall function))
                        (unwind-protect
                             (progn (run-hook package :each-setup)
                                    (funcall thunk))
                          (run-hook package :each-teardown)))
                   (loop for (nil . function) in (hook package :after)
                         do (funcall function))
                   (mapc #'funcall (reverse *after-test-hooks*))))))

;;; ------------------------------------------------------------------
;;; Tests

(defvar *test-files* (make-hash-table :test 'eq)
  "Test name -> the namestring of the file it was last loaded from.")

(defmacro deftest (name-and-options &body body)
  (destructuring-bind (name &key compile-at marks timeout)
      (if (consp name-and-options) name-and-options (list name-and-options))
    (declare (ignore compile-at))
    (when (and (consp marks) (eq (first marks) 'quote))
      (error "DEFTEST :marks must not be quoted."))
    (let ((marks (if (listp marks) marks (list marks)))
          (file (or *compile-file-truename* *load-truename*))
          (package (package-name *package*)))
      (dolist (mark marks)
        (check-type mark keyword))
      `(progn
         (meridian:register-test
          ',name
          :suite ,package
          :tags ',marks
          :timeout (or ,timeout *default-test-timeout*)
          :location (meridian:here)
          :function (lambda () (call-test ,package (lambda () ,@body))))
         ,@(when file
             `((setf (gethash ',name *test-files*) ,(namestring file))))
         ',name))))

(defun call-test (package thunk)
  (let ((*package* (find-package package)))
    (call-in-frame
     nil
     (lambda ()
       (call-with-test-hooks
        package
        ;; An error in the test does not unwind through EACH-AROUND.
        (lambda () (meridian:call-recording-errors thunk)))))))

(defmacro testing (desc &body body)
  `(call-testing ,desc (lambda () ,@body) (meridian:here)))

(defun call-testing (desc thunk location)
  (let ((expectation (and *frame* (expectation *frame*))))
    (flet ((body ()
             (call-in-frame
              expectation
              (if expectation
                  (lambda () (call-expecting-error thunk location))
                  thunk))))
      (if desc
          (meridian:call-with-subtest desc #'body :location location)
          (body)))))

(defun call-expecting-error (thunk location)
  "In FAILING, an error in a TESTING block is a failure like any other."
  (block nil
    (handler-bind ((error (lambda (condition)
                            (record nil '(testing) location
                                    (condition-values condition) nil)
                            (return nil))))
      (funcall thunk))))

(defmacro failing (desc &body body)
  "Expect every check in BODY to fail."
  `(call-failing ,desc (lambda () ,@body) (meridian:here)))

(defun call-failing (desc thunk location)
  (let* ((outer (and *frame* (expectation *frame*)))
         (expectation (cons nil outer)))
    (meridian:call-with-subtest
     desc (lambda () (call-in-frame expectation thunk) nil)
     :location location)
    (when (and outer (not (car expectation)))
      (note-unexpected outer '(failing) location desc))
    nil))

(defun get-test (name) (meridian:find-test name))

(defun remove-test (name)
  (remhash name *test-files*)
  (meridian:remove-test name)
  (values))

;;; ------------------------------------------------------------------
;;; The environment

(defmacro with-local-envs (env &body body)
  "Evaluate BODY with the environment variables in ENV, an alist, set."
  `(call-with-local-envs ,env (lambda () ,@body)))

(defun call-with-local-envs (env thunk)
  (let ((before (loop for (name) in env collect (cons name (uiop:getenv name)))))
    (unwind-protect
         (progn
           (loop for (name . value) in env
                 do (setf (uiop:getenv name) value))
           (funcall thunk))
      (loop for (name . value) in before
            ;; There is no portable way to unset one.
            do (setf (uiop:getenv name) (or value ""))))))

;;; ------------------------------------------------------------------
;;; Running

(defun resolve-style (style)
  (ecase (if (eq style :auto) :spec style)
    (:spec :verbose)
    (:dot :dots)
    ((:quiet :none :junit) :quiet)))

(defun run-names (names style &key seed junit-file)
  "Run the tests called NAMES.  Returns whether they passed, and the RUN-RESULT."
  ;; MERIDIAN:RUN would take no names to mean all tests.
  (if (null names)
      (values t nil)
      (let ((run (if (eq style :junit)
                     (let ((*standard-output* (make-broadcast-stream)))
                       (%run-names names style seed))
                     (%run-names names style seed))))
        (when (eq style :junit)
          (meridian:export-results run :junit))
        (when junit-file
          (meridian:export-results run :junit :to junit-file))
        (values (meridian:passed-p run) run))))

(defun %run-names (names style seed)
  (apply #'meridian:run names
         :reporter (resolve-style style)
         :on-failure (if *debug-on-error* :debug :continue)
         (when (integerp seed) (list :seed seed :shuffle t))))

(defun run-test (test-name &key (style :spec))
  (run-tests (list test-name) :style style))

(defun run-tests (test-names &key (style :spec))
  (dolist (name test-names)
    (unless (get-test name)
      (error "No test found for ~s" name)))
  (run-names test-names style))

(defun suite-tests (package)
  "The names of the tests defined in PACKAGE, but not in its children."
  (loop for test in (meridian:all-tests)
        when (string= (meridian:test-suite-name test) (package-name package))
          collect (meridian:test-name test)))

(defun run-suite (suite &key (style :spec))
  (run-names (suite-tests (or (find-package suite)
                              (error "No package '~a' found" suite)))
             style))

;;; A system has the tests in its files.  They tell which packages it has, and
;;; so also tests that were redefined from elsewhere since.

(defun component-files (component)
  (typecase component
    (asdf:parent-component (mapcan #'component-files
                                   (copy-list (asdf:component-children component))))
    (asdf:source-file (let ((file (probe-file (asdf:component-pathname component))))
                        (and file (list (namestring file)))))))

(defun related-systems (system)
  "SYSTEM, and if package-inferred, those named under it that it depends on.  If
it has no file of its own, also others with the same primary system."
  (let ((found (list system))
        (name (asdf:component-name system)))
    (labels ((related-p (other)
               (if (asdf:component-children system)
                   (uiop:string-prefix-p (concatenate 'string name "/") other)
                   (equal (asdf:primary-system-name other)
                          (asdf:primary-system-name name))))
             (visit (parent)
               (dolist (dependency (asdf:system-depends-on parent))
                 (when (and (stringp dependency) (related-p dependency))
                   (let ((child (asdf:find-system dependency nil)))
                     (when (and child (not (member child found)))
                       (push child found)
                       (visit child)))))))
      (when (typep system 'asdf:package-inferred-system)
        (visit system)))
    found))

(defun system-tests (system)
  (let* ((files (mapcan #'component-files (related-systems system)))
         (suites (loop for test in (meridian:all-tests)
                       when (member (gethash (meridian:test-name test) *test-files*)
                                    files :test #'equal)
                         collect (meridian:test-suite-name test))))
    (loop for test in (meridian:all-tests)
          when (member (meridian:test-suite-name test) suites :test #'string=)
            collect test)))

(defun marks-match-p (expression marks)
  "EXPRESSION is a keyword, or combines some with AND, OR and NOT."
  (cond ((member expression '(nil t)) t)
        ((keywordp expression) (member expression marks))
        ((and (consp expression) (symbolp (first expression)))
         (flet ((match (expression) (marks-match-p expression marks)))
           (cond ((string= (first expression) '#:and) (every #'match (rest expression)))
                 ((string= (first expression) '#:or) (some #'match (rest expression)))
                 ((and (string= (first expression) '#:not)
                       (= 2 (length expression)))
                  (not (match (second expression))))
                 (t (error "Invalid mark expression: ~s" expression)))))
        (t (error "Invalid mark expression: ~s" expression))))

(defun load-system (system)
  (let* ((package (find-package '#:quicklisp))
         (quickload (and package (find-symbol (string '#:quickload) package))))
    (if (and quickload (fboundp quickload))
        (funcall quickload (asdf:component-name system) :silent t)
        (asdf:load-system system))))

(define-condition no-tests-found (warning)
  ((system :initarg :system))
  (:report (lambda (condition stream)
             (format stream "No tests found for system ~a."
                     (slot-value condition 'system)))))

(defun run (target &key (style *default-reporter*) (env *default-env*)
                        marks seed junit-file)
  "Load the system TARGET, or a list of them, and run its tests.  Returns whether
it has any and they passed, and the RUN-RESULT."
  (with-local-envs env
    (let ((tests '())
          (empty nil))
      (dolist (designator (uiop:ensure-list target))
        (let ((system (asdf:find-system designator)))
          (load-system system)
          (let ((found (system-tests system)))
            (unless found
              (setf empty t)
              (warn 'no-tests-found :system (asdf:component-name system)))
            (setf tests (union tests found)))))
      (let ((names (loop for test in (meridian:all-tests)
                         when (and (member test tests)
                                   (marks-match-p marks (meridian:test-tags test)))
                           collect (meridian:test-name test))))
        (when (and tests (null names))
          (warn "No tests match :marks ~s." marks))
        (multiple-value-bind (passed run)
            (run-names names style :seed seed :junit-file junit-file)
          (values (and passed (not empty)) run))))))

(defun wild-match-p (pattern string)
  (let ((star (position #\* pattern)))
    (if (null star)
        (string= pattern string)
        (and (uiop:string-prefix-p (subseq pattern 0 star) string)
             (loop for start from star to (length string)
                   thereis (wild-match-p (subseq pattern (1+ star))
                                         (subseq string start)))))))

(defun run* (target-pattern &rest arguments &key &allow-other-keys)
  "Like RUN, for every known system whose name matches TARGET-PATTERN, as in
\"myapp/tests/*\".  Not all of them have to have tests."
  (let ((pattern (string-downcase target-pattern)))
    ;; Get the definitions loaded.
    (asdf:find-system (asdf:primary-system-name
                       (subseq pattern 0 (position #\* pattern)))
                      nil)
    (let ((names (remove-if-not (lambda (name) (wild-match-p pattern name))
                                (asdf:registered-systems))))
      (when names
        (handler-bind ((no-tests-found #'muffle-warning))
          (let ((run (nth-value 1 (apply #'run names arguments))))
            (values (and run (meridian:passed-p run)) run)))))))
