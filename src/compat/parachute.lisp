;;;; compat/parachute.lisp --- Parachute's surface, on meridian.
;;;;
;;;; A test with a :PARENT is a subtest of it, and so is a GROUP.  A test named
;;;; alone, or needed by another one's :DEPENDS-ON, runs by itself.
;;;;
;;;; Deliberate deviations:
;;;;   * TEST returns a meridian RUN-RESULT.  STATUS, RESULTS and
;;;;     RESULTS-WITH-STATUS work on it, but there are no classes of results to
;;;;     extend, no EVAL-IN-CONTEXT, and so no reports or test classes of one's
;;;;     own.
;;;;   * A failure shows the arguments of the form in TRUE and FALSE.
;;;;   * TRUE and FALSE return only the first value of their form.
;;;;   * A dependency that fails also fails the run when only the test that needs
;;;;     it was asked for.
;;;;   * If the body of a test has an error, its children still run inside it.
;;;;   * A test where everything was skipped is itself skipped, though those that
;;;;     depend on it run, as in Parachute.
;;;;   * INTERACTIVE offers meridian's restarts.
;;;;   * *ABORT-ON-TIMEOUT-P* only works on SBCL.

(defpackage #:parachute
  (:nicknames #:org.shirakumo.parachute)
  (:use #:cl)
  (:export #:define-test #:define-test+run #:define-test+run-interactively
           #:true #:false #:is #:isnt #:is-values #:isnt-values
           #:fail #:fail-compile #:of-type #:finish
           #:with-forced-status #:skip #:skip-on #:group
           #:featurep #:with-shuffling
           ;; fixtures
           #:*fixture-captures* #:*fixture-restores*
           #:define-fixture-capture #:define-fixture-restore
           #:package-fixtures #:capture-fixtures #:restore-fixtures
           #:call-with-fixtures #:with-fixtures
           ;; tests
           #:name #:home #:description #:parent #:children #:dependencies
           #:fixtures #:time-limit #:skipped-children #:serial
           #:find-test #:remove-test #:remove-all-tests-in-package
           #:test-packages #:package-tests
           ;; running
           #:test #:test-toplevel
           #:quiet #:plain #:summary #:largescale #:interactive
           #:status #:results #:results-with-status #:tests-with-status
           #:*silence-plain-compilation-errors-p* #:*abort-on-timeout-p*))

(in-package #:parachute)

;;; A package-inferred system whose packages use PARACHUTE would otherwise depend
;;; on the system of that name.
(eval-when (:load-toplevel :execute)
  (asdf:register-system-packages "meridian/parachute"
                                 '(#:parachute #:org.shirakumo.parachute)))

(defvar *silence-plain-compilation-errors-p* t
  "If NIL, errors go to the debugger, and so do failed checks.")
(defvar *abort-on-timeout-p* nil
  "If true, a test is stopped at its time limit instead of only failing.")

;;; ------------------------------------------------------------------
;;; Tests.  Parachute knows them by the string of their name and their home
;;; package, so FOO:X and BAR:X can be different tests even if both are CL:X.

(defclass test ()
  ((name :initarg :name :reader name)
   (home :initarg :home :reader home)
   ;; The symbol that is its name for meridian.
   (key :initarg :key :reader key)
   (description :initarg :description :initform nil :reader description)
   (parent :initarg :parent :initform nil :reader parent)
   (children :initarg :children :initform '() :accessor %children)
   (depends-on :initarg :depends-on :initform '() :reader depends-on)
   (fixtures :initarg :fixtures :initform '() :reader fixtures)
   (time-limit :initarg :time-limit :initform nil :reader time-limit)
   (skip :initarg :skip :initform '() :reader skip-designators)
   (serial :initarg :serial :initform t :reader serial)
   (thunks :initarg :thunks :reader thunks)))

(defmethod print-object ((test test) stream)
  (print-unreadable-object (test stream :type t)
    (format stream "~a::~a" (package-name (home test)) (name test))))

(defvar *tests* (make-hash-table :test 'eq) "Meridian's name -> TEST.")

(defun meridian-name (name package)
  "A symbol for the test NAME that no test in another package has."
  (let ((symbol (intern (string name) package)))
    (if (eq (symbol-package symbol) package)
        symbol
        (values (intern (format nil "~a (test)" name) package)))))

(defun registered (key)
  (and (meridian:find-test key) (values (gethash key *tests*))))

(defun the-package (designator)
  (or (find-package designator)
      (error "Couldn't find a package called ~s." designator)))

(defun find-in (name package)
  "The test NAME of PACKAGE, without interning anything."
  (flet ((look (name)
           (multiple-value-bind (symbol found) (find-symbol name package)
             (and found (eq (symbol-package symbol) package)
                  (registered symbol)))))
    (or (look (string name))
        (look (format nil "~a (test)" name)))))

(defun find-test (name &optional package)
  "The test called NAME, a symbol or string, in PACKAGE.  By default that is the
one of the symbol, and then the current one."
  (cond ((typep name 'test) name)
        (package (find-in name (the-package package)))
        (t (or (and (symbolp name) (symbol-package name)
                    (find-in name (symbol-package name)))
               (find-in name *package*)))))

(defun all-tests ()
  (loop for test in (meridian:all-tests)
        for found = (gethash (meridian:test-name test) *tests*)
        when found collect found))

(defun package-tests (package)
  (let ((package (the-package package)))
    (remove package (all-tests) :key #'home :test-not #'eq)))

(defun test-packages ()
  (remove-duplicates (mapcar #'home (all-tests)) :from-end t))

(defun remove-test (name &optional package)
  (let ((test (or (find-test name package) (error "No such test ~a." name))))
    (meridian:remove-test (key test))
    (remhash (key test) *tests*)
    (when (parent test)
      (setf (%children (parent test)) (remove test (%children (parent test)))))
    name))

(defun remove-all-tests-in-package (&optional (package *package*))
  (mapcar #'remove-test (package-tests package)))

(defun find-reference (reference test)
  "What the REFERENCE to another test in the definition of TEST names, NAME or
(PACKAGE NAME)."
  (if (consp reference)
      (find-test (second reference) (first reference))
      (find-test reference (home test))))

;;; Meridian may run tests in several threads, but fixtures here change global
;;; variables, and dependencies need an order.
(meridian:define-fixture one-at-a-time ()
  (let ((meridian:*parallel-map* nil))
    (meridian:call-next)))

(defun ensure-definition (name home location thunks
                          &key parent description depends-on dependencies
                               fix fixtures time-limit skip skipped-children
                               (serial t))
  (let* ((home (the-package home))
         (key (meridian-name name home))
         (old (registered key))
         (test (make-instance 'test
                              :name name :home home :key key
                              :description description
                              :children (and old (%children old))
                              :depends-on (or depends-on dependencies)
                              :fixtures (or fix fixtures)
                              :time-limit time-limit
                              :skip (or skip skipped-children)
                              :serial serial :thunks thunks))
         (parent (and parent
                      (or (find-reference parent test)
                          (error "Could not find the parent ~s of ~s." parent test)))))
    (when (loop for ancestor = parent then (parent ancestor)
                while ancestor thereis (eq (key ancestor) key))
      (error "~s cannot be its own ancestor." test))
    ;; Those of the old one have to know the new one.
    (dolist (child (%children test))
      (setf (slot-value child 'parent) test))
    (when (and old (parent old) (not (eq (parent old) parent)))
      (setf (%children (parent old)) (remove old (%children (parent old)))))
    (when parent
      (setf (slot-value test 'parent) parent
            (%children parent) (if (member old (%children parent))
                                   (substitute test old (%children parent))
                                   (append (%children parent) (list test)))))
    (setf (gethash key *tests*) test)
    (meridian:register-test key
                            :suite (package-name home)
                            :part-of (and parent (key parent))
                            :function (lambda () (call-test key))
                            :documentation description
                            :location location)
    (pushnew 'one-at-a-time (meridian:suite-once-fixtures (package-name home)))
    ;; It may be defined later.
    (labels ((check (combination)
               (dolist (item combination)
                 (cond ((logical-p item) (check (rest item)))
                       ((find-reference item test))
                       (t (warn "~s depends on ~s, which is not defined (yet)."
                                test item))))))
      (check (rest (combination test))))
    test))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun split-options (body)
    (loop while (keywordp (first body))
          do (when (null (rest body))
               (error "The option ~s has no value." (first body)))
          collect (pop body) into options
          collect (pop body) into options
          finally (return (values options body))))

  (defun definition-p (form)
    (and (consp form) (eq (first form) 'define-test)))

  (defun remove-options (options &rest keys)
    (loop for (key value) on options by #'cddr
          unless (member key keys)
            collect key and collect value))

  (defun split-name (name options)
    "Returns (values name parent)."
    (when (and (consp name) (getf options :parent))
      (error "~s has a parent in its name and another in its options." name))
    (if (consp name)
        (values (second name) (first name))
        (values name (getf options :parent)))))

(defmacro define-test (name &body options-and-body)
  "Define the test NAME, or (PARENT NAME).  The body may start with the options
:PARENT, :HOME, :DESCRIPTION, :DEPENDS-ON, :FIX, :TIME-LIMIT, :SKIP, :SERIAL,
:COMPILE-AT and :DEFUN."
  (multiple-value-bind (options body) (split-options options-and-body)
    (multiple-value-bind (name parent) (split-name name options)
      (let* ((known '(:parent :home :description :depends-on :dependencies
                      :fix :fixtures :time-limit :skip :skipped-children :serial
                      :compile-at :defun))
             (compile-at (getf options :compile-at :compile-time))
             (home (getf options :home))
             (home-form (or home (package-name *package*)))
             (definitions (remove-if-not #'definition-p body)))
        (check-type compile-at (member :compile-time :execute))
        (loop for (key nil) on options by #'cddr
              unless (member key known)
                do (error "Unknown option ~s in test ~s.  The options are ~
                           ~{~s~^, ~}." key name known))
        `(progn
           (ensure-definition
            ',name ,home-form (meridian:here)
            (list ,@(loop for form in (remove-if #'definition-p body)
                          collect (if (eq compile-at :execute)
                                      `(lambda () (call-compile ',form))
                                      `(lambda () ,form))))
            :parent ',parent
            ,@(loop for (key value) on (remove-options options :parent :home
                                                       :compile-at :defun)
                    by #'cddr
                    collect key collect `',value))
           ,@(loop for (operator subname . rest) in definitions
                   collect `(,operator (,name ,subname)
                              ,@(when home `(:home ,home))
                              ,@rest))
           ,@(when (getf options :defun)
               `((defun ,(if (stringp name) (read-from-string name) name)
                     (&rest arguments)
                   (apply #'test (find-test ',name ,home-form) arguments))))
           ',name)))))

(defmacro define-and-run (name options-and-body &rest arguments)
  (let ((options (split-options options-and-body)))
    `(progn
       (define-test ,name ,@options-and-body)
       (eval-when (:execute)
         (test (find-test ',(split-name name options)
                          ,(or (getf options :home) (package-name *package*)))
               ,@arguments)))))

(defmacro define-test+run (name &body options-and-body)
  "Define a test, and run it if this is evaluated rather than compiled."
  `(define-and-run ,name ,options-and-body))

(defmacro define-test+run-interactively (name &body options-and-body)
  `(define-and-run ,name ,options-and-body :report 'interactive))

;;; ------------------------------------------------------------------
;;; Dependencies: (AND/OR/NOT item...), where an item is another of those, or a
;;; reference to a test.

(define-condition not-run (meridian:test-skip) ()
  (:documentation "A test is skipped before any of it has run."))

(defun not-run (control &rest arguments)
  (error 'not-run :reason (apply #'format nil control arguments)))

(defun logical-p (item)
  (and (consp item) (member (first item) '(:and :or :not))))

(defun combination (test)
  (let ((given (depends-on test)))
    (if (logical-p given) given (cons :and given))))

(defun shuffle (list)
  (let ((vector (coerce list 'vector)))
    (loop for i from 0 below (length vector)
          do (rotatef (aref vector i)
                      (aref vector (+ i (random (- (length vector) i))))))
    (coerce vector 'list)))

(defun children (test)
  (if (serial test) (%children test) (shuffle (%children test))))

(defun skipped-children (test)
  (loop for reference in (skip-designators test)
        for child = (find-reference reference test)
        if child collect child
        else do (warn "~s skips ~s, which does not exist." test reference)))

(defun dependencies (test)
  "The dependencies of TEST and its ancestors, with tests for references."
  (labels ((resolve (item)
             (if (logical-p item)
                 (cons (first item) (mapcar #'resolve (rest item)))
                 (let ((found (find-reference item test)))
                   (cond ((null found)
                          (error "~s depends on ~s, which does not exist." test item))
                         ((loop for ancestor = test then (parent ancestor)
                                while ancestor thereis (eq ancestor found))
                          (error "~s depends on ~s, which it is a part of."
                                 test found))
                         (t found))))))
    (let ((own (resolve (combination test))))
      (if (parent test)
          (list :and own (dependencies (parent test)))
          own))))

(defun outcome (result)
  "What Parachute calls the status of RESULT."
  (cond ((null result) :unknown)
        ((not (meridian:passed-p result)) :failed)
        ((and (eq (meridian:result-status result) :skipped)
              (or (not (typep result 'meridian:test-result))
                  (typep (meridian:result-condition result) 'not-run)))
         :skipped)
        (t :passed)))

(defun run-dependencies (item)
  (if (listp item)
      (mapc #'run-dependencies (rest item))
      (meridian:ensure-test (key item))))

(defun satisfied-p (item)
  (if (listp item)
      (ecase (first item)
        (:and (every #'satisfied-p (rest item)))
        (:or (some #'satisfied-p (rest item)))
        (:not (notany #'satisfied-p (rest item))))
      (eq :passed (outcome (meridian:find-result (key item))))))

;;; ------------------------------------------------------------------
;;; What a test does

(defvar *forced-status* nil "That of the innermost WITH-FORCED-STATUS.")
(defvar *skipped* nil "A list whose car has what the current block skipped.")

(defun call-test (key)
  (let ((test (or (registered key) (error "The test ~s was removed." key)))
        (*forced-status* nil))
    (let ((dependencies (dependencies test)))
      (run-dependencies dependencies)
      (unless (satisfied-p dependencies)
        ;; They inherit these dependencies, so each is skipped too.
        (run-children test)
        (not-run "Its dependencies did not pass.")))
    (let ((*package* (home test))
          (start (get-internal-real-time)))
      (call-with-fixtures
       (lambda ()
         (call-noting-skips
          (lambda ()
            (meridian:call-recording-errors (lambda () (call-body test)))
            (run-children test)
            (check-time-limit test start))))
       (fixtures test)))))

(defun call-body (test)
  (flet ((body ()
           (mapc #'funcall (if (serial test) (thunks test) (shuffle (thunks test))))))
    (if (and *abort-on-timeout-p* (time-limit test))
        ;; CHECK-TIME-LIMIT reports it.
        #+sbcl (handler-case (sb-ext:with-timeout (time-limit test) (body))
                 (sb-ext:timeout ()))
        #-sbcl (body)
        (body))))

(defun check-time-limit (test start)
  (let ((limit (time-limit test))
        (duration (/ (- (get-internal-real-time) start)
                     internal-time-units-per-second)))
    (when (and limit (< limit duration))
      (meridian:record-check nil `(:time-limit ,limit) nil '()
                             "The test took ~,3fs." (list duration)))))

(defun run-children (test)
  (let ((skipped (and (skip-designators test) (skipped-children test))))
    (dolist (child (children test))
      ;; It has run already if something depended on it.
      (unless (meridian:find-result (key child))
        (let ((result nil))
          (meridian:call-with-subtest
           (string (name child))
           (lambda ()
             (setf result (meridian:current-test-result))
             (when (member child skipped)
               (not-run "Skipped by ~a." (name test)))
             (call-test (key child)))
           :location (meridian:test-location (meridian:find-test (key child))))
          ;; There is none if only another subtest was selected.
          (when result
            (setf (meridian:find-result (key child)) result)))))))

(defun call-noting-skips (thunk)
  "Call THUNK as the body of a block.  If all that it did was to skip, so is the
block; otherwise, print what it skipped."
  (let ((*skipped* (list '())))
    (multiple-value-prog1 (funcall thunk)
      (let ((result (meridian:current-test-result))
            (reasons (remove-duplicates (reverse (car *skipped*)) :test #'equal)))
        (cond ((or (null result) (plusp (meridian:check-count result)))
               (format t "~&~{Skipped: ~a~%~}" reasons))
              (reasons
               (meridian:skip "~{~a~^; ~}" reasons))
              ((find :skipped (meridian:result-subtests result)
                     :key #'meridian:result-status)
               (meridian:skip "Everything in it was skipped.")))))))

(defmacro with-shuffling (&body body)
  "Evaluate the forms in BODY in random order."
  `(mapc #'funcall (shuffle (list ,@(loop for form in body
                                          collect `(lambda () ,form))))))

;;; ------------------------------------------------------------------
;;; Checks

(defun describe-check (thunk)
  (and thunk (funcall thunk)))

(defun record (passed form location values description)
  (meridian:record-check passed form location values
                         (and description "~a") (list description)))

(defun record-forced (form location description)
  "Record a check that is not made."
  (ecase *forced-status*
    (:passed (record t form location '() description))
    (:failed (meridian:call-with-expected-failures
              (lambda () (record nil form location '() description))
              :strict nil))
    ;; WITH-FORCED-STATUS has the reason.
    ((:skipped :unknown :tentative)))
  nil)

(defun condition-values (condition)
  (list (cons :signalled (type-of condition))
        (cons :message (meridian:printed-representation condition :escape nil))))

(defun call-check (thunk form location description)
  "Call THUNK, which returns whether the check passed, the alist to report, and
the list of values to return.  An error is a failed check."
  (if *forced-status*
      (record-forced form location (describe-check description))
      (multiple-value-bind (passed values returned)
          (block nil
            (handler-bind
                ((error (lambda (condition)
                          (unless (eq meridian:*on-failure* :debug)
                            (return (values nil (condition-values condition) '()))))))
              (funcall thunk)))
        (record passed form location values (describe-check description))
        (values-list returned))))

(defun compare (comparison value expected positive)
  "Whether COMPARISON is true, or if not POSITIVE, false.  An error is neither.
The second value is an alist that explains it."
  (handler-case
      (let ((result (funcall comparison value expected)))
        (if positive result (not result)))
    (error (condition)
      (values nil (list (cons comparison condition))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun function-form (comparison)
    (if (or (consp comparison) (constantp comparison))
        comparison
        `',comparison))

  (defun unquote (type)
    (if (and (consp type) (eq (first type) 'quote)) (second type) type))

  (defun description-form (description arguments)
    (and description `(lambda () (format nil ,description ,@arguments)))))

(defmacro check-truth (whole form positive description arguments)
  `(call-check (lambda ()
                 (meridian:with-form-values (value values) ,form
                   (values ,(if positive 'value '(not value)) values (list value))))
               ',whole (meridian:here) ,(description-form description arguments)))

(defmacro true (form &optional description &rest arguments)
  `(check-truth (true ,form) ,form t ,description ,arguments))

(defmacro false (form &optional description &rest arguments)
  `(check-truth (false ,form) ,form nil ,description ,arguments))

(defun check-comparison (comparison expected-form expected-thunk thunk value-form
                         positive form location description)
  ;; An error in what is expected is one in the test.
  (let ((expected (unless *forced-status* (funcall expected-thunk))))
    (call-check (lambda ()
                  (let* ((returned (multiple-value-list (funcall thunk)))
                         (value (first returned)))
                    (multiple-value-bind (passed problem)
                        (compare comparison value expected positive)
                      (values passed
                              (list* (cons value-form value)
                                     (cons expected-form expected)
                                     problem)
                              returned))))
                form location description)))

(defmacro is (comparison expected form &optional description &rest arguments)
  "Check that COMPARISON is true of the value of FORM and that of EXPECTED."
  `(check-comparison ,(function-form comparison)
                     ',expected (lambda () ,expected) (lambda () ,form) ',form t
                     '(is ,comparison ,expected ,form) (meridian:here)
                     ,(description-form description arguments)))

(defmacro isnt (comparison expected form &optional description &rest arguments)
  `(check-comparison ,(function-form comparison)
                     ',expected (lambda () ,expected) (lambda () ,form) ',form nil
                     '(isnt ,comparison ,expected ,form) (meridian:here)
                     ,(description-form description arguments)))

(defun check-values (comparisons expected-thunk thunk positive form location
                     description)
  (let ((expected (unless *forced-status* (funcall expected-thunk))))
    (call-check (lambda ()
                  (let* ((returned (multiple-value-list (funcall thunk)))
                         (problems '())
                         (passed (= (length returned) (length expected))))
                    (loop for comparison in comparisons
                          for value in returned
                          for wanted in expected
                          do (multiple-value-bind (fine problem)
                                 (compare comparison value wanted positive)
                               (unless fine (setf passed nil))
                               (setf problems (append problems problem))))
                    (values passed
                            (list* (cons :values returned)
                                   (cons :expected expected)
                                   problems)
                            returned)))
                form location description)))

(defmacro check-values-form (operator form body positive)
  "BODY is (COMPARISON EXPECTED)..., and then maybe a description."
  (let* ((end (or (position-if #'stringp body) (length body)))
         (pairs (subseq body 0 end))
         (description (nthcdr end body)))
    `(check-values (list ,@(loop for (comparison) in pairs
                                 collect (function-form comparison)))
                   (lambda () (list ,@(mapcar #'second pairs)))
                   (lambda () ,form) ,positive
                   '(,operator ,form ,@pairs) (meridian:here)
                   ,(description-form (first description) (rest description)))))

(defmacro is-values (form &body body)
  "Check each value of FORM: (is-values (f) (= 1) (equal \"a\") \"description\")."
  `(check-values-form is-values ,form ,body t))

(defmacro isnt-values (form &body body)
  `(check-values-form isnt-values ,form ,body nil))

(defun check-type-of (type thunk value-form form location description)
  (call-check (lambda ()
                (let* ((returned (multiple-value-list (funcall thunk)))
                       (value (first returned)))
                  (values (typep value type)
                          (list (cons value-form value) (cons :expected type))
                          returned)))
              form location description))

(defmacro of-type (type form &optional description &rest arguments)
  `(check-type-of ',(unquote type) (lambda () ,form) ',form
                  '(of-type ,type ,form) (meridian:here)
                  ,(description-form description arguments)))

(defmacro fail (form &optional (type 'error) description &rest arguments)
  "Check that FORM signals a condition of TYPE, which is returned."
  `(check-type-of ',(unquote type)
                  (lambda ()
                    (handler-case (progn ,form nil)
                      (,(unquote type) (condition) condition)))
                  :signalled '(fail ,form ,type) (meridian:here)
                  ,(description-form description arguments)))

(defmacro fail-compile (form &optional (type 'error) description &rest arguments)
  "Check that compiling FORM signals a condition of TYPE."
  `(check-type-of ',(unquote type)
                  (lambda () (compilation-condition ',form ',(unquote type)))
                  :signalled '(fail-compile ,form ,type) (meridian:here)
                  ,(description-form description arguments)))

(defmacro finish (form &optional description &rest arguments)
  "Check that FORM returns."
  `(check-finish (lambda () ,form) '(finish ,form) (meridian:here)
                 ,(description-form description arguments)))

(defun check-finish (thunk form location description)
  (let ((left t))
    (unwind-protect
         (multiple-value-prog1
             (call-check (lambda () (values t '() (multiple-value-list (funcall thunk))))
                         form location description)
           (setf left nil))
      ;; By THROW and the like.
      (when left
        (record nil form location '() (describe-check description))))))

;;; ------------------------------------------------------------------
;;; Compiling

(defun original-condition (condition)
  "What the compiler wrapped in CONDITION, if it did."
  (declare (ignorable condition))
  (or #+sbcl
      (when (typep condition 'sb-c:compiler-error)
        (ignore-errors (slot-value condition 'sb-kernel::condition)))
      #+ecl
      ;; Its package may not exist before the compiler is loaded.
      (when (string= (type-of condition) '#:compiler-error)
        (ignore-errors
         (find-if (lambda (argument) (typep argument 'condition))
                  (slot-value condition 'si::format-arguments))))
      condition))

(defun compile-form (form type)
  "Compile FORM quietly.  Returns the function, whether that failed, and the
first condition of TYPE that this signalled."
  (let ((noticed nil))
    (flet ((notice (condition)
             (let ((condition (original-condition condition)))
               (when (and (null noticed) (typep condition type))
                 (setf noticed condition)))))
      (handler-case
          (multiple-value-bind (function warned failed)
              (let ((*error-output* (make-broadcast-stream)))
                (handler-bind ((condition #'notice)
                               (warning #'muffle-warning))
                  (compile nil `(lambda () ,form))))
            (declare (ignore warned))
            (values function failed noticed))
        (error (condition)
          (notice condition)
          (values nil t noticed))))))

#+sbcl
(defun call-seeing-signals (type thunk)
  "Call THUNK, but if a condition of TYPE is signalled in it, even one that is
handled there, return that instead."
  (block nil
    (let ((sb-ext:*invoke-debugger-hook*
            (lambda (condition hook)
              (declare (ignore hook))
              (return (first (simple-condition-format-arguments condition)))))
          (*break-on-signals* type))
      (funcall thunk))))

(defun compilation-condition (form type)
  (flet ((find-condition () (nth-value 2 (compile-form form type))))
    (or (find-condition)
        ;; The compiler replaces errors in macros with its own.
        #+sbcl (call-seeing-signals type #'find-condition))))

(defun call-compile (form)
  (multiple-value-bind (function failed condition)
      (compile-form form '(or error warning))
    (if failed
        (error "The test form failed to compile~@[:~%~a~]" condition)
        (funcall function))))

;;; ------------------------------------------------------------------
;;; Blocks

(defmacro group ((name &optional description &rest arguments) &body body)
  "Give the checks in BODY a result of their own."
  `(meridian:call-with-subtest
    ,(if description
         `(format nil "~a: ~?" ',name ,description (list ,@arguments))
         `(string ',name))
    (lambda () (call-noting-skips (lambda () ,@body)))
    :location (meridian:here)))

(defmacro with-forced-status ((status &optional description &rest arguments)
                              &body body)
  "Evaluate BODY, but instead of making its checks give them STATUS."
  `(call-with-forced-status ,status ,(description-form description arguments)
                            (lambda () ,@body)))

(defun call-with-forced-status (status description thunk)
  (unless (member status '(:passed :failed))
    (push (or (describe-check description) "No reason given.") (car *skipped*)))
  (let ((*forced-status* status))
    (meridian:call-recording-errors thunk))
  nil)

(defmacro skip (description &body body)
  "Skip the checks in BODY.  DESCRIPTION is a string, or a list of a format
string and its arguments."
  `(with-forced-status (:skipped ,@(if (listp description)
                                       description
                                       (list description)))
     ,@body))

(defun featurep (expression)
  (if (consp expression)
      (ecase (first expression)
        ((and :and) (every #'featurep (rest expression)))
        ((or :or) (some #'featurep (rest expression)))
        ((not :not) (not (featurep (second expression)))))
      (and (find expression *features* :test #'string=) t)))

(defmacro skip-on (features description &body body)
  "Skip the checks in BODY if any of FEATURES is present."
  `(flet ((body () ,@body))
     (if (featurep '(or ,@features))
         (skip ,description (body))
         (body))))

;;; ------------------------------------------------------------------
;;; Fixtures: what to restore after a test

(defvar *fixture-captures* (make-hash-table :test 'eql))
(defvar *fixture-restores* (make-hash-table :test 'eql))

(defmacro define-fixture-capture (name lambda-list &body body)
  "Say how to capture the NAME of a symbol.  BODY returns the value, and whether
there is one."
  `(progn (setf (gethash ',name *fixture-captures*) (lambda ,lambda-list ,@body))
          ',name))

(defmacro define-fixture-restore (name lambda-list &body body)
  `(progn (setf (gethash ',name *fixture-restores*) (lambda ,lambda-list ,@body))
          ',name))

(defun locked-p (symbol)
  (let ((package (symbol-package symbol)))
    (or (eq package (find-package '#:cl))
        #+sbcl (and package (sb-ext:package-locked-p package)))))

(define-fixture-capture variable (symbol)
  (when (and (boundp symbol) (not (constantp symbol)))
    (values (symbol-value symbol) t)))

(define-fixture-restore variable (symbol value)
  (setf (symbol-value symbol) value))

(define-fixture-capture macro (symbol)
  (when (and (macro-function symbol) (not (locked-p symbol)))
    (values (macro-function symbol) t)))

(define-fixture-restore macro (symbol value)
  (setf (macro-function symbol) value))

(define-fixture-capture function (symbol)
  (when (and (fboundp symbol) (not (macro-function symbol))
             (not (special-operator-p symbol)) (not (locked-p symbol)))
    (values (fdefinition symbol) t)))

(define-fixture-restore function (symbol value)
  (setf (fdefinition symbol) value))

(defun package-fixtures (package)
  (let ((symbols '()))
    (do-symbols (symbol (the-package package))
      (pushnew symbol symbols))
    (mapcan #'capture-symbol symbols)))

(defun capture-symbol (symbol)
  (let ((captured (loop for type being the hash-keys of *fixture-captures*
                          using (hash-value capture)
                        for (value captured-p)
                          = (multiple-value-list (funcall capture symbol))
                        when captured-p collect (cons type value))))
    (and captured (list (cons symbol captured)))))

(defun capture-fixtures (fixture)
  "Capture a symbol, or all in a package, which is named by a string or keyword."
  (if (and (symbolp fixture) (symbol-package fixture) (not (keywordp fixture)))
      (capture-symbol fixture)
      (package-fixtures fixture)))

(defun restore-fixtures (captured)
  (loop for (symbol . values) in captured
        do (loop for (type . value) in values
                 do (funcall (gethash type *fixture-restores*) symbol value))))

(defun call-with-fixtures (function fixtures)
  (if (null fixtures)
      (funcall function)
      (let ((captured (mapcan #'capture-fixtures (copy-list fixtures))))
        (unwind-protect (funcall function)
          (restore-fixtures captured)))))

(defmacro with-fixtures (fixtures &body body)
  `(call-with-fixtures (lambda () ,@body) ,fixtures))

;;; ------------------------------------------------------------------
;;; Running

(defun resolve-tests (designator)
  (etypecase designator
    (test (list designator))
    (list (mapcan #'resolve-tests (copy-list designator)))
    (package (package-tests designator))
    ((or symbol string)
     (let ((test (find-test designator)))
       (cond (test (list test))
             ((find-package designator) (package-tests designator))
             (t (error "No test or package found for ~s." designator)))))))

(defun resolve-report (report show-listing)
  "Returns the reporter, whether it should be silent, and whether to debug."
  (let ((name (string report)))
    (cond ((string= name '#:plain) (if show-listing :verbose :dots))
          ((or (string= name '#:summary) (string= name '#:largescale)) :dots)
          ((string= name '#:quiet) (values :quiet t nil))
          ((string= name '#:interactive) (values :verbose nil t))
          (t (error "There is no report ~s.  Use PLAIN, SUMMARY, LARGESCALE, ~
                     QUIET or INTERACTIVE." report)))))

(defun test (designator &key (report 'plain) (show-listing t)
                             (stream *standard-output*) (output stream))
  "Run a test, a package, or a list of them, in order of definition, and return
the RUN-RESULT."
  (multiple-value-bind (reporter silent debug) (resolve-report report show-listing)
    (let* ((names (remove-duplicates (mapcar #'key (resolve-tests designator))
                                     :from-end t))
           (run (let ((*standard-output* (if silent (make-broadcast-stream) output)))
                  (if names
                      (meridian:run names
                                    :shuffle nil
                                    :reporter reporter
                                    :on-failure
                                    (if (or debug
                                            (not *silence-plain-compilation-errors-p*))
                                        :debug
                                        :continue))
                      ;; To MERIDIAN:RUN, no names mean all tests.
                      (progn (warn "There are no tests in ~s." designator)
                             (make-instance 'meridian:run-result)))))
           (exit (find-symbol "*EXIT-ON-TEST-FAILURES*" '#:cl-user)))
      (when (and exit (boundp exit) (symbol-value exit))
        (quit (meridian:passed-p run)))
      run)))

(defun quit (success)
  (uiop:quit (if success 0 100)))

(defun test-toplevel (designators &rest arguments)
  "Run tests as TEST does, and exit with code 0 if they passed, or else 100."
  (let ((success t))
    (dolist (designator (uiop:ensure-list designators))
      (unless (meridian:passed-p (apply #'test designator arguments))
        (setf success nil)))
    (quit success)))

(defun status (result)
  ":PASSED, :FAILED or, except for a whole run, :SKIPPED."
  (cond ((typep result 'meridian:run-result)
         (if (meridian:passed-p result) :passed :failed))
        ;; From WITH-FORCED-STATUS.
        ((and (typep result 'meridian:assertion-result)
              (eq (meridian:result-status result) :expected-failure))
         :failed)
        (t (outcome result))))

(defun results (result)
  "Everything in RESULT: tests, groups and checks."
  (loop for child in (meridian:result-children result)
        unless (typep child 'meridian:suite-result)
          collect child
        append (results child)))

(defun results-with-status (status result)
  (remove status (results result) :key #'status :test-not #'eq))

(defun tests-with-status (status run)
  "The tests in RUN that have STATUS."
  (loop for test in (all-tests)
        when (eq status (gethash (key test) (outcomes run)))
          collect test))

(defun outcomes (run)
  (let ((table (make-hash-table :test 'eq)))
    (labels ((note (result package)
               (let ((test (find-in (meridian:result-name result) package)))
                 (when test
                   (setf (gethash (key test) table) (status result))))))
      (dolist (result (results run) table)
        (when (typep result 'meridian:test-result)
          (let ((package (find-package (meridian:result-suite-name result))))
            (when package (note result package))))))))
