;;;; registry.lisp --- Tests are named objects.  A suite is a package.

(in-package #:meridian)

(defvar *tests* (make-hash-table :test 'eq)
  "Maps a test's name symbol to its TEST object.")

(defvar *definition-order* '()
  "Test names, most recently defined first.")

(defvar *suite* nil
  "A suite name overriding the package-derived one for DEFTEST, or NIL.

Meridian's own model is package-as-suite.  Stefil and 5am instead have an
explicit suite hierarchy, which their compatibility layers express by binding
this to a slash-separated name -- so SUITE-MATCH-P gives them nesting for
free, with no second hierarchy mechanism in the core.")

(defvar *define-test-functions* nil
  "When true, DEFTEST also interns an ordinary function of the test's name.
Off by default: a test named FOO would otherwise clash with the FOO it tests.
The compatibility layers for stefil and fiasco bind this to T.")

(defun load-stamp ()
  "(file . write-date) for the file being loaded, or NIL at the REPL."
  (when *load-truename*
    (cons (namestring *load-truename*)
          (ignore-errors (file-write-date *load-truename*)))))

(defclass test ()
  ((name          :initarg :name          :reader test-name)
   (function      :initarg :function      :accessor test-function)
   (tags          :initarg :tags          :initform nil :reader test-tags)
   (fixtures      :initarg :fixtures      :initform nil :reader test-fixtures)
   (timeout       :initarg :timeout       :initform nil :reader test-timeout)
   (location      :initarg :location      :initform nil :reader test-location)
   (documentation :initarg :documentation :initform nil :reader test-documentation)
   (suite         :initarg :suite         :initform nil :reader %explicit-suite)
   ;; The name of a test that runs this one as a subtest, or NIL.
   (part-of       :initarg :part-of       :initform nil :reader test-part-of)
   ;; For a copy that runs only some subtests; see RESULT-ONLY.
   (only          :initarg :only          :initform nil :reader test-only)
   ;; Identifies the version of the file being loaded; see DUPLICATE-TEST-P.
   (load-stamp    :initform (load-stamp)  :reader test-load-stamp)))

(defmethod print-object ((test test) stream)
  (print-unreadable-object (test stream :type t)
    (format stream "~a::~a" (test-suite-name test) (test-name test))))

(defun test-suite-name (test)
  "A test's suite is its symbol's package, unless one was given explicitly
at definition time or by *SUITE*."
  (or (%explicit-suite test)
      (let ((package (symbol-package (test-name test))))
        (if package (package-name package) "#:UNINTERNED"))))

(defun duplicate-test-p (old new)
  "True when NEW is a second test of the same name, not OLD being reloaded.
That is: they come from different files, or from different places in one
version of one file.  An edited file has a new write date, so a test that
merely moved within it is not a duplicate."
  (let ((old-location (test-location old))
        (new-location (test-location new)))
    (when (and old-location new-location
               (test-load-stamp old) (test-load-stamp new))
      (let ((old-file (location-source-file old-location))
            (new-file (location-source-file new-location)))
        (and old-file new-file
             (or (string/= old-file new-file)
                 (and (equal (test-load-stamp old) (test-load-stamp new))
                      ;; Some know it only when compiling, or never.
                      (location-position old-location)
                      (location-position new-location)
                      (not (equal (location-position old-location)
                                  (location-position new-location))))))))))

(defun register-test (name &rest initargs)
  (let ((test (apply #'make-instance 'test :name name initargs))
        (old (gethash name *tests*)))
    (let ((location (test-location test)))
      (when location
        (setf (location-definition location) name
              (location-definition-package location)
              (location-package-name location))))
    (cond ((null old)
           (push name *definition-order*))
          ((duplicate-test-p old test)
           (warn "Test ~s, defined in ~a, replaces the one of the same name ~
                  defined in ~a."
                 name
                 (location-source-file (test-location test))
                 (location-source-file (test-location old)))))
    (setf (gethash name *tests*) test)
    name))

(defun find-test (name &optional (errorp nil))
  (or (gethash name *tests*)
      (when errorp (error "There is no test named ~s." name))))

(defun remove-test (name)
  (when (remhash name *tests*)
    (setf *definition-order* (delete name *definition-order*))
    t))

(defun remove-all-tests (&optional suite)
  "Forget every test, or every test in SUITE."
  (dolist (name (mapcar #'test-name (all-tests suite)))
    (remove-test name))
  (values))

(defun all-tests (&optional suite)
  "Every known test in definition order, optionally narrowed to SUITE."
  (let ((tests (loop for name in (reverse *definition-order*)
                     for test = (gethash name *tests*)
                     when test collect test)))
    (if suite
        (remove-if-not (lambda (test)
                         (suite-match-p (test-suite-name test) (suite-designator suite)))
                       tests)
        tests)))

(defun all-suites ()
  (sort (remove-duplicates (mapcar #'test-suite-name (all-tests)) :test #'string=)
        #'string<))

;;; ------------------------------------------------------------------
;;; Suite selection.  MY-LIB/TEST selects itself and MY-LIB/TEST/PARSER,
;;; which is the package-inferred-system naming convention doing double duty
;;; as a test hierarchy.

(defun tag-match-p (test tags exclude-tags)
  (and (or (null tags)
           (intersection tags (test-tags test)))
       (not (intersection exclude-tags (test-tags test)))))

(defun restrict-test (test paths)
  "A copy of TEST that runs only the subtests that PATHS lead to."
  (make-instance 'test :name (test-name test)
                       :function (test-function test)
                       :tags (test-tags test)
                       :fixtures (test-fixtures test)
                       :timeout (test-timeout test)
                       :location (test-location test)
                       :documentation (test-documentation test)
                       :suite (%explicit-suite test)
                       :part-of (test-part-of test)
                       :only paths))

(defun remove-parts (tests)
  "TESTS without those that others among them run, as told by :PART-OF."
  (let ((whole (loop for test in tests
                     unless (test-only test) collect (test-name test))))
    (flet ((part-p (test)
             (loop with seen = (list (test-name test))
                   for name = (test-part-of test) then (test-part-of parent)
                   for parent = (and name (find-test name))
                   while (and parent (not (member name seen)))
                   thereis (member name whole)
                   do (push name seen))))
      (remove-if #'part-p tests))))

(defun subtest-path-p (object)
  "True when OBJECT is (test-name label...)."
  (and (consp object) (stringp (second object))))

(defun find-listed-tests (list)
  "The tests in LIST, whose elements are names or (name label...).  Several
subtests of one test make one test."
  (loop for (item . rest) on list
        for name = (if (subtest-path-p item) (first item) item)
        for test = (or (find-test name)
                       (error "There is no test named ~s." name))
        for before = (ldiff list rest)
        if (not (subtest-path-p item))
          collect test
        else unless (or (member name list)
                        (find name (butlast before)
                              :key (lambda (item) (if (consp item) (first item)))))
          collect (restrict-test
                   test
                   (loop for other in list
                         when (and (consp other) (eq (first other) name))
                           collect (rest other)))))

(defun select-tests (designator &key tags exclude-tags)
  "Resolve DESIGNATOR to a list of TEST objects.
NIL / :ALL       every test
:FAILED          whatever failed in the last run, here or in the state file
a list           those test names, or (name label...) for a subtest
(name label...)  that one subtest
a test name      that one test
a package name   that suite and its children"
  (let ((tests
          (cond ((or (null designator) (eq designator :all)) (all-tests))
                ;; No error when nothing failed: an empty rerun is a result,
                ;; not a mistake.
                ((eq designator :failed)
                 (loop for name in (previously-failed-names)
                       for test = (find-test name)
                       when test collect test))
                ((subtest-path-p designator) (find-listed-tests (list designator)))
                ((listp designator) (find-listed-tests designator))
                ((and (symbolp designator) (find-test designator))
                 (list (find-test designator)))
                (t (let ((found (all-tests designator)))
                     (unless found
                       (error "Nothing selected: ~s names neither a test nor a ~
                               non-empty suite." designator))
                     found)))))
    (remove-parts
     (remove-if-not (lambda (test) (tag-match-p test tags exclude-tags)) tests))))

;;; ------------------------------------------------------------------

(defun check-deftest-options (name options)
  "Reject a misspelled option: ignoring (:TAG (:SLOW)) would quietly run, or
skip, the wrong tests."
  (let ((known '(:tags :fixtures :timeout :function :suite)))
    (unless (and (proper-list-p options) (evenp (length options)))
      (error "The options of test ~s are not a property list: ~s" name options))
    (loop for (key nil) on options by #'cddr
          unless (member key known)
            do (error "Unknown option ~s in test ~s.  The options are ~{~s~^, ~}."
                      key name known))))

(defmacro deftest (name options &body body)
  "Define a test named NAME.

OPTIONS is a plist:
  :tags (...)      keywords for selection, orthogonal to the suite
  :fixtures (...)  fixture specs, the first outermost
  :timeout n       give up on this test after n seconds
  :function t      also intern an ordinary function of this name
  :suite \"NAME\"    override the package-derived suite

Tests are not functions by default; run one with (RUN 'NAME)."
  (check-deftest-options name options)
  (let* ((tags (getf options :tags))
         (fixtures (getf options :fixtures))
         (timeout (getf options :timeout))
         (suite (getf options :suite))
         (function-spec (getf options :function :default))
         (documentation (and (stringp (first body)) (rest body) (first body)))
         (interns-function
           (if (eq function-spec :default) *define-test-functions* function-spec)))
    `(progn
       (register-test ',name
                      :function ,(if fixtures
                                     `(lambda ()
                                        (call-with-fixtures
                                         (list ,@(mapcar #'expand-fixture-spec fixtures))
                                         (lambda () ,@body)))
                                     `(lambda () ,@body))
                      :fixtures ',fixtures
                      :timeout ,timeout
                      :tags ',(if (listp tags) tags (list tags))
                      :suite (or ,suite *suite*)
                      :documentation ,documentation
                      :location (here))
       ,@(when interns-function
           `((defun ,name () (run (list ',name)))))
       ',name)))
