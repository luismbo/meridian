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

(defclass test ()
  ((name          :initarg :name          :reader test-name)
   (function      :initarg :function      :accessor test-function)
   (tags          :initarg :tags          :initform nil :reader test-tags)
   (fixtures      :initarg :fixtures      :initform nil :reader test-fixtures)
   (timeout       :initarg :timeout       :initform nil :reader test-timeout)
   (location      :initarg :location      :initform nil :reader test-location)
   (documentation :initarg :documentation :initform nil :reader test-documentation)
   (suite         :initarg :suite         :initform nil :reader %explicit-suite)))

(defmethod print-object ((test test) stream)
  (print-unreadable-object (test stream :type t)
    (format stream "~a::~a" (test-suite-name test) (test-name test))))

(defun test-suite-name (test)
  "A test's suite is its symbol's package, unless one was given explicitly
at definition time or by *SUITE*."
  (or (%explicit-suite test)
      (let ((package (symbol-package (test-name test))))
        (if package (package-name package) "#:UNINTERNED"))))

(defun register-test (name &rest initargs)
  (let ((test (apply #'make-instance 'test :name name initargs)))
    (unless (gethash name *tests*)
      (push name *definition-order*))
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

(defun select-tests (designator &key tags exclude-tags)
  "Resolve DESIGNATOR to a list of TEST objects.
NIL / :ALL       every test
:FAILED          whatever failed in the last run, here or in the state file
a list           those test names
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
                ((listp designator)
                 (loop for name in designator
                       collect (or (find-test name)
                                   (error "There is no test named ~s." name))))
                ((and (symbolp designator) (find-test designator))
                 (list (find-test designator)))
                (t (let ((found (all-tests designator)))
                     (unless found
                       (error "Nothing selected: ~s names neither a test nor a ~
                               non-empty suite." designator))
                     found)))))
    (remove-if-not (lambda (test) (tag-match-p test tags exclude-tags)) tests)))

;;; ------------------------------------------------------------------

(defmacro deftest (name options &body body)
  "Define a test named NAME.

OPTIONS is a plist:
  :tags (...)      keywords for selection, orthogonal to the suite
  :fixtures (...)  fixture specs, the first outermost
  :timeout n       give up on this test after n seconds
  :function t      also intern an ordinary function of this name
  :suite \"NAME\"    override the package-derived suite

Tests are not functions by default; run one with (RUN 'NAME)."
  (let* ((options (if (listp options) options (list options)))
         (tags (getf options :tags))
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
