;;;; reproducible.lisp --- Seeds, expected failures, and lines despite #.

(defpackage #:mr-reproducible
  (:use #:cl #:meridian))

(in-package #:mr-reproducible)

(defvar *drawn* '())
(defvar *lock* (mr-threads:make-lock))

(defun draw ()
  (let ((numbers (loop repeat 5 collect (random 1000000))))
    (mr-threads:with-lock-held (*lock*)
      (push numbers *drawn*))))

(deftest draws ()
  (draw)
  (pass))

(deftest draws-too ()
  (draw)
  (pass))

(deftest expects-a-failure-in-vain ()
  (with-expected-failures (is (= 1 1))))

(deftest expects-a-failure-in-vain-then-fails ()
  (with-expected-failures (is (= 1 1)))
  (is (= 1 2)))

(deftest expects-a-failure-around-another ()
  (with-expected-failures
    (with-expected-failures (is (= 1 2)))))

;;; ------------------------------------------------------------------

(in-package #:meridian/test)

(defun drawn (names &rest arguments)
  "What the tests NAMES drew, sorted, because their order is not the point."
  (setf mr-reproducible::*drawn* '())
  (apply #'run-quietly names arguments)
  (sort (copy-list mr-reproducible::*drawn*) #'< :key #'first))

(deftest the-seed-determines-random-numbers ()
  (skip-in-a-worker)
  (let* ((both '(mr-reproducible::draws mr-reproducible::draws-too))
         (first (drawn both :seed 42)))
    (is (= 2 (length (remove-duplicates first :test #'equal))))
    (is (equal first (drawn both :seed 42)))
    (is (equal first (drawn (reverse both) :seed 42 :shuffle nil)))
    (is-not (equal first (drawn both :seed 43)))
    ;; Running a test alone does not change what it draws.
    (is (subsetp (drawn '(mr-reproducible::draws) :seed 42) first :test #'equal))
    (when (parallel-available-p)
      (is (equal first (drawn both :seed 42 :jobs 2))))))

(deftest a-run-leaves-the-random-state-alone ()
  (let* ((*random-state* (make-random-state t))
         (expected (random 1000000 (make-random-state nil))))
    (run-quietly '(mr-reproducible::draws))
    (is (= expected (random 1000000)))))

(deftest a-seed-is-reported-without-shuffling-too ()
  (is (= 42 (meridian:result-seed
             (run-quietly '(mr-reproducible::draws) :seed 42 :shuffle nil)))))

;;; ------------------------------------------------------------------

(deftest an-expected-failure-that-passes-fails-the-run ()
  (multiple-value-bind (run report)
      (run-quietly '(mr-reproducible::expects-a-failure-in-vain))
    (is (eq :unexpected-pass (meridian:result-status (only-test run))))
    (is-not (meridian:passed-p run))
    (is (search "unexpected pass" report))
    (is (search "1 unexpected pass;" report))
    (is (search "WITH-EXPECTED-FAILURES" report))
    (let ((junit (with-output-to-string (stream)
                   (meridian:write-results run :junit stream))))
      (is (search "failures=\"1\"" junit))
      (is (search "type=\"unexpected-pass\"" junit)))
    (dolist (format '(:tap :github :sexp))
      (is (search "WITH-EXPECTED-FAILURES"
                  (with-output-to-string (stream)
                    (meridian:write-results run format stream)))))))

(deftest a-failure-outranks-an-unexpected-pass ()
  (is (eq :failed
          (meridian:result-status
           (only-test
            (run-quietly '(mr-reproducible::expects-a-failure-in-vain-then-fails)))))))

(deftest an-expected-failure-counts-for-enclosing-forms ()
  (is (eq :expected-failure
          (meridian:result-status
           (only-test
            (run-quietly '(mr-reproducible::expects-a-failure-around-another)))))))

;;; ------------------------------------------------------------------

(defpackage #:mr-read-eval
  (:use #:cl #:meridian))

(defvar mr-read-eval::*list* '(1 (2 3)))

(defparameter *read-eval-source* "(in-package #:mr-read-eval)
(defvar *unused* '#.(list 1 2))
#+#.(cl:if t '(:and) '(:or))
(defvar *used* t)
(deftest exact-before ()
  (is (= 1 2))
  (list '#.(list 1 (list 2 3))))
(deftest exact-after-a-variable ()
  (list '#.*list*)
  (is (= 1 2)))
(deftest inexact-after-a-call ()
  (list '#.(list 1 (list 2 3)))
  (is (= 1 2)))
")

(defun failure-lines (source names)
  "Load SOURCE from a file, and return the line of each test's failed check."
  (uiop:with-temporary-file (:stream stream :pathname path :type "lisp"
                             :direction :output)
    (write-string source stream)
    :close-stream
    (unwind-protect
         (progn
           (let ((*package* *package*))
             (handler-bind ((warning #'muffle-warning)) (load path)))
           (loop for name in names
                 for check = (first (meridian:result-assertions
                                     (only-test (run-quietly (list name)))))
                 collect (meridian:location-line
                          (meridian:resolve-location
                           (meridian:result-location check)))))
      (mapc #'meridian:remove-test names))))

(deftest read-time-evaluation-does-not-hide-the-line ()
  (needs-exact-locations)
  (skip-in-a-worker)
  ;; Without the #+#. form, which would have to be evaluated.
  (let ((source (remove-lines "#+#." *read-eval-source*)))
    (is (equal '(5 9 10)
               (failure-lines source '(mr-read-eval::exact-before
                                       mr-read-eval::exact-after-a-variable
                                       ;; The line of the DEFTEST.
                                       mr-read-eval::inexact-after-a-call)))))
  ;; Where a form might have been skipped, forms cannot be counted, so this too
  ;; is the line of the DEFTEST.
  (is (equal '(5)
             (failure-lines *read-eval-source* '(mr-read-eval::exact-before)))))

(defun remove-lines (prefix text)
  (format nil "~{~a~%~}"
          (remove-if (lambda (line) (eql 0 (search prefix line)))
                     (meridian::split-lines text))))
