;;;; parachute.lisp --- Tests for the Parachute layer, and for what the core has
;;;; for it.

(defpackage #:mc-parachute (:use #:cl #:parachute))
(in-package #:mc-parachute)

(defvar *trace* '())
(defvar *global* 1)
(defun note (what) (push what *trace*) t)
(defun redefined () :original)
(defmacro broken-macro () (error "in a macro"))

(define-test comparisons
  (true (= 1 1))
  (false (= 1 2))
  (is = 5 (+ 2 3))
  (isnt = 5 6)
  (is #'eql 1 1)
  (is (lambda (value expected) (< expected value)) 1 2)
  (of-type symbol 'foo)
  (of-type 'symbol 'foo)
  (finish (+ 1 1))
  (is-values (values 1 "a") (= 1) (equal "a") "some ~a" "text")
  (isnt-values (values 1 2) (= 2) (= 3))
  (is-values (values))
  (fail (error "x"))
  (fail (warn "x") warning)
  (fail (warn "x") 'warning))

(define-test failures
  (true (= 1 2))
  (false 1)
  (is = 1 (+ 1 1) "100% ~a" 'wrong)
  (isnt = 1 1)
  (is-values (values 1) (= 1) (= 2))
  (is-values (values 1 2) (= 1))
  (isnt-values (values 1 2) (= 1) (= 3))
  (of-type integer "a")
  (fail 'happy)
  (fail (error "x") type-error)
  (finish (error "x"))
  (true (error "in ~a" 'true))
  (is no-such-function 'a 'a)
  (isnt = 1 'a))

(define-test returns
  (is eql 3 (true (+ 1 2)))
  (of-type error (fail (error "x"))))
(define-test thrown (catch 'out (finish (throw 'out 1))) (true t))

(define-test "a string" (true t))
(define-test list (true t))
(define-test compiled-late :compile-at :execute (true t))
(define-test compiled-badly :compile-at :execute (let ((1 2)) 3))
(define-test compiling
  (fail-compile (let ((1 2)) 3))
  (fail-compile (broken-macro))
  (fail-compile (+ 1 2)))
(define-test in-its-package (is eq (find-package '#:mc-parachute) *package*))
(define-test too-slow :time-limit 0.05 (sleep 0.1))
(define-test fast-enough :time-limit 60 (true t))
(define-test in-any-order :serial nil
  (true (note 1)) (true (note 2)) (true (note 3)))

(define-test skips-all (skip "later" (true (note :evaluated)) (true nil)))
(define-test skips-some (true t) (skip ("not on ~a" 'this) (true nil)))
(define-test skips-errors (skip "later" (error "x")) (note :went-on))
(define-test skips-on (skip-on (common-lisp nonesuch) "it is there" (true nil)))
(define-test skips-not (skip-on (nonesuch) "it is there" (true nil)))
(define-test forces
  (with-forced-status (:failed) (true (note :evaluated)))
  (with-forced-status (:passed) (true nil)))
(define-test groups
  (group (one "number ~d" 1) (true nil))
  (group (two) (error "x"))
  (group (three) (true t)))

;;; Dependencies

(define-test good (note 'good) (true t))
(define-test bad (note 'bad) (true nil))
(handler-bind ((warning #'muffle-warning))
  (define-test before-its-dependency :depends-on (defined-later)
    (note 'before-its-dependency))
  (define-test on-missing :depends-on (nonesuch) (note :never))
  (define-test cycle-a :depends-on (cycle-b) (note :never)))
(define-test defined-later (note 'defined-later) (true t))
(define-test cycle-b :depends-on (cycle-a) (note :never))
(define-test on-good :depends-on (good) (true t))
(define-test on-bad :depends-on (bad) (note :never))
(define-test on-skipped :depends-on (on-bad) (note :never))
(define-test on-not-bad :depends-on (:not bad) (true t))
(define-test on-either :depends-on (:or bad good) (true t))
(define-test on-nested :depends-on (:and good (:not (:and good bad))) (true t))
(define-test on-packaged :depends-on ((#:mc-parachute good)) (true t))
(define-test on-all-skipped :depends-on (skips-all) (true t))

;;; Children

;;; Not with the others, which are all run more than once.
(defpackage #:mc-parachute-slow (:use #:cl #:parachute))
(in-package #:mc-parachute-slow)

(define-test far-too-slow :time-limit 0.1 (sleep 20))

(defpackage #:mc-parachute-family (:use #:cl #:parachute))
(in-package #:mc-parachute-family)

(defun note (what) (mc-parachute::note what))

(define-test family :fix (mc-parachute::*global* mc-parachute::redefined)
  (note 'family)
  (setf mc-parachute::*global* 2
        (fdefinition 'mc-parachute::redefined) (lambda () :changed)))
(define-test one :parent family :depends-on (two)
  (note (list 'one mc-parachute::*global* (funcall 'mc-parachute::redefined))))
(define-test (family two)
  (note 'two)
  (is = 2 mc-parachute::*global*))
(define-test grandchild :parent two (true (note 'grandchild)))
(define-test nesting
  (define-test nested-good (true t))
  (define-test nested-bad (true nil)))
(define-test skipping :skip (skipped) (true t))
(define-test skipped :parent skipping (note :never))
(define-test blocked :depends-on (nested-bad) (note :never))
(define-test blocked-child :parent blocked (note :never))
(define-test broken (error "x"))
(define-test child-of-broken :parent broken (note 'child-of-broken))

;;; ------------------------------------------------------------------

(in-package #:meridian/test)

(defun parachute-run (designator &rest arguments)
  (setf mc-parachute::*trace* '()
        mc-parachute::*global* 1)
  (let ((meridian:*state-file* nil))
    (handler-bind ((warning #'muffle-warning))
      (apply #'parachute:test designator :report 'parachute:quiet arguments))))

(defun parachute-result (name)
  "The result of the test NAME, which is the last when it has dependencies."
  (find name (meridian:all-test-results (parachute-run name))
        :key #'meridian:result-name))

(defun parachute-trace () (reverse mc-parachute::*trace*))

(defun parachute-status (name)
  (meridian:result-status (parachute-result name)))

(deftest parachute-checks ()
  (skip-in-a-worker)
  (is (every (lambda (status) (eq status :passed))
             (check-statuses (parachute-result 'mc-parachute::comparisons))))
  (let ((failures (meridian:result-assertions
                   (parachute-result 'mc-parachute::failures))))
    (is (= 14 (count :failed failures :key #'meridian:result-status)))
    (is (= 14 (length failures)))
    (is (equal '((1 . 1) (2 . 2)) (meridian:result-values (first failures))))
    (is (string= "100% WRONG" (meridian:result-description (third failures))))
    (is (equal '(2 1) (mapcar #'cdr (meridian:result-values (third failures))))))
  (is (eq :passed (parachute-status 'mc-parachute::returns)))
  (is (equal '(:failed :passed)
             (check-statuses (parachute-result 'mc-parachute::thrown)))))

(deftest parachute-checks-know-their-line ()
  (skip-in-a-worker)
  (let ((lines (loop for check in (meridian:result-assertions
                                   (parachute-result 'mc-parachute::failures))
                     collect (meridian:location-line
                              (meridian:resolve-location
                               (meridian:result-location check))))))
    (is (equal (loop for i below 14 collect (+ i (first lines))) lines))))

(deftest parachute-can-abort-on-timeout ()
  (skip-in-a-worker)
  (needs-timeouts)
  (let* ((parachute:*abort-on-timeout-p* t)
         (result (parachute-result 'mc-parachute-slow::far-too-slow)))
    (is (equal '(:failed) (check-statuses result)))
    (is (< (meridian:result-duration result) 5))))

(deftest parachute-compiling ()
  (skip-in-a-worker)
  (is (equal '(:passed :passed :failed)
             (check-statuses (parachute-result 'mc-parachute::compiling))))
  (is (eq :passed (parachute-status 'mc-parachute::compiled-late)))
  (is (eq :errored (parachute-status 'mc-parachute::compiled-badly))))

(deftest parachute-names ()
  (skip-in-a-worker)
  (let ((string (parachute:find-test "a string" '#:mc-parachute))
        (list (parachute:find-test "LIST" '#:mc-parachute)))
    (is (meridian:passed-p (parachute-run (list string list))))
    ;; CL:LIST is not ours to name a test.
    (is-not (meridian:find-test 'list))
    (is (eq list (let ((*package* (find-package '#:mc-parachute)))
                   (parachute:find-test 'list))))
    (is (string= "a string" (parachute:name string))))
  (is-not (parachute:find-test "no such test" '#:mc-parachute))
  (is-not (find-symbol "no such test" '#:mc-parachute))
  (signals error (parachute-run "no such test"))
  (is (eq :passed (parachute-status 'mc-parachute::in-its-package))))

(deftest parachute-options ()
  (skip-in-a-worker)
  (is (eq :failed (parachute-status 'mc-parachute::too-slow)))
  (is (eq :passed (parachute-status 'mc-parachute::fast-enough)))
  (is (eq :passed (parachute-status 'mc-parachute::in-any-order)))
  (is (equal '(1 2 3) (sort (parachute-trace) #'<)))
  (signals error (macroexpand-1 '(parachute:define-test x :dependson (y) nil))))

(deftest parachute-skips ()
  (skip-in-a-worker)
  (is (eq :skipped (parachute-status 'mc-parachute::skips-all)))
  (is (eq :skipped (parachute-status 'mc-parachute::skips-on)))
  (is (eq :passed (parachute-status 'mc-parachute::skips-some)))
  (is (eq :failed (parachute-status 'mc-parachute::skips-not)))
  (is (equal '() (parachute-trace)))
  (is (eq :errored (parachute-status 'mc-parachute::skips-errors)))
  (is (equal '(:went-on) (parachute-trace)))
  (let ((run (parachute-run 'mc-parachute::forces)))
    (is (meridian:passed-p run))
    (is (= 1 (length (parachute:results-with-status :failed run))))
    (is (equal '() (parachute-trace)))))

(deftest parachute-groups ()
  (skip-in-a-worker)
  (is (equal '(("ONE: number 1" :failed) ("TWO" :errored) ("THREE" :passed))
             (loop for part in (meridian:result-subtests
                                (parachute-result 'mc-parachute::groups))
                   collect (list (meridian:result-name part)
                                 (meridian:result-status part))))))

(deftest parachute-dependencies ()
  (skip-in-a-worker)
  (loop for (name status) in '((mc-parachute::on-good :passed)
                               (mc-parachute::on-bad :skipped)
                               (mc-parachute::on-skipped :skipped)
                               (mc-parachute::on-not-bad :passed)
                               (mc-parachute::on-either :passed)
                               (mc-parachute::on-nested :passed)
                               (mc-parachute::on-packaged :passed)
                               (mc-parachute::on-all-skipped :passed)
                               (mc-parachute::cycle-a :skipped)
                               (mc-parachute::on-missing :errored))
        do (subtest name
             (is (eq status (parachute-status name)))
             (is-not (member :never (parachute-trace)))))
  ;; A dependency is part of the run even if not asked for.
  (is-not (meridian:passed-p (parachute-run 'mc-parachute::on-bad)))
  (is (= 2 (length (meridian:all-test-results
                    (parachute-run 'mc-parachute::on-good))))))

(defun check-parachute-package (run)
  "Each test ran once, after what it depends on, whatever the order."
  (let ((names (mapcar #'meridian:result-name (meridian:all-test-results run)))
        (trace (parachute-trace)))
    (is (= (length names) (length (remove-duplicates names))
           (length (parachute:package-tests '#:mc-parachute))))
    (is (= 1 (count 'mc-parachute::good trace)))
    (is (= 1 (count 'mc-parachute::bad trace)))
    (is-not (member :never trace))
    (is (< (position 'mc-parachute::defined-later trace)
           (position 'mc-parachute::before-its-dependency trace)))
    (is (equal '(mc-parachute::cycle-a mc-parachute::cycle-b
                 mc-parachute::on-bad mc-parachute::on-skipped)
               (sort (mapcar #'parachute::key
                             (parachute:tests-with-status :skipped run))
                     #'string<)))))

(deftest parachute-packages ()
  (skip-in-a-worker)
  (check-parachute-package (parachute-run '#:mc-parachute)))

(deftest parachute-packages-in-any-order ()
  (skip-in-a-worker)
  (loop for seed from 1 to 3
        do (subtest seed
             (setf mc-parachute::*trace* '())
             (check-parachute-package
              (handler-bind ((warning #'muffle-warning))
                ;; Without effect on tests that have to run one at a time.
                (run-quietly "MC-PARACHUTE" :seed seed :shuffle t :jobs 4))))))

(deftest parachute-children ()
  (skip-in-a-worker)
  (let ((result (parachute-result 'mc-parachute-family::family)))
    (is (eq :passed (meridian:result-status result)))
    (is (equal '("ONE") (mapcar #'meridian:result-name
                                (meridian:result-subtests result)))
        "TWO ran by itself, as ONE needs it."))
  (is (equal '(mc-parachute-family::family
               mc-parachute-family::two mc-parachute-family::grandchild
               (mc-parachute-family::one 2 :changed))
             (parachute-trace)))
  (is (= 1 mc-parachute::*global*))
  (is (eq :original (funcall 'mc-parachute::redefined))))

(deftest parachute-family-results ()
  (skip-in-a-worker)
  (let ((run (parachute-run '#:mc-parachute-family)))
    (flet ((names (status)
             (sort (mapcar (lambda (test) (string (parachute:name test)))
                           (parachute:tests-with-status status run))
                   #'string<)))
      (is (equal '("BROKEN" "NESTED-BAD" "NESTING") (names :failed)))
      (is (equal '("BLOCKED" "BLOCKED-CHILD" "SKIPPED") (names :skipped)))
      (is (equal '("CHILD-OF-BROKEN" "FAMILY" "GRANDCHILD" "NESTED-GOOD" "ONE"
                   "SKIPPING" "TWO")
                 (names :passed))))
    (is-not (member :never (parachute-trace)))
    (is (eq :failed (parachute:status run)))))

(deftest a-child-can-run-alone ()
  (skip-in-a-worker)
  (let ((run (parachute-run 'mc-parachute-family::nested-good)))
    (is (meridian:passed-p run))
    (is (equal '(mc-parachute-family::nested-good)
               (mapcar #'meridian:result-name (meridian:all-test-results run)))))
  ;; With its parent, it is only a part of that.
  (is (= 1 (length (meridian:all-test-results
                    (run-quietly '(mc-parachute-family::nested-good
                                   mc-parachute-family::nesting))))))
  (is (= 1 (length (meridian:all-test-results
                    (run-quietly '(mc-parachute-family::nesting "NESTED-GOOD")))))))

(deftest parachute-definitions-can-change ()
  (skip-in-a-worker)
  (let ((*package* (make-package (format nil "MC-PARACHUTE-~36r" (random (expt 36 8)))
                                 :use '(#:cl #:parachute))))
    (flet ((definition (text)
             (handler-bind ((warning #'muffle-warning))
               (eval (read-from-string text))))
           (names (tests) (mapcar (lambda (test) (string (parachute:name test))) tests))
           (found (name) (parachute:find-test name)))
      (unwind-protect
           (progn
             (definition "(define-test a (true t))")
             (definition "(define-test b (true t))")
             (definition "(define-test c :parent a (true t))")
             (definition "(define-test d :parent a (true t))")
             (is (equal '("C" "D") (names (parachute:children (found "A")))))
             (definition "(define-test a (true nil))")
             (definition "(define-test c :parent a (true nil))")
             (is (equal '("C" "D") (names (parachute:children (found "A")))))
             (is (eq (found "A") (parachute:parent (found "D"))))
             (definition "(define-test c :parent b (true nil))")
             (is (equal '("D") (names (parachute:children (found "A")))))
             (is (equal '("C") (names (parachute:children (found "B")))))
             (signals error (definition "(define-test b :parent c)"))
             (signals error (definition "(define-test e :parent nonesuch)"))
             (parachute:remove-test "D")
             (is (equal '() (parachute:children (found "A"))))
             (parachute:remove-all-tests-in-package *package*)
             (is (equal '() (parachute:package-tests *package*)))
             ;; No tests must not mean all of them.
             (is (equal '() (meridian:all-test-results (parachute-run *package*)))))
        (parachute:remove-all-tests-in-package *package*)
        (delete-package *package*)))))
