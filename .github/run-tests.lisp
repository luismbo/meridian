;;;; run-tests.lisp --- Run meridian's own suite in CI, on any Lisp.
;;;;
;;;; Usage, from the repository root:
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --load .github/run-tests.lisp
;;;;
;;;; Without Quicklisp, ASDF has to find the dependencies by itself.  JOBS in
;;;; the environment sets :JOBS.  Exits non-zero if anything fails.

(require "asdf")
(asdf:load-asd (truename "meridian.asd"))
(if (find-package '#:ql)
    (uiop:symbol-call '#:ql '#:quickload "meridian/test")
    (asdf:load-system "meridian/test"))

(format t "~&~a ~a~%" (lisp-implementation-type) (lisp-implementation-version))

;; :CONTINUE, because not every Lisp can tell that nobody is there to debug.
(let ((run (uiop:symbol-call '#:meridian '#:run "meridian/test"
                             :on-failure :continue
                             :jobs (parse-integer (or (uiop:getenv "JOBS") "1")))))
  (when (uiop:getenv "GITHUB_ACTIONS")
    (uiop:symbol-call '#:meridian '#:export-results run :github))
  ;; An empty run passes vacuously, so insist that something ran.
  (uiop:quit (if (and (uiop:symbol-call '#:meridian '#:all-test-results run)
                      (uiop:symbol-call '#:meridian '#:passed-p run))
                 0
                 1)))
