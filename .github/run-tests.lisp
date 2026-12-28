;;;; run-tests.lisp --- Run meridian's own suite in CI.
;;;;
;;;; Usage, from the repository root, with Quicklisp already loaded:
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --load .github/run-tests.lisp
;;;;
;;;; JOBS in the environment sets :JOBS.  Exits non-zero if anything fails.

(asdf:load-asd (truename "meridian.asd"))
(ql:quickload "meridian/test")

(let ((run (meridian:run "meridian/test"
                         :jobs (parse-integer (or (uiop:getenv "JOBS") "1")))))
  (when (uiop:getenv "GITHUB_ACTIONS")
    (meridian:export-results run :github))
  ;; An empty run passes vacuously, so insist that something ran.
  (uiop:quit (if (and (meridian:all-test-results run) (meridian:passed-p run))
                 0
                 1)))
