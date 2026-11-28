;;;; parallel.lisp --- Run a suite's tests on several threads.
;;;;
;;;; Optional, because the core carries no dependencies.  It installs itself
;;;; into two documented hooks -- MERIDIAN:*PARALLEL-MAP* and
;;;; MERIDIAN:*REPORT-LOCK-FUNCTION* -- and changes nothing until a run asks
;;;; for :JOBS above 1.
;;;;
;;;; Parallelism and per-test output capture are the same feature twice: once
;;;; each test's output lands in its own buffer, running them at once stops
;;;; producing interleaved noise.

(defpackage #:meridian-parallel
  (:use #:cl)
  (:export #:default-jobs))

(in-package #:meridian-parallel)

#-sbcl
(error "meridian/parallel currently needs SBCL's threads.~%~
        Run sequentially, or add a backend for this implementation.")

(defvar *report-lock* (sb-thread:make-mutex :name "meridian reporting"))

(defun call-with-report-lock (thunk)
  (sb-thread:with-recursive-lock (*report-lock*)
    (funcall thunk)))

(defun default-jobs ()
  "A reasonable :JOBS for this machine."
  (or (ignore-errors
       (with-open-file (stream "/proc/cpuinfo" :if-does-not-exist nil)
         (when stream
           (let ((count 0))
             (loop for line = (read-line stream nil)
                   while line
                   do (when (and (<= 9 (length line))
                                 (string= "processor" line :end2 9))
                        (incf count)))
             (when (plusp count) count)))))
      4))

(defstruct (worker-error (:constructor make-worker-error (condition)))
  condition)

(defun parallel-map (jobs function list)
  "Apply FUNCTION to each element of LIST on at most JOBS threads, returning
the results in LIST's order."
  (let* ((items (coerce list 'vector))
         (count (length items))
         (results (make-array count :initial-element nil))
         (next 0)
         (queue-lock (sb-thread:make-mutex :name "meridian work queue"))
         ;; Dynamic bindings do not cross MAKE-THREAD, so the run's context
         ;; has to be handed to each worker explicitly.  This is the same
         ;; limitation that stops a test's own threads being captured.
         (reporter meridian:*current-reporter*)
         (capture meridian:*capture*)
         (on-failure meridian:*on-failure*)
         (expect-failures meridian:*expect-failures*)
         (package *package*)
         (pathname-defaults *default-pathname-defaults*))
    (flet ((worker ()
             (let ((meridian:*current-reporter* reporter)
                   (meridian:*capture* capture)
                   (meridian:*on-failure* on-failure)
                   (meridian:*expect-failures* expect-failures)
                   (*package* package)
                   (*default-pathname-defaults* pathname-defaults))
               (loop
                 (let ((index (sb-thread:with-mutex (queue-lock)
                                (when (< next count)
                                  (prog1 next (incf next))))))
                   (unless index (return))
                   (setf (aref results index)
                         ;; RUN-TEST handles everything a test can do, so a
                         ;; condition escaping it is a meridian bug.  Carry
                         ;; it back rather than killing the thread and
                         ;; turning it into a join-thread error.
                         (handler-case (funcall function (aref items index))
                           (serious-condition (condition)
                             (make-worker-error condition)))))))))
      (let ((threads (loop repeat (max 1 (min jobs count))
                           collect (sb-thread:make-thread #'worker
                                                          :name "meridian worker"))))
        (unwind-protect
             (mapc #'sb-thread:join-thread threads)
          (dolist (thread threads)
            (when (sb-thread:thread-alive-p thread)
              (ignore-errors (sb-thread:terminate-thread thread)))))))
    (let ((failure (find-if #'worker-error-p results)))
      (when failure
        (error (worker-error-condition failure))))
    (coerce results 'list)))

(setf meridian:*parallel-map* #'parallel-map
      meridian:*report-lock-function* #'call-with-report-lock)
