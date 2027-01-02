;;;; threads.lisp --- The few thread operations the tests need.
;;;;
;;;; This is bordeaux-threads, except on Miser, which it does not support yet, and
;;;; on CLISP, which seldom has threads.  There the suite runs without
;;;; MERIDIAN/PARALLEL, and skips what needs it.

(defpackage #:mr-threads
  (:use #:cl)
  (:export #:make-thread #:join-thread #:thread-alive-p #:in-worker-p
           #:make-lock #:with-lock-held))

(in-package #:mr-threads)

(defun make-thread (function)
  #+miser (miser-thread:make-thread function)
  #+clisp (error "No threads to call ~s in." function)
  #-(or miser clisp) (bordeaux-threads:make-thread function))

(defun join-thread (thread)
  #+miser (miser-thread:join-thread thread)
  #+clisp thread
  #-(or miser clisp) (bordeaux-threads:join-thread thread))

(defun thread-alive-p (thread)
  #+miser (miser-thread:thread-alive-p thread)
  #+clisp (progn thread nil)
  #-(or miser clisp) (bordeaux-threads:thread-alive-p thread))

(defun in-worker-p ()
  "True in a thread of MERIDIAN/PARALLEL."
  #+(or miser clisp) nil
  #-(or miser clisp) (equal "meridian worker"
                 (bordeaux-threads:thread-name (bordeaux-threads:current-thread))))

(defun make-lock ()
  #+miser (miser-thread:make-mutex)
  #+clisp nil
  #-(or miser clisp) (bordeaux-threads:make-lock))

(defmacro with-lock-held ((lock) &body body)
  #+miser `(miser-thread:with-mutex (,lock) ,@body)
  #+clisp `(progn ,lock ,@body)
  #-(or miser clisp) `(bordeaux-threads:with-lock-held (,lock) ,@body))
