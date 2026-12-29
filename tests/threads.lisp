;;;; threads.lisp --- The few thread operations the tests need.
;;;;
;;;; This is bordeaux-threads, except on Miser, which it does not support yet.
;;;; There the suite runs without MERIDIAN/PARALLEL, and skips what needs it.

(defpackage #:mr-threads
  (:use #:cl)
  (:export #:make-thread #:join-thread #:thread-alive-p #:in-worker-p
           #:make-lock #:with-lock-held))

(in-package #:mr-threads)

(defun make-thread (function)
  #+miser (miser-thread:make-thread function)
  #-miser (bordeaux-threads:make-thread function))

(defun join-thread (thread)
  #+miser (miser-thread:join-thread thread)
  #-miser (bordeaux-threads:join-thread thread))

(defun thread-alive-p (thread)
  #+miser (miser-thread:thread-alive-p thread)
  #-miser (bordeaux-threads:thread-alive-p thread))

(defun in-worker-p ()
  "True in a thread of MERIDIAN/PARALLEL."
  #+miser nil
  #-miser (equal "meridian worker"
                 (bordeaux-threads:thread-name (bordeaux-threads:current-thread))))

(defun make-lock ()
  #+miser (miser-thread:make-mutex)
  #-miser (bordeaux-threads:make-lock))

(defmacro with-lock-held ((lock) &body body)
  #+miser `(miser-thread:with-mutex (,lock) ,@body)
  #-miser `(bordeaux-threads:with-lock-held (,lock) ,@body))
