;;;; platform.lisp --- What differs between implementations: locking,
;;;; backtraces, and getting hold of an error before the debugger does.

(in-package #:meridian)

;;; Miser ships its threads as a module that is not loaded by default.
#+miser
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-thread"))

;;; ------------------------------------------------------------------
;;; One recursive lock.  The core has no dependencies, but a test may spawn
;;; threads whether or not MERIDIAN/PARALLEL is loaded.

(defvar *result-lock*
  #+sbcl (sb-thread:make-mutex :name "meridian results")
  #+ccl (ccl:make-lock "meridian results")
  #+(and ecl threads) (mp:make-lock :name "meridian results" :recursive t)
  #+miser (miser-thread:make-recursive-lock :name "meridian results")
  #-(or sbcl ccl (and ecl threads) miser) (list :lock))

(defmacro with-result-lock (&body body)
  "Run BODY with exclusive access to the results being filled in."
  #+sbcl `(sb-thread:with-recursive-lock (*result-lock*) ,@body)
  #+ccl `(ccl:with-lock-grabbed (*result-lock*) ,@body)
  #+(and ecl threads) `(mp:with-lock (*result-lock*) ,@body)
  #+abcl `(threads:synchronized-on *result-lock* ,@body)
  #+miser `(miser-thread:with-recursive-lock (*result-lock*) ,@body)
  ;; Without a native lock, borrow the one MERIDIAN/PARALLEL provides.
  #-(or sbcl ccl (and ecl threads) abcl miser)
  `(call-serialized (lambda () ,@body)))

(defun main-thread-p ()
  "True in the image's initial thread, where known."
  #+sbcl (sb-thread:main-thread-p)
  #+ccl (eq ccl:*current-process* ccl::*initial-process*)
  #+miser (miser-thread:main-thread-p)
  #-(or sbcl ccl miser) nil)

;;; ------------------------------------------------------------------
;;; Backtraces

(defun print-raw-backtrace (stream count)
  #+sbcl (sb-debug:print-backtrace :stream stream :count count)
  #+ccl (let ((*debug-io* stream))
          (ccl:print-call-history :count count :detailed-p nil))
  #+ecl (loop for ihs from (si::ihs-top) above 0
              repeat count
              for number from 0
              do (format stream "~&~d: ~s~%" number (si::ihs-fun ihs)))
  #+abcl (loop for frame in (sys:backtrace count)
               for number from 0
               do (format stream "~&~d: ~a~%" number frame))
  #+clisp (system::print-backtrace :out stream :limit count)
  #+miser (miser-ext:backtrace :stream stream :count count)
  #-(or sbcl ccl ecl abcl clisp miser) (progn stream count nil))

(defun backtrace-lines (&optional (count 100))
  "The stack as a list of strings, innermost frame first, without meridian's
own frames at either end where they can be recognised.  Never signals."
  (let ((lines (ignore-errors
                (split-lines
                 (with-output-to-string (stream)
                   (let ((*print-length* 5) (*print-level* 3)
                         (*print-readably* nil) (*print-pretty* nil)
                         (*print-circle* t))
                     (print-raw-backtrace stream count)))))))
    (flet ((mentions (&rest names)
             (lambda (line)
               (some (lambda (name) (search name line :test #'char-equal)) names))))
      (let* ((inner (position-if (mentions "error-with-backtrace") lines :from-end t))
             (lines (if inner (nthcdr (1+ inner) lines) lines))
             ;; Then comes the hook, or the handler inside RUN-TEST.
             (lines (if (and lines (funcall (mentions "thread-error-hook" "run-test")
                                            (first lines)))
                        (rest lines)
                        lines))
             ;; Whichever of these a compiler left on the stack.
             (outer (position-if (mentions "call-with-fixtures" "call-with-timeout"
                                           "call-with-capture" "run-test")
                                 lines)))
        (remove "" (if outer (subseq lines 0 outer) lines) :test #'string=)))))

;;; ------------------------------------------------------------------
;;; The debugger hook.
;;;
;;; The standard *DEBUGGER-HOOK* is not enough: under --non-interactive SBCL
;;; quits before consulting it, and ECL never shows it to a new thread.  Each of
;;; SBCL, ECL, ABCL and Miser has an *INVOKE-DEBUGGER-HOOK* that comes first.  CCL has
;;; no such variable; there, APPLICATION-ERROR is the way in (see threads.lisp).

(defparameter *hook-variable*
  #+sbcl 'sb-ext:*invoke-debugger-hook*
  #+ecl 'ext:*invoke-debugger-hook*
  #+abcl 'sys::*invoke-debugger-hook*
  #+miser 'miser-ext:*invoke-debugger-hook*
  #-(or sbcl ecl abcl miser) '*debugger-hook*)

(defun call-with-global-values (function)
  "Call FUNCTION where special variables have their global values.  SLIME binds
the debugger hooks around evaluation, so a plain SETF would not be seen by the
threads a test creates.  A new thread is the portable place without bindings."
  #+(and ecl threads)
  (mp:process-join (mp:process-run-function "meridian hook" function))
  #+abcl
  (threads:thread-join (threads:make-thread function :name "meridian hook"))
  #-(or (and ecl threads) abcl)
  (funcall function))

(defun exchange-global-hook (function)
  "Set the global debugger hook to the result of calling FUNCTION on its old
value.  Returns the old value."
  #+sbcl
  (let ((old (sb-ext:symbol-global-value *hook-variable*)))
    (setf (sb-ext:symbol-global-value *hook-variable*) (funcall function old))
    old)
  #+miser
  (let ((old (miser-ext:symbol-global-value *hook-variable*)))
    (setf (miser-ext:symbol-global-value *hook-variable*) (funcall function old))
    old)
  #-(or sbcl miser)
  (let ((old nil))
    (call-with-global-values
     (lambda ()
       (setf old (symbol-value *hook-variable*)
             (symbol-value *hook-variable*) (funcall function old))))
    old))

#+miser
(defun disabled-hook ()
  "The hook that DISABLE-DEBUGGER sets, found without leaving it set."
  (let ((miser-ext:*invoke-debugger-hook* nil))
    (miser-ext:disable-debugger)
    miser-ext:*invoke-debugger-hook*))

(defun debugger-disabled-p (hook)
  "True when the implementation was told to quit rather than debug."
  (declare (ignorable hook))
  #+sbcl (or (eq hook 'sb-debug::debugger-disabled-hook)
             (eq hook #'sb-debug::debugger-disabled-hook))
  #+ccl ccl::*batch-flag*
  ;; ABCL calls its terminal interactive even when it is /dev/null.
  #+abcl (or ext:*batch-mode*
             (null (java:jstatic "console" "java.lang.System")))
  ;; What MISER-EXT:DISABLE-DEBUGGER installs, and scripts start with.
  #+miser (eq hook (disabled-hook))
  #-(or sbcl ccl abcl miser) nil)

(defun slime-connected-p ()
  "True when this thread is evaluating something for SLIME or SLY, whose
debugger works even though there may be no terminal."
  (loop for name in '(#:swank #:slynk)
        for package = (find-package name)
        for symbol = (and package (find-symbol "*EMACS-CONNECTION*" package))
        thereis (and symbol (boundp symbol) (symbol-value symbol) t)))
