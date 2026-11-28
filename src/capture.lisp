;;;; capture.lisp --- Per-test output capture, surfaced only when it matters.
;;;;
;;;; Deliberately NOT rebound: *debug-io*, *query-io* and *terminal-io*.
;;;; Leaving those alone is what keeps the interactive debugger usable while
;;;; a test's output is captured -- otherwise you would be typing into a
;;;; string stream.  This replaces the need for an "uncapture" chokepoint.

(in-package #:meridian)

(defvar *capture* :on-failure
  "What to do with a test's standard and error output.
  :ON-FAILURE  capture, and print it only if the test does not pass (default)
  NIL          do not capture; let it through to the terminal
  T            capture, and always print it")

(defstruct (capture (:constructor %make-capture))
  (out nil)
  (err nil)
  (out-text nil)
  (err-text nil))

(defun nonempty (string)
  (if (and string (string/= string "")) string nil))

(defun make-capture ()
  (if *capture*
      (%make-capture :out (make-string-output-stream)
                     :err (make-string-output-stream))
      (%make-capture)))

(defun finish-capture (capture)
  (when (capture-out capture)
    (setf (capture-out-text capture)
          (nonempty (get-output-stream-string (capture-out capture)))
          (capture-err-text capture)
          (nonempty (get-output-stream-string (capture-err capture)))
          ;; Drop the streams so a finished capture is plain data.
          (capture-out capture) nil
          (capture-err capture) nil))
  capture)

(defun call-with-capture (capture thunk)
  (if (capture-out capture)
      (unwind-protect
           (let ((*standard-output* (capture-out capture))
                 (*error-output*    (capture-err capture))
                 (*trace-output*    (capture-err capture)))
             (funcall thunk))
        (finish-capture capture))
      (funcall thunk)))

(defun show-capture-p (status)
  (case *capture*
    ((nil) nil)
    ((t) t)
    (t (bad-status-p status))))
