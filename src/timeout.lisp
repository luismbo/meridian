;;;; timeout.lisp --- Giving up on a test that takes too long.
;;;;
;;;; The clock stops while someone is in the debugger, since a test must not
;;;; time out because its failure is being looked at.  SBCL's WITH-TIMEOUT
;;;; cannot do that, so this has a timer of its own.

(in-package #:meridian)

(defvar *timeout-warned* nil)
(defvar *timeout* nil "The seconds that the current test may take, or NIL.")

(defun call-with-timeout (seconds thunk)
  "Call THUNK, or signal the error TEST-TIMED-OUT if it takes more than SECONDS,
which may be NIL for no limit.  Time spent in the debugger does not count."
  (cond ((or (null seconds) (not (plusp seconds)))
         (funcall thunk))
        (*timers-p*
         (handler-case
             (call-with-clock seconds (lambda ()
                                        (let ((*timeout* seconds)) (funcall thunk))))
           (#+sbcl sb-ext:timeout #-sbcl time-up ()
             (error 'test-timed-out :seconds seconds))))
        (t
         (unless *timeout-warned*
           (setf *timeout-warned* t)
           (warn "meridian: :TIMEOUT is unsupported on this implementation; ~
                  ignoring it."))
         (funcall thunk))))

(defun timeout-p (condition)
  "True when CONDITION says that time is up for something around the code that
was interrupted."
  (typep condition #+sbcl 'sb-ext:timeout #-sbcl 'time-up))

;;; ------------------------------------------------------------------
;;; Clocks

(defstruct clock
  timer
  ;; The clock of the test that this one is run from.
  outer
  ;; Seconds left when it was last started, and when that was.
  left
  started
  ;; How many threads are in the debugger.  It runs when there are none.
  (stops 0)
  (over nil))

(defun current-clock ()
  (and *test-context* (context-clock *test-context*)))

;;; Timers are set and cancelled without holding the result lock: SBCL waits for
;;; one that is going off, whose thread may want the lock.

(defun start-timer (clock)
  (set-timer (clock-timer clock) (clock-left clock)))

(defun stop-clock (clock)
  (when (with-result-lock
          (when (= 1 (incf (clock-stops clock)))
            (decf (clock-left clock) (- (now) (clock-started clock)))
            t))
    (cancel-timer (clock-timer clock))))

(defun restart-clock (clock)
  (when (with-result-lock
          (when (and (zerop (decf (clock-stops clock)))
                     (not (clock-over clock)))
            (setf (clock-started clock) (now))
            t))
    (start-timer clock)))

(defun call-with-clock (seconds thunk)
  "Call THUNK, and signal SB-EXT:TIMEOUT or TIME-UP in it when SECONDS have
passed, not counting time in the debugger."
  (let ((clock (make-clock :outer (current-clock) :left seconds :started (now)))
        #+ccl (level ccl::*break-level*))
    (setf (clock-timer clock)
          (make-timer
           (lambda ()
             ;; Another thread may just have stopped it.
             (when (and (zerop (clock-stops clock)) (not (clock-over clock))
                        ;; BREAK does not call a hook on CCL, so the clock went
                        ;; on.  Leave alone whoever is in there.
                        #+ccl (<= ccl::*break-level* level))
               (cerror "Continue" #+sbcl 'sb-ext:timeout #-sbcl 'time-up
                       :seconds seconds)))))
    (unwind-protect
         (let* ((*test-context* (make-test-context :clock clock))
                (hook (symbol-value *hook-variable*))
                ;; One is enough, as it stops the outer clocks too.
                (*hook-outside-test* (if (eq hook 'stop-clock-hook)
                                         *hook-outside-test*
                                         hook)))
           (start-timer clock)
           (progv (list *hook-variable*) (list 'stop-clock-hook)
             (funcall thunk)))
      (setf (clock-over clock) t)
      (cancel-timer (clock-timer clock)))))

(defun call-with-clock-stopped (thunk)
  "Call THUNK with the clock of the current test stopped, and those of the tests
that it is run from."
  (let ((clocks (loop for clock = (current-clock) then (clock-outer clock)
                      while clock collect clock))
        (stopped '()))
    (unwind-protect
         (progn
           (dolist (clock clocks)
             (push clock stopped)
             (stop-clock clock))
           (funcall thunk))
      (mapc #'restart-clock stopped))))

;;; ------------------------------------------------------------------
;;; Noticing the debugger.  A hook sees every way into it: failed checks and
;;; errors, but also BREAK and C-c.

(defun debug-with-clock-stopped (condition hook)
  "Enter the debugger as if its hook were HOOK."
  (call-with-clock-stopped
   (lambda ()
     (progv (list *hook-variable*) (list hook)
       (invoke-debugger condition)))))

(defun stop-clock-hook (condition old-hook)
  (declare (ignore old-hook))
  (debug-with-clock-stopped condition *hook-outside-test*))
