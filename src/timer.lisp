;;;; timer.lisp --- Calling a function in this thread, after a while.
;;;;
;;;; SBCL has timers.  Elsewhere a second thread waits, and then interrupts the
;;;; one that wanted to be called.

(in-package #:meridian)

(defparameter *timers-p*
  #+(or sbcl ccl (and ecl threads) abcl miser) t
  #-(or sbcl ccl (and ecl threads) abcl miser) nil
  "Whether there are any timers on this implementation.")

#-sbcl
(define-condition time-up (serious-condition)
  ((seconds :initarg :seconds :initform nil))
  (:report (lambda (condition stream)
             (format stream "~a seconds are up." (slot-value condition 'seconds)))))

;;; A gate is closed until it is opened, and then stays open.

#+(or ccl (and ecl threads) abcl miser)
(progn
  (defstruct gate
    (open nil)
    #+ccl (semaphore (ccl:make-semaphore))
    #+miser (semaphore (miser-thread:make-semaphore)))

  (defun open-gate (gate)
    #+ccl (ccl:signal-semaphore (gate-semaphore gate))
    #+miser (miser-thread:signal-semaphore (gate-semaphore gate))
    #+ecl (setf (gate-open gate) t)
    #+abcl (threads:synchronized-on gate
             (setf (gate-open gate) t)
             (threads:object-notify-all gate)))

  (defun wait-for-gate (gate seconds)
    "Returns true if GATE opens within SECONDS."
    #+ccl (ccl:timed-wait-on-semaphore (gate-semaphore gate) seconds)
    #+miser (miser-thread:wait-on-semaphore (gate-semaphore gate) :timeout seconds)
    #+(or ecl abcl)
    (let ((end (+ (now) seconds)))
      (flet ((wait (pause)
               ;; May return early, or for no reason.
               (loop for left = (- end (now))
                     until (or (gate-open gate) (<= left 0))
                     do (funcall pause left))
               (gate-open gate)))
        ;; Not every ECL has condition variables that can wait for a time.
        #+ecl (wait (lambda (left) (sleep (min left 0.05))))
        ;; No time at all would mean for ever.
        #+abcl (threads:synchronized-on gate
                 (wait (lambda (left) (threads:object-wait gate (max left 0.001)))))))))

(defun current-thread ()
  #+ccl ccl:*current-process*
  #+(and ecl threads) mp:*current-process*
  #+abcl (threads:current-thread)
  #+miser miser-thread:*current-thread*)

(defun spawn (function)
  (declare (ignorable function))
  #+ccl (ccl:process-run-function "meridian timer" function)
  #+(and ecl threads) (mp:process-run-function "meridian timer" function)
  #+abcl (threads:make-thread function :name "meridian timer")
  #+miser (miser-thread:make-thread function :name "meridian timer"))

(defun interrupt (thread function)
  (declare (ignorable thread function))
  #+ccl (ccl:process-interrupt thread function)
  #+(and ecl threads) (mp:interrupt-process thread function)
  #+abcl (threads:interrupt-thread thread function)
  #+miser (miser-thread:interrupt-thread thread function))

(defstruct (timer (:constructor %make-timer (function thread)))
  function thread
  ;; While it is set, what stops it: an SB-EXT:TIMER or a gate.
  (native nil)
  (waiter nil))

(defun make-timer (function)
  "A timer that calls FUNCTION, in the thread that is calling this."
  (let ((timer (%make-timer function (current-thread))))
    #+sbcl (setf (timer-native timer)
                 (sb-ext:make-timer function :name "meridian timer"))
    timer))

(defun set-timer (timer seconds)
  (declare (ignorable timer seconds))
  #+sbcl
  (sb-ext:schedule-timer (timer-native timer) (max seconds 0.001))
  #+(or ccl (and ecl threads) abcl miser)
  (let ((gate (make-gate)))
    (flet ((ring ()
             #+abcl (clear-java-interrupt)
             ;; It may have been cancelled just before this got here.
             (when (eq gate (timer-native timer))
               (setf (timer-native timer) nil)
               (funcall (timer-function timer)))))
      (setf (timer-native timer) gate
            (timer-waiter timer)
            (spawn (lambda ()
                     (unless (wait-for-gate gate (max seconds 0.001))
                       ;; The thread may be gone.
                       (ignore-errors (interrupt (timer-thread timer) #'ring)))))))))

(defun cancel-timer (timer)
  "Stop TIMER from calling its function, if it has not already."
  (declare (ignorable timer))
  #+sbcl
  (sb-ext:unschedule-timer (timer-native timer))
  #+(or ccl (and ecl threads) abcl miser)
  (let ((gate (shiftf (timer-native timer) nil)))
    (when gate (open-gate gate)))
  #+abcl
  (when (eq (timer-thread timer) (current-thread))
    (wait-for-java-interrupt timer)))

;;; On ABCL an interrupt also interrupts the Java thread, which then ends the
;;; next wait, whatever it is for, unless something has noticed it before.

#+abcl
(defun clear-java-interrupt ()
  (java:jstatic "interrupted" "java.lang.Thread"))

#+abcl
(defun wait-for-java-interrupt (timer)
  "Make sure that no interrupt by TIMER is still to come, and clear it."
  (let ((waiter (shiftf (timer-waiter timer) nil)))
    (when waiter
      (clear-java-interrupt)
      (loop while (threads:thread-alive-p waiter)
            do (ignore-errors (threads:thread-join waiter)))
      (clear-java-interrupt))))
