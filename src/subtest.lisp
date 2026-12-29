;;;; subtest.lisp --- Parts of a test, each with a result of its own.

(in-package #:meridian)

(defun result-path (test-result)
  "The name of the test, followed by the labels that lead to TEST-RESULT."
  (if (typep test-result 'subtest-result)
      (append (result-path (result-parent test-result))
              (list (result-name test-result)))
      (list (result-name test-result))))

(defmacro subtest (label &body body)
  "Run BODY as a part of the current test that has a result of its own.

An error, SKIP or ABORT-TEST in BODY ends only BODY, so in a loop the other
iterations still run.  If it fails, so does the test.

LABEL is a string, (format-control argument...) with a literal control string,
or any other form, whose value is printed.  Returns the values of BODY, or none
if it did not return.  Outside of a test, this is just PROGN."
  `(call-with-subtest ,(if (and (consp label) (stringp (first label)))
                           `(format nil ,@label)
                           label)
                      (lambda () ,@body)
                      :location (here)))

(defun call-with-subtest (label thunk &key location)
  (multiple-value-bind (parent late) (with-result-lock (find-owner))
    (if (or (null parent) late)
        (funcall thunk)
        (let ((result (make-subtest-result parent (label-text label) location))
              (start (now)))
          (when result
            (unwind-protect (call-recording-outcome result parent thunk)
              (with-result-lock
                (setf (result-duration result) (- (now) start))
                (note-status parent (result-status result)))))))))

(defun label-text (label)
  "LABEL as one line of text."
  (let ((text (if (stringp label)
                  label
                  (let ((*print-pretty* nil))
                    (printed-representation label :escape nil)))))
    (substitute #\Space #\Newline (let ((*printed-length* 200))
                                    (shorten-text text)))))

(defun make-subtest-result (parent label location)
  "A new result in PARENT, or NIL if this subtest is not selected."
  (note-definition location (result-location parent))
  (with-result-lock
    (let* ((label (unique-label label parent))
           (only (loop for (first . rest) in (result-only parent)
                       when (string= first label) collect rest)))
      (push label (result-labels parent))
      (when (or only (null (result-only parent)))
        (let ((result (make-instance 'subtest-result
                                     :name label
                                     :parent parent
                                     :suite-name (result-suite-name parent)
                                     :location (or location (result-location parent))
                                     ;; One selected itself runs completely.
                                     :only (if (member nil only) nil only)
                                     :start-time (get-universal-time))))
          (push result (result-subtests parent))
          result)))))

(defun unique-label (label parent)
  (if (member label (result-labels parent) :test #'string=)
      (loop for number from 2
            for candidate = (format nil "~a #~d" label number)
            unless (member candidate (result-labels parent) :test #'string=)
              return candidate)
      label))

(defun note-missing-subtests (result)
  "Selecting a subtest that does not exist must not look like success."
  (let ((missing (remove-if (lambda (label)
                              (member label (result-labels result) :test #'string=))
                            (mapcar #'first (result-only result)))))
    (when (and missing (not (bad-status-p (result-status result))))
      (setf (result-status result) :errored
            (result-condition result)
            (make-condition 'simple-error
                            :format-control "There was no subtest ~{~s~^, ~}."
                            :format-arguments (list missing))))))
