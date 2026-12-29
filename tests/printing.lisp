;;;; printing.lisp --- Reports must show what a check saw, and survive it.

(defpackage #:mr-printing
  (:use #:cl #:meridian))

(in-package #:mr-printing)

(defclass broken () ())

(defmethod print-object ((object broken) stream)
  (declare (ignore stream))
  (error "no printing today"))

(defstruct node name parent children)

(define-condition mutable-error (error)
  ((place :initarg :place :reader place))
  (:report (lambda (condition stream)
             (format stream "the place held ~s" (car (place condition))))))

(define-condition broken-report (error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition stream))
             (error "no reporting today"))))

(deftest changes-a-value-afterwards ()
  (let ((list (list 1 2 3)))
    (is (equal '(:other) list))
    (setf (first list) :changed)))

(deftest changes-an-error-afterwards ()
  (let ((place (list :original)))
    (unwind-protect (error 'mutable-error :place place)
      (setf (car place) :changed))))

(deftest has-a-broken-value ()
  (is (null (make-instance 'broken)))
  (is (null (list 1 (make-instance 'broken) 3))))

(deftest has-circular-values ()
  (let ((list (list 1 2 3))
        (parent (make-node :name "parent")))
    (setf (cdr (last list)) list
          (node-children parent) (loop repeat 20
                                       collect (make-node :name "child" :parent parent)))
    (is (null list))
    (is (null parent))))

(deftest has-a-huge-value ()
  (is (null (make-string 100000 :initial-element #\x))))

(deftest signals-an-unprintable-error ()
  (error 'broken-report))

;;; ------------------------------------------------------------------

(in-package #:meridian/test)

(defun printing (name)
  "Run one of the tests above.  Returns everything that shows its result, as
an alist of (format . text)."
  (multiple-value-bind (run report)
      (run-quietly (list (find-symbol (string name) :mr-printing)))
    (acons :report report
           (loop for format in '(:junit :tap :github :sexp)
                 collect (cons format
                               (with-output-to-string (stream)
                                 (meridian:write-results run format stream)))))))

(defun formats-without (string outputs)
  "The formats whose text does not mention STRING."
  (loop for (format . text) in outputs
        unless (search string text :test #'char-equal) collect format))

(deftest a-report-shows-a-value-as-the-check-saw-it ()
  (let ((outputs (printing 'changes-a-value-afterwards)))
    (is (null (formats-without "(1 2 3)" outputs)))
    ;; The form that changes it is not part of any output.
    (is (= 5 (length (formats-without "changed 2 3" outputs))))))

(deftest a-report-shows-an-error-as-it-was-signalled ()
  (let ((outputs (printing 'changes-an-error-afterwards)))
    (is (null (formats-without "the place held :original" outputs)))
    (is (= 5 (length (formats-without "the place held :changed" outputs))))))

(deftest a-broken-printer-does-not-break-the-report ()
  (let ((outputs (printing 'has-a-broken-value)))
    (is (null (formats-without "cannot be printed: no printing today" outputs)))
    ;; The good elements of a list are still shown.
    (is (search "=> (1 #" (cdr (assoc :report outputs))))
    (is (search "> 3)" (cdr (assoc :report outputs)))))
  (is (null (formats-without "broken-report"
                             (printing 'signals-an-unprintable-error)))))

(deftest circular-values-can-be-reported ()
  (let ((outputs (printing 'has-circular-values)))
    (is (null (formats-without "#1=(1 2 3 . #1#)" outputs)))
    (is (null (formats-without "child" outputs)))))

(deftest a-huge-value-is-cut-short ()
  (let ((outputs (printing 'has-a-huge-value)))
    (is (null (formats-without "more characters]" outputs)))
    (is (every (lambda (output) (< (length (cdr output)) 30000)) outputs)))
  (let ((meridian:*printed-length* nil))
    (is (= 100000 (length (meridian:printed-representation
                           (make-string 100000 :initial-element #\x)
                           :escape nil))))))

(deftest shared-structure-is-not-labelled ()
  (let ((shared (list 1)))
    (is (string= "((1) (1))"
                 (meridian:printed-representation (list shared shared))))))

(deftest a-number-is-printed-in-decimal ()
  (let ((*print-base* 16) (*print-radix* t))
    (is (string= "255" (meridian:printed-representation 255)))))

(deftest sexp-can-be-read-without-the-packages-or-the-values ()
  (dolist (name '(has-a-broken-value has-circular-values known-line))
    (let* ((run (if (eq name 'known-line)
                    (fixture name)
                    (run-quietly (list (find-symbol (string name) :mr-printing)))))
           (text (with-output-to-string (stream)
                   (let ((*print-base* 16) (*print-length* 1))
                     (meridian:write-results run :sexp stream))))
           (tree (with-standard-io-syntax
                   (let ((*read-eval* nil)) (read-from-string text)))))
      (labels ((simple-p (object)
                 (typecase object
                   (cons (and (simple-p (car object)) (simple-p (cdr object))))
                   (t (typep object '(or null keyword string real))))))
        (is (simple-p tree))))))
