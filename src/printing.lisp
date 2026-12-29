;;;; printing.lisp --- Turning a test's objects into text, whatever they are.
;;;;
;;;; Reports show objects that are under test, and so quite possibly broken:
;;;; their PRINT-OBJECT may signal, or they may be circular.  Nor will they
;;;; stay as they were, so what a failed check saw is printed on the spot.

(in-package #:meridian)

(defvar *printed-length* 10000
  "How many characters of one value, or of an error message, to keep.  NIL
keeps all.")

(defun plain-data-p (object)
  "True when OBJECT is a small tree of conses and vectors with simple leaves.
Such a thing cannot be circular: walking in circles exhausts the budget."
  (let ((budget 5000))
    (labels ((walk (object)
               (loop
                 (when (minusp (decf budget))
                   (return-from plain-data-p nil))
                 (typecase object
                   (cons (walk (car object))
                    (setf object (cdr object)))
                   ((or symbol number character string) (return))
                   (simple-vector (map nil #'walk object)
                    (return))
                   (t (return-from plain-data-p nil))))))
      (walk object)
      t)))

(defun printed-representation (object &key (escape t) (column 0))
  "OBJECT as PRIN1 would print it, or PRINC if ESCAPE is false, as a string.
Never signals an error, and copes with circular objects.  COLUMN is where the
text will start, which matters when it is pretty-printed over several lines."
  (let ((*print-readably* nil)
        (*print-escape* escape)
        (*print-base* 10)
        (*print-radix* nil)
        (*print-level* 100)
        ;; Every element takes two characters, so this alone loses nothing.
        (*print-length* (and *printed-length* (ceiling *printed-length* 2)))
        ;; Not always, as it also labels what is merely shared: #1=(A) #1#.
        (*print-circle* (or *print-circle* (not (plain-data-p object)))))
    (shorten-text (print-or-explain object column 2))))

(defun print-or-explain (object column depth)
  (handler-case
      (subseq (with-output-to-string (stream)
                (loop repeat column do (write-char #\Space stream))
                (write object :stream stream))
              column)
    (serious-condition (condition)
      (let ((length (and (consp object)
                         (plusp depth)
                         ;; NIL if circular, and an error if dotted.
                         (ignore-errors (list-length object)))))
        (if length
            ;; Most of a list may be fine.
            (format nil "(~{~a~^ ~}~:[~; ...~])"
                    (loop for element in object
                          repeat 100
                          collect (print-or-explain element 0 (1- depth)))
                    (> length 100))
            (format nil "#<~a that cannot be printed: ~a>"
                    (or (ignore-errors (prin1-to-string (type-of object)))
                        "object")
                    (or (ignore-errors (princ-to-string condition))
                        (ignore-errors (prin1-to-string (type-of condition)))
                        "error")))))))

(defun shorten-text (text)
  (let ((excess (if *printed-length* (- (length text) *printed-length*) 0)))
    (if (plusp excess)
        (format nil "~a... [~d more character~:p]"
                (subseq text 0 *printed-length*) excess)
        text)))

(defun print-values (values)
  "Turn VALUES, an alist of (form . value), into one of (string . string)."
  (let* ((labels (loop for (form . nil) in values
                       collect (printed-representation form)))
         (column (+ 6 (reduce #'max labels :key #'length :initial-value 0))))
    (loop for label in labels
          for (nil . value) in values
          collect (cons label (printed-representation value :column column)))))

(defun print-text-table (rows stream)
  "Print ROWS, as PRINT-VALUES returns them."
  (let ((width (reduce #'max rows :key (lambda (row) (length (car row)))
                                  :initial-value 0)))
    (loop for (label . text) in rows
          do (format stream "  ~va => ~a~%" width label text))))

(defun print-value-table (values stream)
  "Print VALUES, an alist of (form . value), as they are now."
  (print-text-table (print-values values) stream))
