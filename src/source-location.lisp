;;;; source-location.lisp --- Where did that assertion come from?
;;;;
;;;; HERE expands to an opaque location object.  RESOLVE-LOCATION turns it
;;;; into file/line/column, and is called ONLY when something fails, so a
;;;; passing run never touches the filesystem.
;;;;
;;;; On SBCL this is exact to the assertion form.  Note the trap: calling
;;;; (sb-c:source-location) inside a macro's *body* yields the macro's own
;;;; definition site, identically for every call site.  It must be emitted
;;;; into the expansion so the compiler expands it at the call site -- which
;;;; is what HERE does.
;;;;
;;;; CCL tells macros where they are too, or at least what they are in.  ECL,
;;;; ABCL and Miser only know the toplevel form, and the rest nothing.  So there
;;;; the check is looked for: in what is known to enclose it, or else in the
;;;; definition of the test.

(in-package #:meridian)

(defstruct (location (:constructor %make-location))
  (file nil)
  ;; What the implementation knows: an object of SBCL's, or else an offset in the
  ;; file, of the form itself or one around it.
  (native nil)
  ;; What to look for, if that does not say it all.
  (form nil)
  (package-name nil)
  (line nil)
  (column nil)
  ;; The name of the test it is in or of, and the package that was current
  ;; there, for when nothing better is known.
  (definition nil)
  (definition-package nil)
  (resolved-p nil))

(defvar *load-pathname-outside-test* :none
  "The value of *LOAD-PATHNAME* when the current test was started.")

(defmacro here ()
  "Expand to a LOCATION for this very form.  Must appear in a macroexpansion."
  #+sbcl
  `(%make-location :native (sb-c:source-location)
                   :package-name ,(package-name *package*))
  #-sbcl
  (multiple-value-bind (file position) (compiler-position)
    `(%make-location :file ,(or file (file-being-read))
                     :native ,position
                     :package-name ,(package-name *package*))))

#-sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun file-being-read ()
    "The name of the file being compiled or loaded, or NIL."
    (let ((file (or *compile-file-pathname*
                    ;; An interpreter may expand a macro only when the test
                    ;; runs.  Then this is the file that is running the tests.
                    (unless (eq *load-pathname* *load-pathname-outside-test*)
                      *load-pathname*))))
      (and file (namestring file))))

  (defun compiler-position ()
    "The file being compiled or loaded, and an offset in it, as far as known.
To be called while expanding a macro."
    (multiple-value-bind (file position)
        (ignore-errors
         #+ccl (let ((note ccl::*nx-current-note*))
                 (when (and note (ccl:source-note-filename note))
                   ;; It may be a logical pathname, such as home:foo.lisp.
                   (values (ccl:native-translated-namestring
                            (ccl:source-note-filename note))
                           (ccl:source-note-start-pos note))))
         #+ecl (values (car ext:*source-location*) (cdr ext:*source-location*))
         ;; While loading a source file these are about another one.
         #+abcl (when *compile-file-pathname*
                  (values sys:*source* sys:*source-position*))
         #+miser (miser-ext:compiler-source-location)
         #-(or ccl ecl abcl miser) nil)
      (if (and file (integerp position)
               (typep file '(or string pathname))
               (ignore-errors (probe-file file)))
          (values (namestring file) position)
          nil))))

;;; Cheap identity, available without resolving (so without reading a file).

(defun location-source-file (location)
  (or (location-file location)
      #+sbcl
      (let ((native (location-native location)))
        (and native (sb-c:definition-source-location-namestring native)))))

(defun location-position (location)
  "Where in its file LOCATION is, in a form only good for comparing."
  #+sbcl
  (let ((native (location-native location)))
    (and native
         (list (sb-c:definition-source-location-toplevel-form-number native)
               (sb-c:definition-source-location-form-number native))))
  #-sbcl (location-native location))

;;; ------------------------------------------------------------------
;;; Reading a source file back, recording where each list started.

(defun file-text (file)
  (handler-case
      (with-open-file (s file :external-format *utf-8*)
        (let ((text (make-string (file-length s))))
          (subseq text 0 (read-sequence text s))))
    (error () nil)))

(defun recording-readtable (table)
  "A readtable that records, in TABLE, the start offset of every list read."
  (let* ((rt (copy-readtable))
         (inner (get-macro-character #\( rt)))
    (set-macro-character
     #\(
     (lambda (stream char)
       (let* ((start (1- (file-position stream)))
              (form (funcall inner stream char)))
         (when (consp form)
           (setf (gethash form table) start))
         form))
     nil rt)
    rt))

(defun read-without-evaluating (unknown)
  "A reader function for #. that never evaluates anything but a variable, since
that could do anything.  What it cannot read is replaced by an atom, and
UNKNOWN is called with its offset."
  (lambda (stream sub-character argument)
    (declare (ignore sub-character argument))
    (let* ((start (file-position stream))
           (form (read stream t nil t)))
      (cond (*read-suppress* nil)
            ((or (keywordp form) (not (typep form '(or symbol cons)))) form)
            ((and (symbolp form) (boundp form) (plain-data-p (symbol-value form)))
             (symbol-value form))
            (t (funcall unknown start)
               ;; Not a symbol, which #+ would accept as a feature.
               0)))))

(defun read-toplevel-form (text n package-name)
  "Read the Nth (0-based) toplevel form of TEXT.
Returns (values form offset-table exact-end).  Past the offset EXACT-END, if
there is one, form numbers are unreliable, because the form has a #. that might
stand for any number of conses."
  (with-input-from-string (stream text)
    (let* ((table (make-hash-table :test 'eq))
           (*readtable* (recording-readtable table))
           (*package* (or (find-package (or package-name :cl-user))
                          (find-package :cl-user)))
           (*read-eval* nil)
           (exact-end nil))
      (set-dispatch-macro-character
       #\# #\. (read-without-evaluating
                (lambda (offset) (unless exact-end (setf exact-end offset)))))
      (dotimes (i n) (read stream))
      (clrhash table)
      (setf exact-end nil)
      (let ((form (read stream)))
        (values form table exact-end)))))

#+sbcl
(defun subform-by-number (form number)
  "Walk FORM to the subform SBCL numbered NUMBER."
  (let ((translations (sb-di:form-number-translations form 0)))
    (when (< -1 number (length translations))
      (let ((path (cdr (reverse (cdr (aref translations number))))))
        (dolist (index path form)
          (unless (consp form) (return nil))
          (setf form (nth index form)))))))

(defun line-and-column (text offset)
  (let ((line 1)
        (bol 0)
        (limit (min offset (length text))))
    (dotimes (i limit)
      (when (char= (char text i) #\Newline)
        (incf line)
        (setf bol (1+ i))))
    (values line (1+ (- limit bol)))))

;;; ------------------------------------------------------------------
;;; Looking for a check in the text, by what it says.

(defun character-offset (text bytes)
  "Where in TEXT is what was at the offset BYTES in the UTF-8 file it is from?"
  (loop for index from 0 below (length text)
        for code = (char-code (char text index))
        while (plusp bytes)
        do (decf bytes (cond ((< code #x80) 1) ((< code #x800) 2)
                             ((< code #x10000) 3) (t 4)))
        finally (return index)))

(defun same-form-p (a b)
  "Might A and B have been read from the same text?"
  (cond ((consp a) (and (consp b)
                        (same-form-p (car a) (car b))
                        (same-form-p (cdr a) (cdr b))))
        ((symbolp a) (or (eq a b)
                         ;; Uninterned ones are new each time.
                         (and a b (symbolp b)
                              (null (symbol-package a)) (null (symbol-package b)))))
        ((stringp a) (and (stringp b) (string= a b)))
        ((or (numberp a) (characterp a)) (eql a b))
        ((vectorp a) (and (vectorp b) (= (length a) (length b))
                          (every #'same-form-p a b)))
        (t (equalp a b))))

(defun own-macro-p (operator)
  (and operator (symbolp operator)
       (or (macro-function operator) (compiler-macro-function operator))
       (not (eq (symbol-package operator) (find-package '#:common-lisp)))))

(defun same-beginning-p (a b)
  "Is one of the lists A and B the beginning of the other?"
  (loop while (and (consp a) (consp b))
        always (same-form-p (pop a) (pop b))))

(defun find-check (form table)
  "The offset in TABLE of the one check that recorded FORM, or NIL if there is
none or several.  FORM is either the whole check or, as for (IS form), only its
first argument."
  (flet ((look (form)
           (let ((found '()) (arguments '()))
             (maphash (lambda (list start)
                        (cond ((same-form-p form list)
                               (push start found))
                              ((and (own-macro-p (first list))
                                    (consp (rest list))
                                    (same-form-p form (second list)))
                               (push start found)
                               (let ((argument (gethash (second list) table)))
                                 (when argument (push argument arguments))))))
                      table)
             (set-difference found arguments))))
    (let ((found (or (look form)
                     ;; (IS-NOT form) records (NOT form).
                     (and (consp form) (eq 'not (first form)) (look (second form)))
                     ;; Some leave out a description, or add a default.
                     (and (consp form)
                          (loop for list being the hash-keys of table
                                  using (hash-value start)
                                when (and (own-macro-p (first list))
                                          (same-beginning-p form list))
                                  collect start)))))
      (and found (null (rest found)) (first found)))))

(defun resolve-by-searching (location text start)
  "Set LOCATION to where its form is in the toplevel form of TEXT that begins at
or after START, or else to that toplevel form."
  (multiple-value-bind (toplevel table)
      (read-toplevel-form (subseq text start) 0 (location-package-name location))
    (or (resolve-to-check location text start table)
        (let ((offset (gethash toplevel table)))
          (when offset
            (set-line-and-column location text (+ start offset)))))))

(defun resolve-to-check (location text start table)
  "TABLE has the offsets from START of the lists that LOCATION's form is in."
  (let ((offset (and (location-form location)
                     (find-check (location-form location) table))))
    (when offset
      (set-line-and-column location text (+ start offset)))))

(defun set-line-and-column (location text offset)
  (setf (values (location-line location) (location-column location))
        (line-and-column text offset)))

;;; ------------------------------------------------------------------
;;; Fallback: find the definition of the test textually.  Not exact, but every
;;; implementation can do it, and it beats having no line at all.

(defun token-end (text start)
  (or (position-if (lambda (character)
                     (find character '(#\Space #\Tab #\Newline #\Return #\( #\) #\" #\;)))
                   text :start start)
      (length text)))

(defun skip-blanks (text start)
  (or (position-if-not (lambda (character)
                         (find character '(#\Space #\Tab #\Newline #\Return)))
                       text :start start)
      (length text)))

(defun token-name (token)
  "What TOKEN names, without a package prefix, #:, a quote or bars."
  (string-trim "|'\"" (subseq token (let ((colon (position #\: token :from-end t)))
                                     (if colon (1+ colon) 0)))))

(defun operator-and-name (text start)
  "The names of the operator and of what it defines, for the list at START in
TEXT.  Understands (operator name ...) and (operator (name ...) ...)."
  (let* ((operator-end (token-end text (1+ start)))
         (name-start (skip-blanks text operator-end)))
    (when (and (< name-start (length text)) (char= (char text name-start) #\())
      (setf name-start (skip-blanks text (1+ name-start))))
    (values (token-name (subseq text (1+ start) operator-end))
            (token-name (subseq text name-start (token-end text name-start))))))

(defun definition-rank (operator indented)
  "How likely (OPERATOR name) defines a test, the lowest first, or NIL if it
does not."
  (cond ((search "test" operator :test #'char-equal) (if indented 1 0))
        ;; Someone's own macro.
        ((and (eql 0 (search "def" operator :test #'char-equal))
              (not (search "suite" operator :test #'char-equal))
              (not (find-symbol (string-upcase operator) '#:common-lisp)))
         (if indented 3 2))))

(defun definition-line (text name package-name)
  "The line in TEXT of the likeliest definition of the test NAME, made while
the package was PACKAGE-NAME, or NIL.  Also returns its offset."
  (let ((name (string name))
        (package (find-package (or package-name :cl-user)))
        (best nil) (best-rank nil) (offset nil)
        ;; Until an IN-PACKAGE says otherwise.
        (here-p t))
    (loop for number from 1
          for start = 0 then (1+ end)
          for end = (position #\Newline text :start start)
          for open = (position-if-not (lambda (character)
                                        (find character '(#\Space #\Tab)))
                                      text :start start :end end)
          do (when (and open (char= (char text open) #\())
               (multiple-value-bind (operator defined) (operator-and-name text open)
                 (if (string-equal operator "in-package")
                     (setf here-p (eq package
                                      (or (find-package defined)
                                          (find-package (string-upcase defined)))))
                     (when (and here-p (string-equal defined name))
                       (let ((rank (definition-rank operator (< start open))))
                         (when (and rank (or (null best) (< rank best-rank)))
                           (setf best number best-rank rank offset open)))))))
          while end)
    (values best offset)))

(defun note-definition (location test-location)
  "Let LOCATION fall back to the line of the test that TEST-LOCATION is of, if
that is in the same file, or if LOCATION does not know its file."
  (when (and location test-location (null (location-source-file location)))
    (setf (location-file location) (location-source-file test-location)
          (location-package-name location) (location-package-name test-location)))
  (when (and location test-location
             (null (location-definition location))
             (equal (location-source-file location)
                    (location-source-file test-location)))
    (setf (location-definition location) (location-definition test-location)
          (location-definition-package location)
          (location-definition-package test-location))))

;;; ------------------------------------------------------------------

(defun resolve-location (location)
  "Fill in LOCATION's file, line and column.  Returns LOCATION.
Never signals: an unresolvable location is still a usable one."
  (when (and location (not (location-resolved-p location)))
    (setf (location-resolved-p location) t)
    (ignore-errors (%resolve location))
    (ignore-errors (resolve-to-definition location)))
  location)

(defun resolve-to-definition (location)
  (when (and (location-definition location)
             (location-file location)
             (null (location-line location)))
    (let ((text (file-text (location-file location))))
      (when text
        (multiple-value-bind (line offset)
            (definition-line text (location-definition location)
                             (location-definition-package location))
          (when line
            (setf (location-line location) line)
            ;; Keep to that line unless the check itself is found.
            (when (location-form location)
              (let ((table (nth-value 1 (read-toplevel-form
                                         (subseq text offset) 0
                                         (location-package-name location)))))
                (resolve-to-check location text offset table)))))))))

(defun %resolve (location)
  #+sbcl
  (let ((native (location-native location)))
    (when native
      (let ((namestring (sb-c:definition-source-location-namestring native))
            (toplevel (sb-c:definition-source-location-toplevel-form-number native))
            (number (sb-c:definition-source-location-form-number native)))
        (setf (location-file location) namestring)
        (when (and namestring toplevel)
          (let ((text (file-text namestring)))
            (when text
              (multiple-value-bind (form table exact-end)
                  (read-toplevel-form text toplevel (location-package-name location))
                (let* ((target (or (and number (subform-by-number form number)) form))
                       (exact (gethash target table))
                       (offset (if (and exact
                                        (or (null exact-end) (< exact exact-end)))
                                   exact
                                   (or (and (location-form location)
                                            (find-check (location-form location) table))
                                       (gethash form table)))))
                  (when offset
                    (multiple-value-bind (line column) (line-and-column text offset)
                      (setf (location-line location) line
                            (location-column location) column)))))))))))
  #-sbcl
  (let ((position (location-native location))
        (text (and (location-native location) (file-text (location-file location)))))
    (when text
      (let ((start #+ecl position #-ecl (character-offset text position)))
        (resolve-by-searching location text start)))))

(defun location-string (location)
  "A short, editor-clickable rendering, or NIL if we know nothing."
  (when location
    (resolve-location location)
    (let ((file (location-file location))
          (line (location-line location))
          (column (location-column location)))
      (when file
        (format nil "~a~@[:~d~]~@[:~d~]"
                (shorten-path file) line (and line column))))))

(defun shorten-path (file)
  "Render FILE relative to *DEFAULT-PATHNAME-DEFAULTS* when that is shorter."
  (let* ((full (namestring file))
         (here (ignore-errors (namestring (truename *default-pathname-defaults*)))))
    (if (and here (> (length full) (length here))
             (string= here full :end2 (length here)))
        (subseq full (length here))
        full)))
