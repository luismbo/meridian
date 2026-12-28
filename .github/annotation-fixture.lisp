;;;; annotation-fixture.lisp --- A test that fails on purpose.
;;;;
;;;; annotations.yml exports this failure with :GITHUB, then asks GitHub's API
;;;; whether it became an annotation on the marked line.  It is not part of
;;;; any system, so it never affects the real suite.

(defpackage #:annotation-fixture
  (:use #:cl #:meridian))

(in-package #:annotation-fixture)

(deftest deliberate-failure ()
  ;; The literal %0A must reach GitHub as text, not as a line break.
  (let ((x "100% %0A") (y "other"))
    (is (string= x y))))                ; ANNOTATION-MARKER
