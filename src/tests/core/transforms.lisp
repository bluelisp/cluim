;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

;/ Transform constant tests

(declaim (ftype function test-transform-position check-transform-box))

(defun test-$identity-transform ()
  (check-true "$identity-transform is a transform" (typep +identity-transform+ 'transform))
  (check-equal "identity components" (multiple-value-list (transform-components +identity-transform+))
               '(1 0 0 1 0 0))
  (test-transform-position
    "Identity transform" +identity-transform+ 10 20 10 20)
  (check-transform-box
    "Identity transform" +identity-transform+
     0 10 100 200
     0 10 100 200))


;/ Transform test suites

(defparameter *translate-up-10+10* (make-translation-transform +10 +10))
(defparameter *translate-down-10+10* (make-translation-transform -10 -10))

(defparameter *scale-up-4x4* (make-scaling-transform 4 4))
(defparameter *scale-down-4x4* (make-scaling-transform 0.25 0.25))

(defparameter *rotate-up-1/4* (make-rotation-transform +0.25))
(defparameter *rotate-down-1/4* (make-rotation-transform -0.25))


(defparameter *transforms-to-invert* (list (list +identity-transform+ +identity-transform+)
         (list *translate-up-10+10* *translate-down-10+10*)
         (list *scale-up-4x4* *scale-down-4x4*)
         (list *rotate-up-1/4* *rotate-down-1/4*)))

(defmethod normalize-transform-component (component)
  (/ (floor (* component 10000)) 10000.0))

(defmethod normalize-transform (transform)
  (multiple-value-bind (mxx mxy myx myy tx ty) (transform-components transform)
    (make-transform (normalize-transform-component mxx)
                    (normalize-transform-component mxy)
                    (normalize-transform-component myx)
                    (normalize-transform-component myy)
                    (normalize-transform-component tx)
                    (normalize-transform-component ty))))

(defmethod test-invert-transform (tr1 tr2)
  (check-true (format nil "invert-transform(~S) = transform(~S)"
                               (printable-value tr1) (printable-value tr2))
             (transform-equal (normalize-transform (invert-transform tr1))
                             (normalize-transform tr2))))

(defun invert-transforms-test ()
  (loop for (tr1 tr2) in *transforms-to-invert* do
    (test-invert-transform tr1 tr2)
    (unless (eq tr1 tr2)
      (test-invert-transform tr2 tr1))))


(defmethod check-transform-box
    ((name string) (transform transform)
     (l1 real) (t1 real) (r1 real) (b1 real)
     (l2 real) (t2 real) (r2 real) (b2 real))
  (check-equal (format nil "~A transform-box" name)
               (multiple-value-list (transform-box transform l1 t1 r1 b1))
               (list l2 t2 r2 b2)))

(defun transform-box-test ()
  (check-transform-box
    "Translation transform" (make-translation-transform 10 20)
     0 10 100 200
     10 30 110 220)
  (check-transform-box
    "Scaling transform" (make-scaling-transform 10 20)
     0 10 100 200
     0 200 1000 4000)
  (check-transform-box
    "Reflection transform"
     (make-reflection-transform* (make-point 0 10) (make-point 10 10))
     0 10 100 200
     0 -180 100 10))


(defparameter *transform-position-tests* (list (list (make-translation-transform 10 10)
              (make-point 0 0) (make-point 10 10))
         (list (make-scaling-transform 10 10)
              (make-point 10 10) (make-point 100 100))
         (list (make-reflection-transform* (make-point 10 0) (make-point 10 10))
              (make-point 20 10) (make-point 0 10))))

(defmethod printable-value
    ((transform transform))
  (format nil "~S" transform))

(defun test-transform-position
    (name transform start-x start-y end-x end-y)
  (check-equal (format nil "~A of ~D, ~D" name start-x start-y)
               (multiple-value-list (transform-position transform start-x start-y))
               (list end-x end-y)))

(defmethod transform-position-test-ok? (data)
  (destructuring-bind (transform start-point end-point) data
    (let ((test-name (format nil "Transform ~A" (printable-value transform))))
      (test-transform-position test-name transform
                               (point-x start-point) (point-y start-point)
                               (point-x end-point) (point-y end-point)))))

(defun transform-position-test ()
  (loop for test in *transform-position-tests* do
    (transform-position-test-ok? test)))


;/ Sheet delta transforms

(defun sheet-delta-transform-test ()
  (let ((sheet (make-instance 'sheet))
        (first-parent (make-instance 'multiple-child-mixin))
        (second-parent (make-instance 'multiple-child-mixin)))
    (add-child second-parent first-parent)
    (add-child first-parent sheet)
    (set-sheet-position first-parent 200 300)
    (set-sheet-position sheet 50 100)
    (check-true "sheet parent" (eq (sheet-parent sheet) first-parent))
    (check-true "sheet grandparent" (eq (sheet-parent first-parent) second-parent))
    (check-equal "Sheet delta transform identity"
                 (sheet-delta-transform sheet sheet)
                 +identity-transform+)
    (check-equal "Sheet delta transform identity"
                 (sheet-delta-transform sheet first-parent)
                 (make-translation-transform 50 100))
    (check-equal "Sheet delta transform one-level"
                 (sheet-delta-transform sheet second-parent)
                 (make-translation-transform 250 400))))


;/ Define the transforms test suite

(defun duim-transforms-suite ()
  (test-$identity-transform)
  (invert-transforms-test)
  (transform-box-test)
  (transform-position-test)
  (sheet-delta-transform-test))

(defun run-tests ()
  (duim-geometry-suite)
  (duim-regions-suite)
  (duim-transforms-suite)
  t)
