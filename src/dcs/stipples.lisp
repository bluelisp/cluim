;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Stipple arrays, for use in creating patterned brushes

(define-macro stipple-definer
  (dylan-brace define stipple ? : name ? stipple:* end)
    => (dylan-brace define constant ? name :: (equal <array> (make-stipple (list ? stipple))))
 :stipple
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? row:* ...) => (dylan-brace (list ? row) ...)
 :row
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? cell:* ...) => (dylan-brace ? cell ...))

(defmethod make-stipple ((rows <sequence>)) (declare (dylan-results (stipple <array>)))
  (let ((height (size rows))) (declare (dylan-type height <integer>)))
  (let ((width (size (aref rows 0)))) (declare (dylan-type width <integer>)))
  (let ((stipple (make <array> :dimensions (list width height)))) (declare (dylan-type stipple <array>)))
  (without-bounds-checks
    (loop for row in rows , i :: <integer> from 0 do
      (assert (equal (size row) width)
             "All the rows in a stipple must have the same length")
      (loop for cell in row , j :: <integer> from 0 do
        (setf (aref stipple i j) cell))))
  stipple)


(define-stipple $horizontal-hatch
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 0
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 0
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 0
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 0)

(define-stipple $vertical-hatch
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0)

(define-stipple $cross-hatch
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0)

(define-stipple $diagonal-hatch-down
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1)

(define-stipple $diagonal-hatch-up
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0
  0 , 1 , 0 , 1 , 0 , 1 , 0 , 1
  1 , 0 , 1 , 0 , 1 , 0 , 1 , 0)

(define-stipple $bricks-stipple
  0 , 0 , 0 , 1 , 0 , 0 , 0 , 0
  0 , 0 , 0 , 1 , 0 , 0 , 0 , 0
  0 , 0 , 0 , 1 , 0 , 0 , 0 , 0
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 1
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 1
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 1
  1 , 1 , 1 , 1 , 1 , 1 , 1 , 1)

(define-stipple $tiles-stipple
  1 , 0 , 0 , 0 , 0 , 0 , 0 , 0
  1 , 0 , 0 , 0 , 0 , 0 , 0 , 0
  0 , 1 , 0 , 0 , 0 , 0 , 0 , 1
  0 , 0 , 1 , 1 , 1 , 1 , 1 , 0
  0 , 0 , 0 , 0 , 1 , 0 , 0 , 0
  0 , 0 , 0 , 0 , 1 , 0 , 0 , 0
  0 , 0 , 0 , 1 , 0 , 1 , 0 , 0
  1 , 1 , 1 , 0 , 0 , 0 , 1 , 1)

(define-stipple $parquet-stipple
  1 , 0 , 0 , 0 , 0 , 0 , 0 , 0
  1 , 1 , 0 , 0 , 0 , 0 , 0 , 1
  0 , 0 , 1 , 0 , 0 , 0 , 1 , 0
  0 , 0 , 0 , 1 , 1 , 1 , 0 , 0
  0 , 0 , 0 , 0 , 1 , 0 , 0 , 0
  0 , 0 , 0 , 1 , 0 , 0 , 0 , 0
  0 , 0 , 1 , 0 , 0 , 0 , 0 , 0
  0 , 1 , 0 , 0 , 0 , 0 , 0 , 0)

(define-stipple $hearts-stipple
  0 , 1 , 1 , 0 , 1 , 1 , 0 , 0
  1 , 0 , 0 , 1 , 0 , 0 , 1 , 0
  1 , 0 , 0 , 1 , 0 , 0 , 1 , 0
  0 , 1 , 0 , 0 , 0 , 1 , 0 , 0
  0 , 0 , 1 , 0 , 1 , 0 , 0 , 0
  0 , 0 , 0 , 1 , 0 , 0 , 0 , 0
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 0
  0 , 0 , 0 , 0 , 0 , 0 , 0 , 0)
