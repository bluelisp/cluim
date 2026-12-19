;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Stipple arrays, for use in creating patterned brushes

(defmacro define-stipple (name &body rows)
  `(defparameter ,name (make-stipple (list ,@(loop for row in rows collect `(list ,@row))))))

(defun make-stipple (rows)
  ;; Rows precede columns, including for non-square stipples.
  (let* ((height (length rows))
         (width (if (zerop height) 0 (length (elt rows 0))))
         (stipple (make-array (list height width) :element-type 'bit)))
    (loop for row in (coerce rows 'list) for i from 0 do
      (assert (= (length row) width) ()
             "All the rows in a stipple must have the same length")
      (loop for cell in (coerce row 'list) for j from 0 do
        (check-type cell bit)
        (setf (aref stipple i j) cell)))
    stipple))


(define-stipple +horizontal-hatch+
  (1 1 1 1 1 1 1 1)
  (0 0 0 0 0 0 0 0)
  (1 1 1 1 1 1 1 1)
  (0 0 0 0 0 0 0 0)
  (1 1 1 1 1 1 1 1)
  (0 0 0 0 0 0 0 0)
  (1 1 1 1 1 1 1 1)
  (0 0 0 0 0 0 0 0))

(define-stipple +vertical-hatch+
  (1 0 1 0 1 0 1 0)
  (1 0 1 0 1 0 1 0)
  (1 0 1 0 1 0 1 0)
  (1 0 1 0 1 0 1 0)
  (1 0 1 0 1 0 1 0)
  (1 0 1 0 1 0 1 0)
  (1 0 1 0 1 0 1 0)
  (1 0 1 0 1 0 1 0))

(define-stipple +cross-hatch+
  (1 1 1 1 1 1 1 1)
  (1 0 1 0 1 0 1 0)
  (1 1 1 1 1 1 1 1)
  (1 0 1 0 1 0 1 0)
  (1 1 1 1 1 1 1 1)
  (1 0 1 0 1 0 1 0)
  (1 1 1 1 1 1 1 1)
  (1 0 1 0 1 0 1 0))

(define-stipple +diagonal-hatch-down+
  (1 0 1 0 1 0 1 0)
  (0 1 0 1 0 1 0 1)
  (1 0 1 0 1 0 1 0)
  (0 1 0 1 0 1 0 1)
  (1 0 1 0 1 0 1 0)
  (0 1 0 1 0 1 0 1)
  (1 0 1 0 1 0 1 0)
  (0 1 0 1 0 1 0 1))

(define-stipple +diagonal-hatch-up+
  (0 1 0 1 0 1 0 1)
  (1 0 1 0 1 0 1 0)
  (0 1 0 1 0 1 0 1)
  (1 0 1 0 1 0 1 0)
  (0 1 0 1 0 1 0 1)
  (1 0 1 0 1 0 1 0)
  (0 1 0 1 0 1 0 1)
  (1 0 1 0 1 0 1 0))

(define-stipple +bricks-stipple+
  (0 0 0 1 0 0 0 0)
  (0 0 0 1 0 0 0 0)
  (0 0 0 1 0 0 0 0)
  (1 1 1 1 1 1 1 1)
  (0 0 0 0 0 0 0 1)
  (0 0 0 0 0 0 0 1)
  (0 0 0 0 0 0 0 1)
  (1 1 1 1 1 1 1 1))

(define-stipple +tiles-stipple+
  (1 0 0 0 0 0 0 0)
  (1 0 0 0 0 0 0 0)
  (0 1 0 0 0 0 0 1)
  (0 0 1 1 1 1 1 0)
  (0 0 0 0 1 0 0 0)
  (0 0 0 0 1 0 0 0)
  (0 0 0 1 0 1 0 0)
  (1 1 1 0 0 0 1 1))

(define-stipple +parquet-stipple+
  (1 0 0 0 0 0 0 0)
  (1 1 0 0 0 0 0 1)
  (0 0 1 0 0 0 1 0)
  (0 0 0 1 1 1 0 0)
  (0 0 0 0 1 0 0 0)
  (0 0 0 1 0 0 0 0)
  (0 0 1 0 0 0 0 0)
  (0 1 0 0 0 0 0 0))

(define-stipple +hearts-stipple+
  (0 1 1 0 1 1 0 0)
  (1 0 0 1 0 0 1 0)
  (1 0 0 1 0 0 1 0)
  (0 1 0 0 0 1 0 0)
  (0 0 1 0 1 0 0 0)
  (0 0 0 1 0 0 0 0)
  (0 0 0 0 0 0 0 0)
  (0 0 0 0 0 0 0 0))
