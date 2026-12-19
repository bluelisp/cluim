;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Images

(defgeneric image-width (image))
(defgeneric image-height (image))
(defgeneric image-depth (image))
  ; Reading and writing images
(defgeneric read-image (locator &key image-type &allow-other-keys))
(defgeneric read-image-as (class locator image-type &key &allow-other-keys))
(defgeneric write-image (image locator))
  ; Image conversion
(defgeneric convert-image (image image-type))
(defgeneric image-convertible-p (image image-type))
(defgeneric decode-pattern (image))
(defgeneric transform-image (transform image))


;/ Stencils

(defparameter +stencil-colors+ (vector +background+ +foreground+))

; A stencil is just a bitmap of the foreground and background colors
(defclass stencil (image)
  ((array :reader stencil-array :initarg :array)
   (transform :reader stencil-transform :initform nil :initarg :transform)))

(defun stencil-p (object) (typep object 'stencil))

(defun image-array (contents)
  "Return CONTENTS as a nonempty, rectangular rank-two array.

A rank-two array is retained, as in the original DUIM implementation.  A
sequence of rows is copied; ragged rows used to acquire silent NIL padding,
which is not a valid bitmap and is now rejected."
  (cond ((and (arrayp contents) (= 2 (array-rank contents)))
         contents)
        ((typep contents 'sequence)
         (let ((rows (coerce contents 'list))
               (width nil))
           (when (null rows)
             (error "An image must contain at least one row."))
           (dolist (row rows)
             (unless (typep row 'sequence)
               (error "Every image row must be a sequence, not ~S." row))
             (let ((length (length row)))
               (when (zerop length)
                 (error "Image rows must not be empty."))
               (when (and width (/= width length))
                 (error "Image rows must all have the same length: expected ~D, got ~D."
                        width length))
               (setf width length)))
           (let ((array (make-array (list (length rows) width))))
             (loop for row in rows
                   for y from 0
                   do (loop for value in (coerce row 'list)
                            for x from 0
                            do (setf (aref array y x) value)))
             array)))
        (t
         (error "Image contents must be a rank-two array or a sequence of rows, not ~S."
                contents))))

(defun validate-image-array (array)
  (unless (and (arrayp array) (= 2 (array-rank array)))
    (error "An image bitmap must be a rank-two array, not ~S." array))
  (when (or (zerop (array-dimension array 0))
            (zerop (array-dimension array 1)))
    (error "An image must have at least one row and one column, not ~Dx~D."
           (array-dimension array 1) (array-dimension array 0)))
  array)

(defun validate-image-indices (array color-count)
  (validate-image-array array)
  (when (zerop color-count)
    (error "An image must have at least one color."))
  (dotimes (y (array-dimension array 0))
    (dotimes (x (array-dimension array 1))
      (let ((index (aref array y x)))
        (unless (and (integerp index) (<= 0 index) (< index color-count))
          (error "Image index ~S at (~D, ~D) is not an integer between 0 and ~D."
                 index x y (1- color-count))))))
  array)

(defgeneric make-stencil (contents))
(defmethod make-stencil (contents)
  (let ((array (image-array contents)))
    (validate-image-indices array 2)
    (make-instance 'stencil :array array)))

(defmacro define-stencil (name &body rows)
  `(defparameter ,name (make-stencil (list ,@(loop for row in rows collect `(list ,@row))))))

(defmethod box-edges ((stencil stencil))
  (values 0 0 (image-width stencil) (image-height stencil)))

(defmethod image-width ((stencil stencil))
  (array-dimension (stencil-array stencil) 1))

(defmethod image-height ((stencil stencil))
  (array-dimension (stencil-array stencil) 0))

(defmethod image-depth ((stencil stencil)) 1)

(defmethod decode-pattern ((stencil stencil))
  (values (stencil-array stencil) +stencil-colors+ (stencil-transform stencil)))

(defmethod transform-image ((transform transform) (stencil stencil))
  (cond ((identity-transform-p transform)
         stencil)
        (t
         (make-instance 'stencil
           :array (stencil-array stencil)
           :transform transform))))


;/ Patterns

; A pattern is a portable bitmap of arbitrary colors
(defclass pattern (stencil)
  ((colors :reader pattern-colors :initarg :colors)))

(defun pattern-p (object) (typep object 'pattern))

(defgeneric make-pattern (contents colors))
(defmethod make-pattern (contents colors)
  (unless (typep colors 'sequence)
    (error "Pattern colors must be a sequence, not ~S." colors))
  (let ((array (image-array contents))
        (color-vector (coerce colors 'simple-vector)))
    (validate-image-indices array (length color-vector))
    (make-instance 'pattern :array array :colors color-vector)))

(defmacro define-pattern (name colors &body rows)
  `(defparameter ,name
     (make-pattern (list ,@(loop for row in rows collect `(list ,@row))) ,colors)))

(defmethod image-depth ((pattern pattern))
  (max 1 (integer-length (1- (length (pattern-colors pattern))))))

(defmethod decode-pattern ((pattern pattern))
  (values (stencil-array pattern) (pattern-colors pattern) (stencil-transform pattern)))

(defmethod transform-image ((transform transform) (pattern pattern))
  (cond ((identity-transform-p transform)
         pattern)
        (t
         (make-instance 'pattern
           :array (stencil-array pattern) :colors (pattern-colors pattern)
           :transform transform))))


;/ Images

(defun image-type-class (image-type)
  (cond ((typep image-type 'class) image-type)
        ((and image-type (symbolp image-type)) (find-class image-type nil))
        (t nil)))

(defun image-type-matches-p (image image-type)
  (or (member image-type '(:image :pattern :stencil) :test
              (lambda (type keyword)
                (and (eq type keyword)
                     (ecase keyword
                       (:image t)
                       (:pattern (pattern-p image))
                       (:stencil (stencil-p image))))))
      (let ((class (image-type-class image-type)))
        (and class (class-name class) (typep image (class-name class))))))

(defun pattern-image-type-p (image-type)
  (or (eq image-type :pattern)
      (eq image-type 'pattern)
      (eq image-type (find-class 'pattern))))

(defmethod convert-image ((image image) image-type)
  (cond ((image-type-matches-p image image-type)
         image)
        ((and (typep image 'stencil) (pattern-image-type-p image-type))
         (let ((result (make-pattern (stencil-array image) +stencil-colors+)))
           (if (stencil-transform image)
               (transform-image (stencil-transform image) result)
               result)))
        (t
         (error "Cannot convert ~S to image type ~S." image image-type))))

(defmethod image-convertible-p ((image image) image-type)
  (and (or (image-type-matches-p image image-type)
           (and (typep image 'stencil) (pattern-image-type-p image-type)))
       t))

(defmethod read-image-as (class locator image-type &rest keys &key &allow-other-keys)
  (declare (ignore keys))
  (error "No image reader is defined for class ~S, locator ~S, and image type ~S."
         class locator image-type))

(defmethod write-image ((image image) locator)
  (declare (ignore locator))
  (error "No image writer is defined for ~S." image))

(defmethod read-image (locator &rest keys &key image-type &allow-other-keys)
  ; The idea is that back ends have methods that '==' specialize
  ; on the image type, and create various subclasses of <image>
  (apply #'read-image-as (find-class 'pattern) locator image-type
         (loop for (key value) on keys by #'cddr
               unless (eq key :image-type) append (list key value))))
