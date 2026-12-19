;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Macros that are best defined early on

(in-package #:cluim)

(export '(with-sheet-medium with-temporary-medium with-drawing-options with-pen
          with-brush with-text-style with-atomic-redisplay with-transform
          with-translation with-rotation with-scaling with-identity-transform
          with-clipping-region with-frame-manager))

;/ Medium binding macros

; Allocates a medium, and attaches it to the sheet
(defmacro with-sheet-medium ((medium sheet) &body body)
  `(do-with-sheet-medium ,sheet (lambda (,medium) ,@body)))

; Allocates a temporary medium, and attaches it to the sheet
(defmacro with-temporary-medium ((medium sheet) &body body)
  (let ((s (gensym "SHEET")) (p (gensym "PORT")) (m (gensym "MEDIUM")))
    `(let* ((,s ,sheet) (,p (port ,s)) (,m (allocate-medium ,p ,s)))
       (unwind-protect (let ((,medium ,m)) ,@body)
         (deallocate-medium ,p ,m)))))


;/ Drawing state macros

(defmacro with-drawing-options ((medium &rest options) &body body)
  `(do-with-drawing-options ,medium (lambda () ,@body) ,@options))

(defmacro with-pen ((medium &rest options) &body body)
  `(with-drawing-options (,medium :pen (make-pen ,@options)) ,@body))

(defmacro with-brush ((medium &rest options) &body body)
  `(with-drawing-options (,medium :brush (make-brush ,@options)) ,@body))

(defmacro with-text-style ((medium &rest options) &body body)
  `(do-with-text-style ,medium (lambda () ,@body) (make-text-style ,@options)))


(defmacro with-atomic-redisplay ((sheet) &body body)
  `(do-with-atomic-redisplay ,sheet (lambda (,sheet) (declare (ignorable ,sheet)) ,@body)))


;/ Medium transform hacking

(defmacro with-transform ((medium transform) &body body)
  `(do-with-transform ,medium (lambda () ,@body) ,transform))

(defmacro with-translation ((medium dx dy) &body body)
  `(with-transform (,medium (make-translation-transform ,dx ,dy)) ,@body))

(defmacro with-rotation ((medium angle &key (x 0) (y 0)) &body body)
  `(with-transform (,medium (make-rotation-transform ,angle :origin-x ,x :origin-y ,y))
     ,@body))

(defmacro with-scaling ((medium sx sy) &body body)
  `(with-transform (,medium (make-scaling-transform ,sx ,sy)) ,@body))

(defmacro with-identity-transform ((medium) &body body)
  (let ((m (gensym)) (saved (gensym)))
    `(let* ((,m ,medium) (,saved (medium-transform ,m)))
       (unwind-protect
           (progn (setf (medium-transform ,m) +identity-transform+) ,@body)
         (setf (medium-transform ,m) ,saved)))))


(defmacro with-clipping-region ((medium region) &body body)
  (let ((m (gensym)) (saved (gensym)))
    `(let* ((,m ,medium) (,saved (medium-clipping-region ,m)))
       (unwind-protect
           (progn (setf (medium-clipping-region ,m) ,region) ,@body)
         (setf (medium-clipping-region ,m) ,saved)))))


;/ Frame managers

(defmacro with-frame-manager ((manager) &body body)
  `(let ((*current-frame-manager* ,manager))
     (declare (special *current-frame-manager*))
     ,@body))
