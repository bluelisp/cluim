;;; Module:       duim-graphics-internals
;;; Synopsis:     DUIM graphics
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(pixmap pixmap-p pixmap-drawable pixmap-medium basic-pixmap-medium
          pixmap-medium-pixmap pixmap-sheet make-pixmap destroy-pixmap
          make-pixmap-medium do-make-pixmap draw-pixmap draw-pixmap*
          copy-area do-copy-area copy-from-pixmap copy-to-pixmap
          with-output-to-pixmap do-with-output-to-pixmap
          with-double-buffering do-with-double-buffering do-with-pixmap-drawable))

;/ Pixmaps

(defclass pixmap (image)
  ((drawable :initarg :drawable :initform nil :accessor pixmap-drawable)))
(defun pixmap-p (object) (typep object 'pixmap))

(defgeneric make-pixmap (medium width height))
(defgeneric do-make-pixmap (port medium width height))
(defgeneric destroy-pixmap (pixmap))
(defgeneric draw-pixmap (drawable pixmap x y &key function))
(defgeneric copy-area (drawable from-x from-y width height to-x to-y &key function))
(defgeneric do-copy-area (source from-x from-y width height destination to-x to-y &key function))
(defgeneric copy-from-pixmap (pixmap from-x from-y width height medium to-x to-y &key function))
(defgeneric copy-to-pixmap (medium from-x from-y width height pixmap to-x to-y &key function))
; Output to pixmaps...
(defgeneric do-with-output-to-pixmap (drawable continuation &key width height clear))
(defgeneric do-with-double-buffering (drawable continuation &key x y width height pixmap))

(defmethod make-pixmap ((m medium) width height)
  (do-make-pixmap (port m) m width height))
(defmethod destroy-pixmap ((pixmap pixmap)) (values))


;/ Pixmap mediums

(defclass pixmap-medium (medium) ())
(defclass basic-pixmap-medium (basic-medium pixmap-medium)
  ((pixmap :initarg :pixmap :reader pixmap-medium-pixmap)))

(defgeneric make-pixmap-medium (port sheet &key width height))
(defmethod make-instance ((class (eql (find-class 'pixmap-medium))) &rest initargs
                          &key port sheet width height)
  (declare (ignore initargs))
  (make-pixmap-medium port sheet :width width :height height))


;/ COPY-AREA

(define-sheet-graphics-method copy-area (from-x from-y width height to-x to-y) t)

(defmethod copy-area ((m medium) from-x from-y width height to-x to-y &key (function +boole-1+))
  (do-copy-area m from-x from-y width height m to-x to-y :function function))
(defmethod copy-area ((p pixmap) from-x from-y width height to-x to-y &key (function +boole-1+))
  (do-copy-area p from-x from-y width height p to-x to-y :function function))
(defmethod copy-from-pixmap ((p pixmap) from-x from-y width height (m medium) to-x to-y
                             &key (function +boole-1+))
  (do-copy-area p from-x from-y width height m to-x to-y :function function))
(defmethod copy-to-pixmap ((m medium) from-x from-y width height p to-x to-y &key (function +boole-1+))
  (let ((target (or p (make-pixmap m width height))) (success nil))
    (unwind-protect
         (progn (do-copy-area m from-x from-y width height target to-x to-y :function function)
                (setf success t)
                target)
      (unless (or p success) (destroy-pixmap target)))))


;/ Pixmap sheets

(defclass pixmap-sheet (permanent-medium-mixin mirrored-sheet-mixin basic-sheet) ()
  (:default-initargs :accepts-focus-p nil))

;; Offscreen sheets have a logical mirror but never map a native window.
(defclass pixmap-mirror (basic-mirror) ())
(defmethod map-mirror ((port port) (sheet pixmap-sheet) (mirror pixmap-mirror))
  (declare (ignore mirror))
  (values))
(defmethod unmap-mirror ((port port) (sheet pixmap-sheet) (mirror pixmap-mirror))
  (declare (ignore mirror))
  (values))
(defmethod update-mirror-region ((port port) (sheet pixmap-sheet) mirror)
  (declare (ignore mirror))
  (values))
(defmethod update-mirror-transform ((port port) (sheet pixmap-sheet) mirror)
  (declare (ignore mirror))
  (values))

; The medium must be a pixmap medium...

;/ Interface to pixmaps

; Options can be WIDTH: and HEIGHT:
; Note that this returns the pixmap, not the values of the body
(defmacro with-output-to-pixmap ((medium &rest source-and-options) &body body)
  (let ((drawable (if (or (null source-and-options) (keywordp (first source-and-options)))
                      medium (pop source-and-options))))
    `(do-with-output-to-pixmap ,drawable (lambda (,medium) ,@body) ,@source-and-options)))

(define-sheet-graphics-method do-with-output-to-pixmap (continuation) t)

(defun pixmap-output-dimensions (m width height)
  (if (and width height)
      (values width height)
      (let ((sheet (medium-sheet m)))
        (unless sheet (error "Specify both pixmap dimensions for a sheetless medium."))
        (multiple-value-bind (w h) (box-size (sheet-device-region sheet))
          (values (or width w) (or height h))))))

(defmethod do-with-output-to-pixmap ((m medium) continuation &key width height (clear t))
  (multiple-value-bind (width height) (pixmap-output-dimensions m width height)
    (let* ((port (port m)) (pm (make-pixmap-medium port (medium-sheet m) :width width :height height))
           (pixmap (pixmap-medium-pixmap pm)) (success nil))
      (unwind-protect
           (let ((sheet (make-instance 'pixmap-sheet :port port
                                       :region (make-bounding-box 0 0 width height))))
             (setf (sheet-medium sheet) pm (medium-sheet pm) sheet
                   (medium-foreground pm) (medium-foreground m)
                   (medium-background pm) (medium-background m)
                   (medium-default-text-style pm) (medium-default-text-style m)
                   (medium-text-style pm) (medium-text-style m)
                   (sheet-direct-mirror sheet) (make-instance 'pixmap-mirror)
                   (sheet-withdrawn-p sheet :do-repaint nil) nil
                   (sheet-mapped-p sheet :do-repaint nil) t)
             (when clear (clear-box pm 0 0 width height))
             (funcall continuation pm)
             (setf success t)
             pixmap)
        (destroy-medium pm)
        (unless success (destroy-pixmap pixmap))))))


;/ Double buffering

(defmacro with-double-buffering ((medium &rest source-and-options) &body body)
  (let ((drawable (if (or (null source-and-options) (keywordp (first source-and-options)))
                      medium (pop source-and-options))))
    `(do-with-double-buffering ,drawable (lambda (,medium) ,@body) ,@source-and-options)))

(define-sheet-graphics-method do-with-double-buffering (continuation) t)

(defgeneric do-with-pixmap-drawable (medium pixmap continuation)
  (:documentation "Redirect MEDIUM for CONTINUATION of no arguments and restore it on all exits.
The default binds MEDIUM-DRAWABLE; backends with separate native contexts can specialize."))
(defmethod do-with-pixmap-drawable ((m medium) (pixmap pixmap) continuation)
  (let ((drawable (medium-drawable m)))
    (unwind-protect
         (progn (setf (medium-drawable m) (pixmap-drawable pixmap)
                      (medium-drawing-state-cache m) 0)
                (funcall continuation))
      (setf (medium-drawable m) drawable (medium-drawing-state-cache m) 0))))

(defmethod do-with-double-buffering ((m medium) continuation &key (x 0) (y 0) width height pixmap)
  (multiple-value-bind (width height) (pixmap-output-dimensions m width height)
    (let* ((borrowed (or pixmap (medium-pixmap m)))
           (buffer (or borrowed (make-pixmap m width height))))
      (unwind-protect
           (unwind-protect
                (do-with-pixmap-drawable
                 m buffer (lambda ()
                            ; Clear the drawing state cache, since we may well need to establish
                            ; drawing state on the new drawable
                            (clear-box m 0 0 width height) (funcall continuation m)))
             (copy-from-pixmap buffer 0 0 width height m x y))
        ; If we allocated a pixmap, get rid of it now
        (unless borrowed (destroy-pixmap buffer))))))


;/ DRAW-PIXMAP

(define-sheet-graphics-method draw-pixmap (pixmap x y) t)

(defmethod draw-pixmap ((m medium) (p pixmap) x y &key (function +boole-1+))
  (copy-from-pixmap p 0 0 (image-width p) (image-height p) m x y :function function))
(defun draw-pixmap* (drawable pixmap point &rest options)
  (apply #'draw-pixmap drawable pixmap (point-x point) (point-y point) options))

; Make 'draw-image' do the right thing on pixmaps
(defmethod draw-image ((m medium) (p pixmap) x y)
  (draw-pixmap m p x y))
