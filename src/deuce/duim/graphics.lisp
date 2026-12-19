;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ DUIM back-end for Deuce graphics

;/ Colors

(defparameter $color-table (make <table>) (declare (dylan-type $color-table <object-table>)))

(defmethod make-duim-color
    ((medium (false-or <medium>)) color) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color (type-union <color> <brush>))))
  (dylan-case
    (eq color $default-foreground) =>
      (cond (medium (medium-foreground medium)) (t $black))
    (eq color $default-background) =>
      (cond (medium (medium-background medium)) (t $white))
    color =>
      (or (gethash $color-table color)
      (progn
          (let ((r (deuce/color-red color))))
          (let ((g (deuce/color-green color))))
          (let ((b (deuce/color-blue color))))
          (let ((c (make-rgb-color (/ r 255.0) (/ g 255.0) (/ b 255.0)))))
          (setf (gethash $color-table color) c)
          c))
    otherwise =>
      (cond (medium (medium-foreground medium)) (t $black))))

(defun establish-color
    ((window <deuce-pane>) (medium <medium>) color) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (unless (eq color (window-color window))
    (let ((brush (make-duim-color medium color))))
    (setf (medium-brush medium) brush)
    (setf (window-color window) color)))


;/ Fonts

(defparameter $font-table (make <table>) (declare (dylan-type $font-table <object-table>)))

(defmethod make-duim-text-style
    ((medium (false-or <medium>)) font) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style <text-style>)))
  (let ((default (cond (medium (medium-default-text-style medium))
                (t $default-text-style)))))
  (cond (font
    (or (gethash $font-table font)
    (progn
        (let ((style (merge-text-styles (make-text-style (font-family font) (font-name font)
                                              (font-weight font) (font-slant font)
                                              (font-size font))
                              default))))
        (setf (gethash $font-table font) style)
        style)))
  (t
    default)))

(defmethod make-font-from-duim-text-style
    ((text-style <text-style>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (font <font>)))
  (multiple-value-bind (family name weight slant point-size) (text-style-components text-style))
  (make-font family name weight slant point-size))

(defun establish-font
    ((window <deuce-pane>) (medium <medium>) font) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (unless (eq font (window-font window))
    (let ((style (make-duim-text-style medium font))))
    (setf (medium-text-style medium) style)
    (setf (window-font window) font)))

(defmethod deuce/font-metrics
    ((window <deuce-pane>) (font (false-or <font>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>) (ascent <integer>) (descent <integer>)))
  (let ((medium (sheet-medium window))))
  (let ((style (make-duim-text-style medium (or font (window-default-font window))))))
  (multiple-value-bind (duim-font width height ascent descent) (font-metrics style (port medium)))
  (ignore duim-font)
  (values width height ascent descent))

(defmethod set-default-font-size
    ((window <deuce-pane>) font-size) (declare (dylan-results))
  (ignore font-size)
  (next-method)
  (let ((medium (sheet-medium window))))
  (let ((style (make-duim-text-style medium (window-default-font window)))))
  (setf (default-text-style window) style)
  (when medium
    (setf (medium-default-text-style medium) style)))


;/ Graphics

(defmethod deuce/draw-string
    ((window <deuce-pane>)
     (string <string>) (x <integer>) (y <integer>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))
          (color $default-foreground) (font (window-default-font window)) (do-tabs? t)
          (align-x :|left|) (align-y :|top|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((medium (sheet-medium window))))
  (establish-color window medium color)
  (establish-font window medium font)
  (draw-text medium string x y
            :start _start :end _end
            :align-x align-x :align-y align-y :do-tabs? do-tabs?))

(defmethod deuce/string-size
    ((window <deuce-pane>) (string <string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))
          (font (window-default-font window)) (do-tabs? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>) (baseline <integer>)))
  (let ((medium (sheet-medium window))))
  (let ((style (make-duim-text-style medium font))))
  (multiple-value-bind (width height cursor-x cursor-y baseline) (text-size medium string :start _start :end _end
                :text-style style :do-tabs? do-tabs?))
  (ignore cursor-x cursor-y)
  (values width height baseline))


(defmethod deuce/draw-line
    ((window <deuce-pane>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)
     &key (color $default-foreground) (thickness 1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((medium (sheet-medium window))))
  (establish-color window medium color)
  (setf (medium-pen medium) (make <pen> :width thickness))
  (draw-line medium x1 y1 x2 y2))

(defmethod deuce/draw-rectangle
    ((window <deuce-pane>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)
     &key (color $default-foreground) (thickness 1) (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((medium (sheet-medium window))))
  (establish-color window medium color)
  (unless filled?
    (setf (medium-pen medium) (make <pen> :width thickness)))
  (draw-rectangle medium left top right bottom :filled? filled?))

(defmethod deuce/draw-image
    ((window <deuce-pane>) image (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((medium (sheet-medium window))))
  (draw-image medium image x y))

(defmethod deuce/clear-area
    ((window <deuce-pane>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((medium (sheet-medium window))))
  (clear-box medium left top right bottom))

(defmethod deuce/copy-area
    ((window <deuce-pane>)
     (from-x <integer>) (from-y <integer>) (width <integer>) (height <integer>)
     (to-x <integer>) (to-y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((medium (sheet-medium window))))
  (copy-area medium from-x from-y width height to-x to-y))
