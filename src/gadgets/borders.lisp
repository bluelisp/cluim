;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(border border-type border-thickness with-border draw-border
          spacing with-spacing group-box grouping group-box-label-position))

;/ Borders

; Outline panes draw a dark (foreground) border around a pane
; This stuff acts like <layout-pane>, but manages only a single child
(defclass border (standard-repainting-mixin single-child-wrapping-pane)
  ((type :initarg :type :initform nil :reader border-type)
   (thickness :initarg :thickness :initform 2 :accessor border-thickness))
  (:default-initargs :accepts-focus-p nil))

; Options can be any of the pane sizing options, plus THICKNESS: and TYPE:
(defmacro with-border ((&rest options) &body child)
  `(make-scroller-component 'border (current-frame-manager)
                            :child (progn ,@child) ,@options)) ; child is a single expression

(defmethod do-compose-space ((pane border) &key width height)
  (let ((inset (* 2 (border-thickness pane))))
    (space-requirement+
     pane (call-next-method pane :width (and width (max 0 (- width inset)))
                                :height (and height (max 0 (- height inset))))
     :width inset :height inset)))

(defmethod do-allocate-space ((pane border) width height)
  (let ((child (sheet-child pane))
        (inset (border-thickness pane)))
    (when (and child (not (sheet-withdrawn-p child)))
      (multiple-value-bind (x y) (sheet-to-window pane inset inset)
        (allocate-space child x y (max 0 (- width (* 2 inset)))
                                  (max 0 (- height (* 2 inset))))))))

(defgeneric draw-border (pane medium type left top right bottom))
(defmethod draw-border ((pane border) (medium medium) type left top right bottom)
  (let ((ink (or (default-foreground pane) +default-foreground+))
        (recessed (member type '(:sunken :groove :input)))
        (raised (member type '(:raised :ridge :output))))
    (dotimes (inset (border-thickness pane))
      (let ((l (+ left inset)) (r (- right inset 1))
            (top-edge (+ top inset)) (bottom-edge (- bottom inset 1)))
        (when (and (< l r) (< top-edge bottom-edge))
          (if (or recessed raised)
              (let ((near (if recessed ink #xffffff))
                    (far (if recessed #xffffff ink)))
                (draw-line medium l bottom-edge l top-edge :color near)
                (draw-line medium l top-edge r top-edge :color near)
                (draw-line medium r top-edge r bottom-edge :color far)
                (draw-line medium r bottom-edge l bottom-edge :color far))
              (draw-rectangle medium l top-edge r bottom-edge :filled nil :color ink)))))))

(defmethod handle-repaint ((pane border) (medium medium) (region region))
  (multiple-value-bind (left top right bottom) (box-edges pane)
    (draw-border pane medium (border-type pane) left top right bottom)))


;/ Spacing

; Spacing panes leaves whitespace (background) around a pane
;--- Like <layout-pane>, but manages only a single child
(defclass spacing (border) ()
  (:default-initargs :thickness 1))

(defmethod border-type ((pane spacing)) nil)

(defmethod initialize-instance :after ((sheet spacing) &key spacing)
  (when spacing (setf (border-thickness sheet) spacing)))

; Options can be any of the pane sizing options, plus THICKNESS:
(defmacro with-spacing ((&rest options) &body child)
  `(make-scroller-component 'spacing (current-frame-manager)
                            :child (progn ,@child) ,@options)) ; child is a single expression


;/ Group boxes, aka labelled borders

(defclass group-box (labelled-gadget-mixin border)
  ((label :initarg :label :initform "" :accessor gadget-label)
   (label-position :initarg :label-position :initform :top :reader group-box-label-position)))

(defmacro grouping ((label &rest options) &body child)
  (if options
      `(make-scroller-component 'group-box (current-frame-manager)
                                :label ,label :child (progn ,@child) ,@options) ; child is a single expression
      `(make-scroller-component 'group-box (current-frame-manager)
                                :label ,label :child (progn ,@child)))) ; child is a single expression

(defmethod handle-repaint :after ((pane group-box) (medium medium) region)
  (declare (ignore region))
  (draw-gadget-label pane medium 4 0))
