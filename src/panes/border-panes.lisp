;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(border-pane spacing-pane group-box-pane border-characteristics))

;/ Generic implementation of borders

(defclass border-pane-mixin (standard-repainting-mixin)
  ((%pen :initform nil :accessor %pen)
   (%brush :initform nil :accessor %brush)))

(defmethod initialize-instance :after ((sheet border-pane-mixin) &key thickness)
  (when (and (not thickness)
             (member (border-type sheet)
                     '(:sunken :raised :ridge :groove :input :output)))
    (setf (border-thickness sheet) 3)))

(defgeneric border-characteristics (pane))

(defmethod do-compose-space ((pane border-pane-mixin) &key width height)
  (let* ((thickness*2 (* (border-thickness pane) 2))
         (child-width (and width (- width thickness*2)))
         (child-height (and height (- height thickness*2)))
         (child (sheet-child pane)))
    ; CL: compose the wrapped child directly so the inset is added exactly once.
    (space-requirement+
     pane (if (and child (not (sheet-withdrawn-p child)))
              (pane-space-requirement child :width child-width :height child-height)
              (default-space-requirement pane :width child-width :height child-height))
     :width thickness*2 :height thickness*2)))

(defmethod do-allocate-space ((pane border-pane-mixin) width height)
  (let ((child (sheet-child pane))
        (thickness (border-thickness pane)))
    (when child
      (set-sheet-edges child
                       thickness thickness
                       (- width thickness) (- height thickness)))))

(defmethod handle-repaint ((pane border-pane-mixin) (medium medium) (region region))
  (declare (ignore region))        ; not worth checking
  (multiple-value-bind (left top right bottom) (box-edges pane)
    (draw-border pane medium (border-type pane) left top right bottom)))

(defmethod draw-border
    ((pane border-pane-mixin) (medium medium) type left top right bottom)
  (declare (ignore type))
  (multiple-value-bind (thickness pen brush) (border-characteristics pane)
    (with-drawing-options (medium :pen pen :brush brush)
      (let ((thickness/2 (ceiling thickness 2)))
        (draw-rectangle medium
                        (+ left thickness/2) (+ top thickness/2)
                        (- right thickness/2 1) (- bottom thickness/2 1)
                        :filled nil)))))


;/ Border panes

(defclass border-pane (border-pane-mixin border basic-sheet) ())

(defmethod border-characteristics ((pane border-pane))
  (let ((thickness (border-thickness pane)))
    (unless (%pen pane)
      (setf (%pen pane) (make-pen :width thickness)))
    (unless (%brush pane)
      (setf (%brush pane)
            (if (port pane)
                (get-default-foreground (port pane) pane)
                (or (default-foreground pane) +default-foreground+))))
    (values thickness (%pen pane) (%brush pane))))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'border)) &rest options
     &key label &allow-other-keys)
  (declare (ignore framem options))
  (let ((border-class (if label 'group-box-pane 'border-pane)))
    (values border-class nil)))


;/ Spacing panes

(defclass spacing-pane (border-pane-mixin spacing basic-sheet) ())

(defmethod border-characteristics ((pane spacing-pane))
  (let ((thickness (border-thickness pane)))
    (unless (%pen pane)
      (setf (%pen pane) (make-pen :width thickness)))
    (unless (%brush pane)
      (setf (%brush pane)
            (if (port pane)
                (get-default-background (port pane) pane)
                (or (default-background pane) +default-background+))))
    (values thickness (%pen pane) (%brush pane))))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'spacing)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'spacing-pane nil))


;/ Group box panes, aka labelled border panes

(defclass group-box-pane (border-pane-mixin group-box basic-sheet)
  ((%border-coords :initform nil :accessor %border-coords)))

(defmethod border-characteristics ((pane group-box-pane))
  (let ((thickness (border-thickness pane)))
    (unless (%pen pane)
      (setf (%pen pane) (make-pen :width thickness)))
    (unless (%brush pane)
      (setf (%brush pane)
            (if (port pane)
                (get-default-foreground (port pane) pane)
                (or (default-foreground pane) +default-foreground+))))
    (values thickness (%pen pane) (%brush pane))))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'group-box)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'group-box-pane nil))

(defconstant +group-box-internal-border+ 7)

(defmethod do-compose-space ((pane group-box-pane) &key width height)
  (let ((child (sheet-child pane))
        (border (* (+ (border-thickness pane) +group-box-internal-border+) 2)))
    (multiple-value-bind (label-width label-height) (gadget-label-size pane)
      (declare (ignore label-width))
      (cond (child
             (space-requirement+
              pane (pane-space-requirement
                    child :width (and width (- width border))
                          :height (and height (- height border)))
              :width border :height (+ border label-height)))
            (t
             (default-space-requirement pane :width width :height height))))))

(defmethod do-allocate-space ((pane group-box-pane) width height)
  (let ((child (sheet-child pane))
        (border (+ (border-thickness pane) +group-box-internal-border+)))
    (multiple-value-bind (label-width label-height) (gadget-label-size pane)
      (declare (ignore label-width))
      (when child
        (ecase (group-box-label-position pane)
          (:top
           (set-sheet-edges child
                            border (+ label-height border)
                            (- width border) (- height border)))
          (:bottom
           (set-sheet-edges child
                            border border
                            (- width border) (- height label-height border)))))))
  (multiple-value-bind (thickness pen brush) (border-characteristics pane)
    (declare (ignore pen brush))
    (multiple-value-bind (left top right bottom) (box-edges pane)
      (let ((thickness/2 (ceiling thickness 2)))
        (incf left thickness/2)
        (incf top thickness/2)
        (decf right (+ thickness/2 1))
        (decf bottom (+ thickness/2 1))
        (multiple-value-bind (label-width label-height) (gadget-label-size pane)
          (incf top (truncate label-height 2))
          (setf (%border-coords pane)
                (ecase (group-box-label-position pane)
                  (:top
                   (vector (+ left (floor (- right left label-width) 2)) top
                           left top
                           left bottom
                           right bottom
                           right top
                           (- right (floor (- right left label-width) 2)) top))
                  (:bottom
                   (vector (+ left (floor (- right left label-width) 2)) bottom
                           left bottom
                           left top
                           right top
                           right bottom
                           (- right (floor (- right left label-width) 2)) bottom)))))))))

; CL: the around qualifier replaces the simplified GROUP-BOX label :after
; method, preventing the label from being painted twice.
(defmethod handle-repaint :around ((pane group-box-pane) (medium medium) (region region))
  (declare (ignore region))
  (multiple-value-bind (thickness pen brush) (border-characteristics pane)
    (with-drawing-options (medium :pen pen :brush brush)
      (multiple-value-bind (left top right bottom) (box-edges pane)
        (let ((thickness/2 (ceiling thickness 2)))
          (incf left thickness/2)
          (incf top thickness/2)
          (decf right (- thickness/2 1))
          (decf bottom (- thickness/2 1))
          (ecase (group-box-label-position pane)
            (:top
             (draw-polygon medium (%border-coords pane) :closed nil :filled nil)
             (draw-gadget-label
              pane medium
              (floor (+ right left) 2) (aref (%border-coords pane) 1) ; what can I say?
              :align-x :center :align-y :center))
            (:bottom
             (draw-polygon medium (%border-coords pane) :closed nil :filled nil)
             (draw-gadget-label
              pane medium
              (floor (- right left) 2) (aref (%border-coords pane) 1) ; I'm embarrassed
              :align-x :center :align-y :center))))))))
