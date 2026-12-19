;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of borders

(defclass <border-pane-mixin>
    (<standard-repainting-mixin>) ((dylan-slot
  sealed slot %pen :: false-or (<standard-pen>) = nil) (dylan-slot
  sealed slot %brush :: false-or (type-union (<standard-brush> , <ink>)) = nil)) (declare (dylan-modifiers open abstract)))

(defmethod initialize ((sheet <border-pane-mixin>) &key thickness) (declare (dylan-results))
  (next-method)
  (when (and (not thickness)
        (member? (border-type sheet)
                  (vector :|sunken| :|raised| :|ridge| :|groove| :|input| :|output|)))
    (setf (border-thickness sheet) 3)))

(defgeneric border-characteristics
    (pane) (declare (dylan-modifiers open)))
 (=> thickness :: <integer>
     pen :: <standard-pen> brush :: (type-union <standard-brush> <ink>))

(defmethod do-compose-space
    ((pane <border-pane-mixin>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((thickness*2 (* (border-thickness pane) 2))))
  (space-requirement+ pane
                     (next-method pane
                                 :width (and width (- width thickness*2))
                                 :height (and height (- height thickness*2)))
                     :width thickness*2 :height thickness*2))

(defmethod do-allocate-space
    ((pane <border-pane-mixin>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((child (sheet-child pane))))
  (let ((thickness (border-thickness pane))))
  (when child
    (set-sheet-edges child
                    thickness thickness
                    (- width thickness) (- height thickness))))

(defmethod handle-repaint
    ((pane <border-pane-mixin>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)        ; not worth checking
  (multiple-value-bind (left top right bottom) (box-edges pane))
  (draw-border pane medium (border-type pane) left top right bottom))

(defmethod draw-border
    ((pane <border-pane-mixin>) (medium <medium>) (type <border-type>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-results))
  (multiple-value-bind (thickness pen brush) (border-characteristics pane))
  (with-drawing-options medium :pen pen :brush brush
    (let ((thickness/2 (ceiling/ thickness 2))))
    (draw-rectangle medium
                   (+ left thickness/2) (+ top thickness/2)
                   (- (- right thickness/2) 1) (- (- bottom thickness/2) 1)
                   :filled? nil)))


;/ Border panes

(defclass <border-pane>
    (<border-pane-mixin> <border> <basic-sheet>) () (declare (dylan-modifiers sealed)))

(defmethod border-characteristics
    ((pane <border-pane>))
 (declare (dylan-results (thickness <integer>)
     (pen <standard-pen>) (brush (type-union <standard-brush> <ink>))))
  (let ((thickness (border-thickness pane))))
  (unless (%pen pane)
    (setf (%pen pane) (make <pen> :width thickness)))
  (unless (%brush pane)
    (setf (%brush pane) (get-default-foreground (port pane) pane)))
  (values thickness (%pen pane) (%brush pane)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <border>)) &key label) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (let ((border-class (cond (label <group-box-pane>) (t <border-pane>)))))
  (values border-class nil))

(define-domain make sealed singleton (<border-pane>))
(define-domain initialize sealed <border-pane>)


;/ Spacing panes

(defclass <spacing-pane>
    (<border-pane-mixin> <spacing> <basic-sheet>) () (declare (dylan-modifiers sealed)))

(defmethod border-characteristics
    ((pane <spacing-pane>))
 (declare (dylan-results (thickness <integer>)
     (pen <standard-pen>) (brush (type-union <standard-brush> <ink>))))
  (let ((thickness (border-thickness pane))))
  (unless (%pen pane)
    (setf (%pen pane) (make <pen> :width thickness)))
  (unless (%brush pane)
    (setf (%brush pane) (get-default-background (port pane) pane)))
  (values thickness (%pen pane) (%brush pane)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <spacing>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <spacing-pane> nil))

(define-domain make sealed singleton (<spacing-pane>))
(define-domain initialize sealed <spacing-pane>)


;/ Group box panes, aka labelled border panes

(defclass <group-box-pane>
    (<border-pane-mixin> <group-box> <basic-sheet>) ((dylan-slot
  sealed slot %border-coords = nil)) (declare (dylan-modifiers sealed)))

(defmethod border-characteristics
    ((pane <group-box-pane>))
 (declare (dylan-results (thickness <integer>)
     (pen <standard-pen>) (brush (type-union <standard-brush> <ink>))))
  (let ((thickness (border-thickness pane))))
  (unless (%pen pane)
    (setf (%pen pane) (make <pen> :width thickness)))
  (unless (%brush pane)
    (setf (%brush pane) (get-default-foreground (port pane) pane)))
  (values thickness (%pen pane) (%brush pane)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <group-box>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <group-box-pane> nil))

(define-domain make sealed singleton (<group-box-pane>))
(define-domain initialize sealed <group-box-pane>)

(defconstant $group-box-internal-border 7 (declare (dylan-type $group-box-internal-border <integer>)))

(defmethod do-compose-space
    ((pane <group-box-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((child (sheet-child pane))))
  (let ((border (* (+ (border-thickness pane) $group-box-internal-border) 2))))
  (multiple-value-bind (label-width label-height) (gadget-label-size pane))
  (ignore label-width)
  (cond (child
    (space-requirement+ pane
                       (compose-space child
                                     :width (and width (- width border))
                                     :height (and height (- height border)))
                       :width border :height (+ border label-height)))
  (t
    (default-space-requirement pane :width width :height height))))

(defmethod do-allocate-space
    ((pane <group-box-pane>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((child (sheet-child pane))))
  (let ((border (+ (border-thickness pane) $group-box-internal-border))))
  (multiple-value-bind (label-width label-height) (gadget-label-size pane))
  (ignore label-width)
  (when child
    (dylan-select group-box-label-position (pane)
      :|top| =>
        (set-sheet-edges child
                        border (+ label-height border)
                        (- width border) (- height border))
      :|bottom| =>
        (set-sheet-edges child
                        border border
                        (- width border) (- (- height label-height) border))))
  (multiple-value-bind (thickness pen brush) (border-characteristics pane))
  (ignore pen brush)
  (multiple-value-bind (left top right bottom) (box-edges pane))
  (let ((thickness/2 (ceiling/ thickness 2))))
  (inc! left thickness/2)
  (inc! top thickness/2)
  (dec! right (+ thickness/2 1))
  (dec! bottom (+ thickness/2 1))
  (multiple-value-bind (label-width label-height) (gadget-label-size pane))
  (inc! top (truncate/ label-height 2))
  (setf (%border-coords pane)
    (dylan-select group-box-label-position (pane)
         :|top| =>
           (vector (+ left (floor/ (- (- right left) label-width) 2)) top
                  left top
                  left bottom
                  right bottom
                  right top
                  (- right (floor/ (- (- right left) label-width) 2)) top)
         :|bottom| =>
           (vector (+ left (floor/ (- (- right left) label-width) 2)) bottom
                  left bottom
                  left top
                  right top
                  right bottom
                  (- right (floor/ (- (- right left) label-width) 2)) bottom))))

(defmethod handle-repaint
    ((pane <group-box-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (multiple-value-bind (thickness pen brush) (border-characteristics pane))
  (with-drawing-options medium :pen pen :brush brush
    (multiple-value-bind (left top right bottom) (box-edges pane))
    (ignore top)
    (let ((thickness/2 (ceiling/ thickness 2))))
    (inc! left thickness/2)
    (inc! top thickness/2)
    (dec! right (- thickness/2 1))
    (dec! bottom (- thickness/2 1))
    (dylan-select group-box-label-position (pane)
      :|top| =>
        (draw-polygon medium (%border-coords pane) :closed? nil :filled? nil)
        (draw-gadget-label
          pane medium
           (floor/ (+ right left) 2) (aref (%border-coords pane) 1)        ; what can I say?
           :align-x :|center| :align-y :|center|)
      :|bottom| =>
        (draw-polygon medium (%border-coords pane) :closed? nil :filled? nil)
        (draw-gadget-label
          pane medium
           (floor/ (- right left) 2) (aref (%border-coords pane) 1)        ; I'm embarrassed
           :align-x :|center| :align-y :|center|))))
