;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of spin boxes


;/ Arrow buttons

(defclass <arrow-button-pane>
    (<push-button> <simple-pane>) ((dylan-slot
  sealed slot %active = nil) (dylan-slot
  sealed constant slot arrow-direction = :|down| ,
    :init-keyword :direction)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<arrow-button-pane>))
(define-domain initialize sealed <arrow-button-pane>)

(defmethod do-compose-space
    ((pane <arrow-button-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (make <space-requirement>
       :width 12 :height 12))

(defmethod handle-repaint
    ((pane <arrow-button-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (draw-arrow-button pane medium :filled? (%active pane)))

(defmethod draw-arrow-button
    ((pane <arrow-button-pane>) (medium <medium>)
     &key filled?) (declare (dylan-results))
  (multiple-value-bind (width height) (box-size pane))
  (setf width (- width 1))
  (setf height (- height 1))
  (let ((half-width (truncate/ width 2))))
  (let ((direction (arrow-direction pane))))
  (let ((base-y (cond ((equal direction :|down|) 0) (t height)))))
  (let ((tip-y (cond ((equal direction :|down|) height) (t 0)))))
  (draw-polygon medium
               (vector 0 base-y width base-y half-width tip-y)
               :closed? t :filled? filled?))

(defmethod handle-event
    ((pane <arrow-button-pane>) (event <button-press-event>)) (declare (dylan-results))
  (when (and (gadget-enabled? pane)
        (eq (event-button event) $left-button))
    (setf (%active pane) t)
    (repaint-sheet pane $everywhere)))

(defmethod handle-event
    ((pane <arrow-button-pane>) (event <button-release-event>)) (declare (dylan-results))
  (when (and (gadget-enabled? pane)
        (eq (event-button event) $left-button))
    (with-sheet-medium (equal medium pane)
      (clear-box* medium (sheet-region pane))
      (setf (%active pane) nil)
      (repaint-sheet pane $everywhere))
    (activate-gadget pane)))


;/ Spin box pane

(define-pane <spin-box-pane> sealed
    <spin-box> ,
     <standard-repainting-mixin> ,
     <permanent-medium-mixin>
  pane (spin-box-pane-text-field pane)
    (make <text-field>
         :client pane
         :value (gadget-label pane)
         :min-width 80
         :foreground (default-foreground pane)
         :background (default-background pane)
         :text-style (default-text-style pane))
  pane (spin-box-pane-up-arrow pane)
    (make <arrow-button-pane>
         :client pane
         :direction :|up|
         :activate-callback (lambda (sheet)
                              (ignore sheet)
                              (spin-box-pane-up pane))
         :foreground (default-foreground pane)
         :background (default-background pane))
  pane (spin-box-pane-down-arrow pane)
    (make <arrow-button-pane>
         :client pane
         :direction :|down|
         :activate-callback (lambda (sheet)
                              (ignore sheet)
                              (spin-box-pane-down pane))
         :foreground (default-foreground pane)
         :background (default-background pane))
  (layout pane)
    (horizontally :spacing 2 :y-alignment :|center|
      (spin-box-pane-text-field pane)
      (vertically :spacing 2
        (spin-box-pane-up-arrow pane)
        (spin-box-pane-down-arrow pane))))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <spin-box>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <spin-box-pane> nil))

(defmethod spin-box-pane-down ((pane <spin-box-pane>)) (declare (dylan-results selection))
  (let ((index (aref (gadget-selection pane) 0))) (declare (dylan-type index <integer>)))
  (let ((n-items (size (gadget-items pane)))) (declare (dylan-type n-items <integer>)))
  (let ((selection (cond ((equal index (- n-items 1))
                    0)
                  (t
                    (+ index 1))))))
  (setf (gadget-selection pane :do-callback? t) (vector selection)))

(defmethod spin-box-pane-up ((pane <spin-box-pane>)) (declare (dylan-results selection))
  (let ((index (aref (gadget-selection pane) 0))) (declare (dylan-type index <integer>)))
  (let ((n-items (size (gadget-items pane)))) (declare (dylan-type n-items <integer>)))
  (let ((selection (cond ((equal index 0)
                    (- n-items 1))
                  (t
                    (- index 1))))))
  (setf (gadget-selection pane :do-callback? t) (vector selection)))

(defmethod note-gadget-selection-changed
    ((pane <spin-box-pane>)) (declare (dylan-results))
  (next-method)
  (let ((text-field (spin-box-pane-text-field pane))))
  (when text-field
    (setf (gadget-value text-field) (gadget-label pane))))

(defmethod note-gadget-enabled (client (gadget <spin-box-pane>)) (declare (dylan-results))
  (note-spin-box-pane-enable-state-changed gadget t))

(defmethod note-gadget-disabled (client (gadget <spin-box-pane>)) (declare (dylan-results))
  (note-spin-box-pane-enable-state-changed gadget nil))

(defmethod note-spin-box-pane-enable-state-changed
    ((gadget <spin-box-pane>) enabled?) (declare (dylan-results))
  (let ((text-field (spin-box-pane-text-field gadget))))
  (when text-field
    (setf (gadget-enabled? text-field) enabled?)
    (setf (gadget-enabled? (spin-box-pane-up-arrow gadget)) enabled?)
    (setf (gadget-enabled? (spin-box-pane-down-arrow gadget)) enabled?)))
