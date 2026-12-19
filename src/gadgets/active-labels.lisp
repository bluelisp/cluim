;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Active labels

(define-protocol <<active-label>>
  function (handle-semantic-event
    frame :: <frame> gadget :: <active-label> object :: <object>
     event :: <pointer-button-event>
     &key button modifiers x y) (=>)
  function (handle-semantic-button-event
    frame :: <frame> gadget :: <active-label> object :: <object>
     event :: <pointer-button-event> button :: <integer>
     &key modifiers x y) (=>))

(defconstant %label_selected #o01 (declare (dylan-type %label_selected <integer>)))
(defconstant %label_underline #o02 (declare (dylan-type %label_underline <integer>)))

(defclass <active-label>
    (<popup-menu-gadget-mixin>
     <labelled-gadget-mixin>
     <value-gadget>
     <basic-action-gadget>) ((dylan-slot
  sealed slot gadget-value :: <object> = nil ,
    :setter %gadget-value-setter ,
    :init-keyword :value) (dylan-slot
  sealed slot %label-flags :: <integer> = 0)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <active-label>) &key (underline? nil))
  (next-method)
  (setf (label-underline? gadget) underline?))


(defmethod gadget-value-setter
    (value (gadget <active-label>) &key (do-callback? nil))
 (declare (dylan-results value))
  (ignore do-callback?)
  (setf (%gadget-value gadget) value))

(defmethod gadget-value-type
    ((gadget <active-label>)) (declare (dylan-results (type <type>)))
  (object-class (gadget-value gadget)))


(defmethod label-selected?
    ((gadget <active-label>)) (declare (dylan-results (selected? <boolean>)))
  (equal (logand (%label-flags gadget) %label_selected) %label_selected))

(defmethod label-selected?-setter
    ((selected? <boolean>) (gadget <active-label>)) (declare (dylan-results (selected? <boolean>)))
  (setf (%label-flags gadget)
    (logior (logand (%label-flags gadget) (lognot %label_selected))
              (cond (selected? %label_selected) (t 0))))
  selected?)


(defmethod label-underline?
    ((gadget <active-label>)) (declare (dylan-results (underline? <boolean>)))
  (equal (logand (%label-flags gadget) %label_underline) %label_underline))

(defmethod label-underline?-setter
    ((underline? <boolean>) (gadget <active-label>)) (declare (dylan-results (underline? <boolean>)))
  (setf (%label-flags gadget)
    (logior (logand (%label-flags gadget) (lognot %label_underline))
              (cond (underline? %label_underline) (t 0))))
  underline?)


(defmethod handle-semantic-event
    ((frame <frame>) (gadget <active-label>) (object <object>)
     (event <pointer-button-event>)
     &key x y (button $left-button) (modifiers 0)) (declare (dylan-results))
  (handle-semantic-button-event frame gadget object event button
                               :modifiers modifiers :x x :y y))

(defmethod handle-semantic-button-event
    ((frame <frame>) (gadget <active-label>) (object <object>)
     (event <pointer-button-event>) (button <integer>)
     &key modifiers x y) (declare (dylan-results))
  (ignore modifiers x y)
  nil)


;/ Concrete implementation of active labels

(defclass <active-label-pane>
    (<active-label>
     <standard-input-mixin>
     <standard-repainting-mixin>
     <cached-space-requirement-mixin>
     <leaf-layout-mixin>
     <basic-sheet>) ((dylan-slot
  keyword :cursor = :|hand|)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <active-label>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <active-label-pane> nil))

(define-domain make sealed singleton (<active-label-pane>))
(define-domain initialize sealed <active-label-pane>)


;/ Layout

(defmethod do-compose-space
    ((gadget <active-label-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (let ((offset 1)) (declare (dylan-type offset <integer>)))
  (multiple-value-bind (width height) (gadget-label-size gadget))
  (make <space-requirement>
       :width (+ width (* offset 2))
       :height height))

; Draw the active label, highlighting it in inverse video if it's selected
(defmethod handle-repaint
    ((gadget <active-label-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((offset 1)) (declare (dylan-type offset <integer>)))
  (let ((selected? (label-selected? gadget))))
  (multiple-value-bind (left top right bottom) (box-edges gadget))
  (let ((brush (cond (selected? $foreground) (t $background)))))
  (with-drawing-options medium :brush brush
    (draw-rectangle medium left top right bottom :filled? t))
  (let ((brush (cond (selected? $background) (t $foreground)))))
  (draw-gadget-label gadget medium (+ 0 offset) 0
                    :brush (and selected? $background)
                    :underline? (label-underline? gadget)))


;/ Event handling

(defmethod handle-event
    ((gadget <active-label-pane>) (event <button-press-event>)) (declare (dylan-results))
  (when (gadget-enabled? gadget)
    (setf (label-selected? gadget) t)
    (repaint-sheet gadget $everywhere)
    (dylan-select event-button (event)
      $left-button , $middle-button =>
        ; Left and middle button generate the semantic event
        ; when the button is released
        nil
      $right-button =>
        ; Right button generates the semantic event when the
        ; button is pressed, since it gets used for pop-up menus
        (let ((x (event-x event))))
        (let ((y (event-y event))))
        (cond ((gadget-popup-menu-callback gadget)
          (execute-popup-menu-callback
            gadget (gadget-client gadget) (gadget-id gadget) (gadget-value gadget)
             :x x :y y))
        (t
          (handle-semantic-event
            (sheet-frame gadget) gadget (gadget-value gadget) event
             :button (event-button event) :modifiers (event-modifier-state event)
             :x x :y y))))))

(defmethod handle-event
    ((gadget <active-label-pane>) (event <double-click-event>)) (declare (dylan-results))
  (when (gadget-enabled? gadget)
    (setf (label-selected? gadget) t)
    (repaint-sheet gadget $everywhere)
    (funcall ; Double click generates the semantic event immediately
    handle-semantic-event
      (sheet-frame gadget) gadget (gadget-value gadget) event
       :button (event-button event) :modifiers (event-modifier-state event)
       :x (event-x event) :y (event-y event))
    (setf (funcall ; Deselect the label immediately, too
    label-selected? gadget) nil)
    (repaint-sheet gadget $everywhere)))

(defmethod handle-event
    ((gadget <active-label-pane>) (event <button-release-event>)) (declare (dylan-results))
  (when (and (gadget-enabled? gadget) (label-selected? gadget))
    (setf (label-selected? gadget) nil)
    (repaint-sheet gadget $everywhere)
    (dylan-select event-button (event)
      $left-button , $middle-button =>
        ; Generate the semantic event for these now
        (let ((x (event-x event))))
        (let ((y (event-y event))))
        (cond ((gadget-activate-callback gadget)
          (execute-activate-callback
            gadget (gadget-client gadget) (gadget-id gadget)))
        (t
          (handle-semantic-event
            (sheet-frame gadget) gadget (gadget-value gadget) event
             :button (event-button event) :modifiers (event-modifier-state event)
             :x x :y y)))
      $right-button =>
        ; The semantic event has already been generated for this
        nil)))


(defmethod handle-event
    ((gadget <active-label-pane>) (event <pointer-enter-event>)) (declare (dylan-results))
  (when (gadget-enabled? gadget)
    (let ((pointer (port-pointer (port gadget)))))
    (when (not (equal (pointer-button-state pointer) 0))
      (setf (label-selected? gadget) t)
      (repaint-sheet gadget $everywhere))))

(defmethod handle-event
    ((gadget <active-label-pane>) (event <pointer-exit-event>)) (declare (dylan-results))
  (when (gadget-enabled? gadget)
    (let ((pointer (port-pointer (port gadget)))))
    (when (not (equal (pointer-button-state pointer) 0))
      (setf (label-selected? gadget) nil)
      (repaint-sheet gadget $everywhere))))
