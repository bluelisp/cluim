;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of <menu-box> using just buttons

; This is really a mixin class, but you can do 'make-pane' on it, so
; we'll go with the more appetizing name...
(defclass <menu-box-pane>
    (<gadget-box-pane-mixin>
     <abstract-sheet>) () (declare (dylan-modifiers open abstract)))

(defmethod button-class-for-gadget-box
    ((box <menu-box-pane>)) (declare (dylan-results (class <class>)))
  <menu-button>)

(defmethod gadget-pane-default-layout-class
    ((box <menu-box-pane>)) (declare (dylan-results class))
  nil)

(defmethod gadget-box-buttons-parent
    ((box <menu-box-pane>)) (declare (dylan-results (sheet <sheet>)))
  box)

(defun menu-box-pane-selection-mode-class
    ((selection-mode <selection-mode>)) (declare (dylan-results (class <class>)))
  (dylan-select selection-mode
    :|none| => <push-menu-box-pane>
    :|single| => <radio-menu-box-pane>
    :|multiple| => <check-menu-box-pane>))

(defmethod make
    ((class (eql <menu-box-pane>)) &rest initargs
     &key (selection-mode <selection-mode> :|none|) &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (component <menu-box-pane>)))
  (apply make (menu-box-pane-selection-mode-class selection-mode) initargs))


; Relaying-out a menu box doesn't make any sense, so just do nothing
(defmethod relayout-parent
    ((sheet <menu-box-pane>) &key width height)
 (declare (dylan-results (did-layout? <boolean>)))
  (ignore width height)
  nil)


(defclass <push-menu-box-pane>
    (<menu-box-pane>
     <push-menu-box>
     <multiple-child-composite-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <push-menu-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <push-menu-box-pane> nil))

(define-domain make sealed singleton (<push-menu-box-pane>))
(define-domain initialize sealed <push-menu-box-pane>)

(defmethod do-execute-activate-callback
    ((button <push-menu-button>) (box <push-menu-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (setf (gadget-value box) (gadget-value button))
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (next-method))


(defclass <radio-menu-box-pane>
    (<menu-box-pane>
     <radio-menu-box>
     <multiple-child-composite-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <radio-menu-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <radio-menu-box-pane> nil))

(define-domain make sealed singleton (<radio-menu-box-pane>))
(define-domain initialize sealed <radio-menu-box-pane>)

(defmethod do-execute-value-changed-callback
    ((button <radio-menu-button>) (box <radio-menu-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (setf (gadget-selection box :do-callback? t)
    (cond ((eq (gadget-value button) t)
         (vector (gadget-box-button-index box button)))
       (t
         (vector))))
  (next-method))


(defclass <check-menu-box-pane>
    (<menu-box-pane>
     <check-menu-box>
     <multiple-child-composite-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <check-menu-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <check-menu-box-pane> nil))

(define-domain make sealed singleton (<check-menu-box-pane>))
(define-domain initialize sealed <check-menu-box-pane>)

(defmethod do-execute-value-changed-callback
    ((button <check-menu-button>) (box <check-menu-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (let ((index (gadget-box-button-index box button))))
  (let ((new-selection (cond ((eq (gadget-value button) t)
        (add-new (gadget-selection box) index))
      (t
        (remove (gadget-selection box) index))))))
  (setf (gadget-selection box :do-callback? t) new-selection)
  (next-method))
