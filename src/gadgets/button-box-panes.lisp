;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Gadget box pane implementation class

; Implements the adding of buttons to a gadget box to represent the items
(defclass <gadget-box-pane-mixin> (<collection-gadget>) ((dylan-slot
  sealed slot frame-manager :: false-or (<frame-manager>) = nil ,
    :init-keyword :frame-manager) (dylan-slot
  sealed slot gadget-box-button-class :: false-or (<class>) = nil ,
    :init-keyword :button-class) (dylan-slot
  sealed slot gadget-box-buttons :: <sequence> = #[])) (declare (dylan-modifiers abstract)))

(defgeneric button-class-for-gadget-box (box) (declare (dylan-modifiers open)))

(defmethod gadget-box-button-value
    ((box <gadget-box-pane-mixin>) item)
  (let ((value-key (gadget-value-key box))))
  (dylan-select gadget-selection-mode (box)
    :|none| => (value-key item)
    otherwise => nil))

(defmethod make-button-for-gadget-box
    ((box <gadget-box-pane-mixin>) item button-class)
 (declare (dylan-results (button <sheet>)))
  (let ((selection-mode (gadget-selection-mode box))))
  (let ((documentation (gadget-documentation box))))
  (let ((label (gadget-item-label box item))))
  (let ((framem (frame-manager box))))
  (with-frame-manager framem
    (make-pane button-class
              :selection-mode selection-mode
              :button-style (and (push-button-like? box) :|push-button|)
              :enabled? (gadget-enabled? box)
              :client box
              :label label
              :documentation documentation
              :value (gadget-box-button-value box item)
              :foreground (default-foreground box)
              :background (default-background box)
              :text-style (default-text-style box))))

(defun make-buttons-for-gadget-box
    ((box <gadget-box-pane-mixin>) (items <sequence>))
 (declare (dylan-results (buttons <vector>)))
  (let ((button-class (or (gadget-box-button-class box)
      (button-class-for-gadget-box box)))))
  ; Make a stretchy vector of the buttons because these are going
  ; to go into the children of some lucky sheet...
  (let ((buttons (map-as <stretchy-vector>
             (lambda (item)
               (make-button-for-gadget-box box item button-class))
             items))))
  (setf (gadget-box-buttons box) buttons))

(defmethod gadget-box-button-index
    ((box <gadget-box-pane-mixin>) (button <button>))
 (declare (dylan-results (index (false-or <integer>))))
  (position (gadget-box-buttons box) button))

(defmethod update-button-selections
    ((box <gadget-box-pane-mixin>) selection) (declare (dylan-results))
  (let ((buttons (gadget-box-buttons box))))
  (when buttons
    (loop for index :: <integer> from 0 below size (buttons) do
      (let ((button (aref buttons index))))
      (setf (gadget-value button) (and selection (member? index selection))))))

;--- Could we make this more general via 'layout-default-spacing' or something?
(defgeneric button-box-spacing
    ((framem <frame-manager>) (box <button-box>)) (declare (dylan-modifiers open)))
 (=> spacing :: <integer>)

(defmethod button-box-spacing
    ((framem <frame-manager>) (box <button-box>))
 (declare (dylan-results (spacing <integer>)))
  2)

(defmethod initialize
    ((box <gadget-box-pane-mixin>) &rest initargs
     &key layout-class spacing rows columns) (declare (dylan-results))
  (dynamic-extent initargs)
  (next-method)
  (when (empty? (sheet-children box))
    (let ((framem (frame-manager box))))
    (with-frame-manager framem
      (let ((items (gadget-items box))))
      (let ((layout-class (or (or layout-class
          (and (or rows columns) <table-layout>))
          (gadget-pane-default-layout-class box)))))
      (let ((layout (cond (layout-class
            (with-keywords-removed (equal pane-args initargs)
                                   (vector :layout-class :border :x :y)
              (apply make-pane
                    layout-class
                    :spacing (or spacing (button-box-spacing framem box))
                    :parent box
                    pane-args)))
          (t
            box)))))
      (let ((buttons (make-buttons-for-gadget-box box items))))
      (setf (sheet-children layout) buttons)
      (unless (equal (gadget-selection-mode box) :|none|)
        (update-button-selections box (gadget-selection box))))))

(defmethod gadget-box-buttons-parent
    ((box <gadget-box-pane-mixin>)) (declare (dylan-results (sheet <sheet>)))
  (sheet-child box))

(defmethod button-first-in-group?
    ((gadget <button>)) (declare (dylan-results (first? <boolean>)))
  (let ((box (button-gadget-box gadget))))
  (dylan-select box by instance?
    <gadget-box-pane-mixin> =>
      (eq gadget (first (gadget-box-buttons box)))
    otherwise =>
      ;--- This is not a very good approximation, and maybe the first
      ;--- select case above is enough on its own.
      (let ((parent (sheet-parent gadget))))
      (let ((children (sheet-children parent))))
      (let ((index (position children gadget))))
      (or (eq index 0)
        (and (> index 0)
             (not (eq (object-class (aref children (- index 1))) (object-class gadget)))))))

(defmethod button-in-tool-bar?
    ((gadget <button>)) (declare (dylan-results (in-tool-bar? <boolean>)))
  (block return
    (loop for parent = sheet-parent (gadget) then sheet-parent (parent) ,
         :while parent do
      (when (instance? parent <tool-bar>)
        (return t)))
    nil))

(defmethod button-gadget-box
    ((gadget <button>)) (declare (dylan-results (box (false-or <gadget-box>))))
  (let ((client (gadget-client gadget))))
  (and (instance? client <gadget-box>) client))

(defmethod note-gadget-items-changed
    ((box <gadget-box-pane-mixin>)) (declare (dylan-results))
  (next-method)
  (let ((layout (gadget-box-buttons-parent box))))
  (let ((buttons (make-buttons-for-gadget-box box (gadget-items box)))))
  (setf (funcall ;--- 'sheet-children-setter' doesn't do relayout so that it remains
  ;--- inexpensive.  Is this really what we want?
  ;---*** Also, won't the layout be the wrong size if box isn't mapped
  ;---*** (hence we don't call 'relayout-parent')?  But we can't call it
  ;---*** because nothing will have been mirrored!
  sheet-children layout) buttons)
  (relayout-parent layout)
  (when (sheet-mapped? layout)
    (do (curry sheet-mapped?-setter t) buttons)))

(defmethod note-gadget-selection-changed
    ((box <gadget-box-pane-mixin>)) (declare (dylan-results))
  (next-method)
  (update-button-selections box (gadget-selection box)))

(defmethod update-button-enabled-states
    ((box <gadget-box-pane-mixin>) (enabled? <boolean>)) (declare (dylan-results))
  (let ((buttons (gadget-box-buttons box))))
  (loop for button in buttons do
    (setf (gadget-enabled? button) enabled?)))

(defmethod note-gadget-enabled
    (client (box <gadget-box-pane-mixin>)) (declare (dylan-results))
  (ignore client)
  (update-button-enabled-states box t))

(defmethod note-gadget-disabled
    (client (box <gadget-box-pane-mixin>)) (declare (dylan-results))
  (ignore client)
  (update-button-enabled-states box nil))


;/ Generic implementation of button-box using just buttons

(defclass <button-box-pane-mixin> (<gadget-box-pane-mixin>) () (declare (dylan-modifiers sealed)))

(defmethod initialize
    ((box <button-box-pane-mixin>) &key child) (declare (dylan-results))
  (when child
    ; Reverse engineer the buttons from the sheet hierarchy
    ;--- One flaw is that we can't notice any new buttons that get added
    (let ((buttons (find-button-box-buttons box child))))
    (setf (gadget-box-buttons box) buttons)
    (setf (%items box) (map-as <vector> gadget-id buttons)))
  (next-method))

(defmethod find-button-box-buttons
    ((box <button-box-pane-mixin>) (child <sheet>))
 (declare (dylan-results (buttons <sequence>)))
  (let ((button-class (button-class-for-gadget-box box))))
  (let ((buttons (make <stretchy-vector>))))
  (do-sheet-tree (lambda (sheet)
                  (when (instance? sheet button-class)
                    (setf (gadget-client sheet) box)
                    (add! buttons sheet)))
                child)
  buttons)


;/ Push box panes

(defclass <push-box-pane>
    (<button-box-pane-mixin>
     <push-box>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <push-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <push-box-pane> nil))

(define-domain make sealed singleton (<push-box-pane>))
(define-domain initialize sealed <push-box-pane>)

(defmethod button-class-for-gadget-box
    ((box <push-box-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (class <class>)))
  <push-button>)

(defmethod do-execute-activate-callback
    ((button <push-button>) (box <push-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (setf (gadget-value box) (gadget-value button))
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (next-method))


;/ Radio box panes

(defclass <radio-box-pane>
    (<button-box-pane-mixin>
     <radio-box>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <radio-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <radio-box-pane> nil))

(define-domain make sealed singleton (<radio-box-pane>))
(define-domain initialize sealed <radio-box-pane>)

(defmethod button-class-for-gadget-box
    ((box <radio-box-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (class <class>)))
  <radio-button>)

(defmethod do-execute-value-changed-callback
    ((button <radio-button>) (box <radio-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (setf (gadget-selection box :do-callback? t)
    (cond ((eq (gadget-value button) t)
         (vector (gadget-box-button-index box button)))
       (t
         (vector))))
  (next-method))

(defmethod do-execute-activate-callback
    ((button <radio-button>) (box <radio-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (next-method))


;/ Check box panes

(defclass <check-box-pane>
    (<button-box-pane-mixin>
     <check-box>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <check-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <check-box-pane> nil))

(define-domain make sealed singleton (<check-box-pane>))
(define-domain initialize sealed <check-box-pane>)

(defmethod button-class-for-gadget-box
    ((box <check-box-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (class <class>)))
  <check-button>)

(defmethod do-execute-value-changed-callback
    ((button <check-button>) (box <check-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (let ((index (gadget-box-button-index box button))))
  (let ((new-selection (cond ((eq (gadget-value button) t)
        (add-new (gadget-selection box) index))
      (t
        (remove (gadget-selection box) index))))))
  (setf (gadget-selection box :do-callback? t) new-selection)
  (next-method))

(defmethod do-execute-activate-callback
    ((button <check-button>) (box <check-box-pane>) id) (declare (dylan-results))
  (ignore id)
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (next-method))
