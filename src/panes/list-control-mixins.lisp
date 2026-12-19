;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Shared list/table/tree control pane functionality

(defclass <homegrown-control-mixin> (<collection-gadget>) ((dylan-slot
  sealed slot %framem :: <frame-manager> ,
    :required-init-keyword :frame-manager) (dylan-slot
  sealed slot %layout-pane :: false-or (<layout-pane>) = nil) (dylan-slot
  sealed slot %old-selection = #[])) (declare (dylan-modifiers open abstract)))

(defmethod frame-manager
    ((pane <homegrown-control-mixin>)) (declare (dylan-results (framem (false-or <frame-manager>))))
  (or (%framem pane) (next-method)))


(defclass <homegrown-control-layout-mixin> (<layout>) ((dylan-slot
  sealed slot %control-pane :: false-or (<homegrown-control-mixin>) = nil)) (declare (dylan-modifiers open abstract)))


(defparameter *layout-delayed?* nil (declare (dylan-modifiers thread)))

; Inhibit updating any scroll bars for the duration of the body
(define-macro delaying-layout
  (dylan-brace (delaying-layout ? pane:expression ? : body))
    => (dylan-brace (progn
           (let ((_pane ?))) pane
           (block
             (dynamic-bind (equal *layout-delayed?* _pane)
               ? body)
           (dylan-cleanup
             (layout-homegrown-control _pane))))))

(defmethod layout-homegrown-control
    ((pane <homegrown-control-mixin>)) (declare (dylan-results))
  (when (sheet-mapped? pane)
    (unless *layout-delayed?*
      (let ((layout (%layout-pane pane))))
      (funcall ; Hack to get the screen to redisplay
      clear-box* (or (sheet-viewport layout) layout) (sheet-viewport-region layout))
      (funcall ; Force relayout of all items, then notify up the sheet tree
      ; if anything changed
      relayout-parent layout)
      (setf (funcall ; Ensure that all kids are mapped
      sheet-mapped? pane :do-repaint? nil) t)
      (repaint-sheet layout $everywhere)
      (force-display pane))))


(defmethod note-gadget-selection-changed
    ((pane <homegrown-control-mixin>)) (declare (dylan-results))
  (when (sheet-mapped? pane)
    (let ((layout (%layout-pane pane))))
    (let ((n-items (size (sheet-children layout)))) (declare (dylan-type n-items <integer>)))
    (dylan-select gadget-selection-mode (pane)
      :|none| => nil
      :|single| , :|multiple| =>
        (loop for index :: <integer> in pane . %old-selection do
          (when (< index n-items)
            (let ((old (index-to-item pane index))))
            (clear-box* old (sheet-region old))
            (repaint-sheet old $everywhere)))
        (loop for index :: <integer> in gadget-selection (pane) do
          (when (< index n-items)
            (let ((new (index-to-item pane index))))
            (repaint-sheet new $everywhere))))
    (force-display pane))
  (setf (%old-selection pane) (gadget-selection pane)))


(defmethod handle-event
    ((control <homegrown-control-mixin>) (event <button-press-event>)) (declare (dylan-results))
  (when (gadget-enabled? control)
    (dylan-select event-button (event)
      $right-button =>
        (let ((x (event-x event))))
        (let ((y (event-y event))))
        (execute-popup-menu-callback
          control (gadget-client control) (gadget-id control) nil :x x :y y)
      $left-button =>
        (when (eq (gadget-selection-mode control) :|multiple|)
          (setf (gadget-selection control :do-callback? t) (vector)))
      otherwise =>
        nil)))

(defmethod handle-event
    ((pane <homegrown-control-layout-mixin>) (event <button-press-event>)) (declare (dylan-results))
  (let ((control (%control-pane pane))))
  (when (gadget-enabled? control)
    (handle-event (event-handler control) event)))

(defmethod handle-event
    ((control <homegrown-control-mixin>) (event <key-press-event>)) (declare (dylan-results))
  (when (gadget-enabled? control)
    (execute-key-press-callback
      control (gadget-client control) (gadget-id control) (event-key-name event))))

(defmethod handle-event
    ((pane <homegrown-control-layout-mixin>) (event <key-press-event>)) (declare (dylan-results))
  (let ((control (%control-pane pane))))
  (when (gadget-enabled? control)
    (handle-event (event-handler control) event)))


;/ Shared list/table/tree control label button functionality

(defconstant $item-label-border 5 (declare (dylan-type $item-label-border <integer>)))

(defclass <homegrown-control-button-mixin> (<abstract-sheet>) () (declare (dylan-modifiers open abstract)))

(defmethod do-compose-space
    ((pane <homegrown-control-button-mixin>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (multiple-value-bind (width height) (gadget-label-size pane))
  (let ((extra-width (* $item-label-border 2))))
  (make <space-requirement>
       :width (+ width extra-width) :height height))

(defmethod handle-repaint
    ((pane <homegrown-control-button-mixin>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (control item) (control-and-item-from-button pane))
  (let ((selected? (item-selected? control item))))
  (let ((offset $item-label-border)))
  (when selected?
    (multiple-value-bind (left top right bottom) (box-edges pane))
    (with-drawing-options medium :brush $foreground
      (draw-rectangle medium left top right bottom :filled? t)))
  (draw-gadget-label pane medium (+ 0 offset) 0
                    :brush (and selected? $background)))

(defmethod handle-event
    ((pane <homegrown-control-button-mixin>) (event <button-press-event>)) (declare (dylan-results))
  (when (gadget-enabled? pane)
    ; First set the selection
    (let ((control (set-control-selection pane event))))
    (dylan-select event-button (event)
      $left-button => nil
      $middle-button =>
        (activate-gadget control)
      $right-button =>
        (multiple-value-bind (control item) (control-and-item-from-button pane))
        ; Pass the value of the selected object to the callback
        (let ((value (gadget-item-value control (item-object item)))))
        (execute-popup-menu-callback
          control (gadget-client control) (gadget-id control) value
           :x (event-x event) :y (event-y event)))))

(defmethod handle-event
    ((pane <homegrown-control-button-mixin>) (event <double-click-event>)) (declare (dylan-results))
  (when (and (gadget-enabled? pane)
        (eq (event-button event) $left-button))
    ; Set the selection and activate
    (let ((control (set-control-selection pane event))))
    (activate-gadget control)))

(defmethod handle-event
    ((pane <homegrown-control-button-mixin>) (event <key-press-event>)) (declare (dylan-results))
  (multiple-value-bind (control item) (control-and-item-from-button pane))
  (when (gadget-enabled? control)
    (execute-key-press-callback
      control (gadget-client control) (gadget-id control) (event-key-name event))))


(defmethod set-control-selection
    ((pane <homegrown-control-button-mixin>) event) (declare (dylan-results control))
  (multiple-value-bind (control item) (control-and-item-from-button pane))
  (let ((index (item-to-index control item))))
  (let ((selection (gadget-selection control))))
  (dylan-select gadget-selection-mode (control)
    :|none| => nil
    :|single| =>
      (setf (gadget-selection control :do-callback? t) (vector index))
    :|multiple| =>
      (dylan-select event-modifier-state (event)
        $shift-key =>
          (let ((min-index (reduce min index selection))))
          (let ((max-index (reduce max index selection))))
          (setf (gadget-selection control :do-callback? t)
            (range :from min-index :to max-index))
        $control-key =>
          (cond ((member? index selection)
            (setf (gadget-selection control :do-callback? t) (remove selection index)))
          (t
            (setf (gadget-selection control :do-callback? t) (add selection index))))
        otherwise =>
          (setf (gadget-selection control :do-callback? t) (vector index))))
  control)


(defmethod item-to-index
    ((control <homegrown-control-mixin>) item)
 (declare (dylan-results (index <integer>)))
  (let ((layout (%layout-pane control))))
  (let ((index (position (sheet-children layout) item))))
  (or index (error "Failed to find item %= in %=" item control)))

(defmethod index-to-item
    ((control <homegrown-control-mixin>) (index <integer>))
 (declare (dylan-results item))
  (let ((layout (%layout-pane control))))
  (aref (sheet-children layout) index))

(defmethod item-selected?
    ((control <homegrown-control-mixin>) item)
 (declare (dylan-results (selected? <boolean>)))
  (block return
    (let ((layout (%layout-pane control))))
    (let ((children (sheet-children layout))))
    (let ((n-children (size children))) (declare (dylan-type n-children <integer>)))
    (loop for index :: <integer> in gadget-selection (control) do
      (when (< index n-children)
        (let ((child (aref children index))))
        (when (eq child item)
          (return t))))
    nil))


(defmethod control-for-item
    ((sheet <sheet>))
 (declare (dylan-results (sheet (false-or <homegrown-control-mixin>))))
  (let ((parent (sheet-parent sheet))))
  (dylan-case
    (instance? parent <homegrown-control-mixin>) =>
      parent
    parent =>
      (control-for-item parent)
    otherwise =>
      nil))

(defmethod control-and-item-from-button
    ((button <homegrown-control-button-mixin>)) (declare (dylan-results control item))
  ; The parent of a list item button is always, and only, a list item
  (let ((item (sheet-parent button))))
  ;--- Can we make this more elegant?
  ; The parent of a list item is always, and only, a list control,
  ; except for table-controls.
  (let ((parent (control-for-item item))))
  (let ((control (cond ((instance? parent <homegrown-control-mixin>)
        parent)
      (t
        (sheet-parent parent))))))
  (values control item))
