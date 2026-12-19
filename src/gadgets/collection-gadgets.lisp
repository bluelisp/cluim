;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Useful constants

;---*** These should really be computed by the backend
(defconstant $progress-bar-best-width 120 (declare (dylan-type $progress-bar-best-width <integer>)))
(defconstant $status-bar-label-min-width 150 (declare (dylan-type $status-bar-label-min-width <integer>)))


;/ Collection gadgets

(defconstant <selection-specifier> (type-union (one-of :|all|) <sequence>))

(defclass <collection-gadget> (<value-gadget>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<collection-gadget-protocol>>
  getter (gadget-items
    gadget :: <collection-gadget>) (=> items :: <sequence>)
  getter (gadget-items-setter
    items :: <sequence> gadget :: <collection-gadget>) (=> items :: <sequence>)
  function (note-gadget-items-changed
    gadget :: <collection-gadget>) (=>)
  getter (gadget-test
    gadget :: <collection-gadget>) (=> test :: <function>)
  getter (gadget-selection
    gadget :: <collection-gadget>) (=> selection :: <sequence>)
  getter (gadget-selection-setter
    selection-specifier :: <selection-specifier> gadget :: <collection-gadget>
     &key do-callback?)
 (=> selection :: <sequence>)
  function (note-gadget-selection-changed
    gadget :: <collection-gadget>) (=>))

; Mix-in for gadgets that operate upon collections (e.g. button-boxes)
(defclass <collection-gadget-mixin>
    (<value-gadget-mixin>
     <collection-gadget>) ((dylan-slot
  slot gadget-items :: <sequence> = #[] ,
    :setter %items-setter ,
    :init-keyword :items) (dylan-slot
  sealed slot gadget-label-key :: <function> = collection-gadget-default-label-key ,
    :init-keyword :label-key) (dylan-slot
  sealed slot gadget-value-key :: <function> = collection-gadget-default-value-key ,
    :init-keyword :value-key) (dylan-slot
  sealed slot gadget-test :: <function> = == ,
    :init-keyword :test)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <collection-gadget-mixin>) &key name-key) (declare (dylan-results))
  ;---*** Hack to remove when name-key has really gone
  (when name-key
    (setf (gadget-label-key gadget) name-key))
  (next-method))

(defmethod gadget-items-setter
    ((items <sequence>) (gadget <collection-gadget-mixin>))
 (declare (dylan-results (items <sequence>)))
  (unless (equal items (gadget-items gadget))
    (setf (%items gadget) items)
    (note-gadget-items-changed gadget))
  items)

(defmethod note-gadget-items-changed
    ((gadget <collection-gadget>)) (declare (dylan-results))
  nil)

(defmethod gadget-item-value
    ((gadget <collection-gadget-mixin>) item) (declare (dylan-results value))
  (let ((value-key (gadget-value-key gadget))))
  (value-key item))

(defmethod gadget-item-label
    ((gadget <collection-gadget-mixin>) item)
 (declare (dylan-results label))
  (let ((label-key (gadget-label-key gadget))))
  (label-key item))

(defmethod collection-gadget-item-label
    ((gadget <collection-gadget-mixin>) item)
 (declare (dylan-results (label <string>)))
  (let ((label (funcall (gadget-label-key gadget) item))))
  (assert (instance? label <string>)
         "'gadget-label-key' returned non-string %= for gadget %=" label gadget)
  (let ((ampersand (position label #\&))))
  (cond ((and ampersand (< ampersand (- (size label) 1)))
    (remove label #\& :count 1))
  (t
    label)))

(define-macro with-preserved-selection
  (dylan-brace (with-preserved-selection ? gadget:expression
      ? body:body))
 => (dylan-brace let (equal gadget ?) gadget
      let (equal value (gadget-value gadget))
      (setf (funcall ; Clear the selection, since it may no longer be valid
      gadget-selection gadget) (vector))
      ? body
      (when value
        (setf (gadget-value gadget) value))))

(defmethod update-gadget
    ((gadget <collection-gadget-mixin>)) (declare (dylan-results))
  (with-preserved-selection gadget
    (note-gadget-items-changed gadget)))

;--- Can we do anything better than this?
(defmethod gadget-value-type
    ((gadget <collection-gadget-mixin>)) (declare (dylan-results (type <type>)))
  (dylan-select gadget-selection-mode (gadget)
    :|multiple| => <sequence>
    otherwise => <object>))


; Mix-in to allow a selection of zero or more items
; Note: This must come before <collection-gadget-mixin> in any CPL,
; as it overrides some of the behavior.
(defclass <gadget-selection-mixin> (<collection-gadget>) ((dylan-slot
  sealed slot gadget-selection :: <sequence> = #[] ,
    :init-keyword :selection ,
    :setter %selection-setter)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <gadget-selection-mixin>)
     &key (keep-selection-visible? t) (value $unsupplied)) (declare (dylan-results))
  (next-method)
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %keep_selection_visible))
              (cond (keep-selection-visible? %keep_selection_visible) (t 0))))
  (cond ((unsupplied? value)
    (let ((selection (gadget-selection gadget))))
    (let ((items (gadget-items gadget))))
    (when (and (and (and (empty? selection)
          items) (> (size items) 0))
          (equal (gadget-selection-mode gadget) :|single|))
      (setf (gadget-selection gadget) (vector 0))))
  (t
    (setf (gadget-selection gadget) (gadget-selection-for-value gadget value)))))

(defmethod gadget-selection-setter
    ((selection <sequence>) (gadget <gadget-selection-mixin>)
     &key (do-callback? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (selection <sequence>)))
  (unless (equal selection (gadget-selection gadget))
    (let ((items-size (size (gadget-items gadget)))))
    (loop for key in selection do
      (assert (and (and (instance? key <integer>) (>= key 0)) (< key items-size))
             "Invalid key %= in selection for %= (%= items)"
             key gadget items-size))
    (setf (%selection gadget) selection)
    (when do-callback?
      (execute-value-changed-callback
        gadget (gadget-client gadget) (gadget-id gadget)))
    (note-gadget-value-changed gadget)
    (note-gadget-selection-changed gadget))
  selection)

(defmethod gadget-selection-setter
    ((selection (eql :|all|)) (gadget <gadget-selection-mixin>)
     &key (do-callback? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-selection <sequence>)))
  (assert (eq (gadget-selection-mode gadget) :|multiple|)
         "Cannot set selection of non-multiple selection gadget to %=: %="
         selection gadget)
  (let ((new-selection (range :from 0 :below (size (gadget-items gadget))))))
  (gadget-selection-setter new-selection gadget :do-callback? do-callback?))

(defmethod gadget-items-setter
    ((items <sequence>) (gadget <gadget-selection-mixin>))
 (declare (dylan-results (items <sequence>)))
  (with-preserved-selection gadget
    (next-method))
  items)

(defmethod note-gadget-selection-changed
    ((gadget <gadget-selection-mixin>)) (declare (dylan-results))
  nil)

(defmethod gadget-value ((gadget <gadget-selection-mixin>)) (declare (dylan-results value))
  (let ((items (gadget-items gadget))))
  (let ((selection (gadget-selection gadget))))
  (when selection
    (dylan-select gadget-selection-mode (gadget)
      :|single| =>
        (unless (empty? selection)
          (gadget-item-value gadget (aref items (aref selection 0))))
      :|multiple| =>
        (map-as <simple-vector>
               (lambda ((index <integer>))
                 (gadget-item-value gadget (aref items index)))
               selection)
      :|none| =>
        nil)))

(defmethod gadget-value-index
    ((gadget <gadget-selection-mixin>) value) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (let ((test (gadget-test gadget))))
  (find-key (gadget-items gadget)
           (lambda (item)
             (test (gadget-item-value gadget item) value))))

(defmethod gadget-selection-for-value
    ((gadget <gadget-selection-mixin>) value) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection <sequence>)))
  (dylan-select gadget-selection-mode (gadget)
    :|single| =>
      (let ((index (gadget-value-index gadget value))))
      (cond (index (vector index)) (t (vector)))
    :|multiple| =>
      (error "Non-sequence %= supplied as value for multiple selection gadget %="
            value gadget)))

(defmethod gadget-selection-for-value
    ((gadget <gadget-selection-mixin>) (value <collection>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (selection <sequence>)))
  (dylan-select gadget-selection-mode (gadget)
    :|single| =>
      (next-method)
    :|multiple| =>
      (let ((indices (map-as <simple-vector>
                 (lambda (subvalue)
                   (gadget-value-index gadget subvalue))
                 value))))
      (remove! indices nil)))

(defmethod do-gadget-value-setter
    ((gadget <gadget-selection-mixin>) value) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (equal value (gadget-value gadget))
    (let ((selection (gadget-selection-for-value gadget value))))
    (setf (%selection gadget) selection)
    (note-gadget-selection-changed gadget)))

; Returns #t if the item is selected in the collection gadget
(defmethod gadget-item-selected?
    ((gadget <collection-gadget-mixin>) item) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (let ((value (gadget-value gadget))))
  (let ((test (gadget-test gadget))))
  (let ((mode (gadget-selection-mode gadget))))
  (dylan-select mode
    :|single| => (test (gadget-item-value gadget item) value)
    :|multiple| => (member? (gadget-item-value gadget item) value :test test)
    :|none| => nil))

(defmethod gadget-keep-selection-visible?
    ((gadget <collection-gadget-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (true? <boolean>)))
  (equal (logand (gadget-flags gadget) %keep_selection_visible) %keep_selection_visible))


;/ Collection gadget state

(defclass <collection-gadget-state> (<value-gadget-state>) ((dylan-slot
  sealed constant slot %state-items :: <sequence> ,
    :required-init-keyword :items)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<collection-gadget-state>))
(define-domain initialize sealed <collection-gadget-state>)

(defmethod gadget-state
    ((gadget <collection-gadget>)) (declare (dylan-results (state <collection-gadget-state>)))
  (make <collection-gadget-state>
       :value (gadget-value gadget)
       :items (gadget-items gadget)))

(defmethod gadget-state-setter
    ((state <collection-gadget-state>) (gadget <collection-gadget>))
 (declare (dylan-results (state <collection-gadget-state>)))
  (setf (gadget-items gadget) (%state-items state))
  (next-method))


; The base class for hairy controls like list and tree controls, etc
(defclass <basic-choice-gadget>
    (<gadget-selection-mixin>
     <collection-gadget-mixin>
     <basic-gadget>) ((dylan-slot
  sealed slot gadget-selection-mode :: <selection-mode> = :|single| ,
    :init-keyword :selection-mode)) (declare (dylan-modifiers open abstract)))


;/ List boxes

; This is both an action gadget and a value gadget. Changing the
; selection invokes the value-changed-callback, and double clicking
; invokes the activate-callback.
; When 'read-only?: #t', this is like a Windows list box.
; When 'read-only?: #f', this is like a Windows combo box, if one existed.
(defclass <list-box>
    (<bordered-gadget-mixin>
     <scrolling-gadget-mixin>
     <action-gadget-mixin>
     <basic-choice-gadget>) ((dylan-slot
  sealed constant slot gadget-lines :: false-or (<integer>) = nil ,
    :init-keyword :lines) (dylan-slot
  keyword :read-only? = t)) (declare (dylan-modifiers open abstract)))


;/ Option boxes

; An option box is like a list box, except that it only displays a single
; selection, and you pull it down to make a different selection.
; When 'read-only?: #t', this is like a Windows drop-down list box.
; When 'read-only?: #f', this is like a Windows drop-down combo box.
(defclass <option-box>
    (<bordered-gadget-mixin>
     <scrolling-gadget-mixin>
     ; No <action-gadget-mixin> because you can't double click!
     <basic-choice-gadget>) ((dylan-slot
  keyword :read-only? = t)) (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((pane <option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|single|)


;/ Combo boxes

; As it turns out, in real life we don't actually model 'read-only?: #f'
; list and option boxes as combo boxes, because we need all the text gadget
; protocols as well.  So we have <combo-box>, too...
(defclass <combo-box>
    (<bordered-gadget-mixin>
     <scrolling-gadget-mixin>
     <action-gadget-mixin>
     <changing-value-gadget-mixin>
     <text-gadget>
     <basic-choice-gadget>) ((dylan-slot
  ; Same deal as <text-field>...
  sealed slot gadget-text-buffer :: <string> = "" ,
    :init-keyword :text) (dylan-slot
  constant slot gadget-value-type :: <type> = <string> ,
    :init-keyword :value-type) (dylan-slot
  sealed slot text-field-maximum-size :: false-or (<integer>) = nil ,
    :init-keyword :maximum-size) (dylan-slot
  keyword :read-only? = nil)) (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((pane <combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|single|)

(defmethod gadget-value
    ((gadget <combo-box>)) (declare (dylan-results value))
  (gadget-text-parser (gadget-value-type gadget) (gadget-text gadget)))

; Back-ends where 'gadget-text' and 'gadget-text-buffer' use different
; representations should specialize this method
(defmethod do-gadget-value-setter
    ((gadget <combo-box>) value) (declare (dylan-results))
  (let ((text (gadget-value-printer (gadget-value-type gadget) value))))
  (unless (equal text (gadget-text gadget))
    (setf (gadget-text-buffer gadget) text)
    (note-gadget-text-changed gadget)))


;/ Spin boxes

; You can get "integer spin boxes" by specifying 'items: range(...)',
; or <option-pane>-like spin boxes by specifying a set of items
(defclass <spin-box>
    (<bordered-gadget-mixin>
     <gadget-selection-mixin>
     <collection-gadget-mixin>
     <basic-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((pane <spin-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|single|)

(defmethod gadget-label
    ((pane <spin-box>)) (declare (dylan-results (label <string>)))
  (let ((selection (gadget-selection pane))))
  (dylan-case
    (empty? selection) =>
      ""
    otherwise =>
      (let ((item (aref (gadget-items pane) (aref selection 0)))))
      (funcall (gadget-label-key pane) item)))


;/ Gadget Boxes

; A gadget box is a value gadget whose value is given by a selection
; of zero of more buttons contained with the box.  For example, radio
; and check boxes.
(defclass <gadget-box>
    (<oriented-gadget-mixin>
     <gadget-command-mixin>
     <collection-gadget-mixin>
     <updatable-gadget-mixin>) () (declare (dylan-modifiers open abstract)))


;/ Tool bars

(defclass <gadget-bar-mixin>
    (<updatable-gadget-mixin>) () (declare (dylan-modifiers abstract)))

(defclass <tool-bar>
    (<no-value-gadget-mixin>
     <gadget-bar-mixin>
     <basic-gadget>) () (declare (dylan-modifiers open abstract)))

(defclass <tool-bar-pane>
    (<tool-bar> <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <tool-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <tool-bar-pane> nil))

(define-domain make sealed singleton (<tool-bar-pane>))
(define-domain initialize sealed <tool-bar-pane>)


;/ Status bars

(defclass <status-bar>
    (<value-gadget-mixin>
     <range-gadget-mixin>
     <bordered-gadget-mixin>
     <labelled-gadget-mixin>
     <gadget-bar-mixin>
     <basic-gadget>) ((dylan-slot
  sealed slot status-bar-label-pane :: false-or (<labelled-gadget-mixin>) = nil ,
    :init-keyword :label-pane) (dylan-slot
  sealed slot status-bar-progress-bar :: false-or (<progress-bar>) = nil ,
    :init-keyword :progress-bar)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((pane <status-bar>)
     &key :frame-manager framem label value value-range progress-bar?)
 (declare (dylan-results))
  (next-method)
  (when (empty? (sheet-children pane))
    (with-frame-manager framem
      (let ((label-pane (make <label> :label (or label "")
               :min-width $status-bar-label-min-width :max-width $fill))))
      (setf (status-bar-label-pane pane) label-pane)
      (let ((children (cond ((or progress-bar? (or value value-range))
            (let ((best-width $progress-bar-best-width)))
            (let ((value-range (or value-range (range :from 0 :to 100)))))
            (let ((progress-bar (make <progress-bar>
                     :value-range value-range
                     :value (or value (aref value-range 0))
                     :withdrawn? (not value)
                     :min-width best-width :max-width best-width))))
            (setf (status-bar-progress-bar pane) progress-bar)
            (vector label-pane progress-bar))
          (t
            (vector label-pane))))))
      (setf (sheet-children pane) children)))
  (setf (gadget-label pane) label))

; The idea is that a status bar can hold at least a label pane
; and a progress control...
(defgeneric status-bar-label-pane
    ((status-bar <status-bar>)) (declare (dylan-modifiers open)))
 (=> label-pane :: (false-or <labelled-gadget-mixin>))
(defgeneric status-bar-progress-bar
    ((status-bar <status-bar>)) (declare (dylan-modifiers open)))
 (=> progress-bar :: (false-or <progress-bar>))

; The label of a status bar is the label of the label pane in the
; status bar, if it has one.  Setting the label updates the label pane.
(defmethod gadget-label
    ((status-bar <status-bar>)) (declare (dylan-results (message (false-or <string>))))
  (let ((label-pane (status-bar-label-pane status-bar))))
  (and label-pane (gadget-label label-pane)))

(defmethod gadget-label-setter
    ((message <string>) (status-bar <status-bar>)) (declare (dylan-results (message <string>)))
  (let ((label-pane (status-bar-label-pane status-bar))))
  (and label-pane (setf (gadget-label label-pane) message))
  message)

; The value of a status bar returns the value of the progress
; control in the status bar, if it has one.  Setting the value
; updates the progress control.
(defmethod gadget-value
    ((status-bar <status-bar>)) (declare (dylan-results (value (false-or <real>))))
  (let ((progress-bar (status-bar-progress-bar status-bar))))
  (and (and progress-bar
    (not (sheet-withdrawn? progress-bar)))
    (gadget-value progress-bar)))

; Allow #f meaning don't display the progress bar if possible
(defmethod normalize-gadget-value
    ((status-bar <status-bar>) (value (false-or <real>)))
 (declare (dylan-results (value (false-or <real>))))
  (let ((progress-bar (status-bar-progress-bar status-bar))))
  (cond (progress-bar
    (and value (normalize-gadget-value progress-bar value)))
  (t
    (next-method))))

(defmethod do-gadget-value-setter
    ((status-bar <status-bar>) (value (false-or <real>))) (declare (dylan-results))
  (let ((progress-bar (status-bar-progress-bar status-bar))))
  (when progress-bar
    (cond (value
      (setf (sheet-withdrawn? progress-bar) nil)
      (setf (gadget-value progress-bar) value))
    (t
      (setf (sheet-withdrawn? progress-bar) t)))
    (cond ((sheet-mapped? status-bar)
      (relayout-children status-bar)
      (setf (sheet-mapped? progress-bar) (true? value))))))

(defmethod gadget-value-range-setter
    ((range <range>) (status-bar <status-bar>))
 (declare (dylan-results (range <range>)))
  (next-method)
  (let ((progress-bar (status-bar-progress-bar status-bar))))
  (when progress-bar
    (setf (gadget-value-range progress-bar) range))
  range)


;/ Status bar pane

(defclass <status-bar-pane>
    (<status-bar> <row-layout>) ((dylan-slot
  inherited slot layout-x-spacing = 4) (dylan-slot
  inherited slot layout-y-alignment = :|center|)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <status-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <status-bar-pane> nil))

(define-domain make sealed singleton (<status-bar-pane>))
(define-domain initialize sealed <status-bar-pane>)


;/ Button box [exclusive-choice] .. [inclusive-choice]

(defclass <button-box>
    (<gadget-box> <basic-gadget>) () (declare (dylan-modifiers open abstract)))

(defun button-box-selection-mode-class
    ((selection-mode <selection-mode>)) (declare (dylan-results (class <class>)))
  (dylan-select selection-mode
    :|none| => <push-box>
    :|single| => <radio-box>
    :|multiple| => <check-box>))

(defmethod make
    ((class (eql <button-box>)) &rest initargs
     &key (selection-mode <selection-mode> :|none|) &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (button <button-box>)))
  (apply make (button-box-selection-mode-class selection-mode) initargs))


;/ Push box

(defclass <push-box>
    (<action-gadget-mixin>
     <button-box>
     <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((box <push-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|none|)


;/ Radio boxes

; Radio box [exclusive-choice] .. [inclusive-choice]
(defclass <radio-box>
    (<gadget-selection-mixin>
     <action-gadget-mixin>
     <button-box>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((box <radio-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|single|)


;/ Check-box

(defclass <check-box>
    (<gadget-selection-mixin>
     <action-gadget-mixin>
     <button-box>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((box <check-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|multiple|)


;/ Some useful default methods

(defmethod collection-gadget-default-label-key
    (object) (declare (dylan-results (name <string>)))
  (format-to-string "%s" object))

(defmethod collection-gadget-default-label-key
    ((string <string>)) (declare (dylan-results (name <string>)))
  string)

(defmethod collection-gadget-default-label-key
    ((n <integer>)) (declare (dylan-results (name <string>)))
  (integer-to-string n))


(defmethod collection-gadget-default-value-key
    (object) (declare (dylan-results value))
  object)


;/ Event handling

(defclass <selection-changed-gadget-event> (<gadget-event>) ((dylan-slot
  sealed constant slot event-selection :: <sequence> ,
    :required-init-keyword :selection)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<selection-changed-gadget-event>))
(define-domain initialize sealed <selection-changed-gadget-event>)

(defmethod handle-event
    ((gadget <gadget-selection-mixin>)
     (event <selection-changed-gadget-event>)) (declare (dylan-results))
  (setf (gadget-selection gadget :do-callback? t) (event-selection event)))

(defun distribute-selection-changed-callback
    ((gadget <gadget-selection-mixin>) (selection <sequence>)) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <selection-changed-gadget-event>
                        :selection selection
                        :gadget gadget)))
