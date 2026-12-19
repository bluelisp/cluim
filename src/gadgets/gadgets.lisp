;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Labels

; Abstract label
(defclass <label>
    (<labelled-gadget-mixin>
     <basic-gadget>) ((dylan-slot
  keyword :accepts-focus? = nil) (dylan-slot
  keyword :tab-stop? = nil)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <label>) &key (multi-line? nil)) (declare (dylan-results))
  (next-method)
  (let ((bit (cond (multi-line? %multi_line_label) (t 0)))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %multi_line_label)) bit)))

(defmethod multi-line-label?
    ((gadget <label>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (multi-line? <boolean>)))
  (equal (logand (gadget-flags gadget) %multi_line_label) %multi_line_label))

; A <label> is always enabled
(defmethod gadget-enabled?
    ((label <label>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (enabled? <boolean>)))
  t)

(defmethod gadget-enabled?-setter
    ((enabled? <boolean>) (label <label>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (enabled? <boolean>)))
  enabled?)

(define-macro labelling
  (dylan-brace (labelling ? label:expression)
      ? contents:body
    end)
    => (dylan-brace let (equal _contents ?) contents        ; contents is a single expression
         (horizontally :x-spacing 2 :y-alignment :|center|
           (make <label> :label ? label)
           _contents))
  (dylan-brace (labelling ? label:expression &rest ? options:expression)
      ? contents:body
    end)
    => (dylan-brace let (equal _contents ?) contents        ; contents is a single expression
         (horizontally ? options :x-spacing 2 :y-alignment :|center|
           (make <label> :label ? label)
           _contents)))

; Everyone always spells this "wrong", so be forgiving
(define-macro labeling
  (dylan-brace (labeling ? label:expression)
      ? contents:*
    end)
    => (dylan-brace (labelling ? label)
           ? contents
         end)
  (dylan-brace (labeling ? label:expression &rest ? options:expression)
      ? contents:*
    end)
    => (dylan-brace (labelling ? label ? options)
           ? contents
         end))


; Default label implementation
(defclass <label-pane> (<label> <simple-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <label>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <label-pane> nil))

(define-domain make sealed singleton (<label-pane>))
(define-domain initialize sealed <label-pane>)

(defmethod do-compose-space
    ((pane <label-pane>) &key width height)
 (declare (dylan-results (space-requirement <space-requirement>)))
  (ignore width height)
  (multiple-value-bind (width height) (gadget-label-size pane))
  (make <space-requirement>
       :width width :height height))

(defmethod handle-repaint
    ((sheet <label-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (draw-gadget-label sheet medium 0 0))


;/ Buttons

(defclass <button>
    (<accelerator-mixin>
     <mnemonic-mixin>
     <labelled-gadget-mixin>
     <gadget-command-mixin>
     <value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod handle-button-gadget-click
    ((gadget <basic-gadget>) &key (double-click? nil))
 (declare (dylan-results (handled? <boolean>)))
  (dylan-select gadget-selection-mode (gadget)
    :|none| =>
      (distribute-activate-callback gadget)
    :|single| =>
      ; You can only turn single-selection buttons on by clicking
      ; on them; they go off when you click on some other button
      (unless (gadget-value gadget)
        (distribute-value-changed-callback gadget t)
        (when double-click?
          (distribute-activate-callback gadget)))
    :|multiple| =>
      (funcall ;---*** 'gadget-value' won't be up to date if we distribute
      ;---*** two of these before handling any of them
      distribute-value-changed-callback gadget (not (gadget-value gadget)))
      (when double-click?
        (distribute-activate-callback gadget)))
  t)

(defun button-selection-mode-class
    ((selection-mode <selection-mode>)) (declare (dylan-results (class <class>)))
  (dylan-select selection-mode
    :|none| => <push-button>
    :|single| => <radio-button>
    :|multiple| => <check-button>))

(defmethod make
    ((class (eql <button>)) &rest initargs
     &key (selection-mode <selection-mode> :|none|) &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (button <button>)))
  (apply make (button-selection-mode-class selection-mode) initargs))

; Inside of things like menus, we want to be able to get the value of
; a button.  When the button is inside some kind of a button box, its
; value is the value of the client box.
(defmethod button-gadget-value ((button <button>)) (declare (dylan-results value))
  (dylan-select gadget-selection-mode (button)
    :|none| =>
      (gadget-value button)
    :|single| , :|multiple| =>
      (let ((client (gadget-client button))))
      (when client
        (gadget-value client))))


;/ Push buttons

(defclass <push-button>
    (<button> <default-gadget-mixin> <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((button <push-button>) &key) (declare (dylan-results))
  (next-method)
  (when (and (gadget-command button) (not (gadget-activate-callback button)))
    (setf (gadget-activate-callback button) (callback-for-command (gadget-command button)))))

(defmethod gadget-selection-mode
    ((button <push-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|none|)


;/ Radio buttons and check buttons

; A button in a "one-of" panel
(defclass <radio-button>
    (<button> <action-gadget-mixin> <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((button <radio-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|single|)


; A button in a "some-of" panel
(defclass <check-button>
    (<button> <action-gadget-mixin> <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((button <check-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|multiple|)


;/ Sliders

; Sliders generate a value-changing callback as the slider is being moved,
; and a value-changed callback once the slider is released
(defclass <slider>
    (<oriented-gadget-mixin>
     <range-gadget-mixin>
     <labelled-gadget-mixin>
     <bordered-gadget-mixin>
     <changing-value-gadget-mixin>
     <basic-value-gadget>) ((dylan-slot
  sealed constant slot slider-tick-marks :: false-or (<integer>) = nil ,
    :init-keyword :tick-marks) (dylan-slot
  ; These ones aren't natively supported on Windows
  sealed slot slider-decimal-places :: <integer> = 0 ,
    :init-keyword :decimal-places) (dylan-slot
  sealed slot slider-min-label = nil ,
    :init-keyword :min-label) (dylan-slot
  sealed slot slider-max-label = nil ,
    :init-keyword :max-label)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((slider <slider>)
     &key (decimal-places $unsupplied) (show-value? t)) (declare (dylan-results))
  (next-method)
  (let ((bit (cond (show-value? %show_value) (t 0)))))
  (setf (gadget-flags slider)
    (logior (logand (gadget-flags slider) (lognot %show_value)) bit))
  (when (unsupplied? decimal-places)
    (let ((slider-range (range-values (gadget-value-range slider)))))
    (dylan-case
      (<= slider-range 1) =>
        (setf (slider-decimal-places slider) 2)
      (<= slider-range 10) =>
        (setf (slider-decimal-places slider) 1))))

(defmethod slider-show-value?
    ((slider <slider>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (default? <boolean>)))
  (equal (logand (gadget-flags slider) %show_value) %show_value))


;/ Progress controls

(defclass <progress-bar>
    (<oriented-gadget-mixin>
     <range-gadget-mixin>
     <basic-value-gadget>) ((dylan-slot
  keyword :accepts-focus? = nil) (dylan-slot
  keyword :tab-stop? = nil)) (declare (dylan-modifiers open abstract)))

(defmethod initialize ((pane <progress-bar>) &key value-range)
  (next-method)
  (unless value-range
    (setf (gadget-value-range pane) (range :from 0 :to 100)))
  (unless (gadget-value pane)
    (setf (gadget-value pane) (aref (gadget-value-range pane) 0))))


;/ Separator panes

(defclass <separator>
    (<oriented-gadget-mixin>
     <no-value-gadget-mixin>
     <basic-gadget>) ((dylan-slot
  keyword :accepts-focus? = nil) (dylan-slot
  keyword :tab-stop? = nil)) (declare (dylan-modifiers open abstract)))


(defclass <separator-pane>
    (<separator>
     <drawing-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <separator>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <separator-pane> nil))

(define-domain make sealed singleton (<separator-pane>))
(define-domain initialize sealed <separator-pane>)

(defmethod do-compose-space
    ((pane <separator-pane>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  (dylan-select gadget-orientation (pane)
    :|horizontal| =>
      (make <space-requirement>
           :min-width 1 :width (or width 1) :max-width $fill
           :height 2)
    :|vertical| =>
      (make <space-requirement>
           :width 2
           :min-height 1 :height (or height 1) :max-height $fill)))

(defmethod handle-repaint
    ((pane <separator-pane>) (medium <medium>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore region)        ; not worth checking
  (multiple-value-bind (left top right bottom) (box-edges pane))
  (draw-separator pane medium (gadget-orientation pane) left top right bottom))

(defgeneric draw-separator
    ((sheet <abstract-sheet>) (medium <abstract-medium>) (orientation <gadget-orientation>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)
     &key (type <border-type>)) (declare (dylan-modifiers open))) (=>)

(defmethod draw-separator
    ((sheet <sheet>) (medium <medium>) (orientation <gadget-orientation>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>) &key (type <border-type> nil)) (declare (dylan-results))
  (ignore type)
  (with-drawing-options medium :brush (default-foreground sheet)
    (dylan-select orientation
      :|horizontal| =>
        (let ((bottom (+ top 1))))
        (draw-rectangle medium left top right bottom :filled? t)
      :|vertical| =>
        (let ((right (+ left 1))))
        (draw-rectangle medium left top right bottom :filled? t))))


;/ Pages

(defclass <page> (<gadget>) () (declare (dylan-modifiers open abstract)))

(defclass <basic-page>
    (<labelled-gadget-mixin>
     <page>
     <basic-gadget>) ((dylan-slot
  sealed slot page-initial-focus :: false-or (<sheet>) = nil ,
    :init-keyword :input-focus)) (declare (dylan-modifiers open abstract)))

; Default method, because we allow property sheets to contain non-<page> objects
(defmethod page-initial-focus
    ((sheet <sheet>)) (declare (dylan-results (focus (false-or <sheet>))))
  nil)
