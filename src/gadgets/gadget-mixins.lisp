;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic gadget protocols

; By the time we instantiate a gadget, it will be a <sheet> as well...
(defclass <abstract-gadget> (<abstract-sheet>) () (declare (dylan-modifiers open abstract)))

; "Primary" gadget classes should inherit from <gadget>
; "Mixin" gadget classes should inherit from <abstract-gadget>
(define-protocol-class gadget <abstract-gadget>
  #|
  virtual slot gadget-enabled? :: <boolean>;
  virtual slot gadget-label;
  virtual slot gadget-value;
  virtual slot gadget-id;
  virtual slot gadget-client;
  virtual slot gadget-documentation;
 |#
)

;--- If you change this method, change the one in sheets/frame-managers
(defmethod make
    ((pane-class (subclass <gadget>))
     &rest pane-options
     &key port :frame-manager framem &allow-other-keys)
 (declare (dylan-results (pane <gadget>)))
  (dynamic-extent pane-options)
  (let ((framem (or (or (or framem
               *current-frame-manager*)
               (port-default-frame-manager (or port (default-port))))
               (error "Can't find a frame manager to use with 'make-pane'")))))
  (multiple-value-bind (concrete-class concrete-options) (apply class-for-make-pane framem pane-class pane-options))
  ; If there's a mapping from the abstract pane class to a concrete pane
  ; class, then use it.  Otherwise just try to create a class named by the
  ; abstract pane class.
  (cond ((eq concrete-class pane-class)
    (apply next-method pane-class
          :frame-manager framem pane-options))
  (t
    (funcall ;---*** Unfortunately, this recursive call to make will call
    ;---*** 'class-for-make-pane' again.  How to speed this up?
    apply make concrete-class
          :frame-manager framem
          (or concrete-options pane-options)))))

(defconstant <gadget-orientation> (one-of :|horizontal| :|vertical| :|none|))

(defconstant <selection-mode> (one-of :|none| :|single| :|multiple|))

; Currently just for Windows "push-button-like" buttons...
(defconstant <button-style> (one-of nil :|push-button|))

(defconstant <mnemonic> (type-union <character> <keyboard-gesture>))

(defclass <gadget-state> (<object>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<gadget-protocol>>
  getter (gadget-enabled?
    gadget :: <abstract-gadget>) (=> enabled? :: <boolean>)
  setter (gadget-enabled?-setter
    enabled? :: <boolean> gadget :: <abstract-gadget>) (=> enabled? :: <boolean>)
  function (note-gadget-disabled
    client gadget :: <abstract-gadget>) (=>)
  function (note-gadget-enabled
    client gadget :: <abstract-gadget>) (=>)
  getter (gadget-id
    gadget :: <abstract-gadget>) (=> id)
  setter (gadget-id-setter
    id gadget :: <abstract-gadget>) (=> id)
  getter (gadget-client
    gadget :: <abstract-gadget>) (=> client)
  function (gadget-client-setter
    client gadget :: <abstract-gadget>) (=> client)
  getter (gadget-documentation
    gadget :: <abstract-gadget>) (=> documentation)
  setter (gadget-documentation-setter
    documentation gadget :: <abstract-gadget>) (=> documentation)
  getter (gadget-selection-mode
    gadget :: <abstract-gadget>) (=> selection-mode :: <selection-mode>)
  getter (gadget-default?
    gadget :: <abstract-gadget>) (=> default? :: <boolean>)
  getter (gadget-default?-setter
    default? :: <boolean> gadget :: <abstract-gadget>)
 (=> default? :: <boolean>)
  getter (gadget-read-only?
    gadget :: <abstract-gadget>) (=> read-only? :: <boolean>)
  getter (gadget-slug-size
    gadget :: <abstract-gadget>) (=> slug-size :: <real>)
  getter (gadget-slug-size-setter
    slug-size :: <real> gadget :: <abstract-gadget>) (=> slug-size :: <real>)
  function (note-gadget-slug-size-changed
    gadget :: <abstract-gadget>) (=>)
  ; Orientation and labels
  getter (gadget-orientation
    gadget :: <abstract-gadget>) (=> orientation :: <gadget-orientation>)
  getter (gadget-label
    gadget :: <abstract-gadget>) (=> label)
  setter (gadget-label-setter
    label gadget :: <abstract-gadget>) (=> label)
  function (note-gadget-label-changed
    gadget :: <abstract-gadget>) (=>)
  function (gadget-label-size
    gadget :: <abstract-gadget> &key do-newlines? do-tabs?)
 (=> width :: <integer> height :: <integer>)
  function (draw-gadget-label
    gadget :: <abstract-gadget> medium :: <medium> x y
     &key align-x align-y state do-tabs? brush underline?) (=>)
  ; Accelerators and mnemonics
  getter (gadget-accelerator
    gadget :: <abstract-gadget>) (=> accelerator)
  setter (gadget-accelerator-setter
    accelerator gadget :: <abstract-gadget>) (=> accelerator)
  getter (defaulted-gadget-accelerator
    framem :: <abstract-frame-manager> gadget :: <abstract-gadget>)
 (=> accelerator :: (false-or <accelerator>))
  getter (gadget-mnemonic
    gadget :: <abstract-gadget>) (=> mnemonic)
  setter (gadget-mnemonic-setter
    mnemonic gadget :: <abstract-gadget>) (=> mnemonic)
  getter (defaulted-gadget-mnemonic
    framem :: <abstract-frame-manager> gadget :: <abstract-gadget>)
 (=> mnemonic :: (false-or <mnemonic>))
  function (compute-mnemonic-from-label
    sheet :: (type-union <abstract-sheet> <abstract-gadget>) label &key remove-ampersand?)
 (=> label mnemonic :: (false-or <mnemonic>) index :: (false-or <integer>))
  getter (gadget-scrolling?
    gadget :: <abstract-gadget>)
 (=> horizontally? :: <boolean> vertically? :: <boolean>)
  getter (gadget-scrolling-horizontally?
    gadget :: <abstract-gadget>) (=> horizontally? :: <boolean>)
  getter (gadget-scrolling-vertically?
    gadget :: <abstract-gadget>) (=> vertically? :: <boolean>)
  getter (gadget-lines
    gadget :: <abstract-gadget>) (=> lines :: (false-or <integer>))
  getter (gadget-columns
    gadget :: <abstract-gadget>) (=> columns :: (false-or <integer>))
  getter (gadget-state
    gadget :: <abstract-gadget>) (=> state :: (false-or <gadget-state>))
  setter (gadget-state-setter
    state :: <gadget-state> gadget :: <abstract-gadget>) (=> state :: <gadget-state>))


;/ Basic gadget definition

; Note that only the concrete gadget classes have a <style-descriptor>,
; which will typically come when <basic-sheet> gets included in the CPL
(defclass <basic-gadget> (<gadget>) ((dylan-slot
  sealed slot gadget-id = nil ,
    :init-keyword :id) (dylan-slot
  sealed slot gadget-client = nil ,
    :init-keyword :client) (dylan-slot
  slot gadget-documentation :: false-or (<string>) = nil ,
    :init-keyword :documentation ,
    :setter %documentation-setter) (dylan-slot
  ; This stores mostly "static" properties that get used at mirroring time
  sealed slot gadget-flags :: <integer> = $initial-gadget-flags)) (declare (dylan-modifiers open abstract)))


; Bits 0..5 are some basic boolean flags
(defconstant %gadget_enabled #o01 (declare (dylan-type %gadget_enabled <integer>)))
(defconstant %gadget_read_only #o02 (declare (dylan-type %gadget_read_only <integer>)))
(defconstant %default_button #o04 (declare (dylan-type %default_button <integer>)))
(defconstant %show_value #o10 (declare (dylan-type %show_value <integer>)))
(defconstant %tear_off_menu #o20 (declare (dylan-type %tear_off_menu <integer>)))
(defconstant %help_menu #o40 (declare (dylan-type %help_menu <integer>)))

; Reuse this bit, since you can't be both a label and a menu
(defconstant %multi_line_label %tear_off_menu (declare (dylan-type %multi_line_label <integer>)))

; Bits 6..8 is the x-alignment field
(defconstant %x_alignment_shift 6 (declare (dylan-type %x_alignment_shift <integer>)))
(defconstant %x_alignment_mask #o700 (declare (dylan-type %x_alignment_mask <integer>)))
(defconstant %x_alignment_left #o000 (declare (dylan-type %x_alignment_left <integer>)))
(defconstant %x_alignment_right #o100 (declare (dylan-type %x_alignment_right <integer>)))
(defconstant %x_alignment_center #o200 (declare (dylan-type %x_alignment_center <integer>)))

; Bits 9..11 is the y-alignment field
(defconstant %y_alignment_shift 9 (declare (dylan-type %y_alignment_shift <integer>)))
(defconstant %y_alignment_mask #o7000 (declare (dylan-type %y_alignment_mask <integer>)))
(defconstant %y_alignment_top #o0000 (declare (dylan-type %y_alignment_top <integer>)))
(defconstant %y_alignment_bottom #o1000 (declare (dylan-type %y_alignment_bottom <integer>)))
(defconstant %y_alignment_center #o2000 (declare (dylan-type %y_alignment_center <integer>)))
(defconstant %y_alignment_baseline #o3000 (declare (dylan-type %y_alignment_baseline <integer>)))

; Bits 12..14 is the scroll bar field
(defconstant %scroll_bar_shift 12 (declare (dylan-type %scroll_bar_shift <integer>)))
(defconstant %scroll_bar_mask #o70000 (declare (dylan-type %scroll_bar_mask <integer>)))
(defconstant %scroll_bar_false #o00000 (declare (dylan-type %scroll_bar_false <integer>)))
(defconstant %scroll_bar_none #o10000 (declare (dylan-type %scroll_bar_none <integer>)))
(defconstant %scroll_bar_horizontal #o20000 (declare (dylan-type %scroll_bar_horizontal <integer>)))
(defconstant %scroll_bar_vertical #o30000 (declare (dylan-type %scroll_bar_vertical <integer>)))
(defconstant %scroll_bar_both #o40000 (declare (dylan-type %scroll_bar_both <integer>)))
(defconstant %scroll_bar_dynamic #o50000 (declare (dylan-type %scroll_bar_dynamic <integer>)))

; Bits 15..17 is the orientation field
; define constant %orientation_shift   :: <integer> = 15;
(defconstant %orientation_mask #o700000 (declare (dylan-type %orientation_mask <integer>)))
(defconstant %orientation_none #o000000 (declare (dylan-type %orientation_none <integer>)))
(defconstant %orientation_horizontal #o100000 (declare (dylan-type %orientation_horizontal <integer>)))
(defconstant %orientation_vertical #o200000 (declare (dylan-type %orientation_vertical <integer>)))

; Bits 18..20 are some text field flags
(defconstant %text_case_shift 18 (declare (dylan-type %text_case_shift <integer>)))
(defconstant %text_case_mask #o3000000 (declare (dylan-type %text_case_mask <integer>)))
(defconstant %text_case_false #o0000000 (declare (dylan-type %text_case_false <integer>)))
(defconstant %text_case_lower #o1000000 (declare (dylan-type %text_case_lower <integer>)))
(defconstant %text_case_upper #o2000000 (declare (dylan-type %text_case_upper <integer>)))
(defconstant %auto_scroll #o4000000 (declare (dylan-type %auto_scroll <integer>)))

; Bits 21..23 are for gadgets that do their own borders
(defconstant %border_shift 21 (declare (dylan-type %border_shift <integer>)))
(defconstant %border_mask #o70000000 (declare (dylan-type %border_mask <integer>)))
(defconstant %border_default #o00000000 (declare (dylan-type %border_default <integer>)))
(defconstant %border_none #o10000000 (declare (dylan-type %border_none <integer>)))
(defconstant %border_sunken #o20000000 (declare (dylan-type %border_sunken <integer>)))
(defconstant %border_raised #o30000000 (declare (dylan-type %border_raised <integer>)))
(defconstant %border_ridge #o40000000 (declare (dylan-type %border_ridge <integer>)))
(defconstant %border_groove #o50000000 (declare (dylan-type %border_groove <integer>)))
(defconstant %border_input #o60000000 (declare (dylan-type %border_input <integer>)))
(defconstant %border_output #o70000000 (declare (dylan-type %border_output <integer>)))

; Bit 24 is for "push-button-like" gadgets in tool bars
(defconstant %push_button_like #o100000000 (declare (dylan-type %push_button_like <integer>)))

; Bit 25 tells the gadget to ensure that the selection is visible
(defconstant %keep_selection_visible #o200000000 (declare (dylan-type %keep_selection_visible <integer>)))

(defconstant $initial-gadget-flags (logior %gadget_enabled %show_value
             %x_alignment_center %y_alignment_top
             %scroll_bar_both %orientation_horizontal
             %border_default %keep_selection_visible) (declare (dylan-type $initial-gadget-flags <integer>)))

(defmethod initialize
    ((gadget <basic-gadget>)
     &key (enabled? t) (read-only? nil) (button-style <button-style> nil))
  (next-method)
  (let ((bits (logior (cond (enabled? %gadget_enabled) (t 0))
                    (cond (read-only? %gadget_read_only) (t 0))
                    (cond ((eq button-style :|push-button|) %push_button_like) (t 0))))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget)
                     (lognot (logior %gadget_enabled %gadget_read_only %push_button_like)))
              bits)))


(defmethod gadget-state
    ((gadget <basic-gadget>)) (declare (dylan-results (state (false-or <gadget-state>))))
  nil)

(defmethod gadget-state-setter
    ((state <gadget-state>) (gadget <basic-gadget>)) (declare (dylan-results (state <gadget-state>)))
  state)


;/ Basic gadget methods

; Make gadgets have no label by default
(defmethod gadget-label ((gadget <gadget>)) (declare (dylan-results label))
  nil)

(defmethod gadget-documentation-setter
    (documentation (gadget <basic-gadget>)) (declare (dylan-results (documentation (false-or <string>))))
  (setf (%documentation gadget) documentation))

(defmethod gadget-read-only?
    ((gadget <basic-gadget>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (read-only? <boolean>)))
  (equal (logand (gadget-flags gadget) %gadget_read_only) %gadget_read_only))

(defmethod push-button-like?
    ((gadget <basic-gadget>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (push-button-like? <boolean>)))
  (equal (logand (gadget-flags gadget) %push_button_like) %push_button_like))

(defmethod update-gadget ((gadget <gadget>)) (declare (dylan-results))
  nil)


;/ Callbacks

; Could be 'false-or(<class>, <command>, <function>, <list>)', but it's not worth it
(defconstant <callback-type> <object>)
(defconstant <callback-client> (type-union <abstract-gadget> <abstract-frame>))

(defgeneric execute-callback
    ((client <callback-client>) (callback <callback-type>) &rest args) (declare (dylan-modifiers open))) (=>)

(defmethod execute-callback
    ((client <callback-client>) (function <function>) &rest args) (declare (dylan-results))
  (dynamic-extent args)
  (apply function args))

; A little bit of Lisp for you...
(defmethod execute-callback
    ((client <callback-client>) (function <list>) &rest args) (declare (dylan-results))
  (dynamic-extent args)
  (apply (head function) (concatenate args (tail function))))


;/ Command callbacks

(defmethod callback-for-command
    ((command <function>)) (declare (dylan-results (callback <function>) command))
  (values (lambda (sheet)
           (command (sheet-frame sheet)))
         command))

(defmethod callback-for-command
    ((command <command>)) (declare (dylan-results (callback <function>) command))
  (values (lambda (sheet)
           (funcall ;--- This could copy the command and plug in the new server and client...
           execute-command command))
         command))

(defmethod callback-for-command
    ((command-type (subclass <command>))) (declare (dylan-results (callback <function>) command))
  (values (lambda (sheet)
           (execute-command-type command-type :server (sheet-frame sheet) :client sheet))
         command-type))

(defmethod callback-for-command
    ((command-type <list>)) (declare (dylan-results (callback <function>) command))
  (values (lambda (sheet)
           (execute-command-type command-type :server (sheet-frame sheet) :client sheet))
         (head command-type)))


;/ Enabling and disabling of gadgets

(defmethod gadget-enabled?
    ((gadget <basic-gadget>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (enabled? <boolean>)))
  (equal (logand (gadget-flags gadget) %gadget_enabled) %gadget_enabled))

(defmethod gadget-enabled?-setter
    ((enabled? <boolean>) (gadget <basic-gadget>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (enabled? <boolean>)))
  (let ((bit (cond (enabled? %gadget_enabled) (t 0)))))
  (when (not (equal (logand (gadget-flags gadget) %gadget_enabled) bit))
    (setf (gadget-flags gadget)
      (logior (logand (gadget-flags gadget) (lognot %gadget_enabled)) bit))
    (cond (enabled?
      (note-gadget-enabled (gadget-client gadget) gadget))
    (t
      (note-gadget-disabled (gadget-client gadget) gadget))))
  enabled?)

(defmethod note-gadget-enabled (client (gadget <gadget>)) (declare (dylan-results))
  (ignore client)
  nil)

(defmethod note-gadget-disabled (client (gadget <gadget>)) (declare (dylan-results))
  (ignore client)
  nil)


;/ Value gadgets

(defclass <value-gadget> (<gadget>) () (declare (dylan-modifiers open abstract)))

(defclass <value-range-gadget> (<value-gadget>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<value-gadget-protocol>> <<gadget-protocol>>
  getter (gadget-value
    gadget :: <value-gadget>) (=> value)
  setter (gadget-value-setter
    value gadget :: <value-gadget> &key do-callback?) (=> value)
  function (do-gadget-value-setter
    gadget :: <value-gadget> normalized-value) (=>)
  getter (gadget-value-type
    gadget :: <value-gadget>) (=> type :: <type>)
  getter (gadget-label-key
    gadget :: <value-gadget>) (=> label-key :: <function>)
  getter (gadget-value-key
    gadget :: <value-gadget>) (=> value-key :: <function>)
  function (normalize-gadget-value
    gadget :: <value-gadget> value) (=> value)
  function (note-gadget-value-changed
    gadget :: <value-gadget>) (=>)
  function (execute-value-changed-callback
    gadget :: <value-gadget> client id) (=>)
  function (do-execute-value-changed-callback
    gadget :: <value-gadget> client id) (=>)
  getter (gadget-value-changed-callback
    gadget :: <value-gadget>) (=> callback :: <callback-type>)
  setter (gadget-value-changed-callback-setter
    callback :: <callback-type> gadget :: <value-gadget>)
 (=> callback :: <callback-type>)
  getter (gadget-value-range
    gadget :: <value-range-gadget>) (=> value-range :: <range>)
  getter (gadget-value-range-setter
    value-range :: <range> gadget :: <value-range-gadget>)
 (=> value-range :: <range>)
  function (note-gadget-value-range-changed
    gadget :: <value-range-gadget>) (=>)
  getter (gadget-start-value
    gadget :: <value-range-gadget>) (=> start-value :: <real>)
  getter (gadget-end-value
    gadget :: <value-range-gadget>) (=> start-value :: <real>)
  getter (gadget-value-increment
    gadget :: <value-range-gadget>) (=> increment :: <real>)
  ; This one is a little odd, but it is exported...
  getter (button-gadget-value button :: <button>) (=> value))


; This class can be used for things that act like value gadgets, but whose
; value is computed on the fly
(defclass <value-gadget-mixin> (<value-gadget>) ((dylan-slot
  sealed slot gadget-value-changed-callback :: <callback-type> = nil ,
    :init-keyword :value-changed-callback)) (declare (dylan-modifiers open abstract)))

(defmethod initialize ((gadget <value-gadget-mixin>) &key value)
  (next-method)
  (setf (funcall ; Ensure that gadget value normalization takes place
  gadget-value gadget) (or value (gadget-value gadget))))

(defmethod normalize-gadget-value
    ((gadget <value-gadget>) value) (declare (dylan-results value))
  value)


; By default, we don't call the value-changed callback
(defmethod gadget-value-setter
    (value (gadget <value-gadget-mixin>) &key (do-callback? nil))
 (declare (dylan-results value))
  (let ((value (normalize-gadget-value gadget value))))
  (unless (equal value (gadget-value gadget))
    (do-gadget-value-setter gadget value)
    (when do-callback?
      (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))
    (note-gadget-value-changed gadget))
  value)

(defmethod note-gadget-value-changed
    ((gadget <value-gadget>)) (declare (dylan-results))
  nil)

; The value-changed callback gets invoked when the value is "definitively"
; changed, such as clicking on a radio button in a radio box or releasing
; the mouse button after dragging a slider
(defmethod execute-value-changed-callback
    ((gadget <value-gadget-mixin>) client id) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-value-changed-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget))
  (t
    (do-execute-value-changed-callback gadget client id))))

(defmethod do-execute-value-changed-callback
    ((gadget <value-gadget-mixin>) client id) (declare (dylan-results))
  (ignore client id)
  nil)

; By default, valued gadgets have unconstrained type
(defmethod gadget-value-type
    ((gadget <value-gadget>)) (declare (dylan-results (type <type>)))
  <object>)

; By default, it is an error to set a gadget's value... if it is legal,
; then there will be another method below it.
(defmethod gadget-value-setter
    (value (gadget <value-gadget>) &key (do-callback? nil))
 (declare (dylan-results value))
  (ignore do-callback?)
  (error "Setting value for %= which is a class of gadget with no value: %="
        gadget value))


(defclass <no-value-gadget-mixin> (<value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-value
    ((gadget <no-value-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results value))
  nil)


(defclass <basic-value-gadget>
    (<value-gadget-mixin>
     <basic-gadget>) ((dylan-slot
  slot gadget-value = nil ,
    :init-keyword :value ,
    :setter %value-setter)) (declare (dylan-modifiers open abstract)))

(defmethod do-gadget-value-setter
    ((gadget <basic-value-gadget>) value) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%value gadget) value))


;/ Value gadget state

(defclass <value-gadget-state> (<gadget-state>) ((dylan-slot
  sealed constant slot %state-value ,
    :required-init-keyword :value)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<value-gadget-state>))
(define-domain initialize sealed <value-gadget-state>)

(defmethod gadget-state
    ((gadget <value-gadget>)) (declare (dylan-results (state <value-gadget-state>)))
  (make <value-gadget-state>
       :value (gadget-value gadget)))

(defmethod gadget-state-setter
    ((state <value-gadget-state>) (gadget <value-gadget>))
 (declare (dylan-results (state <value-gadget-state>)))
  (setf (gadget-value gadget) (%state-value state))
  state)


;/ Value-changing (formerly "dragging") gadgets

(define-protocol <<changing-value-gadget-protocol>>
  getter (gadget-value-changing-callback
    gadget :: <value-gadget>) (=> callback :: <callback-type>)
  getter (gadget-value-changing-callback-setter
    callback :: <callback-type> gadget :: <value-gadget>)
 (=> callback :: <callback-type>)
  function (execute-value-changing-callback
    gadget :: <value-gadget> client id) (=>)
  function (do-execute-value-changing-callback
    gadget :: <value-gadget> client id) (=>))

(defclass <changing-value-gadget-mixin> (<value-gadget>) ((dylan-slot
  sealed slot gadget-value-changing-callback :: <callback-type> = nil ,
    :init-keyword :value-changing-callback)) (declare (dylan-modifiers open abstract)))

; The value-changing callback gets invoked when the value is in the
; process of changing, such as dragging a slider before releasing
; the mouse button or "casual" typing to a text field
(defmethod execute-value-changing-callback
    ((gadget <changing-value-gadget-mixin>) client id) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-value-changing-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget))
  (t
    (do-execute-value-changing-callback gadget client id))))

(defmethod do-execute-value-changing-callback
    ((gadget <changing-value-gadget-mixin>) client id) (declare (dylan-results))
  (ignore client id)
  nil)


;/ Action gadget mixin

(defclass <action-gadget> (<gadget>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<action-gadget-protocol>> <<gadget-protocol>>
  function (execute-activate-callback
    gadget :: <action-gadget> client id) (=>)
  function (do-execute-activate-callback
    gadget :: <action-gadget> client id) (=>)
  getter (gadget-activate-callback
    gadget :: <action-gadget>) (=> callback :: <callback-type>)
  setter (gadget-activate-callback-setter
    callback :: <callback-type> gadget :: <action-gadget>)
 (=> callback :: <callback-type>))

(defclass <action-gadget-mixin> (<action-gadget>) ((dylan-slot
  sealed slot gadget-activate-callback :: <callback-type> = nil ,
    :init-keyword :activate-callback)) (declare (dylan-modifiers open abstract)))

(defmethod activate-gadget
    ((gadget <action-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-activate-callback gadget (gadget-client gadget) (gadget-id gadget)))

(defmethod execute-activate-callback
    ((gadget <action-gadget-mixin>) client id) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-activate-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget))
  (t
    (do-execute-activate-callback gadget client id))))

(defmethod do-execute-activate-callback
    ((gadget <action-gadget-mixin>) client id) (declare (dylan-results))
  (ignore client id)
  nil)


(defclass <basic-action-gadget>
    (<action-gadget-mixin> <basic-gadget>) () (declare (dylan-modifiers open abstract)))


;/ "Updatable" gadgets

(define-protocol <<updatable-gadget-protocol>> <<gadget-protocol>>
  function (update-gadget
    gadget :: <abstract-gadget>) (=>)
  function (execute-update-callback
    gadget :: <abstract-gadget> client id) (=>)
  function (do-execute-update-callback
    gadget :: <abstract-gadget> client id) (=>)
  getter (gadget-update-callback
    gadget :: <abstract-gadget>) (=> callback :: <callback-type>)
  setter (gadget-update-callback-setter
    callback :: <callback-type> gadget :: <abstract-gadget>)
 (=> callback :: <callback-type>))

; This class provides an update callback that should cause the gadget to
; update itself based on the current environment.  Useful for popup menus
; to set their selection correctly, or whatever.
(defclass <updatable-gadget-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-update-callback :: <callback-type> = nil ,
    :init-keyword :update-callback)) (declare (dylan-modifiers open abstract)))

(defmethod execute-update-callback
    ((gadget <updatable-gadget-mixin>) client id) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-update-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget))
  (t
    (do-execute-update-callback gadget client id))))

(defmethod do-execute-update-callback
    ((gadget <updatable-gadget-mixin>) client id) (declare (dylan-results))
  (ignore client id)
  nil)


;/ Key-press gadget mixins

(define-protocol <<key-press-gadget-protocol>> <<gadget-protocol>>
  function (execute-key-press-callback
    gadget :: <abstract-gadget> client id keysym
     &rest args &key &allow-other-keys) (=>)
  function (do-execute-key-press-callback
    gadget :: <abstract-gadget> client id keysym
     &rest args &key &allow-other-keys) (=>)
  getter (gadget-key-press-callback
    gadget :: <abstract-gadget>) (=> callback :: <callback-type>)
  setter (gadget-key-press-callback-setter
    callback :: <callback-type> gadget :: <abstract-gadget>)
 (=> callback :: <callback-type>))

(defclass <key-press-gadget-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-key-press-callback :: <callback-type> = nil ,
    :init-keyword :key-press-callback)) (declare (dylan-modifiers open abstract)))

; GADGET is the gadget that got key press, and KEYSYM is the keysym
; for the key that got pressed.
(defmethod execute-key-press-callback
    ((gadget <key-press-gadget-mixin>) client id keysym
     &rest args &key &allow-other-keys) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-key-press-callback gadget))))
  (cond (callback
    (apply execute-callback gadget callback gadget keysym args))
  (t
    (apply do-execute-key-press-callback gadget client id keysym args))))

(defmethod do-execute-key-press-callback
    ((gadget <key-press-gadget-mixin>) client id keysym
     &rest args &key &allow-other-keys) (declare (dylan-results))
  (ignore client id keysym args)
  nil)


;/ Popup menu gadget mixins

(define-protocol <<popup-menu-gadget-protocol>> <<gadget-protocol>>
  function (execute-popup-menu-callback
    gadget :: <abstract-gadget> client id target
     &rest args &key &allow-other-keys) (=>)
  function (do-execute-popup-menu-callback
    gadget :: <abstract-gadget> client id target
     &rest args &key &allow-other-keys) (=>)
  getter (gadget-popup-menu-callback
    gadget :: <abstract-gadget>) (=> callback :: <callback-type>)
  setter (gadget-popup-menu-callback-setter
    callback :: <callback-type> gadget :: <abstract-gadget>)
 (=> callback :: <callback-type>))

(defclass <popup-menu-gadget-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-popup-menu-callback :: <callback-type> = nil ,
    :init-keyword :popup-menu-callback)) (declare (dylan-modifiers open abstract)))

; GADGET is the recipient of the callback, and TARGET is the gadget
; that actually got the event.  For example, clicking on a node in a
; tree or list control sends the callback to the control, but the
; target is the node
(defmethod execute-popup-menu-callback
    ((gadget <popup-menu-gadget-mixin>) client id target
     &rest args &key &allow-other-keys) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client id)
  (let ((callback (gadget-popup-menu-callback gadget))))
  (cond (callback
    (apply execute-callback gadget callback gadget target args))
  (t
    (apply do-execute-popup-menu-callback gadget client id target args))))

(defmethod do-execute-popup-menu-callback
    ((gadget <popup-menu-gadget-mixin>) client id target
     &rest args &key &allow-other-keys) (declare (dylan-results))
  (ignore client id target args)
  nil)


;/ Oriented gadgets

(defclass <oriented-gadget-mixin> (<abstract-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <oriented-gadget-mixin>) &key (orientation :|horizontal|))
  (next-method)
  (let ((o (dylan-select orientation
            :|horizontal| => %orientation_horizontal
            :|vertical| => %orientation_vertical
            :|none| => %orientation_none))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %orientation_mask)) o)))

(defmethod gadget-orientation
    ((gadget <oriented-gadget-mixin>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (orientation <gadget-orientation>)))
  (dylan-select logand (gadget-flags (gadget) , %orientation_mask)
    %orientation_horizontal => :|horizontal|
    %orientation_vertical => :|vertical|
    %orientation_none => :|none|))

(defmethod gadget-pane-default-layout-class
    ((gadget <oriented-gadget-mixin>)) (declare (dylan-results (class <class>)))
  (dylan-select logand (gadget-flags (gadget) , %orientation_mask)
    %orientation_horizontal => <row-layout>
    %orientation_vertical => <column-layout>
    %orientation_none => <pinboard-layout>))


;/ Labelled gadgets

(defclass <labelled-gadget> (<abstract-gadget>) () (declare (dylan-modifiers open abstract)))

(defclass <labelled-gadget-mixin> (<labelled-gadget>) ((dylan-slot
  sealed slot gadget-label = "" ,
    :init-keyword :label ,
    :setter %label-setter)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <labelled-gadget-mixin>)
     &key label pressed-label armed-label disabled-label
          (x-alignment :|center|) (y-alignment :|top|)) (declare (dylan-results))
  (next-method)
  (let ((xa (dylan-select x-alignment
             :|left| => %x_alignment_left
             :|right| => %x_alignment_right
             :|center| , :|centre| => %x_alignment_center))))
  (let ((ya (dylan-select y-alignment
             :|top| => %y_alignment_top
             :|bottom| => %y_alignment_bottom
             :|baseline| => %y_alignment_baseline
             :|center| , :|centre| => %y_alignment_center))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget)
                     (lognot (logior %x_alignment_mask %y_alignment_mask)))
              (logior xa ya)))
  (when (or (or pressed-label armed-label) disabled-label)
    (setf (%label gadget) (make <image-label>
                          :normal-label label
                          :pressed-label (or pressed-label label)
                          :armed-label (or armed-label label)
                          :disabled-label (or disabled-label label)))))

(defmethod gadget-label-setter
    (label (gadget <labelled-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results label))
  (setf (%label gadget) label)
  (note-gadget-label-changed gadget)
  label)

(defmethod note-gadget-label-changed ((gadget <gadget>)) (declare (dylan-results))
  nil)

; Must be in the same order as the x alignment constants
(defconstant $x-alignments (vector :|left| :|right| :|center|) (declare (dylan-type $x-alignments <simple-object-vector>)))

(defmethod gadget-x-alignment
    ((gadget <labelled-gadget-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (alignment <x-alignment>)))
  (let ((index (ash (logand (gadget-flags gadget) %x_alignment_mask)
                  -% x_alignment_shift))))
  (aref $x-alignments index))

; Must be in the same order as the y alignment constants
(defconstant $y-alignments (vector :|top| :|bottom| :|center| :|baseline|) (declare (dylan-type $y-alignments <simple-object-vector>)))

(defmethod gadget-y-alignment
    ((gadget <labelled-gadget-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (alignment <y-alignment>)))
  (let ((index (ash (logand (gadget-flags gadget) %y_alignment_mask)
                  -% y_alignment_shift))))
  (aref $y-alignments index))

(defmethod gadget-label-size
    ((gadget <labelled-gadget-mixin>)
     &key (do-newlines? nil) (do-tabs? t))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((label (or (gadget-label gadget) ""))))
  (dylan-select label by instance?
    <string> =>
      (let ((_port (port gadget))))
      (let ((text-style (get-default-text-style _port gadget))))
      (funcall ; Use the computed width of the label, but the height of the font
      ; Add a few pixels in each direction to keep the label from being squeezed
      values (+ (ceiling (text-size _port label
                               :text-style text-style
                               :do-newlines? do-newlines? :do-tabs? do-tabs?)) 2)
             (+ (ceiling (font-height text-style _port)) 2))
    <image> =>
      (values (image-width label) (image-height label))
    <compound-label> =>
      (compound-label-size gadget label)
    <image-label> =>
      (values (image-width (%normal-label label)) (image-height (%normal-label label)))))

(defmethod draw-gadget-label
    ((gadget <labelled-gadget-mixin>) (medium <medium>) x y
     &key (align-x :|left|) (align-y :|top|) (state :|normal|)
          (do-tabs? t) brush (underline? nil)) (declare (dylan-results))
  (let ((label (gadget-label gadget))))
  (dylan-select label by instance?
    <string> =>
      (with-drawing-options medium
                            :brush (or brush (default-foreground gadget))
                            :text-style (default-text-style gadget)
        (draw-text medium label x y
                  :align-x align-x :align-y align-y
                  :do-tabs? do-tabs?)
        (when underline?
          (let ((_port (port gadget))))
          (let ((text-style (get-default-text-style _port gadget))))
          (multiple-value-bind (width height) (text-size _port label
                        :text-style text-style
                        :do-newlines? nil :do-tabs? do-tabs?))
          (let ((descent (- (font-descent text-style _port) 1))))
          (funcall ;---*** This needs to handle other alignments!
          draw-line medium x (- (+ y height) descent) (+ x width) (- (+ y height) descent))))
    <image> =>
      (let ((width (image-width label))))
      (let ((height (image-height label))))
      (dylan-select align-x
        :|left| => nil
        :|right| => (dec! x width)
        :|center| , :|centre| => (dec! x (truncate/ width 2)))
      (dylan-select align-y
        :|top| , :|baseline| => nil
        :|bottom| => (dec! x height)
        :|center| , :|centre| => (dec! x (truncate/ height 2)))
      (draw-image medium label x y)
    <compound-label> =>
      (draw-compound-label gadget label medium x y :state state :brush brush)
    <image-label> =>
      (draw-image-label medium label x y :state state)
    (singleton nil) =>
      nil))


;/ Compound labels

(defclass <compound-label> (<object>) ((dylan-slot
  sealed constant slot %text :: <string> ,
    :required-init-keyword :text) (dylan-slot
  sealed constant slot %image :: <image> ,
    :required-init-keyword :image) (dylan-slot
  sealed constant slot %orientation :: one-of (:|horizontal| , :|vertical|) = :|horizontal| ,
    :init-keyword :orientation)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<compound-label>))
(define-domain initialize sealed <compound-label>)

(defmethod compound-label-size
    ((gadget <labelled-gadget-mixin>) (label <compound-label>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((text (%text label))))
  (let ((image (%image label))))
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  (multiple-value-bind (tw th) (text-size _port text :text-style text-style))
  (multiple-value-bind (iw ih) (values (image-width image) (image-height image)))
  (cond ((eq (%orientation label) :|horizontal|)
    (funcall ; Add a little slop so that label doesn't get too squeezed
    values (+ (+ (ceiling (+ iw tw)) 2) 1)
           (+ (ceiling (max (font-height text-style _port) ih)) 1)))
  (t
    (values (ceiling (+ (max iw tw) 2))
           (+ (+ (ceiling (+ ih (font-height text-style _port))) 2) 1)))))

(defmethod draw-compound-label
    ((gadget <labelled-gadget-mixin>) (label <compound-label>) (medium <medium>) x y
     &key (state :|normal|) brush) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((text (%text label))))
  (let ((image (%image label))))
  (multiple-value-bind (iw ih) (values (image-width image) (image-height image)))
  (draw-image medium image x y)
  (with-drawing-options medium
                        :brush (or brush (default-foreground gadget))
                        :text-style (default-text-style gadget)
    (cond ((eq (%orientation label) :|horizontal|)
      (draw-text medium text (+ (+ x iw) 2) (+ y (floor/ ih 2))
                :align-x :|left| :align-y :|center|))
    (t
      (draw-text medium text (+ (+ x (floor/ iw 2)) 2) (+ (+ y ih) 2)
                :align-x :|center| :align-y :|top|)))))


;/ Image labels

(defclass <image-label> (<object>) ((dylan-slot
  sealed constant slot %normal-label ,
    :required-init-keyword :normal-label) (dylan-slot
  sealed constant slot %pressed-label = nil ,
    :init-keyword :pressed-label) (dylan-slot
  sealed constant slot %armed-label = nil ,
    :init-keyword :armed-label) (dylan-slot
  sealed constant slot %disabled-label = nil ,
    :init-keyword :disabled-label)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<image-label>))
(define-domain initialize sealed <image-label>)

(defmethod draw-image-label (medium (label <image-label>) x y
                                &key (state :|normal|)) (declare (dylan-results))
  (let ((image (dylan-select state
                :|normal| => (%normal-label label)
                :|pressed| => (%pressed-label label)
                :|armed| => (%armed-label label)
                :|disabled| => (%disabled-label label)))))
  (draw-image medium image x y))


;/ Mixins for accelerators and mnemonics

(defconstant <accelerator> (type-union <character> <keyboard-gesture>))

(defclass <accelerator-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-accelerator = $unsupplied ,
    :init-keyword :accelerator)) (declare (dylan-modifiers open abstract)))

(defmethod defaulted-gadget-accelerator
    ((framem <frame-manager>) (gadget <accelerator-mixin>))
 (declare (dylan-results (accelerator (false-or <accelerator>))))
  (and (supplied? (gadget-accelerator gadget)) (gadget-accelerator gadget)))


(defclass <mnemonic-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-mnemonic = $unsupplied ,
    :init-keyword :mnemonic)) (declare (dylan-modifiers open abstract)))

(defmethod defaulted-gadget-mnemonic
    ((framem <frame-manager>) (gadget <mnemonic-mixin>))
 (declare (dylan-results (mnemonic (false-or <mnemonic>))))
  (and (supplied? (gadget-mnemonic gadget)) (gadget-mnemonic gadget)))


; This just gets called by the backend to compute its mnemonic
; The index is the position at which the mnemonic character is in the [new] label
(defmethod compute-mnemonic-from-label
    ((sheet <sheet>) label &key (remove-ampersand? nil))
 (declare (dylan-results label (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (dylan-select label by instance?
    <string> =>
      (let ((ampersand (position label #\&))))
      (cond ((and ampersand (< ampersand (- (size label) 1)))
        (cond (remove-ampersand?
          (values (remove label #\& :count 1) (aref label (+ ampersand 1)) ampersand))
        (t
          (values label (aref label (+ ampersand 1)) (+ ampersand 1)))))
      (t
        (values label nil nil)))
    otherwise =>
      (values label nil nil)))

; An explicitly supplied mnemonic wins out over "&", and
; effectively forces the "&" out of the label if there is one
(defmethod compute-mnemonic-from-label
    ((sheet <mnemonic-mixin>) label &key (remove-ampersand? nil))
 (declare (dylan-results label (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (ignore label remove-ampersand?)
  (let ((explicit-mnemonic (and (supplied? (gadget-mnemonic sheet)) (gadget-mnemonic sheet)))))
  (let ((remove-ampersand? (or (and explicit-mnemonic t) remove-ampersand?))))
  (multiple-value-bind (label mnemonic index) (next-method sheet label :remove-ampersand? remove-ampersand?))
  (values label (or explicit-mnemonic mnemonic) (and (not explicit-mnemonic) index)))


;/ Command table support

; Some things here get used in command table menus.  We need a back-pointer
; from the gadget to the command so that we can enabled/disable the gadget
; when, for example, a command gets enabled/disabled.  Note that the command
; can actually be a <class>, <command>, <function>, or <command-table>.
(defclass <gadget-command-mixin> (<abstract-gadget>) ((dylan-slot
  sealed slot gadget-command = nil ,
    :init-keyword :command)) (declare (dylan-modifiers open abstract)))

(defmethod gadget-command ((gadget <gadget>)) (declare (dylan-results command))
  nil)


;/ Range gadgets

; In effect, the default is a continuous slider ranging from 0 to 1
;--- Maybe 0 to 100 by 1 would be more generally useful...
(defconstant $default-value-range (range :from 0.0 :to 1.0 :by 0.001))

;--- We need a general way of changing the range and the value together
(defclass <range-gadget-mixin> (<value-range-gadget>) ((dylan-slot
  sealed slot gadget-value-range :: <range> = $default-value-range ,
    :init-keyword :value-range ,
    :setter %value-range-setter)) (declare (dylan-modifiers open abstract)))

;--- Can we compute this from the underlying range object?
(defmethod gadget-value-type
    ((gadget <range-gadget-mixin>)) (declare (dylan-results (type <type>)))
  <real>)

(defmethod gadget-value-range-setter
    ((range <range>) (gadget <range-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (range <range>)))
  (unless (equal range (gadget-value-range gadget))
    (setf (%value-range gadget) range)
    (note-gadget-value-range-changed gadget))
  range)

(defmethod note-gadget-value-range-changed
    ((gadget <value-range-gadget>)) (declare (dylan-results))
  (let ((value (gadget-value gadget))))
  (let ((normalized-value (normalize-gadget-value gadget value))))
  (when (not (equal value normalized-value))
    (setf (gadget-value gadget) normalized-value)))

(defmethod initialize ((gadget <range-gadget-mixin>) &key) (declare (dylan-results))
  (next-method)
  (let ((range-size (size (gadget-value-range gadget)))))
  (assert (and range-size (> range-size 0))
         "Unbounded or empty value range for %=" gadget))

(defmethod gadget-start-value
    ((gadget <range-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (start-value <real>)))
  (let ((range (gadget-value-range gadget))))
  (aref range 0))

(defmethod gadget-end-value
    ((gadget <range-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (end-value <real>)))
  (let ((range (gadget-value-range gadget))))
  (aref range (- (size range) 1)))

(defmethod gadget-value-increment
    ((gadget <range-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (increment <real>)))
  (let ((range (gadget-value-range gadget))))
  (cond ((<= (size range) 1) 0) (t (- (aref range 1) (aref range 0)))))

(defmethod normalize-gadget-value
    ((gadget <range-gadget-mixin>) (value (eql nil))) (declare (dylan-results (value <real>)))
  (gadget-start-value gadget))

(defmethod normalize-gadget-value
    ((gadget <range-gadget-mixin>) (value <number>)) (declare (dylan-results (value <real>)))
  (let ((range-start (gadget-start-value gadget))))
  (let ((range-end (gadget-end-value gadget))))
  (let ((min-value (min range-start range-end))))
  (let ((max-value (max range-start range-end))))
  (let ((minimized-value (max value min-value))))
  (let ((maximized-value (min minimized-value max-value))))
  maximized-value)

;--- This is unfortunate, but we don't really want to pass the
;--- orientation through at this point.  Any better ideas?
;--- There should maybe be a user-specifiable way to set this.
(defmethod gadget-line-scroll-amount
    ((gadget <range-gadget-mixin>)) (declare (dylan-results (amount <integer>)))
  (line-scroll-amount gadget (gadget-orientation gadget)))

;--- There should maybe be a user-specifiable way to set this
(defmethod gadget-page-scroll-amount
    ((gadget <range-gadget-mixin>)) (declare (dylan-results (amount <integer>)))
  (page-scroll-amount gadget (gadget-orientation gadget)))

; Why doesn't Dylan have this, I wonder?
(defun range-values
    ((range <range>))
 (declare (dylan-results (value-range <real>) (start-value <real>) (end-value <real>) (increment <real>)))
  (let ((start-value (aref range 0))))
  (let ((end-value (aref range (- (size range) 1)))))
  (let ((value-range (abs (- start-value end-value)))))
  (let ((increment (cond ((<= (size range) 1) 1) (t (- (aref range 1) start-value))))))
  (values value-range start-value end-value increment))


;/ Range gadget state

(defclass <range-gadget-state> (<value-gadget-state>) ((dylan-slot
  sealed constant slot %state-range :: <range> ,
    :required-init-keyword :value-range)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<range-gadget-state>))
(define-domain initialize sealed <range-gadget-state>)

(defmethod gadget-state
    ((gadget <range-gadget-mixin>)) (declare (dylan-results (state <range-gadget-state>)))
  (make <range-gadget-state>
       :value (gadget-value gadget)
       :value-range (gadget-value-range gadget)))

(defmethod gadget-state-setter
    ((state <range-gadget-state>) (gadget <range-gadget-mixin>))
 (declare (dylan-results (state <range-gadget-state>)))
  (setf (gadget-value-range gadget) (%state-range state))
  (next-method))


;/ Slug gadget mixin

(defclass <slug-gadget-mixin> (<range-gadget-mixin>) ((dylan-slot
  ; Note that the slug size really is a _size_.  That is, if a scroll bar
  ; ranges from 0 to 10 and you want the slug to take the full range, the
  ; size needs to be 11 (that is, it's the size of the value range, not
  ; its maximum).
  ;--- This isn't a very good default for scroll bars
  sealed slot gadget-slug-size :: <real> = 1 ,
    :init-keyword :slug-size ,
    :setter %slug-size-setter)) (declare (dylan-modifiers open abstract)))

(defmethod gadget-slug-size-setter
    ((slug-size <real>) (gadget <slug-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (slug-size <real>)))
  (unless (equal slug-size (gadget-slug-size gadget))
    (setf (%slug-size gadget) slug-size)
    (note-gadget-slug-size-changed gadget))
  slug-size)

(defmethod note-gadget-slug-size-changed
    ((gadget <slug-gadget-mixin>)) (declare (dylan-results))
  nil)

; The end value of a slug gadget is the end of the range - the slug size + 1
(defmethod gadget-end-value
    ((gadget <slug-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (end-value <real>)))
  (let ((end-value (next-method))))
  (+ (- end-value (gadget-slug-size gadget)) 1))


;/ Slug gadget state

(defclass <slug-gadget-state> (<value-gadget-state>) ((dylan-slot
  sealed constant slot %state-slug-size :: <real> ,
    :required-init-keyword :slug-size)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<slug-gadget-state>))
(define-domain initialize sealed <slug-gadget-state>)

(defmethod gadget-state
    ((gadget <slug-gadget-mixin>)) (declare (dylan-results (state <slug-gadget-state>)))
  (make <slug-gadget-state>
       :value (gadget-value gadget)
       :value-range (gadget-value-range gadget)
       :slug-size (gadget-slug-size gadget)))

(defmethod gadget-state-setter
    ((state <slug-gadget-state>) (gadget <slug-gadget-mixin>))
 (declare (dylan-results (state <slug-gadget-state>)))
  (setf (gadget-slug-size gadget) (%state-slug-size state))
  (next-method))


;/ Scrollable gadgets

; Mix-in for things that might implement their own scrolling
; Valid values for 'scroll-bars' field are:
;    #f, #"none", #"horizontal", #"vertical", #"both", or #"dynamic"
(defclass <scrolling-gadget-mixin> (<abstract-gadget>) () (declare (dylan-modifiers open abstract)))

(defconstant <scroll-bar-type> (one-of nil t :|none| :|horizontal| :|vertical| :|both| :|dynamic|))

(defmethod initialize
    ((gadget <scrolling-gadget-mixin>) &key (scroll-bars :|both|))
  (next-method)
  (setf (gadget-scroll-bars gadget) scroll-bars))

(defconstant $scroll-bars (vector nil :|none| :|horizontal| :|vertical| :|both| :|dynamic|) (declare (dylan-type $scroll-bars <simple-object-vector>)))

(defmethod gadget-scroll-bars
    ((gadget <scrolling-gadget-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (scroll-bars <scroll-bar-type>)))
  (let ((index (ash (logand (gadget-flags gadget) %scroll_bar_mask)
                  -% scroll_bar_shift))))
  (aref $scroll-bars index))

(defmethod gadget-scroll-bars-setter
    ((scroll-bars <scroll-bar-type>) (gadget <scrolling-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (scroll-bars <scroll-bar-type>)))
  (let ((sb (dylan-select scroll-bars
             nil => %scroll_bar_false
             :|none| => %scroll_bar_none
             :|horizontal| => %scroll_bar_horizontal
             :|vertical| => %scroll_bar_vertical
             :|both| => %scroll_bar_both
             :|dynamic| => %scroll_bar_dynamic))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %scroll_bar_mask)) sb))
  scroll-bars)

(defmethod gadget-scrolling?
    ((gadget <scrolling-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (horizontally? <boolean>) (vertically? <boolean>)))
  (let ((sb (logand (gadget-flags gadget) %scroll_bar_mask))))
  (values (or (or (equal sb %scroll_bar_horizontal)
         (equal sb %scroll_bar_both))
         (equal sb %scroll_bar_dynamic))
           (or (or (equal sb %scroll_bar_vertical)
         (equal sb %scroll_bar_both))
         (equal sb %scroll_bar_dynamic))))

(defmethod gadget-scrolling-horizontally?
    ((gadget <scrolling-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (horizontally? <boolean>)))
  (multiple-value-bind (horizontally? vertically?) (gadget-scrolling? gadget))
  (ignore vertically?)
  horizontally?)

(defmethod gadget-scrolling-vertically?
    ((gadget <scrolling-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (vertically? <boolean>)))
  (multiple-value-bind (horizontally? vertically?) (gadget-scrolling? gadget))
  (ignore horizontally?)
  vertically?)


;/ Gadgets with borders

; Mix-in for things that might implement their own borders
(defclass <bordered-gadget-mixin> (<abstract-gadget>) () (declare (dylan-modifiers open abstract)))

(defconstant <border-type> (one-of nil :|default|                ; use the default
             :|none| :|flat|                ; no border
             :|sunken| :|raised| :|ridge| :|groove|
             :|input| :|output|))        ; "logical" borders

(defmethod initialize
    ((gadget <bordered-gadget-mixin>) &key :border-type (borders nil))
  (next-method)
  (setf (border-type gadget) borders))

(defconstant $borders (vector nil :|none| :|sunken| :|raised| :|ridge| :|groove| :|input| :|output|) (declare (dylan-type $borders <simple-object-vector>)))

(defmethod border-type
    ((gadget <bordered-gadget-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (borders <border-type>)))
  (let ((index (ash (logand (gadget-flags gadget) %border_mask)
                  -% border_shift))))
  (aref $borders index))

(defmethod border-type-setter
    ((borders <border-type>) (gadget <bordered-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (borders <border-type>)))
  (let ((bt (dylan-select borders
             nil => %border_default        ; #f == #"default"
             :|default| => %border_default        ; #"default" == #f
             :|none| => %border_none        ; #"none" == #"flat"
             :|flat| => %border_none        ; #"flat" == #"none"
             :|sunken| => %border_sunken
             :|raised| => %border_raised
             :|ridge| => %border_ridge
             :|groove| => %border_groove
             :|input| => %border_input
             :|output| => %border_output))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %border_mask)) bt))
  borders)


;/ Default button

(defclass <default-gadget-mixin> (<action-gadget-mixin>) () (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <default-gadget-mixin>) &key (default? nil)) (declare (dylan-results))
  (next-method)
  (let ((bit (cond (default? %default_button) (t 0)))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %default_button)) bit)))

(defmethod gadget-default?
    ((gadget <default-gadget-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (default? <boolean>)))
  (equal (logand (gadget-flags gadget) %default_button) %default_button))

(defmethod gadget-default?-setter
    ((default? <boolean>) (gadget <default-gadget-mixin>))
 (declare (dylan-results (default? <boolean>)))
  (let ((bit (cond (default? %default_button) (t 0)))))
  (setf (gadget-flags gadget)
    (logior (logand (gadget-flags gadget) (lognot %default_button)) bit))
  default?)


;/ Scrolling sheets

(defclass <scrolling-sheet-mixin> (<abstract-sheet>) ((dylan-slot
  ; The setters for these are in gadgets/scroll-bars.dylan
  sealed slot sheet-horizontal-scroll-bar :: false-or (<scroll-bar>) = nil ,
    :setter %horizontal-scroll-bar-setter ,
    :init-keyword :horizontal-scroll-bar) (dylan-slot
  sealed slot sheet-vertical-scroll-bar :: false-or (<scroll-bar>) = nil ,
    :setter %vertical-scroll-bar-setter ,
    :init-keyword :vertical-scroll-bar)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((sheet <scrolling-sheet-mixin>)
     &key :horizontal-scroll-bar horizontal-bar
          :vertical-scroll-bar vertical-bar) (declare (dylan-results))
  (next-method)
  (when horizontal-bar
    (attach-scroll-bar sheet horizontal-bar))
  (when vertical-bar
    (attach-scroll-bar sheet vertical-bar)))


;/ Scrolling Protocols

(define-protocol <<sheet-scrolling-protocol>>
  function (line-scroll-amount
    sheet :: <abstract-sheet> orientation :: <gadget-orientation>)
 (=> amount :: (false-or <integer>))
  function (page-scroll-amount
    sheet :: <abstract-sheet> orientation :: <gadget-orientation>)
 (=> amount :: (false-or <integer>))
  function (horizontal-line-scroll-amount
    sheet :: <abstract-sheet>) (=> amount :: <integer>)
  function (vertical-line-scroll-amount
    sheet :: <abstract-sheet>) (=> amount :: <integer>)
  function (sheet-scroll-range
    sheet :: <abstract-sheet>)
 (=> left :: <real> top :: <real> right :: <real> bottom :: <real>)
  function (sheet-visible-range
    sheet :: <abstract-sheet>)
 (=> left :: <real> top :: <real> right :: <real> bottom :: <real>)
  function (set-sheet-visible-range
    sheet :: <abstract-sheet>
     left :: <real> top :: <real> right :: <real> bottom :: <real>) (=>)
  ; User-level scrolling functionality
  function (scroll-position
    sheet :: <abstract-sheet>) (=> x :: <integer> y :: <integer>)
  function (set-scroll-position
    sheet :: <abstract-sheet> x :: <integer> y :: <integer>) (=>)
  ; For back-end tinkering...
  function (gadget-supplies-scroll-bars?
    framem :: <frame-manager> gadget :: (false-or <gadget>)
     &key &allow-other-keys)
 (=> true? :: <boolean>))

(defmethod line-scroll-amount
    ((sheet <scrolling-sheet-mixin>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount <integer>)))
  (dylan-select orientation
    :|horizontal| => (horizontal-line-scroll-amount sheet)
    :|vertical| => (vertical-line-scroll-amount sheet)))

(defmethod line-scroll-amount
    ((sheet <sheet>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount (false-or <integer>))))
  nil)

; Page scroll scroll amount is the viewport size minus one line
;--- Seems reasonable, but maybe this is a frame manager decision
(defmethod page-scroll-amount
    ((sheet <scrolling-sheet-mixin>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount <integer>)))
  (multiple-value-bind (left top right bottom) (sheet-visible-range sheet))
  (let ((line-amount (line-scroll-amount sheet orientation))))
  (dylan-select orientation
    :|horizontal| => (- (- right left) line-amount)
    :|vertical| => (- (- bottom top) line-amount)))

(defmethod page-scroll-amount
    ((sheet <sheet>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount (false-or <integer>))))
  nil)

(defmethod horizontal-line-scroll-amount
    ((sheet <sheet>)) (declare (dylan-results (amount <integer>)))
  (with-sheet-medium (equal medium sheet)
    (let ((text-style (medium-merged-text-style medium))))
    (floor (font-width text-style (port medium)))))

(defmethod vertical-line-scroll-amount
    ((sheet <sheet>)) (declare (dylan-results (amount <integer>)))
  (with-sheet-medium (equal medium sheet)
    (let ((text-style (medium-merged-text-style medium))))
    (floor (font-height text-style (port medium)))))

(defmethod gadget-supplies-scroll-bars?
    ((framem <frame-manager>) (gadget (false-or <gadget>)) &key)
 (declare (dylan-results (true? <boolean>)))
  nil)


;/ Updating scrollbars

(defparameter *inhibit-updating-scroll-bars?* nil (declare (dylan-modifiers thread)))
(defparameter *inhibit-updating-scroll-bars-viewports* nil (declare (dylan-modifiers thread)))

; Inhibit updating any scroll bars for the duration of the body
(define-macro inhibit-updating-scroll-bars
  (dylan-brace inhibit-updating-scroll-bars ? : body end)
    => (dylan-brace (dynamic-bind (equal *inhibit-updating-scroll-bars-viewports* (list))
           (block
             (dynamic-bind (equal *inhibit-updating-scroll-bars?* t)
               ? body)
           (dylan-cleanup
             (loop for _viewport in *inhibit-updating-scroll-bars-viewports* do
               (when _viewport
                 (update-scroll-bars _viewport))))))))

(defmethod update-scroll-bars
    ((sheet <scrolling-sheet-mixin>)) (declare (dylan-results))
  (cond (*inhibit-updating-scroll-bars?*
    ; Who cares that this is not the most efficient thing in the world...
    (unless (member? sheet *inhibit-updating-scroll-bars-viewports*)
      (push! *inhibit-updating-scroll-bars-viewports* sheet)))
  (t
    (update-dynamic-scroll-bars sheet)
    (let ((horizontal-bar (sheet-horizontal-scroll-bar sheet))))
    (let ((vertical-bar (sheet-vertical-scroll-bar sheet))))
    (multiple-value-bind (left top right bottom) (sheet-scroll-range sheet))
    (multiple-value-bind (vleft vtop vright vbottom) (sheet-visible-range sheet))
    (when vertical-bar
      (update-scroll-bar vertical-bar top bottom vtop vbottom))
    (when horizontal-bar
      (update-scroll-bar horizontal-bar left right vleft vright)))))


;/ Dynamic scroll bars

(defmethod update-dynamic-scroll-bars
    ((sheet <scrolling-sheet-mixin>) &key (relayout? nil)) (declare (dylan-results))
  (multiple-value-bind (changed? hscroll-bar hscroll-enabled? vscroll-bar vscroll-enabled?) (compute-dynamic-scroll-bar-values sheet))
  (when changed?
    ;--- Really the back-end should take care of graying out (or hiding)
    ;--- scroll bars when everything in the viewport is visible
    (when hscroll-bar
      (setf (gadget-enabled? hscroll-bar) hscroll-enabled?))
    (when vscroll-bar
      (setf (gadget-enabled? vscroll-bar) vscroll-enabled?))
    (when relayout?
      (let ((scroller (sheet-scroller sheet))))
      (when scroller
        (relayout-children scroller)))))

(defmethod compute-dynamic-scroll-bar-values
    ((sheet <scrolling-sheet-mixin>))
 (declare (dylan-results (changed? <boolean>)
     horizontal-bar (hscroll-enabled? <boolean>)
     vertical-bar (vscroll-enabled? <boolean>)))
  (let ((scroller (sheet-scroller sheet))))
  (cond ((and scroller (eq (gadget-scroll-bars scroller) :|dynamic|))
    (let ((horizontal-bar (sheet-horizontal-scroll-bar sheet))))
    (let ((vertical-bar (sheet-vertical-scroll-bar sheet))))
    (multiple-value-bind (left top right bottom) (sheet-scroll-range sheet))
    (multiple-value-bind (vleft vtop vright vbottom) (sheet-visible-range sheet))
    (let ((oh-enabled? (gadget-enabled? horizontal-bar))))
    (let ((ov-enabled? (gadget-enabled? vertical-bar))))
    (let ((nh-enabled? (or (not (equal left vleft)) (not (equal right vright))))))
    (let ((nv-enabled? (or (not (equal top vtop)) (not (equal bottom vbottom))))))
    (values (not (and (eq oh-enabled? nh-enabled?) (eq ov-enabled? nv-enabled?)))
           (and (not (eq oh-enabled? nh-enabled?)) horizontal-bar) nh-enabled?
           (and (not (eq ov-enabled? nv-enabled?)) vertical-bar) nv-enabled?))
  (t
    (values nil nil nil nil nil))))

(defmethod sheet-scroller
    ((sheet <scrolling-sheet-mixin>)) (declare (dylan-results (scroller (false-or <sheet>))))
  (let ((layout (sheet-parent sheet))))
  (let ((scroller (and layout (sheet-parent layout)))))
  (and (instance? scroller <scroller>) scroller))


;/ Viewport fenceposts... don't ask

(defgeneric viewport-fencepost? (object)) (=> true? :: <boolean>)

(defmethod viewport-fencepost? (sheet) (declare (dylan-results (true? <boolean>)))
  nil)


;/ Callbacks on gadgets generate these events

(defclass <gadget-event> (<basic-event>) ((dylan-slot
  sealed constant slot event-gadget :: false-or (<gadget>) ,
    :required-init-keyword :gadget)) (declare (dylan-modifiers open abstract)))

(defmethod event-client
    ((event <gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (gadget (false-or <gadget>))))
  (event-gadget event))


(defclass <activate-gadget-event> (<gadget-event>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<activate-gadget-event>))
(define-domain initialize sealed <activate-gadget-event>)

(defmethod handle-event
    ((gadget <action-gadget-mixin>) (event <activate-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-activate-callback gadget (gadget-client gadget) (gadget-id gadget)))

(defun distribute-activate-callback
    ((gadget <action-gadget-mixin>)) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <activate-gadget-event>
                        :gadget gadget)))


(defclass <value-changed-gadget-event> (<gadget-event>) ((dylan-slot
  sealed constant slot event-value ,
    :required-init-keyword :value)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<value-changed-gadget-event>))
(define-domain initialize sealed <value-changed-gadget-event>)

(defmethod handle-event
    ((gadget <value-gadget-mixin>) (event <value-changed-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (gadget-value gadget :do-callback? t) (event-value event)))

(defun distribute-value-changed-callback
    ((gadget <value-gadget-mixin>) value) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <value-changed-gadget-event>
                        :gadget gadget
                        :value value)))


(defclass <value-changing-gadget-event> (<gadget-event>) ((dylan-slot
  sealed constant slot event-value ,
    :required-init-keyword :value)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<value-changing-gadget-event>))
(define-domain initialize sealed <value-changing-gadget-event>)

(defmethod handle-event
    ((gadget <changing-value-gadget-mixin>) (event <value-changing-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (gadget-value gadget) (event-value event))
  (execute-value-changing-callback gadget (gadget-client gadget) (gadget-id gadget)))

(defun distribute-value-changing-callback
    ((gadget <changing-value-gadget-mixin>) value) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <value-changing-gadget-event>
                        :gadget gadget
                        :value value)))


(defclass <key-press-gadget-event>
    (<gadget-event>) ((dylan-slot
  sealed constant slot event-key-name = nil ,
    :init-keyword :key-name)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<key-press-gadget-event>))
(define-domain initialize sealed <key-press-gadget-event>)

(defmethod handle-event
    ((gadget <key-press-gadget-mixin>) (event <key-press-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-key-press-callback
    gadget (gadget-client gadget) (gadget-id gadget) (event-key-name event)))

(defun distribute-key-press-callback
    ((gadget <key-press-gadget-mixin>) keysym) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <key-press-gadget-event>
                        :gadget gadget
                        :key-name keysym)))


(defclass <popup-menu-gadget-event>
    (<gadget-event>) ((dylan-slot
  sealed constant slot event-target ,
    :required-init-keyword :target) (dylan-slot
  sealed constant slot event-x :: false-or (<integer>) = nil ,
    :init-keyword :x) (dylan-slot
  sealed constant slot event-y :: false-or (<integer>) = nil ,
    :init-keyword :y)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<popup-menu-gadget-event>))
(define-domain initialize sealed <popup-menu-gadget-event>)

(defmethod handle-event
    ((gadget <popup-menu-gadget-mixin>) (event <popup-menu-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-popup-menu-callback
    gadget (gadget-client gadget) (gadget-id gadget) (event-target event)
     :x (event-x event) :y (event-y event)))

(defun distribute-popup-menu-callback
    ((gadget <popup-menu-gadget-mixin>) target &key x y) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <popup-menu-gadget-event>
                        :gadget gadget
                        :target target
                        :x x :y y)))


(defclass <update-gadget-event> (<gadget-event>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<update-gadget-event>))
(define-domain initialize sealed <update-gadget-event>)

(defmethod handle-event
    ((gadget <updatable-gadget-mixin>) (event <update-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-update-callback gadget (gadget-client gadget) (gadget-id gadget)))

(defun distribute-update-callback
    ((gadget <updatable-gadget-mixin>)) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <update-gadget-event>
                        :gadget gadget)))
