;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Frames

(defconstant <frame-state> (one-of :|detached| :|unmapped| :|mapped| :|destroyed|))

(defconstant <frame-mode> (one-of :|modeless| :|modal| :|system-modal|))

(define-protocol <<frame-protocol>>
  getter (frame-layout
    frame :: <abstract-frame>) (=> layout :: (false-or <abstract-sheet>))
  setter (frame-layout-setter
    layout :: (false-or <abstract-sheet>) frame :: <abstract-frame>)
 (=> layout :: (false-or <abstract-sheet>))
  function (layout-frame
    frame :: <abstract-frame> &key width height) (=>)
  getter (frame-owner
    frame :: <abstract-frame>) (=> owner :: (false-or <abstract-frame>))
  getter (frame-owned-frames
    frame :: <abstract-frame>) (=> owned-frames :: <sequence>)
  getter (frame-owned-menus
    frame :: <abstract-frame>) (=> owned-menus :: <sequence>)
  getter (frame-menu-bar
    frame :: <abstract-frame>) (=> menu-bar :: (false-or <menu-bar>))
  setter (frame-menu-bar-setter
    menu-bar :: (false-or <menu-bar>) frame :: <abstract-frame>)
 (=> menu-bar :: (false-or <menu-bar>))
  getter (frame-tool-bar
    frame :: <abstract-frame>) (=> tool-bar :: (false-or <tool-bar>))
  setter (frame-tool-bar-setter
    tool-bar :: (false-or <tool-bar>) frame :: <abstract-frame>)
 (=> tool-bar :: (false-or <tool-bar>))
  getter (frame-status-bar
    frame :: <abstract-frame>) (=> status-bar :: (false-or <status-bar>))
  setter (frame-status-bar-setter
    status-bar :: (false-or <status-bar>) frame :: <abstract-frame>)
 (=> status-bar :: (false-or <status-bar>))
  getter (frame-status-message
    frame :: <abstract-frame>) (=> message :: (false-or <string>))
  setter (frame-status-message-setter
    message :: (false-or <string>) frame :: <abstract-frame>)
 (=> message :: (false-or <string>))
;  getter frame-input-focus                // defined in DUIM-sheets
;    (frame :: <abstract-frame>) => (sheet :: false-or(<abstract-sheet>));
;  setter frame-input-focus-setter        // defined in DUIM-sheets
;    (sheet :: false-or(<abstract-sheet>), frame :: <abstract-frame>)
; => (sheet :: false-or(<abstract-sheet>));
  getter (frame-command-table
    frame :: <abstract-frame>) (=> command-table :: (false-or <command-table>))
  setter (frame-command-table-setter
    command-table :: (false-or <command-table>) frame :: <abstract-frame>)
 (=> command-table :: (false-or <command-table>))
  function (note-command-table-changed
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (handle-id-activation
    frame :: <abstract-frame> id) (=> handled? :: <boolean>)
  function (frame-top-level-sheet-class
    frame :: <abstract-frame> &key &allow-other-keys) (=> class :: <class>)
  function (frame-wrapper
    framem :: <abstract-frame-manager> frame :: <abstract-frame>
     sheet :: (false-or <abstract-sheet>))
 (=> wrapper :: (false-or <abstract-sheet>))
  getter (frame-resource-id
    frame :: <abstract-frame>) (=> resource-id)
  function (start-frame
    frame :: <abstract-frame>) (=> status-code :: (false-or <integer>))
  function (port-start-frame
    port :: <abstract-port> frame :: <abstract-frame>)
 (=> status-code :: (false-or <integer>))
  function (make-event-queue
    framem :: <abstract-frame-manager> frame :: <abstract-frame>)
 (=> event-queue :: (false-or <event-queue>))
  function (frame-needs-event-queue?
    framem :: <abstract-frame-manager> frame :: <abstract-frame> &key mode)
 (=> needs-event-queue? :: <boolean>)
  function (frame-can-exit?
    frame :: <abstract-frame>) (=> can-exit? :: <boolean>)
  function (frame-top-level
    frame :: <abstract-frame>) (=> &rest values)
  ; Enabling and disabling a whole frame (for modal dialog parents)
  getter (frame-enabled?
    frame :: <abstract-frame>) (=> enabled? :: <boolean>)
  setter (frame-enabled?-setter
    enabled? :: <boolean> frame :: <abstract-frame>) (=> enabled? :: <boolean>)
  function (note-frame-enabled
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-disabled
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  ; Iconifying, etc
  function (frame-iconified?
    frame :: <abstract-frame>) (=> iconified? :: <boolean>)
  function (frame-iconified?-setter
    iconified? :: <boolean> frame :: <abstract-frame>) (=> iconified? :: <boolean>)
  function (frame-maximized?
    frame :: <abstract-frame>) (=> maximized? :: <boolean>)
  function (frame-maximized?-setter
    maximized? :: <boolean> frame :: <abstract-frame>) (=> maximized? :: <boolean>)
  function (raise-frame frame :: <abstract-frame> &key activate?) (=>)
  function (lower-frame frame :: <abstract-frame>) (=>)
  ; For exit buttons, etc
  getter (frame-default-button
    frame :: <abstract-frame>) (=> button :: (false-or <button>))
  getter (frame-default-button-setter
    button :: (false-or <button>) frame :: <abstract-frame>)
 (=> button :: (false-or <button>))
  getter (frame-accelerators
    frame :: <abstract-frame>) (=> accelerators :: <sequence>)
  getter (frame-accelerators-setter
    accelerators :: (false-or <sequence>) frame :: <abstract-frame>)
 (=> accelerators :: (false-or <sequence>))
  function (note-accelerators-changed
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  ; User frame classes can use this to watch transition in 'frame-state',
  ; 'frame-iconified?', and 'frame-maximized?'
  function (note-frame-state-changed
    frame :: <abstract-frame> old-state new-state) (=>)
  ; User frame classes can add methods to these, provided the methods
  ; start with a call to 'next-method'
  function (note-frame-mapped
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-unmapped
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-iconified
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-deiconified
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-maximized
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-unmaximized
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  ; These communicate to the back-end to do some layout work
  function (update-frame-layout
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (update-frame-wrapper
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-title-changed
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  function (note-frame-icon-changed
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=>)
  ; The most basic support for documents
  getter (frame-document
    frame :: <abstract-frame>) (=> document :: (false-or <object>))
  setter (frame-document-setter
    document :: (false-or <object>) frame :: <abstract-frame>)
 (=> document :: (false-or <object>))
  ; Is this frame covered by any other window?
  function (frame-occluded?
    frame :: <abstract-frame>) (=> occluded? :: <boolean>)
  function (do-frame-occluded?
    framem :: <abstract-frame-manager> frame :: <abstract-frame>) (=> occluded? :: <boolean>))


;/ Decoding the frame flags

; Bits 0..2 are the frames's state
(defconstant %frame_state_mask #o07 (declare (dylan-type %frame_state_mask <integer>)))
(defconstant %frame_detached #o00 (declare (dylan-type %frame_detached <integer>)))
(defconstant %frame_unmapped #o01 (declare (dylan-type %frame_unmapped <integer>)))
(defconstant %frame_mapped #o02 (declare (dylan-type %frame_mapped <integer>)))
(defconstant %frame_destroyed #o03 (declare (dylan-type %frame_destroyed <integer>)))

(defconstant $frame-states (vector :|detached| :|unmapped| :|mapped| :|destroyed|) (declare (dylan-type $frame-states <simple-object-vector>)))

; Bits 3..5 are the frames's mode
(defconstant %frame_mode_shift 3 (declare (dylan-type %frame_mode_shift <integer>)))
(defconstant %frame_mode_mask #o70 (declare (dylan-type %frame_mode_mask <integer>)))
(defconstant %frame_modeless #o00 (declare (dylan-type %frame_modeless <integer>)))
(defconstant %frame_modal #o10 (declare (dylan-type %frame_modal <integer>)))
(defconstant %frame_system_modal #o20 (declare (dylan-type %frame_system_modal <integer>)))

(defconstant $frame-modes (vector :|modeless| :|modal| :|system-modal| :|unknown|) (declare (dylan-type $frame-modes <simple-object-vector>)))

; Bit 6 is the enabled flag
(defconstant %frame_enabled #o100 (declare (dylan-type %frame_enabled <integer>)))

; Bits 7 and 8 are the iconified and maximized flags
(defconstant %frame_iconified #o200 (declare (dylan-type %frame_iconified <integer>)))
(defconstant %frame_maximized #o400 (declare (dylan-type %frame_maximized <integer>)))

; Bits 9 and 10 are the fixed width/height flags
(defconstant %frame_fixed_width #o1000 (declare (dylan-type %frame_fixed_width <integer>)))
(defconstant %frame_fixed_height #o2000 (declare (dylan-type %frame_fixed_height <integer>)))

; Bit 11 is the save-under flag
(defconstant %frame_save_under #o4000 (declare (dylan-type %frame_save_under <integer>)))

; Bits 12 and 13 are alt=meta and allow-control-meta flags
(defconstant %frame_alt_is_meta #o10000 (declare (dylan-type %frame_alt_is_meta <integer>)))
(defconstant %frame_allow_control_alt #o20000 (declare (dylan-type %frame_allow_control_alt <integer>)))

; Bit 14 is the "always on top" flag
(defconstant %frame_on_top #o40000 (declare (dylan-type %frame_on_top <integer>)))

; Bits 15 and 16 are the minimize/maximize box flags
(defconstant %frame_minimize_box #o100000 (declare (dylan-type %frame_minimize_box <integer>)))
(defconstant %frame_maximize_box #o200000 (declare (dylan-type %frame_maximize_box <integer>)))

; Bit 17 is the "center over parent" flag
(defconstant %frame_centered #o400000 (declare (dylan-type %frame_centered <integer>)))

; Bit 18 is the "handle keyboard interrupt" flag
(defconstant %keyboard_interrupt #o1000000 (declare (dylan-type %keyboard_interrupt <integer>)))

(defconstant $initial-frame-flags (logior %frame_detached %frame_modeless %frame_enabled
             %frame_minimize_box %frame_maximize_box %keyboard_interrupt) (declare (dylan-type $initial-frame-flags <integer>)))


(defclass <basic-frame> (<frame>) ((dylan-slot
  slot frame-title :: false-or (<string>) = nil ,
    :init-keyword :title ,
    :setter %title-setter) (dylan-slot
  slot frame-icon :: false-or (<image>) = nil ,
    :init-keyword :icon ,
    :setter %icon-setter) (dylan-slot
  sealed slot frame-manager :: false-or (<frame-manager>) = nil) (dylan-slot
  sealed slot frame-owner :: false-or (<frame>) = nil ,
    :init-keyword :owner) (dylan-slot
  sealed slot frame-flags :: <integer> = $initial-frame-flags) (dylan-slot
  sealed constant slot frame-owned-frames :: <stretchy-object-vector>
    = make (<stretchy-vector>)) (dylan-slot
  sealed constant slot frame-owned-menus :: <stretchy-object-vector>
    = make (<stretchy-vector>)) (dylan-slot
  sealed slot top-level-sheet :: false-or (<sheet>) = nil ,
    :init-keyword :top-level-sheet) (dylan-slot
  sealed slot frame-default-button :: false-or (<button>) = nil ,
    :init-keyword :default-button ,
    :setter %default-button-setter) (dylan-slot
  sealed constant slot frame-geometry :: <simple-object-vector>
    = vector (nil , nil , nil , nil) ,                ; x, y, width, height
    :init-keyword :geometry) (dylan-slot
  sealed constant slot frame-properties :: <stretchy-object-vector>
    = make (<stretchy-vector>)) (dylan-slot
  sealed slot frame-thread = nil ,
    :init-keyword :thread) (dylan-slot
  sealed slot frame-event-queue :: false-or (<event-queue>) = nil ,
    :init-keyword :event-queue) (dylan-slot
  sealed slot event-handler :: false-or (<event-handler>) = nil ,
    :init-keyword :event-handler) (dylan-slot
  sealed slot %input-focus :: false-or (<sheet>) = nil ,
    :init-keyword :input-focus) (dylan-slot
  sealed slot frame-cursor-override :: false-or (<cursor>) = nil ,
    :setter %cursor-override-setter ,
    :init-keyword :cursor-override) (dylan-slot
  sealed slot frame-background-operations :: <integer> = 0) (dylan-slot
  sealed slot %style-descriptor :: false-or (<style-descriptor>) = nil ,
    :init-keyword :style-descriptor) (dylan-slot
  sealed slot %palette :: false-or (<palette>) = nil ,
    :init-keyword :palette) (dylan-slot
  sealed slot %exit-function :: false-or (<function>) = nil) (dylan-slot
  sealed slot %accelerators :: false-or (<sequence>) = nil) (dylan-slot
  ; Documents
  slot frame-document :: false-or (<object>) = nil ,
    :init-keyword :document) (dylan-slot
  ; Resources
  ; Use 'keyword resource-id: = $mumble-frame-id' to initialize this
  sealed constant slot frame-resource-id = nil ,
    :init-keyword :resource-id) (dylan-slot
  ; For handing to top level sheet in case this is an embedded frame...
  sealed slot %container = nil ,
    :init-keyword :container) (dylan-slot
  sealed slot %container-region = nil ,
    :init-keyword :container-region)) (declare (dylan-modifiers open abstract primary)))

; Users can make an instance of this class, but it's better to subclass it
(defclass <simple-frame> (<basic-frame>) ((dylan-slot
  sealed slot frame-command-queue :: <event-queue> = make (<event-queue>) ,
    :init-keyword :command-queue) (dylan-slot
  sealed slot frame-pointer-documentation :: false-or (<sheet>) = nil ,
    :init-keyword :pointer-documentation) (dylan-slot
  sealed slot %command-table :: false-or (<command-table>) = nil ,
    :init-keyword :command-table) (dylan-slot
  sealed slot frame-disabled-commands :: <object-table> = make (<table>)) (dylan-slot
  ; The next four slots have accessors defined for them by 'define frame'
  ; for every user-defined subclass of <simple-frame>
  sealed slot %layout :: false-or (<sheet>) = nil ,
    :init-keyword :layout) (dylan-slot
  sealed slot %menu-bar :: false-or (<menu-bar>) = nil ,
    :init-keyword :menu-bar) (dylan-slot
  sealed slot %tool-bar :: false-or (<tool-bar>) = nil ,
    :init-keyword :tool-bar) (dylan-slot
  sealed slot %status-bar :: false-or (<status-bar>) = nil ,
    :init-keyword :status-bar)) (declare (dylan-modifiers open abstract primary)))

(defclass <concrete-simple-frame> (<simple-frame>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<concrete-simple-frame>))
(define-domain initialize sealed <concrete-simple-frame>)

;--- 'sideways' because <frame> is defined in DUIM-Sheets
(defmethod make
    ((class (eql <frame>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline sideways))
 (declare (dylan-results (pane <concrete-simple-frame>)))
  (apply make <concrete-simple-frame> initargs))

(defmethod make
    ((class (eql <simple-frame>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-simple-frame>)))
  (apply make <concrete-simple-frame> initargs))


(defmethod port ((frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (port (false-or <port>))))
  (port (frame-manager frame)))

(defmethod display ((frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (display (false-or <display>))))
  (let ((framem (frame-manager frame))))
  (and framem (display framem)))


(defmethod frame-state
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (state <frame-state>)))
  (let ((state (logand (frame-flags frame) %frame_state_mask))))
  (aref $frame-states state))

(defmethod frame-state-setter
    ((state <frame-state>) (frame <basic-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (state <frame-state>)))
  (let ((old-state (frame-state frame))))
  (unless (eq state old-state)
    (let ((new-state (dylan-select state
          :|detached| => %frame_detached
          :|unmapped| => %frame_unmapped
          :|mapped| => %frame_mapped
          :|destroyed| => %frame_destroyed))) (declare (dylan-type new-state <integer>)))
    (setf (frame-flags frame)
      (logior (logand (frame-flags frame) (lognot %frame_state_mask)) new-state))
    (note-frame-state-changed frame old-state state))
  state)

(defmethod note-frame-state-changed
    ((frame <basic-frame>) old-state new-state) (declare (dylan-results))
  nil)


(defmethod frame-mode
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (mode <frame-mode>)))
  (let ((mode (ash (logand (frame-flags frame) %frame_mode_mask) -% frame_mode_shift))))
  (aref $frame-modes mode))

(defmethod frame-mode-setter
    ((mode <frame-mode>) (frame <basic-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mode <frame-mode>)))
  (let ((new-mode (dylan-select mode
        :|modeless| => %frame_modeless
        :|modal| => %frame_modal
        :|system-modal| => %frame_system_modal))) (declare (dylan-type new-mode <integer>)))
  (setf (frame-flags frame)
    (logior (logand (frame-flags frame) (lognot %frame_mode_mask)) new-mode))
  mode)


(defmethod frame-enabled?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (enabled? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_enabled))))

(defmethod frame-enabled?-setter
    ((enabled? <boolean>) (frame <basic-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (enabled? <boolean>)))
  (when (not (equal (frame-enabled? frame) enabled?))
    (setf (frame-flags frame)
      (logior (logand (frame-flags frame) (lognot %frame_enabled))
                (cond (enabled? %frame_enabled) (t 0))))
    (cond (enabled?
      (note-frame-enabled (frame-manager frame) frame))
    (t
      (note-frame-disabled (frame-manager frame) frame))))
  enabled?)

(defmethod note-frame-enabled
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)

(defmethod note-frame-disabled
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)


(defmethod frame-iconified?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (iconified? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_iconified))))

(defmethod frame-iconified?-setter
    ((iconified? <boolean>) (frame <basic-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (iconified? <boolean>)))
  (when (not (equal (frame-iconified? frame) iconified?))
    (setf (frame-flags frame)
      (logior (logand (frame-flags frame) (lognot %frame_iconified))
                (cond (iconified? %frame_iconified) (t 0))))
    (cond (iconified?
      (note-frame-state-changed frame :|deiconified| :|iconified|)
      (note-frame-iconified (frame-manager frame) frame))
    (t
      (note-frame-state-changed frame :|iconified| :|deiconified|)
      (note-frame-deiconified (frame-manager frame) frame))))
  iconified?)

(defmethod note-frame-iconified
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)

(defmethod note-frame-deiconified
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)


(defmethod frame-maximized?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (maximized? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_maximized))))

(defmethod frame-maximized?-setter
    ((maximized? <boolean>) (frame <basic-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (maximized? <boolean>)))
  (when (not (equal (frame-maximized? frame) maximized?))
    (setf (frame-flags frame)
      (logior (logand (frame-flags frame) (lognot %frame_maximized))
                (cond (maximized? %frame_maximized) (t 0))))
    (cond (maximized?
      (note-frame-state-changed frame :|unmaximized| :|maximized|)
      (note-frame-maximized (frame-manager frame) frame))
    (t
      (note-frame-state-changed frame :|maximized| :|unmaximized|)
      (note-frame-unmaximized (frame-manager frame) frame))))
  maximized?)

(defmethod note-frame-maximized
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)

(defmethod note-frame-unmaximized
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)


(defmethod frame-fixed-width?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (fixed-width? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_fixed_width))))

(defmethod frame-fixed-height?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (fixed-height? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_fixed_height))))

(defun frame-resizable?
    ((frame <frame>)) (declare (dylan-results (resizable? <boolean>)))
  (or (not (frame-fixed-width? frame)) (not (frame-fixed-height? frame))))


(defmethod frame-alt-key-is-meta?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (alt-is-meta? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_alt_is_meta))))

(defmethod frame-alt-key-is-meta?-setter
    ((alt-is-meta? <boolean>) (frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (alt-is-meta? <boolean>)))
  (setf (frame-flags frame)
    (logior (logand (frame-flags frame) (lognot %frame_alt_is_meta))
              (cond (alt-is-meta? %frame_alt_is_meta) (t 0))))
  alt-is-meta?)


(defmethod frame-allow-control-alt?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (alt-is-meta? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_alt_is_meta))))

(defmethod frame-allow-control-alt?-setter
    ((alt-is-meta? <boolean>) (frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (alt-is-meta? <boolean>)))
  (setf (frame-flags frame)
    (logior (logand (frame-flags frame) (lognot %frame_alt_is_meta))
              (cond (alt-is-meta? %frame_alt_is_meta) (t 0))))
  alt-is-meta?)


(defmethod frame-save-under?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (save-under? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_save_under))))

(defmethod frame-minimize-box?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (minimize-box? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_minimize_box))))

(defmethod frame-maximize-box?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (maximize-box? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_maximize_box))))

(defmethod frame-always-on-top?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (always-on-top? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_on_top))))

(defmethod frame-centered?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (centered? <boolean>)))
  (not (zero? (logand (frame-flags frame) %frame_centered))))


(defmethod frame-keyboard-interrupt?
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (keyboard-interrupt? <boolean>)))
  (not (zero? (logand (frame-flags frame) %keyboard_interrupt))))


; Go up the 'frame-owner' path until we find a frame with a thread
(defmethod frame-controlling-frame
    ((frame <basic-frame>)) (declare (dylan-results (frame (false-or <frame>))))
  (loop for f = frame then frame-owner (f) ,
       :until ~ f | frame-thread (f) do
  finally f))

(defmethod find-color
    (name (frame <basic-frame>) &key (error? t)) (declare (dylan-results (color <color>)))
  (find-color name (frame-palette frame) :error? error?))

(defmethod frame-palette
    ((frame <basic-frame>)) (declare (dylan-results (palette (false-or <palette>))))
  (let ((framem (frame-manager frame))))
  (or (%palette frame)
  (cond (framem
      (frame-manager-palette framem))
    (t
      (and (port frame) (port-default-palette (port frame)))))))

(defmethod frame-palette-setter
    ((palette (false-or <palette>)) (frame <basic-frame>))
 (declare (dylan-results (palette (false-or <palette>))))
  (setf (%palette frame) palette))


(defmethod default-foreground
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (fg (false-or <ink>))))
  (let ((style (%style-descriptor frame))))
  (and style (default-foreground style)))

(defmethod default-foreground-setter
    ((fg (false-or <ink>)) (frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (fg (false-or <ink>))))
  (let ((style (or (%style-descriptor frame)
              (progn
                  (let ((style (make <style-descriptor>))))
                  (setf (%style-descriptor frame) style)
                  style)))))
  (setf (default-foreground style) fg)
  fg)

(defmethod default-background
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (fg (false-or <ink>))))
  (let ((style (%style-descriptor frame))))
  (and style (default-background style)))

(defmethod default-background-setter
    ((bg (false-or <ink>)) (frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (bg (false-or <ink>))))
  (let ((style (or (%style-descriptor frame)
              (progn
                  (let ((style (make <style-descriptor>))))
                  (setf (%style-descriptor frame) style)
                  style)))))
  (setf (default-background style) bg)
  bg)

(defmethod default-text-style
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (ts (false-or <text-style>))))
  (let ((style (%style-descriptor frame))))
  (and style (default-text-style style)))

(defmethod default-text-style-setter
    ((ts (false-or <text-style>)) (frame <basic-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (ts (false-or <text-style>))))
  (let ((style (or (%style-descriptor frame)
              (progn
                  (let ((style (make <style-descriptor>))))
                  (setf (%style-descriptor frame) style)
                  style)))))
  (setf (default-text-style style) ts)
  ts)


;/ Accelerators

; The idea here is to allow the accelerators to be set explicitly,
; or computed from the all the gadgets in the frame
(defmethod frame-accelerators
    ((frame <basic-frame>)) (declare (dylan-results (accelerators <sequence>)))
  (or (%accelerators frame)
  (progn
      (let ((top-sheet (top-level-sheet frame))))
      (let ((framem (frame-manager frame))))
      (cond (top-sheet
        (local (local-method do-accelerators ((function <function>))
                (do-sheet-tree (lambda (sheet)
                                (when (instance? sheet <accelerator-mixin>)
                                  (let ((accelerator (defaulted-gadget-accelerator framem sheet))))
                                  (when accelerator
                                    (function sheet accelerator)))) top-sheet)))
        (let ((n 0)) (declare (dylan-type n <integer>)))
        (do-accelerators (lambda (gadget accelerator)
                          (ignore gadget accelerator)
                          (inc! n)))
        (let ((accelerators (make <vector> :size n))) (declare (dylan-type accelerators <simple-object-vector>)))
        (let ((i 0)) (declare (dylan-type i <integer>)))
        (do-accelerators (lambda (gadget accelerator)
                          (setf (aref accelerators i) (vector gadget accelerator))
                          (inc! i)))
        (setf (%accelerators frame) accelerators))
      (t
        (vector))))))

(defmethod frame-accelerators-setter
    ((accelerators (false-or <sequence>)) (frame <basic-frame>))
 (declare (dylan-results (accelerators (false-or <sequence>))))
  (note-accelerators-changed (frame-manager frame) frame)
  (setf (%accelerators frame) accelerators))

(defmethod note-accelerators-changed
    ((framem <frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  nil)


;/ Frame geometry

; If the frame has not been layed out yet, return the default geometry,
; otherwise return the live value from the top level sheet
(defmethod frame-position
    ((frame <basic-frame>))
 (declare (dylan-results (x (false-or <integer>)) (y (false-or <integer>))))
  (let ((top-sheet (top-level-sheet frame))))
  (let ((container-region (%container-region frame))))
  (dylan-case
    container-region =>
      (box-position container-region)
    (and top-sheet (sheet-layed-out? top-sheet)) =>
      (sheet-position top-sheet)
    otherwise =>
      (let ((geometry (frame-geometry frame))))
      (values (aref geometry 0) (aref geometry 1))))

; Always update the geometry hint.  If the frame has a top level sheet,
; update it as well.
(defmethod set-frame-position
    ((frame <basic-frame>) (x <integer>) (y <integer>)
     &key (constrain? t)) (declare (dylan-results))
  (multiple-value-bind (x y) (cond (constrain? (constrained-frame-position frame x y))
      (t (values x y))))
  (let ((top-sheet (top-level-sheet frame))))
  (let ((geometry (frame-geometry frame))))
  (setf (aref geometry 0) x)
  (setf (aref geometry 1) y)
  (when (and top-sheet (sheet-layed-out? top-sheet))
    (set-sheet-position top-sheet x y)))

(defmethod constrained-frame-position
    ((frame <frame>) (x <integer>) (y <integer>))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((_display (display frame))))
  (cond (_display
    (multiple-value-bind (width height) (frame-size frame))
    (multiple-value-bind (dright dbottom) (box-size _display))
    (let ((width (or width $default-sheet-size))) (declare (dylan-type width <integer>)))
    (let ((height (or height $default-sheet-size))) (declare (dylan-type height <integer>)))
    (let ((left x)) (declare (dylan-type left <integer>)))
    (let ((top y)) (declare (dylan-type top <integer>)))
    (let ((right (+ left width))) (declare (dylan-type right <integer>)))
    (let ((bottom (+ top height))) (declare (dylan-type bottom <integer>)))
    (when (> right dright)
      (setf left (- dright width)))
    (when (> bottom dbottom)
      (setf top (- dbottom height)))
    (values (max 0 left) (max 0 top)))
  (t
    (values x y))))

(defmethod frame-size
    ((frame <basic-frame>))
 (declare (dylan-results (width (false-or <integer>)) (height (false-or <integer>))))
  (let ((top-sheet (top-level-sheet frame))))
  (let ((container-region (%container-region frame))))
  (dylan-case
    container-region =>
      (box-size container-region)
    (and top-sheet (sheet-layed-out? top-sheet)) =>
      (sheet-size top-sheet)
    otherwise =>
      (let ((geometry (frame-geometry frame))))
      (values (aref geometry 2) (aref geometry 3))))

(defmethod set-frame-size
    ((frame <basic-frame>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (let ((geometry (frame-geometry frame))))
  (setf (aref geometry 2) width)
  (setf (aref geometry 3) height)
  (when (and top-sheet (sheet-layed-out? top-sheet))
    (set-sheet-size top-sheet width height)))


;/ Input focus

(defmethod frame-input-focus
    ((frame <simple-frame>)) (declare (dylan-results (sheet (false-or <sheet>))))
  (%input-focus frame))

(defmethod frame-input-focus-setter
    ((new (false-or <sheet>)) (frame <basic-frame>))
 (declare (dylan-results (new (false-or <sheet>))))
  (let ((old (%input-focus frame))))
  (when (not (eq new old))
    (let ((_port (port frame))))
    (setf (%input-focus frame) new)
    (cond ((eq (port-input-focus _port) old)
      (setf (port-input-focus _port) new)))
    (when (frame-mapped? frame)
      (distribute-event _port
                       (make <frame-input-focus-changed-event>
                            :frame frame
                            :old-focus old
                            :new-focus new))))
  new)


;/ Pointer cursors

(defmethod frame-cursor-override-setter
    ((new (false-or <cursor>)) (frame <basic-frame>))
 (declare (dylan-results (new (false-or <cursor>))))
  (let ((old (frame-cursor-override frame))))
  (when (not (eq new old))
    (setf (%cursor-override frame) new)
    (let ((_port (port frame))))
    (cond (_port
      (let ((pointer (port-pointer _port))))
      (update-pointer-cursor pointer :frame frame))))
  new)

(define-macro with-background-cursor
  (dylan-brace (with-background-cursor ? frame:expression ? cursor:expression ? : body))
    => (dylan-brace (progn
           (let ((body (lambda () ? body))))
           (do-with-background-cursor ? frame ? cursor body)))
  (dylan-brace (with-background-cursor ? frame:expression ? : body))
    => (dylan-brace (progn
           (let ((body (lambda () ? body))))
           (do-with-background-cursor ? frame :|starting| body))))

(defmethod do-with-background-cursor
    ((sheet <sheet>) cursor (continuation <function>)) (declare (dylan-results &rest values))
  (let ((frame (sheet-frame sheet))))
  (cond (frame
    (do-with-background-cursor frame cursor continuation))
  (t
    (continuation))                ; sheet is not grafted
  ))

(defmethod do-with-background-cursor
    ((frame <frame>) cursor (continuation <function>)) (declare (dylan-results &rest values))
  (block
    (call-in-frame frame
                  note-background-operation-started frame :cursor cursor)
    (continuation)
  (dylan-cleanup
    (call-in-frame frame note-background-operation-finished frame))))

(defmethod note-background-operation-started
    ((frame <frame>) &key (cursor :|starting|)) (declare (dylan-results))
  (inc! (frame-background-operations frame))
  (setf (frame-cursor-override frame) cursor))

(defmethod note-background-operation-finished
    ((frame <frame>)) (declare (dylan-results))
  (let ((operations (dec! (frame-background-operations frame)))))
  (when (zero? operations)
    (setf (frame-cursor-override frame) nil)))


;/ Command table handling

(defmethod frame-command-table
    ((frame <simple-frame>)) (declare (dylan-results (command-table (false-or <command-table>))))
  (%command-table frame))

(defmethod frame-command-table-setter
    ((command-table (false-or <command-table>)) (frame <simple-frame>))
 (declare (dylan-results (command-table (false-or <command-table>))))
  (setf (%command-table ;---*** How does this interact with command loops?
  ;---*** What if there was an explicit <menu> given as the menu bar?
  frame) command-table)
  (let ((framem (frame-manager frame))))
  (when framem
    (note-command-table-changed framem frame))
  command-table)

(defmethod note-command-table-changed
    ((framem <frame-manager>) (frame <simple-frame>)) (declare (dylan-results))
  (let ((menu-bar (frame-menu-bar frame))))
  (when menu-bar
    (let ((command-table (frame-command-table frame))))
    (let ((menus (make-menus-from-command-table command-table frame framem))))
    (let ((old-menus (sheet-children menu-bar))))
    (setf (sheet-children menu-bar) menus)
    (do destroy-sheet old-menus)))

(defmethod handle-id-activation
    ((frame <frame>) id) (declare (dylan-results (handled? <boolean>)))
  (let ((command-table (frame-command-table frame))))
  (when command-table
    (block return
      (do-command-table-menu-items
        (lambda (decorator command-table)
           (ignore command-table)
           (when (equal (decorator-resource-id decorator) id)
             (let ((object (decorator-object decorator))))
             (let ((type (decorator-type decorator))))
             (dylan-select type
               <function> , <command> =>
                 (distribute-command-event frame object)
                 (return t)
               otherwise =>
                 nil)))
         command-table
         :do-inherited? t))))


;/ Menu bar handling

; Back-ends specialize this to install sensible mnemonics for
; the particular platform (e.g. 'x' for 'Exit' in MS Windows)
(defgeneric install-frame-mnemonics ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=>)

(defmethod frame-menu-bar
    ((frame <simple-frame>)) (declare (dylan-results (menu-bar (false-or <menu-bar>))))
  (%menu-bar frame))

(defmethod frame-menu-bar-setter
    ((menu-bar (false-or <menu-bar>)) (frame <simple-frame>))
 (declare (dylan-results (menu-bar (false-or <menu-bar>))))
  (unless (equal menu-bar (frame-menu-bar frame))
    (setf (%menu-bar frame) menu-bar)
    (let ((framem (frame-manager frame))))
    (and framem (update-frame-wrapper framem frame)))
  menu-bar)


(defmethod frame-tool-bar
    ((frame <simple-frame>)) (declare (dylan-results (tool-bar (false-or <tool-bar>))))
  (%tool-bar frame))

(defmethod frame-tool-bar-setter
    ((tool-bar (false-or <tool-bar>)) (frame <simple-frame>))
 (declare (dylan-results (tool-bar (false-or <tool-bar>))))
  (unless (equal tool-bar (frame-tool-bar frame))
    (setf (%tool-bar frame) tool-bar)
    (let ((framem (frame-manager frame))))
    (and framem (update-frame-wrapper framem frame)))
  tool-bar)


(defmethod frame-status-bar
    ((frame <simple-frame>)) (declare (dylan-results (status-bar (false-or <status-bar>))))
  (%status-bar frame))

(defmethod frame-status-bar-setter
    ((status-bar (false-or <status-bar>)) (frame <simple-frame>))
 (declare (dylan-results (status-bar (false-or <status-bar>))))
  (unless (equal status-bar (frame-status-bar frame))
    (setf (%status-bar frame) status-bar)
    (let ((framem (frame-manager frame))))
    (update-frame-wrapper framem frame))
  status-bar)


; A little more support for OLE, which has a simplistic notion of status bars
(defmethod frame-status-message
    ((frame <simple-frame>)) (declare (dylan-results (message (false-or <string>))))
  (let ((status-bar (frame-status-bar frame))))
  (when status-bar
    (gadget-label status-bar)))

(defmethod frame-status-message-setter
    ((message (false-or <string>)) (frame <simple-frame>))
 (declare (dylan-results (message (false-or <string>))))
  (let ((status-bar (frame-status-bar frame))))
  (when status-bar
    (setf (gadget-label status-bar) message))
  message)


;/ Popup menu handling

(defmethod note-menu-attached
    ((frame <basic-frame>) (menu <menu>)) (declare (dylan-results))
  (next-method)
  (add! (frame-owned-menus frame) menu))

(defmethod note-menu-detached
    ((frame <basic-frame>) (menu <menu>)) (declare (dylan-results))
  (next-method)
  (remove! (frame-owned-menus frame) menu))


;/ Frame initialization

(defmethod initialize
    ((frame <basic-frame>)
     &key :frame-manager framem (parent $unsupplied)
          (state :|detached|) (mode :|modeless|)
          (enabled? t) (iconified? nil) (maximized? nil)
          (fixed-width? nil) (fixed-height? nil) (resizable? t)
          (always-on-top? nil)
               (alt-key-is-meta? nil) (allow-control-alt? $unsupplied)
          x y width height (disabled-commands (vector))
          foreground background text-style
          (dialog-for $unsupplied) (save-under? nil)
          (minimize-box? t) (maximize-box? t)
          (center? nil) (keyboard-interrupt? t))
  (next-method)
  ; Initialize the event handler very early
  (unless (event-handler frame)
    (setf (event-handler frame) frame))
  (let ((state (dylan-select state
        :|detached| => %frame_detached
        :|unmapped| => %frame_unmapped
        :|mapped| => %frame_mapped
        :|destroyed| => %frame_destroyed))) (declare (dylan-type state <integer>)))
  (let ((mode (dylan-select mode
        :|modeless| => %frame_modeless
        :|modal| => %frame_modal
        :|system-modal| => %frame_system_modal))) (declare (dylan-type mode <integer>)))
  (let ((fixed-width? (cond (resizable? fixed-width?) (t t)))))
  (let ((fixed-height? (cond (resizable? fixed-height?) (t t)))))
  (let ((allow-control-alt? (cond ((supplied? allow-control-alt?) allow-control-alt?) (t alt-key-is-meta?)))))
  (setf (frame-flags frame)
    (logior state mode
              (cond (enabled? %frame_enabled) (t 0))
              (cond (iconified? %frame_iconified) (t 0))
              (cond (maximized? %frame_maximized) (t 0))
              (cond (fixed-width? %frame_fixed_width) (t 0))
              (cond (fixed-height? %frame_fixed_height) (t 0))
              (cond (always-on-top? %frame_on_top) (t 0))
              (cond (alt-key-is-meta? %frame_alt_is_meta) (t 0))
              (cond (allow-control-alt? %frame_allow_control_alt) (t 0))
              (cond (save-under? %frame_save_under) (t 0))
              (cond (minimize-box? %frame_minimize_box) (t 0))
              (cond (maximize-box? %frame_maximize_box) (t 0))
              (cond (center? %frame_centered) (t 0))
              (cond (keyboard-interrupt? %keyboard_interrupt) (t 0))))
  (when (or (or foreground background) text-style)
    (setf (%style-descriptor frame)
      (make <style-descriptor>
              :foreground foreground
              :background background
              :text-style text-style)))
  ; Save various other frame properties
  (let ((properties (frame-properties frame))) (declare (dylan-type properties <stretchy-object-vector>)))
  (when (supplied? dialog-for)
    (put-property! properties :dialog-for dialog-for))
  ; Save the requested geometry
  (let ((geometry (frame-geometry frame))))
  (setf (aref geometry 0) x)
  (setf (aref geometry 1) y)
  (setf (aref geometry 2) width)
  (setf (aref geometry 3) height)
  ; Initially disable some commands
  (let ((table (frame-disabled-commands frame))) (declare (dylan-type table <object-table>)))
  (loop for command in disabled-commands do
    (setf (gethash table command) t))
  ; The frame doesn't get attached and mapped until 'start-frame',
  ; but we still want to figure out where to attach the frame for later
  (let ((parent-supplied? (supplied? parent))))
  (let ((parent (cond (parent-supplied? parent) (t framem)))))
  (let ((framem (dylan-select parent by instance?
        (singleton nil) =>
          (unless parent-supplied?
            (or (current-frame-manager) (find-frame-manager)))
        <frame-manager> => parent
        <frame> => (frame-manager parent)
        <port> => (find-frame-manager :port parent)
        <display> => (find-frame-manager :port (port parent))
        <sheet> => (frame-manager (sheet-frame parent))))))
  (setf (frame-manager frame) framem)
  ; Now initialize the event queue
  (unless (frame-event-queue frame)
    (let ((owner (frame-owner frame))))
    (setf (frame-event-queue frame)
      (cond ((and owner (not (frame-needs-event-queue? framem frame)))
           (frame-event-queue owner))
         (t
           (make-event-queue framem frame))))))

; Will return either <top-level-sheet> or <top-level-stream>
(defmethod frame-top-level-sheet-class
    ((frame <basic-frame>) &key) (declare (dylan-results (class <class>)))
  <top-level-sheet>)


;/ Creating frames

; Create a frame of the specified type if one does not already exist,
; and then run it, possibly in its own thread.  If one already exists,
; just select it.
(defmethod find-frame
    (frame-class &rest initargs
     &key (create? t) (activate? t) (own-thread? t)
          :port _port :frame-manager framem (test identity)
          (z-order (one-of :|top-down| :|bottom-up|) :|top-down|)
     &allow-other-keys)
 (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (let ((frame (unless (eq create? :|force|)
        (block return
          (do-frames (lambda (frame)
                      (when (and (instance? frame frame-class) (test frame))
                        (return frame)))
                    ; Restrict the search if these are supplied
                    :port _port :frame-manager framem :z-order z-order))))))
  (when (and create? (not frame))
    (with-keywords-removed
        (equal initargs initargs)
         (vector :create? :activate? :own-thread? :port :frame-manager :z-order)
      (dylan-case
        framem => nil
        _port =>
          (setf framem (find-frame-manager :port _port))
        otherwise =>
          (setf framem (find-frame-manager)))
      (setf frame (apply make frame-class :frame-manager framem initargs))))
  (when (and frame activate?)
    (dylan-case
      (frame-thread frame) =>
        (raise-frame frame :activate? t)
      own-thread? =>
        (make <thread>
             :function (lambda () (start-frame frame))
             :name (or (frame-title frame) "Unnamed frame"))
      otherwise =>
        (start-frame frame)))
  frame)


;/ Attaching and detaching frames

; Attach the frame to a frame manager
(defmethod attach-frame
    ((framem <frame-manager>) (frame <basic-frame>)) (declare (dylan-results (frame <frame>)))
  (assert (not (eq (frame-state frame) :|destroyed|))
         "You cannot attach frame %= because it has been destroyed" frame)
  (assert (eq (frame-state frame) :|detached|)
         "There is already a frame manager for %=" frame)
  (setf (frame-manager frame) framem)
  (dynamic-bind (equal *current-frame* frame)
    (let ((panes (generate-panes framem frame))))
    ; If there's a command table, install it now
    (let ((command-table (frame-command-table frame))))
    (when command-table
      (let ((menu-bar (frame-menu-bar frame))))
      (cond (menu-bar
        (unless (sheet-resource-id menu-bar)
          (error "You can't supply both a menu bar and a command table for %="
                frame)))
      (t
        (setf (frame-menu-bar frame) (make-command-menu-bar framem frame)))))
    ; Note that we always generate a frame wrapper, even when there are no
    ; panes in the layout.  This means, for example, that we can get a frame
    ; that has only a menu-bar.
    ;--- Do we really want to do this?  Of course, 'frame-wrapper' is free
    ;--- to return #f if it really wants a frame with no UI component...
    (let ((layout (frame-wrapper framem frame panes))))
    (when layout
      ;---*** How do we specify a different display than the default
      ;---*** one for the port?
      (let ((top-sheet (attach-sheet (find-display :port (port frame)) layout
                       :sheet-class (frame-top-level-sheet-class frame)
                       :fixed-width? (frame-fixed-width? frame)
                       :fixed-height? (frame-fixed-height? frame)
                       :frame-manager framem :frame frame
                       :event-queue (frame-event-queue frame)
                       :container (%container frame)
                       :container-region (%container-region frame)
                       :foreground (default-foreground frame)
                       :background (default-background frame)
                       :text-style (default-text-style frame)
                       :resource-id (frame-resource-id frame)))))
      (setf (top-level-sheet frame) top-sheet)))
  (setf (frame-state frame) :|unmapped|)
  (let ((owner (frame-owner frame))))
  (and owner (add! (frame-owned-frames owner) frame))
  (add! (frame-manager-frames framem) frame)
  (funcall ; This uses 'handle-event' rather than 'distribute-event' because
  ; the user needs to see this before the event loop starts, since by
  ; that time everything has already happened (mapping etc).
  handle-event (event-handler frame)
               (make <frame-created-event> :frame frame))
  frame)

; Detach the frame from its frame manager
(defmethod detach-frame
    ((framem <frame-manager>) (frame <basic-frame>)) (declare (dylan-results (frame <frame>)))
  (unless (eq (frame-state frame) :|destroyed|)
    (assert (eq (frame-manager frame) framem)
           "The frame %= does not belong to this frame manager" frame)
    (dylan-select frame-state (frame)
      :|mapped| =>
        (setf (frame-mapped? frame) nil)
      otherwise => nil)
    ; Detach the frame's top-level sheet from the display
    (let ((top-sheet (top-level-sheet frame))))
    (when top-sheet
      ; Update the frame's geometry
      (let ((geometry (frame-geometry frame))))
      (multiple-value-bind (x y) (sheet-position top-sheet))
      (multiple-value-bind (width height) (sheet-size top-sheet))
      (setf (aref geometry 0) x)
      (setf (aref geometry 1) y)
      (setf (aref geometry 2) width)
      (setf (aref geometry 3) height)
      (let ((_display (display top-sheet))))
      (when _display
        (detach-sheet _display top-sheet)))
    (setf (top-level-sheet frame) nil)
    ; If there are any menus still attached, detach them, too
    (let ((owned-menus (frame-owned-menus frame))))
    (loop for menu in owned-menus do
      ;--- Can we make 'detach-sheet' remove the owned menu?
      (let ((_display (display menu))))
      (when _display
        (detach-sheet _display menu)))
    (setf (size owned-menus) 0)
    (setf (funcall ; Now detach the frame from the frame manager
    frame-state frame) :|detached|)
    (let ((owner (frame-owner frame))))
    (and owner (remove! (frame-owned-frames owner) frame))
    (remove! (frame-manager-frames framem) frame))
  frame)

; The default wrapper does nothing -- it just returns the user-generated
; "top level" sheet...
(defmethod frame-wrapper
    ((framem <frame-manager>) (frame <frame>) (sheet (false-or <sheet>)))
 (declare (dylan-results (wrapper (false-or <sheet>))))
  sheet)


;/ Frame-defining macrology

(define-macro frame-definer
  (dylan-brace define ? modifiers:* frame ? : (name ? superclasses:*) ? slots:* end)
    => (dylan-brace define ? modifiers frame-class ? (name ? superclasses) ? slots end
         define frame-panes ? (name ? superclasses) ? slots end
         define frame-gadget-bars ? (name ? superclasses) ? slots end
         define frame-layout ? (name ? superclasses) ? slots end))

(define-macro frame-class-definer
  (dylan-brace define ? modifiers:* frame-class ? : (name ? superclasses:*) ? slots:* end)
    => (dylan-brace define ? modifiers class ? (name ? superclasses) ? slots end)
 :slots
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? slot:* ...) => (dylan-brace ? slot ...)
 :slot
  (dylan-brace ? modifiers:* pane ? : (name ? frame:variable) ? : body)
    => (dylan-brace ? modifiers slot ? name ## "-pane" :: (equal (false-or <abstract-sheet>) nil))
  (dylan-brace ? modifiers:* resource ? : name :: ? (equal type:name ?) resource-id:expression)
    => (dylan-brace ? modifiers slot ? name ## "-pane" :: (equal (false-or <abstract-sheet>) nil))
  ; The next seven feel like the 'exception' clause in 'block', in that
  ; they take an argument (the frame) and a body, but no 'end'
  (dylan-brace (layout ? frame:variable) ? : body) => (dylan-brace)                ; uses %layout slot
  (dylan-brace (menu-bar ? frame:variable) ? : body) => (dylan-brace)                ; uses %menu-bar slot
  (dylan-brace (tool-bar ? frame:variable) ? : body) => (dylan-brace)                ; uses %tool-bar slot
  (dylan-brace (status-bar ? frame:variable) ? : body) => (dylan-brace)        ; uses %status-bar slot
  (dylan-brace (command-table ? frame:variable) ? : body) => (dylan-brace)        ; uses %command-table slot
  (dylan-brace (input-focus ? frame:variable) ? : body) => (dylan-brace)        ; uses %input-focus slot
  (dylan-brace (pages ? frame:variable) ? : body) => (dylan-brace)                ; uses %pages slot
  ; Catch 'slot', 'keyword', and so forth
  (dylan-brace ? other:*) => (dylan-brace ? other))

(define-macro frame-panes-definer
  (dylan-brace define frame-panes ? (class:name ? superclasses:*) end)
    => (dylan-brace)
  (dylan-brace define frame-panes ? (class:name ? superclasses:*)
      pane ? : (name ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method ? (name) (values ? frame :: ? class) (=> pane :: <sheet>)
           (let ((_framem (frame-manager ? frame))))
           ? (? frame) name ## (or "-pane"
           (values ? (? frame) name ## (setf "-pane"
                (with-frame-manager _framem
                     ? body))))) name
         define frame-panes ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-panes ? (class:name ? superclasses:*)
      resource ? : name :: ? (equal type:name ?) resource-id:expression ? more-slots:*
    end)
    => (dylan-brace define (local-method ? (name) (values _frame :: ? class) (=> pane :: <sheet>)
           (let ((_framem (frame-manager _frame))))
           (? _frame) name ## (or "-pane"
           (values (? _frame) name ## (setf "-pane"
                (with-frame-manager _framem
                     (make ? type :resource-id ? resource-id)))))) name
         define frame-panes ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-panes ? (class:name ? superclasses:*)
      ? non-pane-slot:* ? more-slots:*
    end)
    => (dylan-brace define frame-panes ? (class ? superclasses) ? more-slots end))

(define-macro frame-gadget-bars-definer
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*) end)
    => (dylan-brace)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      (layout ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method frame-layout
             (? (frame ?) class) (declare (dylan-results (sheet (false-or <sheet>))))
           (let ((framem (frame-manager ? frame))))
           ? (or (%layout frame)
           (values ? (setf (%layout frame)
                (with-frame-manager framem
                     ? body)))))
         define frame-gadget-bars ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      (menu-bar ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method frame-menu-bar
             (? (frame ?) class) (declare (dylan-results (sheet (false-or <menu-bar>))))
           (let ((framem (frame-manager ? frame))))
           ? (or (%menu-bar frame)
           (values ? (setf (%menu-bar frame)
                (with-frame-manager framem
                     ? body)))))
         define frame-gadget-bars ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      (tool-bar ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method frame-tool-bar
             (? (frame ?) class) (declare (dylan-results (sheet (false-or <tool-bar>))))
           (let ((framem (frame-manager ? frame))))
           ? (or (%tool-bar frame)
           (values ? (setf (%tool-bar frame)
                (with-frame-manager framem
                     ? body)))))
         define frame-gadget-bars ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      (status-bar ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method frame-status-bar
             (? (frame ?) class) (declare (dylan-results (sheet (false-or <status-bar>))))
           (let ((framem (frame-manager ? frame))))
           ? (or (%status-bar frame)
           (values ? (setf (%status-bar frame)
                (with-frame-manager framem
                     ? body)))))
         define frame-gadget-bars ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      (command-table ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method frame-command-table
             (? (frame ?) class) (declare (dylan-results (command-table (false-or <command-table>))))
           ? (or (%command-table frame)
           (values ? (setf (%command-table frame)
                (progn
                     ? body)))))
         define frame-gadget-bars ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      (input-focus ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method frame-input-focus
             (? (frame ?) class) (declare (dylan-results (sheet (false-or <sheet>))))
           ? (or (%input-focus frame)
           (values ? (setf (%input-focus frame)
                (progn
                     ? body)))))
         define frame-gadget-bars ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      (pages ? frame:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method dialog-pages
             (? (frame ?) class) (declare (dylan-results (pages <sequence>)))
           (let ((framem (frame-manager ? frame))))
           ? (or (%pages frame)
           (values ? (setf (%pages frame)
                (with-frame-manager framem
                     ? body)))))
         define frame-gadget-bars ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-gadget-bars ? (class:name ? superclasses:*)
      ? non-bar-slot:* ? more-slots:*
    end)
    => (dylan-brace define frame-gadget-bars ? (class ? superclasses) ? more-slots end))

(define-macro frame-layout-definer
  (dylan-brace define frame-layout ? (class:name ? superclasses:*) end)
    => (dylan-brace)
  (dylan-brace define frame-layout ? (class:name ? superclasses:*)
      resource ? : name :: ? (equal type:name ?) resource-id:expression ? more-slots:*
    end)
    => (dylan-brace ;---*** How do we now get this pane into a pinboard layout?
         define frame-layout ? (class ? superclasses) ? more-slots end)
  (dylan-brace define frame-layout ? (class:name ? superclasses:*)
      ? non-resource-slot:* ? more-slots:*
    end)
    => (dylan-brace define frame-layout ? (class ? superclasses) ? more-slots end))


(defgeneric generate-panes
    ((framem <abstract-frame-manager>) (frame <abstract-frame>)) (declare (dylan-modifiers open)))
 (=> panes :: (false-or <sheet>))

; Note that this assumes that 'current-frame()' will return the right thing...
(defmethod generate-panes
    ((framem <frame-manager>) (frame <simple-frame>)) (declare (dylan-results (panes (false-or <sheet>))))
  (frame-layout frame))


;/ Frame titles and icons

(defmethod frame-title-setter
    ((title (false-or <string>)) (frame <basic-frame>)) (declare (dylan-results (title (false-or <string>))))
  (setf (%title frame) title)
  (let ((framem (frame-manager frame))))
  (when framem
    (note-frame-title-changed framem frame))
  title)

(defmethod note-frame-title-changed
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)


(defmethod frame-icon-setter
    ((icon (false-or <image>)) (frame <basic-frame>)) (declare (dylan-results (icon (false-or <image>))))
  (setf (%icon frame) icon)
  (let ((framem (frame-manager frame))))
  (when framem
    (note-icon-changed framem frame))
  icon)

(defmethod note-icon-changed
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  nil)


;/ Layout

(defmethod layout-frame
    ((frame <basic-frame>) &key width height) (declare (dylan-results))
  (dynamic-bind (equal *current-frame* frame)
    (let ((top-sheet (top-level-sheet frame))))
    (when top-sheet
      (multiple-value-bind (new-width new-height) (frame-top-level-sheet-size (frame-manager frame) frame width height))
      (when (and (or (and width (not (equal new-width width))) height) (not (equal new-height height)))
        (warn "Frame %= rejected size %dX%d, using %dX%d instead"
             frame width height new-width new-height))
      ; Setting the top level sheets edges will call 'allocate-space'.
      ;--- Don't bother with this if the size didn't change?
      ;--- Really 'set-sheet-size' should handle this kludge
      (let ((mirror (sheet-direct-mirror top-sheet))))
      (cond (mirror
        (multiple-value-bind (x y right bottom) (mirror-edges (port frame) top-sheet mirror))
        (ignore right bottom)
        (funcall ; Do this instead of just 'set-sheet-size' to ensure that the
        ; frame does not get moved by a window manager to (0,0)
        set-sheet-edges top-sheet x y (+ x new-width) (+ y new-height)))
      (t
        (set-sheet-size top-sheet new-width new-height))))))


(defmethod frame-layout ((frame <simple-frame>)) (declare (dylan-results (layout (false-or <sheet>))))
  (%layout frame))

(defmethod frame-layout-setter
    ((layout (false-or <sheet>)) (frame <simple-frame>))
 (declare (dylan-results (layout (false-or <sheet>))))
  (let ((old-layout (frame-layout frame))))
  (unless (eq layout old-layout)
    (dynamic-bind (equal *old-layout* old-layout)
      (setf (%layout frame) layout)
      (when old-layout
        (setf (sheet-mapped? old-layout) nil))
      (let ((framem (frame-manager frame))))
      (and framem (update-frame-layout framem frame))))
  layout)


(defmethod frame-top-level-sheet-size
    ((framem <frame-manager>) (frame <basic-frame>)
     (width (false-or <integer>)) (height (false-or <integer>)))
 (declare (dylan-results width height))
  (let ((top-sheet (top-level-sheet frame))))
  (let ((resizable (frame-resizable? frame))))
  (when top-sheet
    (invalidate-space-requirements top-sheet)
    ; Don't let the frame get bigger than the whole screen
    (multiple-value-bind (gwidth gheight) (box-size (display frame)))
    (when width
      (min! width gwidth))
    (when height
      (min! height gheight))
    (when (or (or (not width) (not height)) resizable)
      (let ((space-req (compose-space top-sheet :width width :height height))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components top-sheet space-req))
      (ignore w- w+ h- h+)
      (when (or (not width) resizable) (setf width w))
      (when (or (not height) resizable) (setf height h))))
  (values width height))


;/ Default button handling

(defmethod frame-default-button-setter
    ((new-button (false-or <button>)) (frame <basic-frame>))
 (declare (dylan-results (new-button (false-or <button>))))
  (let ((old-button (frame-default-button frame))))
  (setf (%default-button frame) new-button)
  (when old-button (setf (gadget-default? old-button) nil))
  (when new-button (setf (gadget-default? new-button) t))
  new-button)


;/ Mapping and unmapping

(defmethod frame-mapped?
    ((frame <basic-frame>)) (declare (dylan-results (mapped? <boolean>)))
  (eq (frame-state frame) :|mapped|))

(defmethod frame-mapped?-setter
    ((mapped? <boolean>) (frame <basic-frame>)) (declare (dylan-results (mapped? <boolean>)))
  (cond (mapped?
    (map-frame frame))
  (t
    (unmap-frame frame)))
  mapped?)


(defmethod map-frame ((frame <basic-frame>)) (declare (dylan-results))
  (assert (not (eq (frame-state frame) :|destroyed|))
         "You cannot map frame %= because it has been destroyed" frame)
  (dylan-select frame-state (frame)
    :|mapped| =>
      nil
    :|detached| =>
      (attach-frame (frame-manager frame) frame)
      (let ((top-sheet (top-level-sheet frame))))
      (when top-sheet
        (let ((geometry (frame-geometry frame))))
        (let ((x (aref geometry 0))))
        (let ((y (aref geometry 1))))
        (let ((width (aref geometry 2))))
        (let ((height (aref geometry 3))))
        (layout-frame frame :width width :height height)
        (funcall ; This uses 'handle-event' rather than 'distribute-event' because
        ; the user needs to see this before the event loop starts
        handle-event (event-handler frame)
                     (make <frame-layed-out-event> :frame frame))
        ; Position the frame on the screen
        (dylan-case
          (frame-centered? frame) =>
            (multiple-value-bind (width height) (frame-size frame))
            (multiple-value-bind (screen-width screen-height) (sheet-size (display frame)))
            (let ((x (max (floor/ (- screen-width width) 2) 0))))
            (let ((y (max (floor/ (- screen-height height) 2) 0))))
            (set-frame-position frame x y)
          (and x y) =>
            (set-frame-position frame x y)
          otherwise => nil))
      (map-frame frame)
    :|unmapped| =>
      (setf (frame-state frame) :|mapped|)
      (note-frame-mapped (frame-manager frame) frame)))

(defmethod note-frame-mapped
    ((framem <frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  (update-frame-settings framem frame)
  (let ((top-sheet (top-level-sheet frame))))
  ;--- Perhaps we want to resize the top level sheet if there is one
  (when top-sheet
    (setf (sheet-mapped? top-sheet) t))
  (distribute-event (port frame)
                   (make <frame-mapped-event> :frame frame)))


(defmethod unmap-frame ((frame <basic-frame>)) (declare (dylan-results))
  (unless (eq (frame-state frame) :|destroyed|)
    (dylan-select frame-state (frame)
      :|detached| , :|unmapped| =>
        ; Nothing to do
        nil
      :|mapped| =>
        (setf (frame-state frame) :|unmapped|)
        (note-frame-unmapped (frame-manager frame) frame)
        (funcall ; 'force-display' to ensure that the frame disappears immediately
        force-display frame)
        (let ((_port (port frame))))
        (funcall ; Distribute an exit event from the top level sheet so that none
        ; of the frame's sheets appear in the port's trace stack
        distribute-event _port (make <pointer-exit-event>
                                     :sheet (top-level-sheet frame)
                                     :x -1 :y -1
                                     :modifier-state (port-modifier-state _port)
                                     :pointer (port-pointer _port)))
        (distribute-event _port (make <frame-unmapped-event>
                                     :frame frame)))))

(defmethod note-frame-unmapped
    ((framem <frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet                        (setf (funcall ; might be a pane-less frame
    sheet-mapped? top-sheet) nil)))


; This is "sideways" because it is a forward reference from DUIM-Sheets.
(defmethod destroy-frame ((frame <frame>)) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (unless (eq (frame-state frame) :|destroyed|)
    (when (frame-mapped? frame)
      (setf (frame-mapped? frame) nil))
    ; NB: copy the sequence because it will get changed from under us
    (loop for owned-frame in copy-sequence (frame-owned-frames (frame)) do
      (funcall ;--- Maybe use 'exit-frame'?
      destroy-frame owned-frame))
    (let ((top-sheet (top-level-sheet frame))))
    (when (frame-manager frame)                (funcall ; just in case
      detach-frame (frame-manager frame) frame))
    (when top-sheet
      (destroy-sheet top-sheet))
    (funcall ; Note that we use 'handle-event' instead of 'distribute-event',
    ; because the event loop and event queue may well already be gone
    handle-event (event-handler frame)
                 (make <frame-destroyed-event> :frame frame))
    (setf (frame-state frame) :|destroyed|)))

(defmethod raise-frame
    ((frame <frame>) &key (activate? t)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (assert (and top-sheet (sheet-mapped? top-sheet))
         "Attempted to raise %=, which isn't mapped"
         frame)
  (raise-sheet top-sheet :activate? activate?))

(defmethod lower-frame
    ((frame <frame>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (assert (and top-sheet (sheet-mapped? top-sheet))
         "Attempted to lower %=, which isn't mapped"
         frame)
  (lower-sheet top-sheet))


(defmethod frame-occluded?
    ((frame <frame>)) (declare (dylan-results (occluded? <boolean>)))
  (let ((framem (frame-manager frame))))
  (or ; If it's not attached to a frame manager, just pretend it's occluded
  (not framem) (do-frame-occluded? framem frame)))

(defmethod do-frame-occluded?
    ((framem <frame-manager>) (frame <frame>))
 (declare (dylan-results (occluded? <boolean>)))
  nil)


(defmethod update-frame-settings
    ((framem <frame-manager>) (frame <frame>)) (declare (dylan-results))
  (ignore frame)
  nil)


; For compatibility...
(defmethod iconify-frame ((frame <frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (frame-iconified? frame) t))

(defmethod deiconify-frame ((frame <frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (frame-iconified? frame) nil))

(defmethod maximize-frame ((frame <frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (frame-maximized? frame) t))

(defmethod unmaximize-frame ((frame <frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (frame-maximized? frame) nil))


(defmethod beep ((frame <basic-frame>)) (declare (dylan-results))
  (let ((_port (port frame))))
  (and _port (beep _port)))

(defmethod force-display ((frame <basic-frame>)) (declare (dylan-results))
  (let ((_port (port frame))))
  (and _port (force-display _port)))

(defmethod synchronize-display ((frame <basic-frame>)) (declare (dylan-results))
  (let ((_port (port frame))))
  (and _port (synchronize-display _port)))


;/ Frame event distribution and queueing

(defmethod do-dispatch-event
    ((frame <basic-frame>) (event <event>)) (declare (dylan-results))
  (queue-event frame event))

(defmethod queue-event
    ((frame <basic-frame>) (event <event>)) (declare (dylan-results))
  ; Push the new event onto the tail of the event queue,
  ; or handle the event directly if there is no queue
  (let ((queue (frame-event-queue frame))))
  (cond (queue
    (event-queue-push-last queue event))
  (t
    (handle-event (event-handler frame) event))))


; Returns #t if this frame needs its very own event queue
(defmethod frame-needs-event-queue?
    ((framem <frame-manager>) (frame <frame>) &key mode)
 (declare (dylan-results (needs-event-queue? <boolean>)))
  (dylan-select mode | frame-mode (frame)
    :|modeless| =>
      ; Modeless frames get their own event queue only when they have no owner
      (not (and (frame-owner frame) (equal (port-event-processor-type (port framem)) :|n|)))
    :|modal| , :|system-modal| =>
      ; Modal frames always get their own event queue
      t))

(defmethod make-event-queue
    ((framem <frame-manager>) (frame <frame>))
 (declare (dylan-results (event-queue <event-queue>)))
  (make <event-queue>))


;/ Thread handling

; Users can use these functions to make a function call in the frame's
; thread. If calling from a different thread, it queues a function event
; onto the frame's event loop.

(defun in-frame-thread?
    ((frame <frame>)) (declare (dylan-modifiers inline)) (declare (dylan-results (in-frame-thread? <boolean>)))
  (eq (current-thread) (frame-thread frame)))

(defmethod queue-call-in-frame
    ((frame <frame>) (function <function>) &rest args) (declare (dylan-results))
  (let ((_function (lambda () (apply function args)))))
  (distribute-function-event frame _function))

(defmethod queue-apply-in-frame
    ((frame <frame>) (function <function>) arg &rest more-args) (declare (dylan-results))
  (let ((_function (lambda () (apply apply function arg more-args)))))
  (distribute-function-event frame _function))

(defmethod call-in-frame
    ((frame <frame>) (function <function>) &rest args) (declare (dylan-results))
  (cond ((in-frame-thread? frame)
    (apply function args))
  (t
    (let ((_function (lambda () (apply function args)))))
    (distribute-function-event frame _function))))

(defmethod apply-in-frame
    ((frame <frame>) (function <function>) arg &rest more-args) (declare (dylan-results))
  (cond ((in-frame-thread? frame)
    (apply apply function arg more-args))
  (t
    (let ((_function (lambda () (apply apply function arg more-args)))))
    (distribute-function-event frame _function))))


;/ Starting frames

; Realizes and displays the frame's UI, then starts the frame's event loop.
; Note that when 'start-frame' is called on modeless, owned frames, it
; will return immediately with a single value of #f
(defmethod start-frame
    ((frame <simple-frame>))
 (declare (dylan-results (status-code (false-or <integer>))))
  (assert (not (eq (frame-state frame) :|destroyed|))
         "You cannot start frame %= because it has been destroyed" frame)
  (port-start-frame (port frame) frame))

(defmethod port-start-frame
    ((_port <port>) (frame <simple-frame>))
 (declare (dylan-results (status-code (false-or <integer>))))
  (block return
    (let ((framem (frame-manager frame))))
    (dynamic-bind (equal *current-frame* frame)
      ; Map the frame now if it's not already mapped
      (unless (frame-mapped? frame)
        (setf (frame-mapped? frame) t))
      ; If we are starting an "owned" frame, we need to be careful with
      ; multiple threads -- in an "in thread" event processor, we mustn't
      ; start a new event loop since we already have one.
      (cond ((frame-needs-event-queue? framem frame :mode (frame-mode frame))
        (block
          (let ((status-code (execute-frame-top-level frame))))
          (return status-code)
        (dylan-cleanup
          (note-frame-top-level-finished frame))))
      (t
        (funcall ; Modeless, owned frame sharing a thread and event queue!
        ; Just return #f
        return nil))))))

(defmethod execute-frame-top-level
    ((frame <simple-frame>))
 (declare (dylan-results (status-code (false-or <integer>))))
  (duim-debug-message "Starting up frame %=" frame)
  (when (frame-thread frame)
    (cerror "Bludgeon ahead, assuming the risk"
           "The thread %= is already running the top-level function for frame %="
           (frame-thread frame) frame))
  (setf (frame-thread frame) (current-thread))
  (block return
    (setf (%exit-function ; Set up the exit function for use by the exit event handler
    frame) return)
    (duim-debug-message "Starting top level loop for frame %=" frame)
    (with-abort-restart-loop "Exit frame %s"
                             (or (frame-title frame) "Unnamed frame")
      (funcall ; This will return when a <frame-exited-event> comes in
      frame-top-level frame))
  (dylan-cleanup
    (duim-debug-message "Finished top level loop for frame %=" frame))))

;--- Frames really need to have a first-class "command loop" object
;---  - It implements 'read-command', 'do-execute-command', and 'redisplay'
;---  - It has notification protocols to install/deinstall menu bars, etc.
(defmethod frame-top-level
    ((frame <simple-frame>)) (declare (dylan-results &rest values))
  ; The "read-eval-print" loop for event-driven applications...
  (let ((top-sheet (top-level-sheet frame))))
  (assert top-sheet
         "The frame %= does not have a top-level sheet after it was started" frame)
  (loop while t do
    ; Get an event and then handle it.  Note that the user
    ; program is responsible for managing its own redisplay.
    (let ((event (read-event top-sheet))))
    (let ((client (event-client event))))
    (unless (instance? event <pointer-motion-event>)
      (duim-debug-message "  Handling event %= for %=" event client))
    (funcall ; Note that if a <frame-exited-event> comes in, the
    ; event handler for it will exit this loop by calling the
    ; frame.%exit-function thunk
    handle-event (event-handler client) event)))

(defmethod note-frame-top-level-finished
    ((frame <simple-frame>)) (declare (dylan-results))
  (event-queue-clear (frame-command-queue frame))
  (when (top-level-sheet frame)                ; some hackers do this themselves
    (let ((queue (sheet-event-queue (top-level-sheet frame)))))
    (when queue
      (event-queue-clear queue)))
  (setf (frame-thread frame) nil))


;/ Stopping frames

(defmethod exit-frame
    ((frame <frame>) &key (destroy? t)) (declare (dylan-results))
  (let ((_port (port frame))))
  (when _port
    (distribute-event _port (make <frame-exit-event>
                                 :frame frame
                                 :destroy-frame? destroy?))
    (let ((top-sheet (top-level-sheet frame))))
    (when top-sheet
      (generate-trigger-event _port top-sheet))))

(defmethod exit-frame
    ((sheet <sheet>) &key (destroy? t)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (exit-frame frame :destroy? destroy?))

; Intended to be specialized by users
(defmethod frame-can-exit?
    ((frame <frame>)) (declare (dylan-results (can-exit? <boolean>)))
  t)

(defmethod handle-event
    ((frame <frame>) (event <frame-exit-event>)) (declare (dylan-results))
  (when (frame-can-exit? frame)
    (do-exit-frame (frame-manager frame) frame :destroy? (event-destroy-frame? event))))

(defgeneric do-exit-frame
    ((framem <abstract-frame-manager>) (frame <abstract-frame>)
     &key status-code destroy?) (declare (dylan-modifiers open))) (=>)

(defmethod do-exit-frame
    ((framem <frame-manager>) (frame <frame>)
     &key status-code (destroy? t)) (declare (dylan-results))
  ; First get rid of the windows
  (cond (destroy?
    (funcall ; 'destroy-frame' will arrange to handle a <frame-destroyed-event>...
    destroy-frame frame))
  (t
    (setf (frame-mapped? frame) nil)))
  (funcall ; Now we can claim that the frame has exited
  ; Note that we use 'handle-event' instead of 'distribute-event',
  ; because the event loop and event queue may well already be gone
  handle-event (event-handler frame)
               (make <frame-exited-event>
                    :frame frame
                    :status-code status-code)))

(defmethod handle-event
    ((frame <frame>) (event <frame-exited-event>)) (declare (dylan-results))
  (let ((exit-function (%exit-function frame))))
  (when exit-function
    (setf (%exit-function frame) nil)
    (duim-debug-message "Shutting down event loop for frame %=" frame)
    (exit-function (event-status-code event))))


;/ Pointer documentation

(defmethod display-pointer-documentation
    ((frame <frame>) (sheet (false-or <sheet>))
     (string (false-or <string>))) (declare (dylan-results))
  (let ((framem (or (frame-manager frame) (find-frame-manager)))))
  (do-display-pointer-documentation framem frame sheet string))

(defmethod do-display-pointer-documentation
    ((framem <frame-manager>) (frame <frame>) (sheet (false-or <sheet>))
     (string (false-or <string>))) (declare (dylan-results))
  (let ((sheet (pointer-documentation-sheet framem frame sheet))))
  (when sheet
    (with-sheet-medium (equal medium sheet)
      (clear-box* medium (sheet-viewport-region sheet))
      (when string
        (draw-text medium string 0 0
                  :align-x :|left| :align-y :|top|)))))

; This method allows a frame to redirect the pointer documentation
(defmethod pointer-documentation-sheet
    ((framem <frame-manager>) (frame <frame>) (sheet (false-or <sheet>)))
 (declare (dylan-results (sheet (false-or <sheet>))))
  sheet)


#|
///---*** This all belongs in the presentation layer

define variable *pointer-documentation-interval*
    = max(truncate($internal-time-units-per-second * 0.10), 1);

define variable *last-pointer-documentation-time* = 0;

define variable *last-pointer-documentation-modifier-state* = 0;

define method document-highlighted-presentation
    (frame :: <frame>, sheet :: false-or(<sheet>),
     presentation, input-context, window, x, y) => ()
  let framem = frame-manager(frame) | find-frame-manager();
  display-presentation-documentation
    (framem, frame, sheet, presentation, input-context, window, x, y)
end method document-highlighted-presentation;

define method display-presentation-documentation
    (framem :: <frame-manager>, frame :: <frame>, sheet :: false-or(<sheet>),
     presentation, input-context, window, x, y) => ()
  ignore(input-context, x, y);
  block (return)
    let framem = frame-manager(frame) | find-frame-manager();
    when (pointer-documentation-sheet(framem, frame, sheet))
      // The documentation should never say anything if we're not over a presentation
      unless (presentation)
        display-pointer-documentation(frame, sheet, #f)
      end;
      // Cheap test to not do this work too often
      let old-modifier-state = *last-pointer-documentation-modifier-state*;
      let modifier-state = port-modifier-state(port(window));
      let last-time = *last-pointer-documentation-time*;
      let time = get-internal-real-time();
      *last-pointer-documentation-modifier-state* := modifier-state;
      when (time < last-time + *pointer-documentation-interval*
            & modifier-state = old-modifier-state)
        return(#f)
      end;
      *last-pointer-documentation-time* := time;
      //---*** See frame-manager-display-pointer-documentation
      //---*** See frame-document-highlighted-presentation-1
      //---*** See find-applicable-translators-for-documentation
      do-display-presentation-documentation
        (framem, frame, sheet, presentation, input-context, window, x, y)
    end
  end
end method display-presentation-documentation;
|#
