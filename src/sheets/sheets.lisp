;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Sheets

; The basic sheet protocol
(define-protocol <<sheet-protocol>>
  ; Sheet region
  getter (sheet-region
    sheet :: <abstract-sheet>) (=> region :: <region>)
  setter (sheet-region-setter
    region :: <region> sheet :: <abstract-sheet>) (=> region :: <region>)
  function (note-region-changed
    sheet :: <abstract-sheet>) (=>)
  ; Sheet transform
  getter (sheet-transform
    sheet :: <abstract-sheet>) (=> transform :: <transform>)
  setter (sheet-transform-setter
    transform :: <transform> sheet :: <abstract-sheet>) (=> transform :: <transform>)
  function (note-transform-changed
    sheet :: <abstract-sheet>) (=>)
  function (sheet-delta-transform
    sheet :: <abstract-sheet> ancestor :: <abstract-sheet>) (=> transform :: <transform>)
  ; Sheet mapping
  getter (sheet-mapped?
    sheet :: <abstract-sheet>) (=> mapped? :: <boolean>)
  setter (sheet-mapped?-setter
    mapped? :: <boolean> sheet :: <abstract-sheet> &key do-repaint? clear?)
 (=> mapped? :: <boolean>)
  getter (sheet-withdrawn?
    sheet :: <abstract-sheet>) (=> withdrawn? :: <boolean>)
  setter (sheet-withdrawn?-setter
    withdrawn? :: <boolean> sheet :: <abstract-sheet> &key do-repaint? clear?)
 (=> withdrawn? :: <boolean>)
  function (note-sheet-mapped sheet :: <abstract-sheet>) (=>)
  function (note-sheet-unmapped sheet :: <abstract-sheet>) (=>)
  getter (sheet-layed-out?
    sheet :: <abstract-sheet>) (=> layed-out? :: <boolean>)
  setter (sheet-layed-out?-setter
    layed-out? :: <boolean> sheet :: <abstract-sheet>)
 (=> layed-out? :: <boolean>)
  ; Cursors
  getter (sheet-cursor
    sheet :: <abstract-sheet>) (=> cursor :: <cursor>)
  setter (sheet-cursor-setter
    cursor :: <cursor> sheet :: <abstract-sheet>) (=> cursor :: <cursor>)
  ; Carets
  getter (sheet-caret
    sheet :: <abstract-sheet>) (=> caret :: (type-union <caret> (one-of nil t)))
  ; Focus
  getter (sheet-input-focus
    sheet :: <abstract-sheet>) (=> focus :: (false-or <abstract-sheet>))
  getter (sheet-accepts-focus?
    sheet :: <abstract-sheet>) (=> focus? :: <boolean>)
  setter (sheet-accepts-focus?-setter
    focus? :: <boolean> sheet :: <abstract-sheet>) (=> focus? :: <boolean>)
  ; Clearing
  function (clear-box
    drawable :: <drawable> left top right bottom) (=>)
  function (clear-box*
    drawable :: <drawable> region :: <region>) (=>)
  ; Destruction
  function (destroy-sheet sheet :: <abstract-sheet>) (=>)
  function (do-destroy-sheet sheet :: <abstract-sheet>) (=>)
  ; Help
  getter (sheet-help-context
    sheet :: <abstract-sheet>) (=> context)
  setter (sheet-help-context-setter
    context sheet :: <abstract-sheet>) (=> context)
  getter (sheet-help-source
    sheet :: <abstract-sheet>) (=> locator)
  setter (sheet-help-source-setter
    locator sheet :: <abstract-sheet>) (=> locator))

; Sheet genealogy
(define-protocol <<sheet-genealogy-protocol>> <<sheet-protocol>>
  getter (sheet-parent
    sheet :: <abstract-sheet>) (=> parent :: (false-or <abstract-sheet>))
  setter (sheet-parent-setter
    parent :: (false-or <abstract-sheet>) sheet :: <abstract-sheet>)
 (=> parent :: (false-or <abstract-sheet>))
  function (sheet-ancestor?
    sheet :: <abstract-sheet> putative-ancestor :: <abstract-sheet>)
 (=> true? :: <boolean>)
  getter (sheet-children
    sheet :: <abstract-sheet>) (=> children :: <sequence>)
  setter (sheet-children-setter
    children :: <sequence> sheet :: <abstract-sheet>)
 (=> children :: <sequence>)
  getter (sheet-child
    sheet :: <abstract-sheet>) (=> child :: (false-or <abstract-sheet>))
  setter (sheet-child-setter
    child :: (false-or <abstract-sheet>) sheet :: <abstract-sheet>)
 (=> child :: (false-or <abstract-sheet>))
  ; Adding a child sheet
  function (add-child
    sheet :: <abstract-sheet> child :: <abstract-sheet> &key index &allow-other-keys)
 (=> sheet :: <abstract-sheet>)
  function (do-add-child
    sheet :: <abstract-sheet> child :: <abstract-sheet> &key index &allow-other-keys) (=>)
  function (note-child-added
    sheet :: <abstract-sheet> child :: <abstract-sheet>) (=>)
  ; Removing a child sheet
  function (remove-child
    sheet :: <abstract-sheet> child :: <abstract-sheet>)
 (=> sheet :: <abstract-sheet>)
  function (do-remove-child
    sheet :: <abstract-sheet> child :: <abstract-sheet>) (=>)
  function (note-child-removed
    sheet :: <abstract-sheet> child :: <abstract-sheet>) (=>)
  ; Replacing a child
  function (replace-child
    sheet :: <abstract-sheet> old-child :: <abstract-sheet> new-child :: <abstract-sheet>)
 (=> sheet :: <abstract-sheet>)
  function (do-replace-child
    sheet :: <abstract-sheet> old-child :: <abstract-sheet> new-child :: <abstract-sheet>) (=>)
  ; Traversing children
  function (child-containing-position
    sheet :: <abstract-sheet> x :: <real> y :: <real>)
 (=> sheet :: (false-or <abstract-sheet>))
  function (do-children-containing-position
    function :: <function> sheet :: <abstract-sheet> x :: <real> y :: <real>) (=>)
  function (children-overlapping-region
    sheet :: <abstract-sheet> region :: <region>) (=> sheets :: <sequence>)
  function (do-children-overlapping-region
    function :: <function> sheet :: <abstract-sheet> region :: <region>) (=>)
  ; Raising and lowering
  function (raise-sheet
    sheet :: <abstract-sheet> &key activate?) (=> sheet :: <abstract-sheet>)
  function (do-raise-sheet
    parent :: <abstract-sheet> sheet :: <abstract-sheet> &key (equal activate? t)) (=>)
  function (lower-sheet
    sheet :: <abstract-sheet>) (=> sheet :: <abstract-sheet>)
  function (do-lower-sheet
    parent :: <abstract-sheet> sheet :: <abstract-sheet>) (=>))


; Cached geometry
(defgeneric invalidate-cached-regions ((sheet <abstract-sheet>)) (declare (dylan-modifiers open))) (=>)
(defgeneric invalidate-cached-region ((drawable <drawable>)) (declare (dylan-modifiers open))) (=>)

(defgeneric invalidate-cached-transforms ((sheet <abstract-sheet>)) (declare (dylan-modifiers open))) (=>)
(defgeneric invalidate-cached-transform ((drawable <drawable>)) (declare (dylan-modifiers open))) (=>)

(defgeneric invalidate-cached-drawing-state
    ((medium <medium>) (new-state <integer>)) (declare (dylan-modifiers open))) (=>)


;/ General accessors

(defgeneric port
    (object) (declare (dylan-modifiers open))) (=> port :: (false-or <abstract-port>))
(defgeneric port-setter
    ((port (false-or <abstract-port>)) object) (declare (dylan-modifiers open)))
 (=> port :: (false-or <abstract-port>))
(defgeneric %port-setter        ;--- sigh...
    ((port (false-or <abstract-port>)) object) (declare (dylan-modifiers open)))
 (=> port :: (false-or <abstract-port>))

(defgeneric display
    (object) (declare (dylan-modifiers open))) (=> display :: (false-or <abstract-display>))
(defgeneric display-setter
    ((display (false-or <abstract-display>)) object) (declare (dylan-modifiers open)))
 (=> display :: (false-or <abstract-display>))

(defgeneric sheet-frame
    ((sheet <abstract-sheet>)) (declare (dylan-modifiers open))) (=> frame :: (false-or <abstract-frame>))

(defgeneric sheet-frame-setter
    ((frame (false-or <abstract-frame>)) (sheet <abstract-sheet>)) (declare (dylan-modifiers open)))
 (=> frame :: (false-or <abstract-frame>))

(defgeneric frame-manager
    (object) (declare (dylan-modifiers open))) (=> framem :: (false-or <abstract-frame-manager>))
(defgeneric frame-manager-setter
    ((framem (false-or <abstract-frame-manager>)) object) (declare (dylan-modifiers open)))
 (=> framem :: (false-or <abstract-frame-manager>))

(defgeneric top-level-sheet
    (object) (declare (dylan-modifiers open))) (=> sheet :: (false-or <abstract-sheet>))
(defgeneric top-level-sheet-setter
    ((sheet (false-or <abstract-sheet>)) object) (declare (dylan-modifiers open))) (=> sheet :: (false-or <abstract-sheet>))

(defconstant <z-order> (one-of nil :|top-down| :|bottom-up|))

(defgeneric do-sheet-children
    ((function <function>) (sheet <abstract-sheet>) &key (z-order <z-order>)) (declare (dylan-modifiers open))) (=>)
(defgeneric do-sheet-tree
    ((function <function>) (sheet <abstract-sheet>)) (declare (dylan-modifiers open))) (=>)

(defgeneric sheet-shell
    ((sheet <abstract-sheet>)) (declare (dylan-modifiers open)))
 (=> sheet :: (false-or <abstract-sheet>))


;/ Decoding the sheet flags

; Bits 0..1 are the sheet's state
(defconstant %sheet_mapped_mask #o03 (declare (dylan-type %sheet_mapped_mask <integer>)))
(defconstant %sheet_withdrawn #o00 (declare (dylan-type %sheet_withdrawn <integer>)))
(defconstant %sheet_managed #o01 (declare (dylan-type %sheet_managed <integer>)))
(defconstant %sheet_mapped #o02 (declare (dylan-type %sheet_mapped <integer>)))

(defconstant $sheet-states (vector :|withdrawn| :|managed| :|mapped| :|unknown|) (declare (dylan-type $sheet-states <simple-object-vector>)))

; Bit 2 is the "layed out" flag
(defconstant %layed_out #o04 (declare (dylan-type %layed_out <integer>)))

; Bits 3..5 are the event mask
(defconstant %sheet_event_mask #o70 (declare (dylan-type %sheet_event_mask <integer>)))
(defconstant %pointer_motion_mask #o10 (declare (dylan-type %pointer_motion_mask <integer>)))
(defconstant %pointer_button_mask #o20 (declare (dylan-type %pointer_button_mask <integer>)))
(defconstant %keyboard_mask #o40 (declare (dylan-type %keyboard_mask <integer>)))

; Bits 6..11 are the pointer cursor type
(defconstant %pointer_cursor_shift 6 (declare (dylan-type %pointer_cursor_shift <integer>)))
(defconstant %pointer_cursor_mask #o7700 (declare (dylan-type %pointer_cursor_mask <integer>)))

; Bits 12..13 are reserved for box layouts (see layouts/box-pane)
; define constant %equalize_widths  :: <integer> = #o10000;
; define constant %equalize_heights :: <integer> = #o20000;

; Bit 14 is the "mirror accepts children" flag
(defconstant %mirror_accepts_children #o40000 (declare (dylan-type %mirror_accepts_children <integer>)))

; Bits 15..16 are reserved for fixed space requirements (see layouts/layout)
; define constant %fixed_width  :: <integer> = #o100000;
; define constant %fixed_height :: <integer> = #o200000;

; Bit 17 is presently unused
; define constant %presently_unused :: <integer> = #o400000;

; Bit 18 and 19 are the "accepts focus" and "keyboard navigation tab stop" flags
(defconstant %accepts_focus #o1000000 (declare (dylan-type %accepts_focus <integer>)))
(defconstant %tab_stop #o2000000 (declare (dylan-type %tab_stop <integer>)))

(defconstant $initial-sheet-flags (logior %sheet_managed
             %pointer_motion_mask %pointer_button_mask %keyboard_mask
             %mirror_accepts_children %accepts_focus %tab_stop) (declare (dylan-type $initial-sheet-flags <integer>)))

; Note: these are intentionally not open
(defgeneric sheet-flags
    ((sheet <sheet>))) (=> flags :: <integer>)
(defgeneric sheet-flags-setter
    ((flags <integer>) (sheet <sheet>))) (=> flags :: <integer>)


;/ Basic sheet implementation class

(defclass <basic-sheet> (<sheet>) ((dylan-slot
  sealed slot sheet-parent :: false-or (<sheet>) = nil ,
    :setter %parent-setter) (dylan-slot
  sealed slot sheet-region :: <region> = $nowhere ,
    :init-keyword :region ,
    :setter %region-setter) (dylan-slot
  sealed slot sheet-transform :: <transform> = $identity-transform ,
    :init-keyword :transform ,
    :setter %transform-setter) (dylan-slot
  sealed slot sheet-cached-device-region :: false-or (<region>) = nil) (dylan-slot
  sealed slot sheet-cached-device-transform :: false-or (<transform>) = nil) (dylan-slot
  ; This is the port to which the sheet has been grafted
  ;--- This should really be a %display slot (but see <basic-display>)
  sealed slot port :: false-or (<port>) = nil ,
    :init-keyword :port ,
    :setter %port-setter) (dylan-slot
  ; #t if the sheet (and it's mirror, if it has one) has been mapped,
  ; #f otherwise (by "mapped" we mean "visible on the display" -- ignoring
  ; issues of occlusion, of course)
  sealed slot sheet-flags :: <integer> = $initial-sheet-flags) (dylan-slot
  ; Default style, for when we create mediums and mirrors
  sealed slot %style-descriptor :: false-or (<style-descriptor>) = nil ,
    :init-keyword :style-descriptor) (dylan-slot
  ; Help contexts and locators
  ; We store these as class slots in separate tables because we expect the
  ; number of UI objects that have distinct contexts and locators to be small.
  ; Pretending that these are slots lets users use 'help-context: #"foo"'
  ;--- Maybe just add a 'sheet-properties' slots for these and for documentation?
  virtual slot sheet-help-context ,
    :init-keyword :help-context) (dylan-slot
  class slot %help-contexts :: <object-table> = make (<table> , :weak :|key|) ,
    :setter nil) (dylan-slot
  virtual slot sheet-help-source ,
    :init-keyword :help-source) (dylan-slot
  class slot %help-sources :: <object-table> = make (<table> , :weak :|key|) ,
    :setter nil)) (declare (dylan-modifiers open abstract primary)))

(defmethod initialize ((sheet <sheet>) &key parent)
  (next-method)
  (when parent
    (setf (sheet-parent sheet) parent)))

(defconstant $default-sheet-size 100 (declare (dylan-type $default-sheet-size <integer>)))

; The flag initializations here need to be consonant with $initial-sheet-flags
(defmethod initialize
    ((sheet <basic-sheet>)
     &key x y width height region transform
          withdrawn? (accepts-focus? t) (tab-stop? t) cursor
          foreground background text-style
          help-context help-source)
  (funcall ; Be forgiving of things that pass in #f by mistake...
  initialize-sheet-geometry
    sheet
     (or x 0) (or y 0)
     (or width $default-sheet-size) (or height $default-sheet-size)
     :region region :transform transform)
  (when (or (or foreground background) text-style)
    (setf (%style-descriptor sheet)
      (make <style-descriptor>
              :foreground foreground
              :background background
              :text-style text-style)))
  (unless accepts-focus?
    (setf (funcall ; If this sheet doesn't accept the focus, turn off the flag
    sheet-flags sheet)
      (logand (sheet-flags sheet) (lognot %accepts_focus))))
  (unless tab-stop?
    (setf (funcall ; Ditto for the "tab stop" flag
    sheet-flags sheet)
      (logand (sheet-flags sheet) (lognot %tab_stop))))
  (when cursor
    (let ((index (or (position $pointer-cursors cursor) 0))))
    (setf (sheet-flags sheet)
      (logior (logand (sheet-flags sheet) (lognot %pointer_cursor_mask))
                (ash index %pointer_cursor_shift))))
  (next-method)
  (when withdrawn?
    (setf (sheet-withdrawn? sheet) t))
  (when help-context
    (setf (gethash (%help-contexts sheet) sheet) help-context))
  (when help-source
    (setf (gethash (%help-sources sheet) sheet) help-source)))


(defgeneric initialize-sheet-geometry
    ((sheet <abstract-sheet>)
     (x <integer>) (y <integer>) (width <integer>) (height <integer>)
     &key region transform) (declare (dylan-modifiers open))) (=>)

(defmethod initialize-sheet-geometry
    ((sheet <basic-sheet>)
     (x <integer>) (y <integer>) (width <integer>) (height <integer>)
     &key region transform) (declare (dylan-modifiers sealed inline)) (declare (dylan-results))
  (unless region
    (setf (%region sheet) (make-bounding-box 0 0 width height)))
  (unless transform
    (setf (%transform sheet) (make-translation-transform x y))))


(defmethod destroy-sheet ((sheet <sheet>)) (declare (dylan-results))
  (local (local-method destroy ((sheet <sheet>))
          (do destroy (sheet-children sheet))
          (do-destroy-sheet sheet)))
  ; First remove the sheet from its parent, then destroy the
  ; hierarchy under the sheet from the bottom up.  We are
  ; relying on the fact that removing the top sheet from its
  ; parent will degraft all the descendent sheets.
  (let ((parent (sheet-parent sheet))))
  (when parent
    (remove-child parent sheet))
  (destroy sheet))

(defmethod do-destroy-sheet ((sheet <sheet>)) (declare (dylan-results))
  nil)

(defmethod do-destroy-sheet ((sheet <basic-sheet>)) (declare (dylan-results))
  (remhash (%help-contexts sheet) sheet)
  (remhash (%help-sources sheet) sheet))


(defmethod sheet-parent-setter
    ((parent <sheet>) (sheet <sheet>)) (declare (dylan-results (parent <sheet>)))
  (add-child parent sheet)
  parent)

(defmethod sheet-parent-setter
    ((parent (eql nil)) (sheet <sheet>)) (declare (dylan-results (parent (singleton nil))))
  (remove-child (sheet-parent sheet) sheet)
  parent)


; By default, sheets have no children
(defmethod sheet-children ((sheet <sheet>)) (declare (dylan-results (children <sequence>)))
  (vector))


(defmethod sheet-region-setter
    ((region <region>) (sheet <basic-sheet>)) (declare (dylan-results (region <region>)))
  (setf (%region sheet) region)
  (note-region-changed sheet)
  region)

(defmethod sheet-transform-setter
    ((transform <transform>) (sheet <basic-sheet>)) (declare (dylan-results (transform <transform>)))
  (setf (%transform sheet) transform)
  (note-transform-changed sheet)
  transform)

; Returns the edges of the sheet in the sheet's own coordinate space
; Note that this is different from calling 'sheet-edges' on a sheet!
(defmethod box-edges
    ((sheet <sheet>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges (sheet-region sheet)))


(defmethod sheet-state
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results state))
  (let ((state (logand (sheet-flags sheet) %sheet_mapped_mask))))
  (aref $sheet-states state))

(defmethod sheet-state-setter
    (state (sheet <basic-sheet>)
     &rest keys &key do-repaint? clear?) (declare (dylan-modifiers sealed)) (declare (dylan-results state))
  (ignore do-repaint? clear?)
  (dylan-select state
    :|mapped| => (apply sheet-mapped?-setter t sheet keys)
    :|managed| => (apply sheet-mapped?-setter nil sheet keys)
    :|withdrawn| => (apply sheet-withdrawn?-setter t sheet keys))
  state)

; Is the sheet mapped, i.e., is both grafted and visible on the display device
; (ignoring issues of occluding windows)?
(defmethod sheet-mapped?
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (mapped? <boolean>)))
  (equal (logand (sheet-flags sheet) %sheet_mapped_mask) %sheet_mapped))

; Map sheets from the bottom up
; This can only move a sheet tree from the "managed" to the "mapped" state
(defmethod sheet-mapped?-setter
    ((mapped? (eql t)) (sheet <basic-sheet>)
     &key (do-repaint? t) (clear? do-repaint?))
 (declare (dylan-results (mapped? <boolean>)))
  ;--- We should really do something like this to protect unwary users
  #| assert(sheet-mapped?(sheet-parent(sheet)),
            "Attempting to map %= whose parent %= is unmapped",
            sheet, sheet-parent(sheet)); |#
  (let ((flags (sheet-flags sheet))))
  (let ((state (logand flags %sheet_mapped_mask))))
  (unless (equal state %sheet_withdrawn)        ; sheet is withdrawn, stop here
    (loop for child :: <basic-sheet> in sheet-children (sheet) do
      (setf (sheet-mapped? child :do-repaint? nil) t))
    (when (equal state %sheet_managed)
      (setf (sheet-flags sheet)
        (logior (logand flags (lognot %sheet_mapped_mask)) %sheet_mapped))
      (note-sheet-mapped sheet)
      (when (and do-repaint? (sheet-handles-repaint? sheet))
        (repaint-within-parent sheet :clear? clear?))))
  t)

(defmethod note-sheet-mapped ((sheet <sheet>)) (declare (dylan-results))
  nil)

(defgeneric repaint-within-parent
    ((sheet <abstract-sheet>) &key clear?) (declare (dylan-modifiers open))) (=>)

;---*** Suspicious! Should maybe use 'sheet-device-parent'
(defmethod repaint-within-parent
    ((sheet <sheet>) &key (clear? t)) (declare (dylan-results))
  (let ((parent (sheet-parent sheet))))
  (when (sheet-mapped? parent)
    (let ((region (transform-region (sheet-transform sheet) (sheet-region sheet)))))
    (when clear?
      (clear-box* parent region))
    (repaint-sheet parent region)))


; Unmap sheets from the top down
; This can only move a sheet tree from the "mapped" to the "managed" state
(defmethod sheet-mapped?-setter
    ((mapped? (eql nil)) (sheet <basic-sheet>)
     &key (do-repaint? t) (clear? do-repaint?))
 (declare (dylan-results (mapped? <boolean>)))
  (let ((flags (sheet-flags sheet))))
  (let ((state (logand flags %sheet_mapped_mask))))
  (unless (equal state %sheet_withdrawn)        ; sheet is withdrawn, stop here
    (when (equal state %sheet_mapped)
      (setf (sheet-flags sheet)
        (logior (logand flags (lognot %sheet_mapped_mask)) %sheet_managed))
      (note-sheet-unmapped sheet))
    (loop for child :: <basic-sheet> in sheet-children (sheet) do
      (setf (sheet-mapped? child :do-repaint? nil) nil))
    (when (and (and do-repaint? (equal state %sheet_mapped)) (sheet-handles-repaint? sheet))
      (repaint-within-parent sheet :clear? clear?)))
  nil)

(defmethod note-sheet-unmapped ((sheet <sheet>)) (declare (dylan-results))
  ; If we're unmapping a sheet, make sure it doesn't hold the focus
  (let ((_port (port sheet))))
  (let ((new-focus nil)))
  (let ((old-focus (and port (port-input-focus _port)))))
  (when (eq sheet old-focus)
    (setf (port-input-focus _port) new-focus)))


; Stronger than unmapped.  The sheet doesn't even participate in layout
(defmethod sheet-withdrawn?
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (withdrawn? <boolean>)))
  (equal (logand (sheet-flags sheet) %sheet_mapped_mask) %sheet_withdrawn))

; Moves a sheet from "mapped" or "managed" to "withdrawn"
(defmethod sheet-withdrawn?-setter
    ((withdrawn? (eql t)) (sheet <basic-sheet>)
     &key (do-repaint? t) (clear? do-repaint?))
 (declare (dylan-results (withdrawn? <boolean>)))
  (let ((flags (sheet-flags sheet))))
  (let ((state (logand flags %sheet_mapped_mask))))
  (unless (equal state %sheet_withdrawn)
    (setf (sheet-flags sheet)
      (logior (logand flags (lognot %sheet_mapped_mask)) %sheet_withdrawn))
    ; When we go into the withdrawn state, pass through unmapped first...
    (when (equal state %sheet_mapped)
      (note-sheet-unmapped sheet))
    ; Ensure all of the kids are unmapped (not withdrawn!)
    ; We do this so that layout is unaffected below the withdrawn sheet
    (loop for child :: <basic-sheet> in sheet-children (sheet) do
      (setf (sheet-mapped? child) nil))
    (when (and do-repaint? (equal state %sheet_mapped))
      (repaint-within-parent sheet :clear? clear?)))
  t)

; Moves a sheet from "withdrawn" to "managed" (_not_ to "mapped")
(defmethod sheet-withdrawn?-setter
    ((withdrawn? (eql nil)) (sheet <basic-sheet>)
     &key (do-repaint? t) (clear? do-repaint?))
 (declare (dylan-results (withdrawn? <boolean>)))
  (ignore do-repaint? clear?)
  (let ((flags (sheet-flags sheet))))
  (let ((state (logand flags %sheet_mapped_mask))))
  (when (equal state %sheet_withdrawn)
    (setf (sheet-flags sheet)
      (logior (logand flags (lognot %sheet_mapped_mask)) %sheet_managed))
    ; Ensure all of the kids are unwithdrawn, so that they can be
    ; moved into managed or mapped later
    (loop for child :: <basic-sheet> in sheet-children (sheet) do
      (setf (sheet-withdrawn? child) nil)))
  nil)


; Returns #t only when 'allocate-space' has been run on the sheet
(defmethod sheet-layed-out?
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (layed-out? <boolean>)))
  (equal (logand (sheet-flags sheet) %layed_out) %layed_out))

; Don't seal this, because layout needs to augment it
(defmethod sheet-layed-out?-setter
    ((layed-out? <boolean>) (sheet <basic-sheet>))
 (declare (dylan-results (layed-out? <boolean>)))
  (setf (sheet-flags sheet)
    (logior (logand (sheet-flags sheet) (lognot %layed_out))
              (cond (layed-out? %layed_out) (t 0))))
  layed-out?)


(defmethod sheet-accepts-focus?
    ((sheet <basic-sheet>)) (declare (dylan-results (accepts-focus? <boolean>)))
  (equal (logand (sheet-flags sheet) %accepts_focus) %accepts_focus))

(defmethod sheet-accepts-focus?-setter
    ((accepts-focus? <boolean>) (sheet <basic-sheet>))
 (declare (dylan-results (accepts-focus? <boolean>)))
  (setf (sheet-flags sheet)
    (logior (logand (sheet-flags sheet) (lognot %accepts_focus))
              (cond (accepts-focus? %accepts_focus) (t 0))))
  accepts-focus?)


(defmethod sheet-tab-stop?
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (tab-stop? <boolean>)))
  (equal (logand (sheet-flags sheet) %tab_stop) %tab_stop))


; This property allows certain mirrored sheets (e.g., Windows group boxes)
; to decline to have mirrors parented into them.  The interesting method
; is defined on <mirrored-sheet-mixin>.
; For unmirrored sheets, this must return #f.
(defmethod sheet-mirror-accepts-children?
    ((sheet <basic-sheet>)) (declare (dylan-results (accepts-children? <boolean>)))
  nil)


(defmethod sheet-event-mask
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (mask <integer>)))
  (logand (sheet-flags sheet) %sheet_event_mask))

(defmethod sheet-event-mask-setter
    ((mask <integer>) (sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mask <integer>)))
  (setf (sheet-flags sheet)
    (logior (logand (sheet-flags sheet) (lognot %sheet_event_mask)) mask)))


(defmethod display
    ((sheet <sheet>)) (declare (dylan-results (display (false-or <display>))))
  (let ((top-sheet (top-level-sheet sheet))))
  (and top-sheet (display top-sheet)))

; This method just provides a uniform protocol for setting the display
;--- Note that setting the display is done only during the grafting process
(defmethod display-setter
    ((_display (false-or <display>)) (sheet <sheet>))
 (declare (dylan-results (_display (false-or <display>))))
  _display)


(defmethod sheet-frame
    ((sheet <sheet>)) (declare (dylan-results (frame (false-or <frame>))))
  (let ((top-sheet (top-level-sheet sheet))))
  (and top-sheet (sheet-frame top-sheet)))

(defmethod sheet-frame-setter
    ((frame (false-or <frame>)) (sheet <sheet>))
 (declare (dylan-results (frame (false-or <frame>))))
  (error "Attempt to set frame of a non top-level sheet %=
" sheet))

(defmethod frame-manager
    ((sheet <sheet>)) (declare (dylan-results (framem (false-or <frame-manager>))))
  (let ((top-sheet (top-level-sheet sheet))))
  (and top-sheet (frame-manager top-sheet)))


; Some mirrored sheets might have a "shell" that acts as it's external handle
(defmethod sheet-shell ((sheet <sheet>)) (declare (dylan-results (shell <sheet>)))
  sheet)

; This method allows a sheet to delegate its focus somewhere else.
; Most sheets just keep the focus themselves -- but not viewports
(defmethod sheet-input-focus ((sheet <sheet>)) (declare (dylan-results (focus <sheet>)))
  sheet)


(defmethod default-foreground
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (fg (false-or <ink>))))
  (let ((style (%style-descriptor sheet))))
  (and style (default-foreground style)))

(defmethod default-foreground-setter
    ((fg (false-or <ink>)) (sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (fg (false-or <ink>))))
  (let ((style (or (%style-descriptor sheet)
              (progn
                  (let ((style (make <style-descriptor>))))
                  (setf (%style-descriptor sheet) style)
                  style)))))
  (setf (default-foreground style) fg)
  fg)

(defmethod default-background
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (fg (false-or <ink>))))
  (let ((style (%style-descriptor sheet))))
  (and style (default-background style)))

(defmethod default-background-setter
    ((bg (false-or <ink>)) (sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (bg (false-or <ink>))))
  (let ((style (or (%style-descriptor sheet)
              (progn
                  (let ((style (make <style-descriptor>))))
                  (setf (%style-descriptor sheet) style)
                  style)))))
  (setf (default-background style) bg)
  bg)

(defmethod default-text-style
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (ts (false-or <text-style>))))
  (let ((style (%style-descriptor sheet))))
  (and style (default-text-style style)))

(defmethod default-text-style-setter
    ((ts (false-or <text-style>)) (sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (ts (false-or <text-style>))))
  (let ((style (or (%style-descriptor sheet)
              (progn
                  (let ((style (make <style-descriptor>))))
                  (setf (%style-descriptor sheet) style)
                  style)))))
  (setf (default-text-style style) ts)
  ts)


;/ Help

(defmethod sheet-help-context
    ((sheet <basic-sheet>)) (declare (dylan-results context))
  (gethash (%help-contexts sheet) sheet))

(defmethod sheet-help-context-setter
    (context (sheet <basic-sheet>)) (declare (dylan-results context))
  (setf (gethash (%help-contexts sheet) sheet) context))

(defmethod sheet-help-source
    ((sheet <basic-sheet>)) (declare (dylan-results locator))
  (gethash (%help-sources sheet) sheet))

(defmethod sheet-help-source-setter
    (locator (sheet <basic-sheet>)) (declare (dylan-results locator))
  (setf (gethash (%help-sources sheet) sheet) locator))


;/ Cursors

(defconstant $pointer-cursors (vector :|default|                ; must be at index 0
        :|busy|
        :|vertical-scroll|
        :|horizontal-scroll|
        :|scroll-up|
        :|scroll-down|
        :|scroll-left|
        :|scroll-right|
        :|upper-left|
        :|upper-right|
        :|lower-left|
        :|lower-right|
        :|vertical-thumb|
        :|horizontal-thumb|
        :|button|
        :|prompt|
        :|move|
        :|position|
        :|i-beam|
        :|cross|
        :|starting|
        :|hand|) (declare (dylan-type $pointer-cursors <simple-object-vector>)))

(defmethod sheet-cursor
    ((sheet <basic-sheet>)) (declare (dylan-results (cursor <cursor>)))
  (let ((index (ash (logand (sheet-flags sheet) %pointer_cursor_mask)
                  -% pointer_cursor_shift))))
  (aref $pointer-cursors index))

(defmethod sheet-cursor-setter
    ((cursor <cursor>) (sheet <basic-sheet>)) (declare (dylan-results (cursor <cursor>)))
  (unless (eq (sheet-cursor sheet) cursor)
    (do-set-sheet-cursor (port sheet) sheet cursor)
    (let ((index (or (position $pointer-cursors cursor) 0))))
    (setf (sheet-flags sheet)
      (logior (logand (sheet-flags sheet) (lognot %pointer_cursor_mask))
                (ash index %pointer_cursor_shift))))
  cursor)


;/ Carets

(defclass <sheet-with-caret-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot sheet-caret :: type-union (<caret> , one-of (nil , t)) = nil ,
    :init-keyword :caret)) (declare (dylan-modifiers open abstract)))

(defmethod sheet-caret
    ((sheet <basic-sheet>)) (declare (dylan-results (caret (singleton nil))))
  nil)

(defmethod note-sheet-attached ((sheet <sheet-with-caret-mixin>)) (declare (dylan-results))
  (next-method)
  (when (equal (sheet-caret sheet) t)
    (setf (sheet-caret sheet) (make-caret (port sheet) sheet))))


;/ Genealogy

(defmethod sheet-child
    ((sheet <sheet>)) (declare (dylan-results (child (false-or <sheet>))))
  (let ((children (sheet-children sheet))))
  (let ((n-children (size children))) (declare (dylan-type n-children <integer>)))
  (assert (<= n-children 1)
         "The sheet %= has more than one child" sheet)
  (cond ((zero? n-children) nil) (t (aref children 0))))


;--- Kludge so that sheets can be shared among multiple layouts
(defparameter *old-layout* nil (declare (dylan-modifiers thread)) (declare (dylan-type *old-layout* (false-or <sheet>))))

(defmethod add-child
    ((sheet <sheet>) (child <sheet>) &rest keys &key index) (declare (dylan-results (sheet <sheet>)))
  (dynamic-extent keys)
  (ignore index)
  (when (sheet-parent child)
    (cond ((and *old-layout* (sheet-ancestor? child *old-layout*))
      (funcall ; If this child is parented into an old layout, just remove it
      remove-child (sheet-parent child) child))
    (t
      (assert (not (sheet-parent child))
             "The sheet %= already has a parent" child))))
  (apply do-add-child sheet child keys)
  (note-child-added sheet child)
  sheet)

(defmethod note-child-added ((sheet <sheet>) (child <sheet>)) (declare (dylan-results))
  (setf (sheet-layed-out? sheet) nil)
  (when (sheet-attached? sheet)
    (funcall ; If the sheet we're adding is attached, attach the child as well
    graft-sheet sheet child)))

(defmethod note-child-added ((sheet <sheet>) (child <basic-sheet>)) (declare (dylan-results))
  (setf (%parent child) sheet)
  (next-method))

; Attach the sheet all the way up to the display, and make sure all its
; children are attached as well.  Note that this doesn't map the sheet,
; because we don't want to willy-nilly pop windows up on the screen.
;--- Should this avoid grafting if the sheet is withdrawn?
(defmethod graft-sheet ((parent <sheet>) (sheet <sheet>)) (declare (dylan-results))
  (let ((_port (port parent))))
  (let ((_display (display parent))))
  (setf (%port sheet) _port)
  (setf (display sheet) _display)
  (note-sheet-attached sheet)
  (loop for child :: <sheet> in sheet-children (sheet) do
    (graft-sheet sheet child)                ; graft it, but don't map it
  ))


(defmethod remove-child
    ((sheet <sheet>) (child <sheet>)) (declare (dylan-results (sheet <sheet>)))
  (assert (eq (sheet-parent child) sheet)
         "The sheet %= is not a child of %=" child sheet)
  (do-remove-child sheet child)
  (note-child-removed sheet child)
  sheet)

(defmethod note-child-removed ((sheet <sheet>) (child <sheet>)) (declare (dylan-results))
  (setf (sheet-layed-out? sheet) nil)
  (when (sheet-attached? sheet)
    (setf (funcall ; If we're going to degraft it, unmap it first
    sheet-mapped? child) nil)
    (funcall ; If the sheet we're removing from was attached, detach the child
    degraft-sheet sheet child)))

(defmethod note-child-removed ((sheet <sheet>) (child <basic-sheet>)) (declare (dylan-results))
  (next-method)
  (setf (%parent child) nil))

(defmethod degraft-sheet ((parent <sheet>) (sheet <sheet>)) (declare (dylan-results))
  (loop for child :: <sheet> in sheet-children (sheet) do
    (degraft-sheet sheet child))
  (note-sheet-detached sheet)
  (setf (sheet-layed-out? sheet) nil)
  (setf (funcall ; We remove the sheet from the display, but not from the port.  The
  ; reason is that we don't want to lose any closing-down events
  display sheet) nil))


(defmethod replace-child
    ((sheet <sheet>) (old-child <sheet>) (child <sheet>)) (declare (dylan-results (sheet <sheet>)))
  (when (sheet-parent child)
    (cond ((and *old-layout* (sheet-ancestor? child *old-layout*))
      (funcall ; If this child is parented into an old layout, just remove it
      remove-child (sheet-parent child) child))
    (t
      (assert (not (sheet-parent child))
             "The sheet %= already has a parent" child))))
  (do-replace-child sheet old-child child)
  (note-child-removed sheet old-child)
  (note-child-added sheet child)
  sheet)


(defclass <multiple-child-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot sheet-children :: <sequence> = make (<stretchy-vector>) ,
    :setter %children-setter)) (declare (dylan-modifiers open abstract)))

(defmethod initialize ((sheet <multiple-child-mixin>) &key children)
  (next-method)
  (when children
    (setf (%children sheet) (as <stretchy-vector> children))
    (do (curry note-child-added sheet) children)))

(defmethod sheet-children-setter
    ((children <sequence>) (sheet <multiple-child-mixin>))
 (declare (dylan-results (children <sequence>)))
  (let ((old-children (sheet-children sheet))))
  (let ((new-children (as <stretchy-vector> children))) (declare (dylan-type new-children <stretchy-object-vector>)))
  (setf (%children sheet) new-children)
  (loop for child :: <basic-sheet> in old-children do
    (unless (member? child new-children)
      (note-child-removed sheet child)))
  (loop for child :: <basic-sheet> in new-children do
    (unless (member? child old-children)
      (note-child-added sheet child)))
  children)

(defmethod do-add-child
    ((sheet <multiple-child-mixin>) (child <sheet>)
     &key (index :|end|)) (declare (dylan-results))
  (funcall ;--- This might not get the Z-ordering right if the children overlap...
  insert-at! (sheet-children sheet) child index))

(defmethod do-remove-child
    ((sheet <multiple-child-mixin>) (child <sheet>)) (declare (dylan-results))
  (remove! (sheet-children sheet) child))

(defmethod do-replace-child
    ((sheet <multiple-child-mixin>) (old-child <sheet>) (new-child <sheet>)) (declare (dylan-results))
  (substitute! (sheet-children sheet) old-child new-child))


(defclass <single-child-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot sheet-children :: <sequence> = #[] ,
    :setter %children-setter)) (declare (dylan-modifiers open abstract)))

(defmethod initialize ((sheet <single-child-mixin>) &key child)
  (next-method)
  (when child
    (setf (%children sheet) (vector child))
    (note-child-added sheet child)))

(defmethod sheet-children-setter
    ((children <sequence>) (sheet <single-child-mixin>)) (declare (dylan-results (children <sequence>)))
  (assert (<= (size children) 1)
         "You can only add one child to the sheet %=" sheet)
  (let ((old-children (sheet-children sheet))))
  (let ((old-child (and (not (empty? old-children)) (aref old-children 0)))))
  (let ((new-child (and (not (empty? children)) (aref children 0)))))
  (setf (%children sheet) (as <simple-vector> children))
  (unless (eq old-child new-child)
    (when old-child
      (note-child-removed sheet old-child))
    (when new-child
      (note-child-added sheet new-child)))
  children)

(defmethod sheet-child ((sheet <single-child-mixin>)) (declare (dylan-results (child (false-or <sheet>))))
  (let ((children (sheet-children sheet))))
  (unless (empty? children)
    (aref children 0)))

(defmethod sheet-child-setter
    ((child <sheet>) (sheet <single-child-mixin>)) (declare (dylan-results (child <sheet>)))
  (setf (sheet-children sheet) (vector child))
  child)

(defmethod do-add-child
    ((sheet <single-child-mixin>) (child <basic-sheet>) &key index) (declare (dylan-results))
  (ignore index)
  (assert (empty? (sheet-children sheet))
         "The single-child sheet %= already has a child" sheet)
  (setf (%children sheet) (vector child)))

(defmethod do-remove-child
    ((sheet <single-child-mixin>) (child <basic-sheet>)) (declare (dylan-results))
  (setf (%children sheet) (vector)))

(defmethod do-replace-child
    ((sheet <single-child-mixin>) (old-child <sheet>) (new-child <sheet>)) (declare (dylan-results))
  (substitute! (sheet-children sheet) old-child new-child))


;/ Traversing sheet regions

; When a sequence is used to store children, DUIM requires that the
; lowest sheets in the Z-ordering (bottom) be at the front of the sequence
(defmethod bottom-up-iteration-protocol
    ((children <sequence>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (initial-state <integer>) (limit <integer>)
     (next-state <function>) (finished-state? <function>)
     (current-key <function>)
     (current-element <function>) (current-element-setter <function>)
     (copy-state <function>)))
  (forward-iteration-protocol children))

; When a sequence is used to store children, DUIM requires that the
; highest sheets in the Z-ordering (top) be at the back of the sequence
(defmethod top-down-iteration-protocol
    ((children <sequence>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (initial-state <integer>) (limit <integer>)
     (next-state <function>) (finished-state? <function>)
     (current-key <function>)
     (current-element <function>) (current-element-setter <function>)
     (copy-state <function>)))
  (backward-iteration-protocol children))

; X and Y are in the coordinate system of SHEET
(defmethod child-containing-position
    ((sheet <basic-sheet>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (sheet (false-or <sheet>))))
  (block return
    (loop for child :: <basic-sheet> in sheet-children (sheet)
           using top-down-iteration-protocol do
      (when (and (sheet-mapped? child)
            (progn
                (multiple-value-bind (x y) (untransform-position (sheet-transform child) x y))
                (region-contains-position? (sheet-region child) x y)))
        (return child)))
    nil))

; X and Y are in the coordinate system of SHEET
(defmethod do-children-containing-position
    ((function <function>) (sheet <basic-sheet>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (dynamic-extent function)
  (loop for child :: <basic-sheet> in sheet-children (sheet)
         using top-down-iteration-protocol do
    (when (and (sheet-mapped? child)
          (progn
              (multiple-value-bind (x y) (untransform-position (sheet-transform child) x y))
              (region-contains-position? (sheet-region child) x y)))
      (function child))))

; REGION is in the coordinate system of SHEET
(defmethod children-overlapping-region
    ((sheet <basic-sheet>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (children <sequence>)))
  (cond ((everywhere? region)
    (sheet-mapped-children sheet))
  (t
    (multiple-value-bind (left top right bottom) (box-edges region))
    (let ((result (make <stretchy-vector>))) (declare (dylan-type result <stretchy-object-vector>)))
    (loop for child :: <basic-sheet> in sheet-children (sheet)
           using bottom-up-iteration-protocol do
      (when (and (sheet-mapped? child)
            (progn
                (multiple-value-bind (left1 top1 right1 bottom1) (box-edges child))
                (multiple-value-bind (left2 top2 right2 bottom2) (untransform-box (sheet-transform child)
                                    left top right bottom))
                (ltrb-intersects-ltrb? left1 top1 right1 bottom1
                                      left2 top2 right2 bottom2)))
        (add! result child)))
    result)))

; REGION is in the coordinate system of SHEET
(defmethod do-children-overlapping-region
    ((function <function>) (sheet <basic-sheet>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (dynamic-extent function)
  (cond ((everywhere? region)
    (loop for child :: <basic-sheet> in sheet-children (sheet)
           using bottom-up-iteration-protocol do
      (when (sheet-mapped? child)
        (function child))))
  (t
    (multiple-value-bind (left top right bottom) (box-edges region))
    (loop for child :: <basic-sheet> in sheet-children (sheet)
           using bottom-up-iteration-protocol do
      (when (and (sheet-mapped? child)
            (progn
                (multiple-value-bind (left1 top1 right1 bottom1) (box-edges child))
                (multiple-value-bind (left2 top2 right2 bottom2) (untransform-box (sheet-transform child)
                                    left top right bottom))
                (ltrb-intersects-ltrb? left1 top1 right1 bottom1
                                      left2 top2 right2 bottom2)))
        (function child))))))


;/ Sheet transforms

; Returns the transform that maps SHEET's coordinate system all
; the way up to ANCESTOR
(defmethod sheet-delta-transform
    ((sheet <sheet>) (ancestor <sheet>)) (declare (dylan-results (transform <transform>)))
  (cond ((eq sheet ancestor)
    $identity-transform)
  (t
    (local (local-method delta-transform
              ((s <sheet>) (a <sheet>)) (declare (dylan-results (transform <transform>)))
            (let ((parent (sheet-parent s))))
            (dylan-case
              (eq parent a) =>
                (sheet-transform s)
              (not parent) =>
                (error "The sheet %= is not an ancestor of %=" ancestor sheet)
              otherwise =>
                (funcall ;---*** Why doesn't this call the local 'delta-transform' function?
                compose-transforms (sheet-transform s)
                                   (sheet-delta-transform parent a)))))
    (delta-transform sheet ancestor))))


;/ A little more genealogy

(defmethod sheet-ancestor?
    ((sheet <sheet>) (putative-ancestor <sheet>)) (declare (dylan-results (true? <boolean>)))
  (block return
    (loop for sheet = sheet then sheet-parent (sheet) ,
         :until ~ sheet do
      (when (eq sheet putative-ancestor)
        (return t)))
    nil))


;/ Cached geometry

(defmethod note-region-changed ((sheet <sheet>)) (declare (dylan-results))
  (invalidate-cached-regions sheet))

; Invalidate the cached device region for this sheet and its descendents
(defmethod invalidate-cached-regions ((sheet <sheet>)) (declare (dylan-results))
  (invalidate-cached-region sheet)
  ; Once we hit a mirrored sheet that accepts children, then we know the
  ; regions below that sheet are "normalized", so we can stop smashing
  ; the cached regions
  (unless (and (sheet-direct-mirror sheet)
            (sheet-mirror-accepts-children? sheet))
    (do invalidate-cached-regions (sheet-children sheet))))

(defmethod invalidate-cached-region ((sheet <sheet>)) (declare (dylan-results))
  nil)

(defmethod invalidate-cached-region ((sheet <basic-sheet>)) (declare (dylan-results))
  (let ((region (sheet-cached-device-region sheet))))
  (when region
    (cond ((eq region $nowhere)        (setf (funcall ; it can happen...
      sheet-cached-device-region sheet) nil))
    (t
      (invalidate-box! (sheet-cached-device-region sheet))))))


(defmethod note-transform-changed ((sheet <sheet>)) (declare (dylan-results))
  (invalidate-cached-transforms sheet))

; Invalidate the cached device transform for this sheet and its descendents
(defmethod invalidate-cached-transforms ((sheet <sheet>)) (declare (dylan-results))
  (invalidate-cached-transform sheet)
  ; Once we hit a mirrored sheet that accepts children, then we know the
  ; transforms below that sheet are "normalized", so we can stop smashing
  ; the cached transforms
  (unless (and (sheet-direct-mirror sheet)
            (sheet-mirror-accepts-children? sheet))
    (do invalidate-cached-transforms (sheet-children sheet))))

(defmethod invalidate-cached-transform ((sheet <sheet>)) (declare (dylan-results))
  nil)

(defmethod invalidate-cached-transform ((sheet <basic-sheet>)) (declare (dylan-results))
  (funcall ; Changing the transform also invalidates the region
  invalidate-cached-region sheet)
  (setf (sheet-cached-device-transform sheet) nil))


;/ Functions that work on all sheets

(defmethod do-sheet-children
    ((function <function>) (sheet <sheet>) &key (z-order <z-order> nil)) (declare (dylan-results))
  (dynamic-extent function)
  (let ((iteration-protocol (cond ((eq z-order :|top-down|) top-down-iteration-protocol)
      (t bottom-up-iteration-protocol)))))
  (loop for child :: <sheet> in sheet-children (sheet)
         using iteration-protocol do
    (function child)))

; Bottom up (lowest in Z order), breadth-first recursive...
(defmethod do-sheet-tree
    ((function <function>) (sheet <sheet>)) (declare (dylan-results))
  (dynamic-extent function)
  (function sheet)
  ; 'sheet-children' is defined to support the forward iteration protocol...
  (loop for child :: <sheet> in sheet-children (sheet) do
    (do-sheet-tree function child)))

; There's a "stopper" method on the <top-level-sheet> class
; that returns the top level sheet itself.
(defmethod top-level-sheet
    ((sheet <sheet>)) (declare (dylan-results (sheet (false-or <sheet>))))
  (let ((parent (sheet-parent sheet))))
  (and parent (top-level-sheet parent)))

; Find the first ancestor of 'sheet' of the given class,
; or #f if there is no such ancestor
(defmethod find-ancestor-of-type
    ((sheet <sheet>) (type <type>)) (declare (dylan-results (sheet (false-or <sheet>))))
  (block return
    (loop for s = sheet-parent (sheet) then sheet-parent (s) do
      (when (or (not s) (instance? s type))
        (return s)))
    nil))

(defmethod sheet-mapped-children ((sheet <sheet>)) (declare (dylan-results (children <sequence>)))
  (choose sheet-mapped? (sheet-children sheet)))


;/ Raising and lowering

(defmethod raise-sheet
    ((sheet <sheet>) &key (activate? t)) (declare (dylan-results (sheet <sheet>)))
  (let ((parent (sheet-parent sheet))))
  (when parent
    (do-raise-sheet parent sheet :activate? activate?))
  (let ((mirror (sheet-direct-mirror sheet))))
  (when mirror
    (raise-mirror (port sheet) sheet mirror :activate? activate?))
  sheet)

(defmethod do-raise-sheet
    ((parent <sheet>) (sheet <sheet>) &key (activate? t)) (declare (dylan-results))
  (ignore activate?)
  nil)

(defmethod do-raise-sheet
    ((parent <multiple-child-mixin>) (sheet <sheet>) &key (activate? t)) (declare (dylan-results))
  (ignore activate?)
  (remove! (sheet-children parent) sheet)
  (insert-at! (sheet-children parent) sheet :|start|))


(defmethod lower-sheet ((sheet <sheet>)) (declare (dylan-results (sheet <sheet>)))
  (let ((parent (sheet-parent sheet))))
  (when parent
    (do-lower-sheet parent sheet))
  (let ((mirror (sheet-direct-mirror sheet))))
  (when mirror
    (lower-mirror (port sheet) sheet mirror))
  sheet)

(defmethod do-lower-sheet ((parent <sheet>) (sheet <sheet>)) (declare (dylan-results))
  nil)

(defmethod do-lower-sheet ((parent <multiple-child-mixin>) (sheet <sheet>)) (declare (dylan-results))
  (remove! (sheet-children parent) sheet)
  (insert-at! (sheet-children parent) sheet :|end|))
