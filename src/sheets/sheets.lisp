;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Sheets

(export '(sheet-ancestor-p sheet-child sheet-children sheet-parent sheet-frame
          add-child do-add-child note-child-added remove-child do-remove-child
          note-child-removed replace-child do-replace-child
          multiple-child-mixin single-child-mixin do-sheet-children do-sheet-tree
          find-ancestor-of-type top-level-sheet sheet-mapped-children
          sheet-state sheet-delta-transform sheet-layed-out-p
          sheet-mapped-p sheet-withdrawn-p note-sheet-mapped
          note-sheet-unmapped repaint-within-parent
          basic-sheet initialize-sheet-geometry destroy-sheet do-destroy-sheet sheet-destroyed-p
          note-region-changed note-transform-changed sheet-cached-device-region
          sheet-cached-device-transform invalidate-cached-region invalidate-cached-regions
          invalidate-cached-transform invalidate-cached-transforms
          sheet-accepts-focus-p sheet-tab-stop-p sheet-input-focus sheet-shell
          sheet-event-mask sheet-help-context sheet-help-source sheet-cursor
          sheet-caret sheet-with-caret-mixin sheet-mirror-accepts-children-p
          child-containing-position do-children-containing-position
          children-overlapping-region do-children-overlapping-region
          graft-sheet degraft-sheet raise-sheet lower-sheet do-raise-sheet do-lower-sheet))

; The basic sheet protocol
  ; Sheet region
  ;; SHEET-REGION is a reader in classes.lisp.
  (defgeneric (setf sheet-region) (region sheet))
  (defgeneric note-region-changed (sheet))
  ; Sheet transform
  (defgeneric (setf sheet-transform) (transform sheet))
  (defgeneric note-transform-changed (sheet))
  (defgeneric sheet-delta-transform (sheet ancestor))
  ; Sheet mapping
  (defgeneric sheet-mapped-p (sheet))
  (defgeneric (setf sheet-mapped-p) (mapped-p sheet &key do-repaint clear))
  (defgeneric sheet-withdrawn-p (sheet))
  (defgeneric (setf sheet-withdrawn-p) (withdrawn-p sheet &key do-repaint clear))
  (defgeneric note-sheet-mapped (sheet))
  (defgeneric note-sheet-unmapped (sheet))
  (defgeneric sheet-layed-out-p (sheet))
  (defgeneric (setf sheet-layed-out-p) (laid-out-p sheet))
  ; Cursors
  (defgeneric sheet-cursor (sheet))
  (defgeneric (setf sheet-cursor) (cursor sheet))
  ; Carets
  (defgeneric sheet-caret (sheet))
  ; Focus
  (defgeneric sheet-input-focus (sheet))
  (defgeneric sheet-accepts-focus-p (sheet))
  (defgeneric (setf sheet-accepts-focus-p) (focus-p sheet))
  ; Clearing
  (defgeneric clear-box (drawable left top right bottom))
  (defgeneric clear-box* (drawable region))
  ; Destruction
  (defgeneric destroy-sheet (sheet))
  (defgeneric do-destroy-sheet (sheet))
  ; Help
  (defgeneric sheet-help-context (sheet))
  (defgeneric (setf sheet-help-context) (context sheet))
  (defgeneric sheet-help-source (sheet))
  (defgeneric (setf sheet-help-source) (locator sheet))

; Sheet genealogy
  ;; SHEET-PARENT is a reader in classes.lisp.
  (defgeneric (setf sheet-parent) (parent sheet))
  (defgeneric sheet-ancestor-p (sheet putative-ancestor)
    (:documentation "Test ancestry by identity, including SHEET itself."))
  (defgeneric sheet-children (sheet))
  (defgeneric (setf sheet-children) (children sheet))
  (defgeneric sheet-child (sheet))
  (defgeneric (setf sheet-child) (child sheet))
  ; Adding a child sheet
  (defgeneric add-child (sheet child &key index &allow-other-keys))
  (defgeneric do-add-child (sheet child &key index &allow-other-keys))
  (defgeneric note-child-added (sheet child))
  ; Removing a child sheet
  (defgeneric remove-child (sheet child))
  (defgeneric do-remove-child (sheet child))
  (defgeneric note-child-removed (sheet child))
  ; Replacing a child
  (defgeneric replace-child (sheet old-child new-child))
  (defgeneric do-replace-child (sheet old-child new-child))
  ; Traversing children
  (defgeneric child-containing-position (sheet x y))
  (defgeneric do-children-containing-position (function sheet x y))
  (defgeneric children-overlapping-region (sheet region))
  (defgeneric do-children-overlapping-region (function sheet region))
  ; Raising and lowering
  (defgeneric raise-sheet (sheet &key activate))
  (defgeneric do-raise-sheet (parent sheet &key activate))
  (defgeneric lower-sheet (sheet))
  (defgeneric do-lower-sheet (parent sheet))


; Cached geometry
(defgeneric invalidate-cached-regions (sheet))
(defgeneric invalidate-cached-region (drawable))

(defgeneric invalidate-cached-transforms (sheet))
(defgeneric invalidate-cached-transform (drawable))

(defgeneric invalidate-cached-drawing-state (medium new-state))


;/ General accessors

(defgeneric port (object))
(defgeneric (setf port) (port object))
(defgeneric (setf %port)        ;--- sigh...
    (port object))

(defgeneric display (object))
(defgeneric (setf display) (display object))

;; SHEET-FRAME is a reader in classes.lisp.
(defgeneric (setf sheet-frame) (frame sheet))

(defgeneric frame-manager (object))
(defgeneric (setf frame-manager) (framem object))

(defgeneric top-level-sheet (object))
(defgeneric (setf top-level-sheet) (sheet object))

(deftype z-order () '(member nil :top-down :bottom-up))

(defgeneric do-sheet-children (function sheet &key z-order))
(defgeneric do-sheet-tree (function sheet))

(defgeneric sheet-shell (sheet))


;/ Decoding the sheet flags

; Bits 0..1 are the sheet's state
(defconstant %sheet_mapped_mask #o03)
(defconstant %sheet_withdrawn #o00)
(defconstant %sheet_managed #o01)
(defconstant %sheet_mapped #o02)

(defparameter $sheet-states #(:withdrawn :managed :mapped :unknown))

; Bit 2 is the "layed out" flag
(defconstant %layed_out #o04)

; Bits 3..5 are the event mask
(defconstant %sheet_event_mask #o70)
(defconstant %pointer_motion_mask #o10)
(defconstant %pointer_button_mask #o20)
(defconstant %keyboard_mask #o40)

; Bits 6..11 are the pointer cursor type
(defconstant %pointer_cursor_shift 6)
(defconstant %pointer_cursor_mask #o7700)

; Bits 12..13 are reserved for box layouts (see layouts/box-pane)
; define constant %equalize_widths  :: <integer> = #o10000;
; define constant %equalize_heights :: <integer> = #o20000;

; Bit 14 is the "mirror accepts children" flag
(defconstant %mirror_accepts_children #o40000)

; Bits 15..16 are reserved for fixed space requirements (see layouts/layout)
; define constant %fixed_width  :: <integer> = #o100000;
; define constant %fixed_height :: <integer> = #o200000;

; Bit 17 is presently unused
; define constant %presently_unused :: <integer> = #o400000;

; Bit 18 and 19 are the "accepts focus" and "keyboard navigation tab stop" flags
(defconstant %accepts_focus #o1000000)
(defconstant %tab_stop #o2000000)

(defconstant $initial-sheet-flags (logior %sheet_managed
             %pointer_motion_mask %pointer_button_mask %keyboard_mask
             %mirror_accepts_children %accepts_focus %tab_stop))

; Note: these are intentionally not open
(defgeneric sheet-flags (sheet))
(defgeneric (setf sheet-flags) (flags sheet))

(defmethod sheet-flags ((sheet sheet))
  (or (slot-value sheet 'flags) $initial-sheet-flags))

(defmethod (setf sheet-flags) (flags (sheet sheet))
  (setf (slot-value sheet 'flags) flags))


;/ Basic sheet implementation class

;; The portable SHEET is itself concrete, so its storage is in classes.lisp.
(defclass basic-sheet (sheet) ())

  ; This is the port to which the sheet has been grafted
  ;--- This should really be a %display slot (but see <basic-display>)
(defmethod port ((sheet sheet))
  (slot-value sheet 'port))

(defmethod (setf %port) (port (sheet sheet))
  (setf (slot-value sheet 'port) port))

(defmethod (setf port) (port (sheet sheet))
  (setf (%port sheet) port))

  ; #t if the sheet (and it's mirror, if it has one) has been mapped,
  ; #f otherwise (by "mapped" we mean "visible on the display" -- ignoring
  ; issues of occlusion, of course)
(defconstant +default-sheet-size+ 100)

  ; Default style, for when we create mediums and mirrors
(defun ensure-sheet-style (sheet)
  (or (slot-value sheet 'style-descriptor)
      (setf (slot-value sheet 'style-descriptor) (make-instance 'style-descriptor))))

  ; Help contexts and locators
  ; We store these as class slots in separate tables because we expect the
  ; number of UI objects that have distinct contexts and locators to be small.
  ; Pretending that these are slots lets users use 'help-context: #"foo"'
  ;--- Maybe just add a 'sheet-properties' slots for these and for documentation?
;; Use the existing per-sheet slots in CL: no global table retains a sheet.

;; Install the parent only after all child and mixin initializers have run.
(defmethod initialize-instance :around ((sheet sheet) &rest initargs &key parent)
  (declare (ignore initargs))
  (call-next-method)
  (when parent
    (setf (sheet-parent sheet) parent))
  sheet)

(defvar *pointer-cursors*)
(defgeneric initialize-sheet-geometry (sheet x y width height &key region transform))

; The flag initializations here need to be consonant with $initial-sheet-flags
(defmethod shared-initialize :after
    ((sheet sheet) slot-names
     &key x y width height region transform
          withdrawn-p (accepts-focus-p t) (tab-stop-p t) cursor
          foreground background text-style
          help-context help-source)
  (when (eq slot-names t)
    ; Be forgiving of things that pass in #f by mistake...
    (initialize-sheet-geometry
     sheet (or x 0) (or y 0)
     ;; Non-integer requirements (e.g. :fill) are resolved by layout.
     (if (integerp width) width +default-sheet-size+)
     (if (integerp height) height +default-sheet-size+)
     :region region :transform transform)
    (when (or foreground background text-style)
      (setf (slot-value sheet 'style-descriptor)
            (make-instance 'style-descriptor :foreground foreground
                           :background background :text-style text-style)))
    (unless accepts-focus-p
      ; If this sheet doesn't accept the focus, turn off the flag
      (setf (sheet-flags sheet) (logandc2 (sheet-flags sheet) %accepts_focus)))
    (unless tab-stop-p
      ; Ditto for the "tab stop" flag
      (setf (sheet-flags sheet) (logandc2 (sheet-flags sheet) %tab_stop)))
    (when cursor
      (setf (ldb (byte 6 %pointer_cursor_shift) (sheet-flags sheet))
            (or (position cursor *pointer-cursors*) 0)))
    (when withdrawn-p
      (setf (sheet-withdrawn-p sheet) t))
    (when help-context
      (setf (sheet-help-context sheet) help-context))
    (when help-source
      (setf (sheet-help-source sheet) help-source))))


(defmethod initialize-sheet-geometry
    ((sheet sheet) x y width height &key region transform)
  (setf (slot-value sheet 'region) (or region (make-bounding-box 0 0 width height))
        (slot-value sheet 'transform) (or transform (make-translation-transform x y)))
  (values))


(defgeneric sheet-destroyed-p (sheet))
(defmethod sheet-destroyed-p ((sheet sheet))
  (slot-value sheet 'destroyed-p))

(defmethod destroy-sheet ((sheet sheet))
  (labels ((destroy (sheet)
             (unless (sheet-destroyed-p sheet)
               (map nil #'destroy (sheet-children sheet))
               (do-destroy-sheet sheet)
               (setf (slot-value sheet 'destroyed-p) t))))
  ; First remove the sheet from its parent, then destroy the
  ; hierarchy under the sheet from the bottom up.  We are
  ; relying on the fact that removing the top sheet from its
  ; parent will degraft all the descendent sheets.
    (let ((parent (sheet-parent sheet)))
      (when parent
        (remove-child parent sheet)))
    (destroy sheet))
  (values))

(defmethod do-destroy-sheet ((sheet sheet))
  (setf (sheet-help-context sheet) nil
        (sheet-help-source sheet) nil)
  (values))


(defmethod (setf sheet-parent)
    ((parent sheet) (sheet sheet))
  (add-child parent sheet)
  parent)

(defmethod (setf sheet-parent)
    ((parent (eql nil)) (sheet sheet))
  (when (sheet-parent sheet)
    (remove-child (sheet-parent sheet) sheet))
  parent)


; By default, sheets have no children
(defmethod sheet-children ((sheet sheet))
  nil)


(defmethod (setf sheet-region) ((region region) (sheet sheet))
  (setf (slot-value sheet 'region) region)
  (note-region-changed sheet)
  region)

(defgeneric sheet-transform (sheet))
(defmethod sheet-transform ((sheet sheet))
  (slot-value sheet 'transform))

(defmethod (setf sheet-transform) ((transform transform) (sheet sheet))
  (setf (slot-value sheet 'transform) transform)
  (note-transform-changed sheet)
  transform)

; Returns the edges of the sheet in the sheet's own coordinate space
; Note that this is different from calling 'sheet-edges' on a sheet!
(defmethod box-edges ((sheet sheet))
  (box-edges (sheet-region sheet)))


(defgeneric sheet-state (sheet))
(defgeneric (setf sheet-state) (state sheet &key do-repaint clear))
(defgeneric repaint-within-parent (sheet &key clear))

(defmethod sheet-state ((sheet sheet))
  (let ((state (logand (sheet-flags sheet) %sheet_mapped_mask)))
    (aref $sheet-states state)))

(defmethod (setf sheet-state)
    (state (sheet sheet) &rest keys &key do-repaint clear)
  (declare (ignore do-repaint clear))
  (ecase state
    (:mapped (apply #'(setf sheet-mapped-p) t sheet keys))
    (:managed (apply #'(setf sheet-mapped-p) nil sheet keys))
    (:withdrawn (apply #'(setf sheet-withdrawn-p) t sheet keys)))
  state)

; Is the sheet mapped, i.e., is both grafted and visible on the display device
; (ignoring issues of occluding windows)?
(defmethod sheet-mapped-p ((sheet sheet))
  (= (logand (sheet-flags sheet) %sheet_mapped_mask) %sheet_mapped))

; Map sheets from the bottom up
; This can only move a sheet tree from the "managed" to the "mapped" state
(defmethod (setf sheet-mapped-p)
    ((mapped-p (eql t)) (sheet sheet)
     &key (do-repaint t) (clear do-repaint))
  ;--- We should really do something like this to protect unwary users
  #| assert(sheet-mapped?(sheet-parent(sheet)),
            "Attempting to map %= whose parent %= is unmapped",
            sheet, sheet-parent(sheet)); |#
  (let ((state (sheet-state sheet)))
    (unless (eq state :withdrawn)        ; sheet is withdrawn, stop here
      (map nil (lambda (child) (setf (sheet-mapped-p child :do-repaint nil) t))
           (sheet-children sheet))
      (when (eq state :managed)
        (setf (ldb (byte 2 0) (sheet-flags sheet)) %sheet_mapped)
        (note-sheet-mapped sheet)
        (when do-repaint
          (repaint-within-parent sheet :clear clear)))))
  t)

(defmethod note-sheet-mapped ((sheet sheet))
  (values))

;---*** Suspicious! Should maybe use 'sheet-device-parent'
(defmethod repaint-within-parent ((sheet sheet) &key (clear t))
  (let ((parent (sheet-parent sheet)))
    (when (and parent (sheet-mapped-p parent))
      (let ((frame (sheet-frame parent)))
        (cond ((and frame (frame-port frame))
               ;; Native widgets are reconciled and redrawn by the frame's port.
               (repaint parent))
              ((typep parent 'display)
               (repaint-sheet sheet (sheet-region sheet)))
              (t
               (let ((region (transform-region (sheet-transform sheet) (sheet-region sheet))))
                 (when clear
                   (clear-box* parent region))
                 (repaint-sheet parent region)))))))
  (values))


; Unmap sheets from the top down
; This can only move a sheet tree from the "mapped" to the "managed" state
(defmethod (setf sheet-mapped-p)
    ((mapped-p (eql nil)) (sheet sheet)
     &key (do-repaint t) (clear do-repaint))
  (let ((state (sheet-state sheet)))
    (unless (eq state :withdrawn)        ; sheet is withdrawn, stop here
      (when (eq state :mapped)
        (setf (ldb (byte 2 0) (sheet-flags sheet)) %sheet_managed)
        (note-sheet-unmapped sheet))
      (map nil (lambda (child) (setf (sheet-mapped-p child :do-repaint nil) nil))
           (sheet-children sheet))
      (when (and do-repaint (eq state :mapped))
        (repaint-within-parent sheet :clear clear))))
  nil)

;; The frame reader and the focus transition function load after sheets.
(declaim (ftype function frame-input-focus (setf frame-input-focus)))
(defmethod note-sheet-unmapped ((sheet sheet))
  ; If we're unmapping a sheet, make sure it doesn't hold the focus
  (let ((frame (sheet-frame sheet)))
    (when (and frame (eq sheet (frame-input-focus frame)))
      (setf (frame-input-focus frame) nil)))
  (values))


; Stronger than unmapped.  The sheet doesn't even participate in layout
(defmethod sheet-withdrawn-p ((sheet sheet))
  (= (logand (sheet-flags sheet) %sheet_mapped_mask) %sheet_withdrawn))

; Moves a sheet from "mapped" or "managed" to "withdrawn"
(defmethod (setf sheet-withdrawn-p)
    ((withdrawn-p (eql t)) (sheet sheet)
     &key (do-repaint t) (clear do-repaint))
  (let ((state (sheet-state sheet)))
    (unless (eq state :withdrawn)
      (setf (ldb (byte 2 0) (sheet-flags sheet)) %sheet_withdrawn)
      ; When we go into the withdrawn state, pass through unmapped first...
      (when (eq state :mapped)
        (note-sheet-unmapped sheet))
      ; Ensure all of the kids are unmapped (not withdrawn!)
      ; We do this so that layout is unaffected below the withdrawn sheet
      (map nil (lambda (child) (setf (sheet-mapped-p child) nil))
           (sheet-children sheet))
      (when (and do-repaint (eq state :mapped))
        (repaint-within-parent sheet :clear clear))))
  t)

; Moves a sheet from "withdrawn" to "managed" (_not_ to "mapped")
(defmethod (setf sheet-withdrawn-p)
    ((withdrawn-p (eql nil)) (sheet sheet) &key do-repaint clear)
  (declare (ignore do-repaint clear))
  (when (sheet-withdrawn-p sheet)
    (setf (ldb (byte 2 0) (sheet-flags sheet)) %sheet_managed)
    ; Ensure all of the kids are unwithdrawn, so that they can be
    ; moved into managed or mapped later
    (map nil (lambda (child) (setf (sheet-withdrawn-p child) nil))
         (sheet-children sheet)))
  nil)


; Returns #t only when 'allocate-space' has been run on the sheet
(defmethod sheet-layed-out-p ((sheet sheet))
  (logtest (sheet-flags sheet) %layed_out))

; Don't seal this, because layout needs to augment it
(defmethod (setf sheet-layed-out-p) (laid-out-p (sheet sheet))
  (setf (ldb (byte 1 2) (sheet-flags sheet)) (if laid-out-p 1 0))
  laid-out-p)


(defmethod sheet-accepts-focus-p ((sheet sheet))
  (logtest (sheet-flags sheet) %accepts_focus))

(defmethod (setf sheet-accepts-focus-p) (accepts-focus-p (sheet sheet))
  (setf (sheet-flags sheet)
        (logior (logandc2 (sheet-flags sheet) %accepts_focus)
                (if accepts-focus-p %accepts_focus 0)))
  accepts-focus-p)


(defgeneric sheet-tab-stop-p (sheet))
(defmethod sheet-tab-stop-p ((sheet sheet))
  (logtest (sheet-flags sheet) %tab_stop))


; This property allows certain mirrored sheets (e.g., Windows group boxes)
; to decline to have mirrors parented into them.  The interesting method
; is defined on <mirrored-sheet-mixin>.
; For unmirrored sheets, this must return #f.
(defgeneric sheet-mirror-accepts-children-p (sheet))
(defmethod sheet-mirror-accepts-children-p ((sheet sheet))
  nil)


(defgeneric sheet-event-mask (sheet))
(defgeneric (setf sheet-event-mask) (mask sheet))
(defmethod sheet-event-mask ((sheet sheet))
  (logand (sheet-flags sheet) %sheet_event_mask))

(defmethod (setf sheet-event-mask) ((mask integer) (sheet sheet))
  (setf (sheet-flags sheet)
        (logior (logandc2 (sheet-flags sheet) %sheet_event_mask)
                (logand mask %sheet_event_mask)))
  mask)


(defmethod display ((sheet sheet))
  (let ((top-sheet (top-level-sheet sheet)))
    (and top-sheet (not (eq sheet top-sheet)) (display top-sheet))))

; This method just provides a uniform protocol for setting the display
;--- Note that setting the display is done only during the grafting process
(defmethod (setf display) (display (sheet sheet))
  display)


;; Portable frames also keep an explicit owner on sheets without a top level.
(defmethod sheet-frame :around ((sheet sheet))
  (or (call-next-method)
      (let ((top-sheet (top-level-sheet sheet)))
        (and top-sheet (not (eq sheet top-sheet)) (sheet-frame top-sheet)))))

(defmethod (setf sheet-frame) (frame (sheet sheet))
  (declare (ignore frame))
  (error "Attempt to set frame of a non top-level sheet ~S" sheet))

(defmethod frame-manager ((sheet sheet))
  (let ((top-sheet (top-level-sheet sheet)))
    (and top-sheet (not (eq sheet top-sheet)) (frame-manager top-sheet))))


; Some mirrored sheets might have a "shell" that acts as it's external handle
(defmethod sheet-shell ((sheet sheet))
  sheet)

; This method allows a sheet to delegate its focus somewhere else.
; Most sheets just keep the focus themselves -- but not viewports
(defmethod sheet-input-focus ((sheet sheet))
  sheet)


(defmethod default-foreground ((sheet sheet))
  (let ((style (slot-value sheet 'style-descriptor)))
    (and style (default-foreground style))))

(defmethod (setf default-foreground) (fg (sheet sheet))
  (setf (default-foreground (ensure-sheet-style sheet)) fg))

(defmethod default-background ((sheet sheet))
  (let ((style (slot-value sheet 'style-descriptor)))
    (and style (default-background style))))

(defmethod (setf default-background) (bg (sheet sheet))
  (setf (default-background (ensure-sheet-style sheet)) bg))

(defmethod default-text-style ((sheet sheet))
  (let ((style (slot-value sheet 'style-descriptor)))
    (and style (default-text-style style))))

(defmethod (setf default-text-style) (ts (sheet sheet))
  (setf (default-text-style (ensure-sheet-style sheet)) ts))


;/ Help

(defmethod sheet-help-context ((sheet sheet))
  (slot-value sheet 'help-context))

(defmethod (setf sheet-help-context) (context (sheet sheet))
  (setf (slot-value sheet 'help-context) context))

(defmethod sheet-help-source ((sheet sheet))
  (slot-value sheet 'help-source))

(defmethod (setf sheet-help-source) (locator (sheet sheet))
  (setf (slot-value sheet 'help-source) locator))


;/ Cursors

(defparameter *pointer-cursors* (vector :default                ; must be at index 0
        :busy
        :vertical-scroll
        :horizontal-scroll
        :scroll-up
        :scroll-down
        :scroll-left
        :scroll-right
        :upper-left
        :upper-right
        :lower-left
        :lower-right
        :vertical-thumb
        :horizontal-thumb
        :button
        :prompt
        :move
        :position
        :i-beam
        :cross
        :starting
        :hand))

(defmethod sheet-cursor ((sheet sheet))
  (let ((index (ldb (byte 6 %pointer_cursor_shift) (sheet-flags sheet))))
    (or (slot-value sheet 'cursor) (aref *pointer-cursors* index))))

(declaim (ftype function do-set-sheet-cursor))
(defmethod (setf sheet-cursor) (cursor (sheet sheet))
  (unless (eq (sheet-cursor sheet) cursor)
    (when (port sheet)
      (do-set-sheet-cursor (port sheet) sheet cursor))
    (setf (slot-value sheet 'cursor) cursor
          (ldb (byte 6 %pointer_cursor_shift) (sheet-flags sheet))
          (or (position cursor *pointer-cursors*) 0)))
  cursor)


;/ Carets

;; The common caret slot and its accessors are shared with the caret protocol.
(defclass sheet-with-caret-mixin (abstract-sheet)
  ((caret :initarg :caret :initform nil)))

(declaim (ftype function make-caret))
(defmethod note-sheet-attached :after ((sheet sheet-with-caret-mixin))
  (when (eq (sheet-caret sheet) t)
    (setf (sheet-caret sheet) (make-caret (port sheet) sheet))))


;/ Genealogy

(defmethod sheet-child ((sheet sheet))
  (let* ((children (sheet-children sheet))
         (n-children (length children)))
    (assert (<= n-children 1) ()
            "The sheet ~S has more than one child" sheet)
    (unless (zerop n-children) (elt children 0))))


;--- Kludge so that sheets can be shared among multiple layouts
(defvar *old-layout* nil)
(defvar *wrapping-frame* nil)

(defun check-new-child (sheet child &optional (seen (make-hash-table :test #'eq)))
  ;; Layout panes can have children before their parent links are installed.
  ;; Validate the incoming tree before changing any ownership links.
  (check-type child sheet)
  (when (or (sheet-destroyed-p sheet) (sheet-destroyed-p child))
    (error "Cannot adopt a child in a destroyed hierarchy."))
  (when (sheet-ancestor-p sheet child)
    (error "Adding ~S under ~S would create a cycle." child sheet))
  (labels ((visit (node parent)
             (check-type node sheet)
             (when (or (eq node sheet) (gethash node seen)
                       (and (sheet-frame node) (not (eq (sheet-frame node) *wrapping-frame*)))
                       (and parent (sheet-parent node) (not (eq parent (sheet-parent node)))))
               (error "Duplicate, cyclic or already owned sheet ~S" node))
             (setf (gethash node seen) t)
             (map nil (lambda (kid) (visit kid node)) (sheet-children node))))
    (visit child nil)))

(defmethod add-child
    ((sheet sheet) (child sheet) &rest keys &key index &allow-other-keys)
  (declare (dynamic-extent keys) (ignore index))
  (check-new-child sheet child)
  (when (sheet-parent child)
    (cond ((and *old-layout* (sheet-ancestor-p child *old-layout*))
           ; If this child is parented into an old layout, just remove it
           (remove-child (sheet-parent child) child))
          (t
           (error "The sheet ~S already has a parent" child))))
  (apply #'do-add-child sheet child keys)
  (note-child-added sheet child)
  sheet)

(declaim (ftype function sheet-attached-p note-sheet-detached sheet-direct-mirror
                sheet-cached-device-region (setf sheet-cached-device-region)
                (setf sheet-cached-device-transform) raise-mirror lower-mirror))

(defgeneric graft-sheet (parent sheet))
(defgeneric degraft-sheet (parent sheet))

(defmethod note-child-added ((sheet sheet) (child sheet))
  (setf (slot-value child 'parent) sheet)
  (invalidate-cached-transforms child)
  (setf (sheet-layed-out-p sheet) nil)
  (when (or (sheet-frame sheet) (sheet-attached-p sheet))
    ; If the sheet we're adding is attached, attach the child as well
    (graft-sheet sheet child))
  (values))

; Attach the sheet all the way up to the display, and make sure all its
; children are attached as well.  Note that this doesn't map the sheet,
; because we don't want to willy-nilly pop windows up on the screen.
;--- Should this avoid grafting if the sheet is withdrawn?
(defmethod graft-sheet ((parent sheet) (sheet sheet))
  (setf (slot-value sheet 'frame) (if (typep parent 'display)
                                     (sheet-frame sheet)
                                     (sheet-frame parent))
        (%port sheet) (port parent)
        (display sheet) (display parent))
  (when (port sheet)
    (note-sheet-attached sheet))
  (map nil (lambda (child)
             (setf (slot-value child 'parent) sheet)
             (graft-sheet sheet child))        ; graft it, but don't map it
       (sheet-children sheet))
  (values))


(defmethod remove-child ((sheet sheet) (child sheet))
  (assert (eq (sheet-parent child) sheet) ()
          "The sheet ~S is not a child of ~S" child sheet)
  (do-remove-child sheet child)
  (note-child-removed sheet child)
  sheet)

(defmethod note-child-removed ((sheet sheet) (child sheet))
  (let ((frame (sheet-frame sheet)))
    (setf (sheet-layed-out-p sheet) nil)
    (when (or frame (sheet-attached-p sheet))
      (setf (sheet-mapped-p child) nil)
      (degraft-sheet sheet child))
    (setf (slot-value child 'parent) nil)
    (invalidate-cached-transforms child)
    (when frame
      (flet ((removed-p (target) (and target (sheet-ancestor-p target child))))
        (when (removed-p (pointer-capture frame)) (setf (pointer-capture frame) nil))
        (when (removed-p (frame-input-focus frame)) (setf (frame-input-focus frame) nil)))))
  (values))

(defmethod degraft-sheet ((parent sheet) (sheet sheet))
  (map nil (lambda (child) (degraft-sheet sheet child)) (sheet-children sheet))
  (when (port sheet)
    (note-sheet-detached sheet))
  (setf (sheet-layed-out-p sheet) nil)
  ; We remove the sheet from the display, but not from the port.  The
  ; reason is that we don't want to lose any closing-down events
  (setf (display sheet) nil
        (slot-value sheet 'frame) nil)
  (values))


(defmethod replace-child ((sheet sheet) (old-child sheet) (child sheet))
  (assert (eq (sheet-parent old-child) sheet) ()
          "The sheet ~S is not a child of ~S" old-child sheet)
  (check-new-child sheet child)
  (when (sheet-parent child)
    (cond ((and *old-layout* (sheet-ancestor-p child *old-layout*))
           ; If this child is parented into an old layout, just remove it
           (remove-child (sheet-parent child) child))
          (t
           (error "The sheet ~S already has a parent" child))))
  (do-replace-child sheet old-child child)
  (note-child-removed sheet old-child)
  (note-child-added sheet child)
  sheet)


;; Both mixins use lists, as do the portable layouts. Inherit from SHEET
;; so that their readers take precedence over the leaf default.
(defclass multiple-child-mixin (sheet)
  ((children :initform nil :reader sheet-children)))

(defmethod initialize-instance :after ((sheet multiple-child-mixin) &key children)
  (when children
    (setf (sheet-children sheet) children)))

(defmethod (setf sheet-children) (children (sheet multiple-child-mixin))
  (let ((old-children (sheet-children sheet))
        (new-children (map 'list #'identity children))
        (seen (make-hash-table :test #'eq)))
    (loop for (child . rest) on new-children do
      (when (member child rest)
        (error "Duplicate child ~S" child))
      (unless (member child old-children)
        (check-new-child sheet child seen)
        (when (sheet-parent child)
          (error "The sheet ~S already has a parent" child))))
    (setf (slot-value sheet 'children) new-children)
    (dolist (child old-children)
      (unless (member child new-children)
        (note-child-removed sheet child)))
    (dolist (child new-children)
      (unless (member child old-children)
        (note-child-added sheet child))))
  children)

(defmethod do-add-child
    ((sheet multiple-child-mixin) (child sheet) &key (index :end) &allow-other-keys)
  ;--- This might not get the Z-ordering right if the children overlap...
  (let* ((children (sheet-children sheet))
         (at (case index (:start 0) (:end (length children)) (t index))))
    (unless (and (integerp at) (<= 0 at (length children)))
      (error "Invalid child index ~S" index))
    (setf (slot-value sheet 'children)
          (append (subseq children 0 at) (cons child (nthcdr at children)))))
  (values))

(defmethod do-remove-child ((sheet multiple-child-mixin) (child sheet))
  (setf (slot-value sheet 'children) (remove child (sheet-children sheet)))
  (values))

(defmethod do-replace-child
    ((sheet multiple-child-mixin) (old-child sheet) (new-child sheet))
  (setf (slot-value sheet 'children)
        (substitute new-child old-child (sheet-children sheet)))
  (values))


(defclass single-child-mixin (sheet)
  ((children :initform nil :reader sheet-children)))

(defmethod initialize-instance :after ((sheet single-child-mixin) &key child)
  (when child
    (setf (sheet-child sheet) child)))

(defmethod (setf sheet-children) (children (sheet single-child-mixin))
  (assert (<= (length children) 1) ()
          "You can only add one child to the sheet ~S" sheet)
  (let ((old-child (sheet-child sheet))
        (new-child (unless (zerop (length children)) (elt children 0))))
    (unless (zerop (length children)) (check-type new-child sheet))
    (unless (eq old-child new-child)
      (cond ((and old-child new-child) (replace-child sheet old-child new-child))
            (old-child (remove-child sheet old-child))
            (new-child (add-child sheet new-child)))))
  children)

(defmethod sheet-child ((sheet single-child-mixin))
  (first (sheet-children sheet)))

(defmethod (setf sheet-child) (child (sheet single-child-mixin))
  (setf (sheet-children sheet) (when child (list child)))
  child)

(defmethod do-add-child
    ((sheet single-child-mixin) (child sheet) &key index &allow-other-keys)
  (declare (ignore index))
  (assert (null (sheet-children sheet)) ()
          "The single-child sheet ~S already has a child" sheet)
  (setf (slot-value sheet 'children) (list child))
  (values))

(defmethod do-remove-child ((sheet single-child-mixin) (child sheet))
  (setf (slot-value sheet 'children) nil)
  (values))

(defmethod do-replace-child
    ((sheet single-child-mixin) (old-child sheet) (new-child sheet))
  (setf (slot-value sheet 'children) (list new-child))
  (values))


;/ Traversing sheet regions

; When a sequence is used to store children, DUIM requires that the
; lowest sheets in the Z-ordering (bottom) be at the front of the sequence
(defun bottom-up-iteration-protocol (children)
  children)

; When a sequence is used to store children, DUIM requires that the
; highest sheets in the Z-ordering (top) be at the back of the sequence
(defun top-down-iteration-protocol (children)
  (reverse children))

; X and Y are in the coordinate system of SHEET
(defmethod child-containing-position ((sheet sheet) x y)
  (do-children-containing-position
   (lambda (child) (return-from child-containing-position child)) sheet x y)
  nil)

; X and Y are in the coordinate system of SHEET
(defmethod do-children-containing-position (function (sheet sheet) x y)
  (do-sheet-children
   (lambda (child)
     (when (sheet-mapped-p child)
       (multiple-value-bind (cx cy) (untransform-position (sheet-transform child) x y)
         (when (region-contains-position-p (sheet-region child) cx cy)
           (funcall function child)))))
   sheet :z-order :top-down))

; REGION is in the coordinate system of SHEET
(defmethod children-overlapping-region ((sheet sheet) (region region))
  (let ((result nil))
    (do-children-overlapping-region (lambda (child) (push child result)) sheet region)
    (nreverse result)))

; REGION is in the coordinate system of SHEET
(defmethod do-children-overlapping-region (function (sheet sheet) (region region))
  (cond ((everywhere-p region)
         (map nil function (sheet-mapped-children sheet)))
        ((not (region-empty-p region))
         (multiple-value-bind (left top right bottom) (box-edges region)
           (do-sheet-children
            (lambda (child)
              (when (sheet-mapped-p child)
                (multiple-value-bind (left1 top1 right1 bottom1) (box-edges child)
                  (multiple-value-bind (left2 top2 right2 bottom2)
                      (untransform-box (sheet-transform child) left top right bottom)
                    (when (ltrb-intersects-ltrb-p left1 top1 right1 bottom1
                                                  left2 top2 right2 bottom2)
                      (funcall function child))))))
            sheet :z-order :bottom-up))))
  (values))


;/ Sheet transforms

(declaim (ftype function sheet-transform))

; Returns the transform that maps SHEET's coordinate system all
; the way up to ANCESTOR
(defmethod sheet-delta-transform
    ((sheet sheet) (ancestor sheet))
  (let ((parent (sheet-parent sheet)))
    (cond ((eq sheet ancestor) +identity-transform+)
          ((eq parent ancestor) (sheet-transform sheet))
          ((not parent)
           (error "The sheet ~S is not an ancestor of ~S" ancestor sheet))
          (t
           ;---*** Why doesn't this call the local 'delta-transform' function?
           ;; CL composes outer after inner: apply the child's transform first.
           (compose-transforms (sheet-delta-transform parent ancestor)
                               (sheet-transform sheet))))))


;/ A little more genealogy

(defmethod sheet-ancestor-p ((sheet sheet) (putative-ancestor sheet))
  (loop for s = sheet then (sheet-parent s)
        while s thereis (eq s putative-ancestor)))


;/ Cached geometry

(defmethod note-region-changed ((sheet sheet))
  (invalidate-cached-regions sheet))

; Invalidate the cached device region for this sheet and its descendents
(defmethod invalidate-cached-regions ((sheet sheet))
  (invalidate-cached-region sheet)
  ; Once we hit a mirrored sheet that accepts children, then we know the
  ; regions below that sheet are "normalized", so we can stop smashing
  ; the cached regions
  (unless (and (sheet-direct-mirror sheet)
               (sheet-mirror-accepts-children-p sheet))
    (map nil #'invalidate-cached-regions (sheet-children sheet)))
  (values))

(defmethod invalidate-cached-region ((sheet sheet))
  (let ((region (sheet-cached-device-region sheet)))
    (when region
      (if (eq region +nowhere+)        ; it can happen...
          (setf (sheet-cached-device-region sheet) nil)
          (invalidate-box! region))))
  (values))


(defmethod note-transform-changed ((sheet sheet))
  (invalidate-cached-transforms sheet))

; Invalidate the cached device transform for this sheet and its descendents
(defmethod invalidate-cached-transforms ((sheet sheet))
  (invalidate-cached-transform sheet)
  ; Once we hit a mirrored sheet that accepts children, then we know the
  ; transforms below that sheet are "normalized", so we can stop smashing
  ; the cached transforms
  (unless (and (sheet-direct-mirror sheet)
               (sheet-mirror-accepts-children-p sheet))
    (map nil #'invalidate-cached-transforms (sheet-children sheet)))
  (values))

(defmethod invalidate-cached-transform ((sheet sheet))
  ; Changing the transform also invalidates the region
  (invalidate-cached-region sheet)
  (setf (sheet-cached-device-transform sheet) nil)
  (values))


;/ Functions that work on all sheets

(defmethod do-sheet-children (function (sheet sheet) &key z-order)
  (check-type z-order z-order)
  (let ((children (sheet-children sheet)))
    (map nil function (if (eq z-order :top-down)
                          (top-down-iteration-protocol children)
                          (bottom-up-iteration-protocol children))))
  (values))

; Bottom up (lowest in Z order), breadth-first recursive...
;; The reference actually performs depth-first preorder.
(defmethod do-sheet-tree (function (sheet sheet))
  (funcall function sheet)
  ; 'sheet-children' is defined to support the forward iteration protocol...
  (map nil (lambda (child) (do-sheet-tree function child)) (sheet-children sheet))
  (values))

; There's a "stopper" method on the <top-level-sheet> class
; that returns the top level sheet itself.
(defmethod top-level-sheet ((sheet sheet))
  (let ((parent (sheet-parent sheet)))
    (and parent (top-level-sheet parent))))

; Find the first ancestor of 'sheet' of the given class,
; or #f if there is no such ancestor
(defgeneric find-ancestor-of-type (sheet type))
(defmethod find-ancestor-of-type ((sheet sheet) type)
  (loop for s = (sheet-parent sheet) then (sheet-parent s)
        while s when (typep s type) return s))

(defgeneric sheet-mapped-children (sheet))
(defmethod sheet-mapped-children ((sheet sheet))
  (remove-if-not #'sheet-mapped-p (sheet-children sheet)))


;/ Raising and lowering

(defmethod raise-sheet ((sheet sheet) &key (activate t))
  (let ((parent (sheet-parent sheet)))
    (when parent
      (do-raise-sheet parent sheet :activate activate)))
  (let ((mirror (sheet-direct-mirror sheet)))
    (when mirror
      (raise-mirror (port sheet) sheet mirror :activate activate)))
  sheet)

(defmethod do-raise-sheet ((parent sheet) (sheet sheet) &key activate)
  (declare (ignore activate))
  (values))

(defmethod do-raise-sheet ((parent multiple-child-mixin) (sheet sheet) &key activate)
  (declare (ignore activate))
  ;; Dylan inserts at :start here, contrary to its top-down iteration protocol.
  ;; Keep hit testing and painting consistent: the last child is on top.
  (setf (slot-value parent 'children)
        (append (remove sheet (sheet-children parent)) (list sheet)))
  (values))


(defmethod lower-sheet ((sheet sheet))
  (let ((parent (sheet-parent sheet)))
    (when parent
      (do-lower-sheet parent sheet)))
  (let ((mirror (sheet-direct-mirror sheet)))
    (when mirror
      (lower-mirror (port sheet) sheet mirror)))
  sheet)

(defmethod do-lower-sheet ((parent sheet) (sheet sheet))
  (values))

(defmethod do-lower-sheet ((parent multiple-child-mixin) (sheet sheet))
  (setf (slot-value parent 'children)
        (cons sheet (remove sheet (sheet-children parent))))
  (values))
