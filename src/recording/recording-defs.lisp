;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ New implementation of output recording

; Composite output records will have a transform (TX, TY) and a full bounding
; box (L, T, R, B).  (TX, TY) is effectively the record's "origin", which doesn't
; change when the region changes.  The region (L, T, R, B) might have a non-(0, 0)
; position; this can happen when a record gets added before (above or to the left)
; the previous value of (L, T).
;
; Creation of a composite record is as follows:
;  1) Initialize the bounding box BL, BT, BR, BB to (0, 0, 0, 0).
;  2) Fetch the current output history position into (RX, RY)
;  3) Create the output record with region = make-box(BL, BT, BR, BB) and
;     transform = make-[mutable-]translation(RX, RY).
;  4) Add the record to the parent.
;
; Adding a child record to a composite:
;  1) Add the new child.
;  2) Extend the region of the composite, if that's enabled.
;
; Leaf output records will have a transform (TX, TY) and a simple bounding
; box (W, H).  (TX, TY) acts as both the origin and, effectively, as the position.
; We don't need a full LTRB because we can't add a child to a leaf output record,
; so the region never changes.
;
; Output recording of leaf (e.g., graphics) records happens as follows:
;  1) Fetch the sheet's medium state from 'sheet-medium-state'.
;  2) Fetch the medium transform, and apply it to all the positions, distances,
;     and angles supplied by the user.
;  3) Compute the absolute bounding box edges in BL, BT, BR, BB.
;  4) Subtract (BL, BT) from all (x,y) positions, making them all relative to
;     the bounding box.
;  5) Fetch the current output history position into (RX, RY), which is the
;     position of the output record we will be adding the new record to.
;     ('do-with-output-record' continually updates the current history position.)
;  6) Subtract (RX, RY) from BL, BT, BR, BB, giving the bounding box in the
;     coordinates of the parent record.
;  7) Now compute (TX, TY) = (BL, BT) and (WIDTH, HEIGHT) = (BR - BL, BB - BT).
;  8) Create the output record with region = make-box(0, 0, WIDTH, HEIGHT) and
;     transform = make-[mutable-]translation(TX, TY), medium state, and the
;     various user-supplied positions, distances, and angles.
;  9) Add the record to the parent.
;
; The recording-medium compatibility adapter retains absolute user coordinates
; and an identity initial record transform.  This preserves RECORD-ARGUMENTS and
; existing formatting clients; subsequent record and ancestor transforms are
; still composed normally during replay and selection.


;/ Output record protocol classes

(defclass abstract-output-record (abstract-sheet) ())

; The protocol class for all output records
(defclass output-record (sheet abstract-output-record) ())

; The protocol class for output records that store other output records
(defclass composite-output-record (output-record) ())

; The protocol class for output records that are leaves.
(defclass leaf-output-record (output-record) ())

(defun output-record-p (object) (typep object 'output-record))
(defun composite-output-record-p (object) (typep object 'composite-output-record))
(defun leaf-output-record-p (object) (typep object 'leaf-output-record))

(export '(abstract-output-record output-record composite-output-record leaf-output-record
          output-record-p composite-output-record-p leaf-output-record-p
          replay-output-record hit-test-output-record output-record-children
          add-output-record clear-output-history refined-position-test
          highlight-output-record erase-output-record recompute-region
          do-recompute-region update-region-for-new-child
          update-region-for-changed-child record-medium-state
          medium-state-brush medium-state-pen medium-state-clipping-region
          medium-state-text-style with-record-medium-state
          sheet-recording-p sheet-drawing-p sheet-output-history
          sheet-output-record sheet-medium-state sheet-highlighted-record
          output-history-p output-history-sheet recording-pane sheet-element sheet-child-count
          call-with-record-group))

;; Unlike the sheet algorithm above, the CL medium stores absolute coordinates
;; and applies the supplied transform during replay and selection.
(defgeneric replay-output-record (record medium &key transform clip)
  (:documentation "Replay in insertion order. CLIP is a device rectangle or bounding box.
Fonts, dash lengths and widths are in device units. Lines clip their centerlines;
filled rectangles require a rectilinear transform. Returns RECORD."))

(defgeneric hit-test-output-record (record x y &key transform clip medium)
  (:documentation "Return the frontmost leaf at device coordinates X,Y, or NIL.
Supply a metrics MEDIUM for text. Strokes test their envelope, not dash gaps."))

(defgeneric add-output-record (sheet record))
(defgeneric clear-output-history (object))
(defgeneric refined-position-test (record x y))
(defgeneric highlight-output-record (record sheet state))
(defgeneric erase-output-record (record sheet))
(defgeneric recompute-region (record))
(defgeneric do-recompute-region (record))
(defgeneric update-region-for-new-child (record child))
(defgeneric update-region-for-changed-child (record child old-left old-top old-right old-bottom))
(defgeneric record-medium-state (record))
(defgeneric sheet-recording-p (sheet))
(defgeneric (setf sheet-recording-p) (value sheet))
(defgeneric sheet-drawing-p (sheet))
(defgeneric (setf sheet-drawing-p) (value sheet))
(defgeneric sheet-output-history (sheet))
(defgeneric (setf sheet-output-history) (record sheet))
(defgeneric sheet-output-record (sheet))
(defgeneric (setf sheet-output-record) (record sheet))
(defgeneric sheet-medium-state (sheet))
(defgeneric (setf sheet-medium-state) (state sheet))
(defgeneric sheet-highlighted-record (sheet))
(defgeneric (setf sheet-highlighted-record) (record sheet))
(defgeneric output-history-p (record))
(defgeneric output-history-sheet (record))
(defgeneric (setf output-history-sheet) (sheet record))
(defgeneric sheet-element (record index))
(defgeneric sheet-child-count (record &key fast))
