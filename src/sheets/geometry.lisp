;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ User-level geometry, interacts correctly with layout (later)

(define-protocol <<sheet-geometry-protocol>> <<sheet-protocol>>
  ; Simple geometry changes
  function (sheet-position
    sheet :: <abstract-sheet>) (=> x :: <integer> y :: <integer>)
  function (set-sheet-position
    sheet :: <abstract-sheet> x :: <integer> y :: <integer>) (=>)
  function (sheet-size
    sheet :: <abstract-sheet>) (=> width :: <integer> height :: <integer>)
  function (set-sheet-size
    sheet :: <abstract-sheet> width :: <integer> height :: <integer>) (=>)
  function (sheet-edges
    sheet :: <abstract-sheet>)
 (=> left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>)
  function (set-sheet-edges
    sheet :: <abstract-sheet>
     left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>) (=>)
  ; Geometry propagation
  function (relayout-children
    sheet :: <abstract-sheet>) (=>)
  function (relayout-parent
    sheet :: <abstract-sheet> &key width height) (=> did-layout? :: <boolean>))


; Returns the position of the sheet in the parent's coordinate space
(defmethod sheet-position
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((transform (sheet-transform sheet))))
  (transform-position transform 0 0))

(defmethod set-sheet-position
    ((sheet <basic-sheet>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (width height) (sheet-size sheet))
  (set-sheet-edges sheet x y (+ x width) (+ y height)))

(defmethod sheet-size
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>) (height <integer>)))
  (box-size (sheet-region sheet)))

(defmethod set-sheet-size
    ((sheet <basic-sheet>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (x y) (sheet-position sheet))
  (set-sheet-edges sheet x y (+ x width) (+ y height)))

; Returns the edges of the sheet in the parent's coordinate space
; Note that this is different from calling 'box-edges' on a sheet!
(defmethod sheet-edges
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((transform (sheet-transform sheet))))
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (transform-box transform left top right bottom))

(defmethod set-sheet-edges
    ((sheet <basic-sheet>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (old-x old-y) (sheet-position sheet))
  (let ((new-transform nil)))
  (when (or (not (equal left old-x)) (not (equal top old-y)))
    (setf ; We would like to use volatile transformations here, but it's
    ; not really safe, since the current implementation of transformations
    ; is likely to cause them to be shared
    new-transform
      (compose-translation-with-transform
           (sheet-transform sheet) (- left old-x) (- top old-y))))
  (let ((width (- right left))) (declare (dylan-type width <integer>)))
  (let ((height (- bottom top))) (declare (dylan-type height <integer>)))
  (let ((new-region nil)))
  (unless (sheet-layed-out-to-size? sheet width height)
    (validate-sheet-size sheet width height)
    (multiple-value-bind (old-left old-top) (box-position sheet))
    (setf ; It should be safe to modify the sheet's region, since
    ; each sheet gets a fresh region when it is created
    new-region                                ; might cons a new region...
      (set-box-edges (sheet-region sheet)
                       old-left old-top (+ old-left width) (+ old-top height))))
  (dylan-case
    new-transform =>
      (setf (sheet-transform sheet) new-transform)
    ;---*** Should we do this?  It's intended to move mirrors for
    ;---*** sheets that have been "regrafted" even if their sheet
    ;---*** position has not changed
    ; sheet-direct-mirror(sheet) =>
    ;   update-mirror-transform(port(sheet), sheet, sheet-direct-mirror(sheet));
    otherwise =>
      nil)
  (when new-region
    (setf (sheet-region sheet) new-region)
    (funcall ; We need to relayout the kids only if the region changed.
    ; (Note that full-strength layout will take care of moving mirrors.)
    relayout-children sheet))
  ;--- A new transform could cause any of the mirrors to be incorrectly
  ;--- positioned, so currently we update them all. There must be a more
  ;--- efficient algorithm...
  (when new-transform
    (update-all-mirror-positions sheet)))


(defgeneric sheet-layed-out-to-size?
    ((sheet <abstract-sheet>) (width <integer>) (height <integer>)) (declare (dylan-modifiers open)))
 (=> layed-out? :: <boolean>)

(defmethod sheet-layed-out-to-size?
    ((sheet <basic-sheet>) (width <integer>) (height <integer>))
 (declare (dylan-results (layed-out? <boolean>)))
  (multiple-value-bind (old-width old-height) (box-size sheet))
  (and (equal ; We don't need to check 'sheet-layed-out?' here because this
  ; only get called for non-composite sheets
  width old-width) (equal height old-height)))


; On raw sheets, this doesn't need to do anything
(defmethod relayout-children
    ((pane <sheet>)) (declare (dylan-results))
  nil)


(defgeneric validate-sheet-size
    ((sheet <abstract-sheet>) (width <integer>) (height <integer>)) (declare (dylan-modifiers open))) (=>)

(defmethod validate-sheet-size
    ((sheet <sheet>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (ignore width height)
  nil)
