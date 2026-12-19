;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Output record element mixin

; A mixin for output records that can be stored by other output records --
; in practice, _all_ output records use this.
; Note that this must follow <composite-output-record-mixin> in any CPL.
;---*** Do we need a port/graft/sheet slot for use by gadget records, etc?
(defclass <output-record-element-mixin> (<abstract-output-record>) ((dylan-slot
  sealed slot sheet-parent :: false-or (<output-record>) = nil ,
    :init-keyword :parent ,
    :setter %parent-setter) (dylan-slot
  sealed slot sheet-region :: <region> = make-bounding-box (0 , 0 , 0 , 0) ,
    :init-keyword :region ,
    :setter %region-setter) (dylan-slot
  sealed slot sheet-transform :: <transform> = make-translation-transform (0 , 0) ,
    :init-keyword :transform ,
    :setter %transform-setter) (dylan-slot
  ; We cache the device transform, but the device region is so rarely
  ; used it's not worth the extra slot
  sealed slot %device-transform :: false-or (<transform>) = nil) (dylan-slot
  sealed slot default-background :: false-or (<ink>) = nil ,
    :init-keyword :background ,
    :setter %background-setter) (dylan-slot
  sealed slot record-redisplay-state = nil)) (declare (dylan-modifiers open abstract)))

(defmethod do-destroy-sheet ((record <output-record-element-mixin>)) (declare (dylan-results))
  nil)

(defmethod default-background-setter
    ((background (false-or <ink>)) (record <output-record-element-mixin>))
 (declare (dylan-results (background (false-or <ink>))))
  (setf (%background record) background)
  ; If we're removing background highlighting, fill in the old background by hand
  (unless background
    (let ((sheet (top-level-sheet record))))
    (let ((medium (sheet-medium sheet))))
    (dynamic-bind (equal (medium-brush medium) (medium-background medium))
                  (equal (medium-pen medium) $solid-pen)
                  (equal (medium-clipping-region medium) $everywhere)
      (multiple-value-bind (left top right bottom) (box-edges record))
      (transform-coordinates! (sheet-device-transform record)
                             left top right bottom)
      (draw-rectangle medium left top right bottom :filled? t)))
  (repaint-sheet record $everywhere)
  background)

; Most 'handle-repaint' methods start with this in order to display their
; backgrounds correctly.  Note that this function gets called with the
; medium's transform set up to cause drawing to happen in the right place.
(defmethod repaint-background
    ((record <output-record-element-mixin>) (medium <medium>)) (declare (dylan-results))
  (dynamic-bind (equal (medium-brush medium) (default-background record))
                (equal (medium-pen medium) $solid-pen)
                (equal (funcall ;---*** This is not right, methinks (see 'with-record-medium-state')
                medium-clipping-region medium) $everywhere)
    (multiple-value-bind (left top right bottom) (box-edges record))
    (draw-rectangle medium left top right bottom :filled? t)))


(defmethod sheet-parent-setter
    ((parent <output-record>) (record <output-record-element-mixin>))
 (declare (dylan-results (parent <output-record>)))
  (add-child parent record)
  parent)

(defmethod sheet-parent-setter
    ((parent (eql nil)) (record <output-record-element-mixin>))
 (declare (dylan-results (parent (singleton nil))))
  (remove-child (sheet-parent record) record)
  nil)

; By default, output records have no children
(defmethod sheet-children
    ((record <output-record-element-mixin>)) (declare (dylan-results (children <vector>)))
  (vector))

(defmethod sheet-child-count
    ((record <output-record-element-mixin>) &key fast?) (declare (dylan-results (count <integer>)))
  (ignore fast?)
  0)


;---*** Shouldn't allow setting the region of a leaf record this way!
(defmethod sheet-region-setter
    ((region <region>) (record <output-record-element-mixin>)) (declare (dylan-results (region <region>)))
  (setf (%region record) region)
  (note-region-changed record)
  region)

(defmethod note-region-changed
    ((record <output-record-element-mixin>)) (declare (dylan-results))
  ; Don't do anything.  Let the layout protocol take care of notifying
  ; our parent of relevant changes.
  nil)

(defmethod box-edges
    ((record <output-record-element-mixin>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges (sheet-region record)))


(defmethod sheet-transform-setter
    ((transform <transform>) (record <output-record-element-mixin>))
 (declare (dylan-results (transform <transform>)))
  (setf (%transform record) transform)
  (setf (%device-transform record) nil)
  (note-transform-changed record)
  transform)

(defmethod note-transform-changed
    ((record <output-record-element-mixin>)) (declare (dylan-results))
  ; Don't do anything.  Let the layout protocol take care of notifying
  ; our parent of relevant changes.
  nil)


(defmethod sheet-device-region
    ((record <output-record>)) (declare (dylan-results (region <region>)))
  (transform-region (sheet-device-transform record) (sheet-region record)))

(defmethod invalidate-cached-region ((record <output-record>)) (declare (dylan-results))
  nil)


(defmethod sheet-device-transform
    ((record <output-record>)) (declare (dylan-results (transform <transform>)))
  (or (%device-transform record)
  (progn
      (let ((dx 0)))
      (let ((dy 0)))
      (let ((rec record)))
      (let ((parent record)))
      (block return
        (loop while t do
          (setf parent (sheet-parent parent))
          (unless parent
            (return))
          (funcall ; If this record has a parent, transform the (dx,dy) by the
          ; sheet->parent transform
          transform-coordinates! (sheet-transform rec) dx dy)
          (setf rec parent)))
      (setf (%device-transform ; Cache and return the result
      record) (make-translation-transform dx dy)))))

(defmethod invalidate-cached-transform ((record <output-record>)) (declare (dylan-results))
  (setf (%device-transform record) nil))


(defmethod sheet-delta-transform
    ((record <output-record>) (ancestor <output-record>)) (declare (dylan-results (transform <transform>)))
  (cond ((eq (sheet-parent record) ancestor)
    (sheet-transform record))
  (t
    (let ((dx 0)))
    (let ((dy 0)))
    (let ((parent record)))
    (block return
      (loop while t do
        (setf parent (sheet-parent parent))
        (unless parent
          (error "The sheet %= has no parent" record))
        (transform-coordinates! (sheet-transform record) dx dy)
        (setf record parent)
        (when (eq record ancestor)
          (return))))
    (make-translation-transform dx dy))))


(defmethod do-sheet-children
    ((function <function>) (record <output-record>)
     &key (z-order <z-order> nil)) (declare (dylan-results))
  nil)

(defmethod do-sheet-tree ((function <function>) (record <output-record>)) (declare (dylan-results))
  (dynamic-extent function)
  (function record))


; For output records, this returns the sheet that holds the output history
(defmethod top-level-sheet
    ((record <output-record-element-mixin>)) (declare (dylan-results (sheet (false-or <sheet>))))
  (block return
    (loop while t do
      (unless record
        (return nil))
      (when (output-history? record)
        (return (output-history-sheet record)))
      (setf record (sheet-parent record)))))


(defmethod sheet-attached?
    ((record <output-record-element-mixin>))
 (declare (dylan-results (mapped? <boolean>)))
  (and (top-level-sheet record) t))

(defmethod sheet-mapped?
    ((record <output-record-element-mixin>))
 (declare (dylan-results (mapped? <boolean>)))
  (and (top-level-sheet record) t))

(defmethod sheet-mapped?-setter
    ((mapped? <boolean>) (record <output-record-element-mixin>)
     &key (do-repaint? t) (clear? do-repaint?))
 (declare (dylan-results (mapped? <boolean>)))
  (ignore mapped? do-repaint? clear?)
  (error "You can't explicitly set the 'mapped?' flag for output records"))


(defmethod sheet-cursor
    ((record <output-record-element-mixin>)) (declare (dylan-results (cursor <cursor>)))
  :|default|)

(defmethod sheet-cursor-setter
    ((cursor <cursor>) (record <output-record-element-mixin>)) (declare (dylan-results (cursor <cursor>)))
  cursor)


(defmethod sheet-caret
    ((record <output-record-element-mixin>)) (declare (dylan-results (caret (singleton nil))))
  nil)


(defmethod raise-sheet
    ((record <output-record-element-mixin>) &key (activate? t))
 (declare (dylan-results (record <output-record>)))
  (let ((parent (sheet-parent record))))
  (when parent
    (do-raise-sheet parent record :activate? activate?))
  (repaint-sheet parent record)
  record)

(defmethod lower-sheet
    ((record <output-record-element-mixin>)) (declare (dylan-results (record <output-record>)))
  (let ((parent (sheet-parent record))))
  (when parent
    (do-lower-sheet parent record))
  (repaint-sheet parent record)
  record)


; For specialization by graphics output records, for example
; (X,Y) is in the coordinate system of the record
(defgeneric refined-position-test
    ((record <abstract-output-record>) x y) (declare (dylan-modifiers open))) (=> true? :: <boolean>)

(defmethod refined-position-test
    ((record <output-record-element-mixin>) x y) (declare (dylan-results (true? <boolean>)))
  (ignore x y)
  t)

(defconstant $highlighting-pen (make <pen> :width 1) (declare (dylan-type $highlighting-pen <standard-pen>)))

(defgeneric highlight-output-record
    ((record <abstract-output-record>) (sheet <abstract-sheet>) state) (declare (dylan-modifiers open))) (=>)

; For specialization by graphics output records, for example
(defmethod highlight-output-record
    ((record <output-record-element-mixin>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (funcall ; State is HIGHLIGHT: or UNHIGHLIGHT:
  ignore state)
  (let ((medium (sheet-medium sheet))))
  (multiple-value-bind (left top right bottom) (box-edges record))
  ;--- Would it be better to recursively maintain the proper transform
  ;--- on the medium itself?  This would require 'do-highlight' methods...
  (let ((transform (sheet-device-transform record))))
  (transform-coordinates! transform left top right bottom)
  (with-drawing-options medium #| ---*** brush: $xor-brush, |# :pen $highlighting-pen
    (draw-rectangle medium left top right bottom :filled? nil)))


;/ Getting and setting output record positions

; Returns sheet's edges relative to its parent
(defmethod sheet-edges
    ((record <output-record-element-mixin>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges record))
  (transform-box (sheet-transform record) left top right bottom))

; Sets the sheet's edges.  LTRB is relative to parent
(defmethod set-sheet-edges
    ((record <output-record-element-mixin>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-results))
  ; Untransform the edges w.r.t. the parent transform
  (multiple-value-bind (left top right bottom) (untransform-box (sheet-transform record) left top right bottom))
  (setf (funcall ; Modify the existing region (if possible) and note the change
  sheet-region record)
    (set-box-edges (sheet-region record) left top right bottom))
  (funcall ; We don't cache regions, but we have to invalidate transforms
  invalidate-cached-transforms record))


; Returns the sheet position relative to its parent
(defmethod sheet-position
    ((record <output-record-element-mixin>))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind (x y) (box-position (sheet-region record)))
  (transform-position (sheet-transform record) x y))

; Sets the sheet's position by hacking its transform.  XY is relative to parent
(defmethod set-sheet-position
    ((record <output-record-element-mixin>) (x <integer>) (y <integer>)) (declare (dylan-results))
  ; Modify the existing transform (if possible) and note the change.
  ; Note that, since the position is encoded in both the transform and
  ; the region, we need to be a bit careful
  (multiple-value-bind (old-x old-y) (sheet-position record))
  (let ((dx (- x old-x))))
  (let ((dy (- y old-y))))
  (setf (sheet-transform record)
    (compose-translation-into! dx dy (sheet-transform record)))
  (invalidate-cached-transforms record))


(defmethod sheet-size
    ((record <output-record-element-mixin>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (box-size (sheet-region record)))

(defmethod set-sheet-size
    ((record <output-record-element-mixin>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges record))
  (ignore right bottom)
  (let ((right (+ left width))))
  (let ((bottom (+ top height))))
  (setf (funcall ; Modify the existing region (if possible) and note the change.
  ; The new size gets added to the right and bottom
  sheet-region record)
    (set-box-edges (sheet-region record) left top right bottom)))


;/ Composite output record mixin

; Note that this must precede <output-record-element-mixin> in any CPL.
(defclass <composite-output-record-mixin> (<abstract-output-record>) () (declare (dylan-modifiers open abstract)))

(defmethod add-child
    ((record <output-record>) (child <output-record>) &rest keys &key index)
 (declare (dylan-results (record <output-record>)))
  (ignore index)
  (assert (not (sheet-parent child))
         "The record %= already has a parent" child)
  (apply do-add-child record child keys)
  (note-child-added record child)
  record)

(defmethod note-child-added
    ((record <output-record>) (child <output-record>)) (declare (dylan-results))
  (note-child-added-1 record child))

(defmethod note-child-added
    ((record <composite-output-record-mixin>) (child <output-record>)) (declare (dylan-results))
  (next-method)
  (update-region-for-new-child record child))

(defmethod note-child-added-1
    ((record <output-record>) (child <output-record>)) (declare (dylan-results))
  nil)

(defmethod note-child-added-1
    ((record <output-record>) (child <output-record-element-mixin>)) (declare (dylan-results))
  (next-method)
  (setf (%parent child) record))


(defmethod remove-child
    ((record <output-record>) (child <output-record>))
 (declare (dylan-results (record <output-record>)))
  (assert (eq (sheet-parent child) record)
         "The sheet %= is not a child of %=" child record)
  (do-remove-child record child)
  (note-child-removed record child)
  record)

(defmethod note-child-removed
    ((record <output-record>) (child <output-record>)) (declare (dylan-results))
  (note-child-removed-1 record child))

(defmethod note-child-removed
    ((record <composite-output-record-mixin>) (child <output-record>)) (declare (dylan-results))
  (next-method)
  (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
  (transform-coordinates! (sheet-transform child) cleft ctop cright cbottom)
  (update-region-for-changed-child record child cleft ctop cright cbottom))

(defmethod note-child-removed-1
    ((record <output-record>) (child <output-record>)) (declare (dylan-results))
  nil)

(defmethod note-child-removed-1
    ((record <output-record>) (child <output-record-element-mixin>)) (declare (dylan-results))
  (next-method)
  (setf (%parent child) nil))


(defmethod replace-child
    ((record <output-record>) (old-child <output-record>) (new-child <output-record>))
 (declare (dylan-results (record <output-record>)))
  (do-replace-child record old-child new-child)
  (note-child-removed record old-child)
  (note-child-added record new-child)
  record)


(defmethod child-containing-position
    ((record <output-record>) (x <real>) (y <real>))
 (declare (dylan-results (child (false-or <output-record>))))
  (block return
    (do-children-containing-position
      (lambda (child) (return child))
       record x y)
    nil))

(defmethod children-overlapping-region
    ((record <output-record>) (region <region>)) (declare (dylan-results (children <sequence>)))
  (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
  (do-children-overlapping-region
    (lambda (child) (add! children child))
     record region)
  children)


;---*** Does setting the edges of a composite need to notify any kids?
(defmethod set-sheet-edges
    ((record <composite-output-record-mixin>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-results))
  (next-method))

;---*** Does setting the edges of a composite need to notify any kids?
;---*** Yes, in order to cause gadget records to move properly...
(defmethod set-sheet-position
    ((record <composite-output-record-mixin>) (x <integer>) (y <integer>)) (declare (dylan-results))
  (next-method))

;---*** Does setting the size of a composite need to notify any kids?
(defmethod set-sheet-size
    ((record <composite-output-record-mixin>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (next-method))


(defmethod raise-sheet
    ((record <output-record>) &key (activate? t))
 (declare (dylan-results (record <output-record>)))
  (let ((parent (sheet-parent record))))
  (when parent
    (do-raise-sheet parent record :activate? activate?))
  record)

(defmethod do-raise-sheet
    ((parent <output-record>) (record <output-record>) &key (activate? t)) (declare (dylan-results))
  (ignore activate?)
  nil)

(defmethod lower-sheet ((record <output-record>)) (declare (dylan-results (record <output-record>)))
  (let ((parent (sheet-parent record))))
  (when parent
    (do-lower-sheet parent record))
  record)

(defmethod do-lower-sheet
    ((parent <output-record>) (record <output-record>)) (declare (dylan-results))
  nil)


;/ Repainting

; Repainting an output record first normalizes the drawing state, then
; calls 'handle-repaint'
; This could establish a clipping region for the supplied region, but I
; think it's better to be fast.  The user can easily do that himself.
(defmethod repaint-sheet
    ((record <output-record>) (region <region>) &key medium force?) (declare (dylan-results))
  (ignore force?)
  (let ((sheet (top-level-sheet record))))
  (let ((medium (or medium (sheet-medium sheet)))))
  (let ((region (normalize-repaint-region region sheet))))
  ; Put a mutable transform into the sheet's medium so that the
  ; 'handle-repaint' method on composite records can be more efficient
  (multiple-value-bind (tx ty) (transform-position (sheet-device-transform record) 0 0))
  (let ((transform (make <mutable-translation-transform> :tx tx :ty ty))))
  (dynamic-bind (equal (medium-transform medium) transform)
    (handle-repaint record medium region))
  (let ((_port (port sheet))))
  (when _port
    (force-display _port)))

; Return a new (mutable) bounding box for the region if possible,
; otherwise just return an immutable bounded region
(defmethod normalize-repaint-region
    (region (sheet <sheet>)) (declare (dylan-results (region <region>)))
  (dylan-case
    (everywhere? region) =>
      ; If we've been asked to replay everything, set the replay
      ; region to the viewport
      (let ((region (or (sheet-viewport-region sheet) (sheet-region sheet)))))
      (cond ((bounding-box? region) (bounding-box region)) (t region))
    (output-record? region) =>
      ; If the replay region is itself an output record, make a
      ; new region in the proper coordinate system
      (multiple-value-bind (left top right bottom) (box-edges region))
      (transform-coordinates! (sheet-device-transform region)
                             left top right bottom)
      (make-bounding-box left top right bottom)
    otherwise =>
      (cond ((bounding-box? region) (bounding-box region)) (t region))))

; All we do here is call 'handle-repaint' on the children within the region,
; keeping the medium transform set up correctly.
(defmethod handle-repaint
    ((record <composite-output-record-mixin>) (medium <medium>) (region <region>)) (declare (dylan-results))
  ; If there's a non-default background, fill it in now
  (when (default-background record)
    (repaint-background record medium))
  (do-children-overlapping-region
    (lambda (child)
       (multiple-value-bind (cx cy) (transform-position (sheet-transform child) 0 0))
       (setf (medium-transform medium)
         (compose-translation-into! cx cy (medium-transform medium)))
       (handle-repaint child medium (untransform-region (sheet-transform child) region))
       (setf (medium-transform medium)
         (compose-translation-into! (- cx) (- cy) (medium-transform medium))))
     record region))

; 'normalize-repaint-region' might have given us a mutable bounding box,
; in which case we can avoid consing intermediate regions
(defmethod handle-repaint
    ((record <composite-output-record-mixin>) (medium <medium>) (region <bounding-box>)) (declare (dylan-results))
  (when (default-background record)
    (repaint-background record medium))
  (do-children-overlapping-region
    (lambda (child)
       (let ((transform (sheet-transform child))))
       (multiple-value-bind (cx cy) (transform-position transform 0 0))
       (setf (medium-transform medium)
         (compose-translation-into! cx cy (medium-transform medium)))
       (untransform-region! transform region)
       (handle-repaint child medium region)
       (transform-region! transform region)
       (setf (medium-transform medium)
         (compose-translation-into! (- cx) (- cy) (medium-transform medium))))
     record region))


;/ Geometry maintenance

; Updates the region of RECORD to be large enough to hold the new child,
; recursively propagating the region expansion up the output record tree.
(defmethod update-region-for-new-child
    ((record <output-record-element-mixin>) child) (declare (dylan-results))
  (multiple-value-bind (rleft rtop rright rbottom) (box-edges record))
  (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
  (funcall ; Get the new child's box into the record's coordinate system
  transform-coordinates! (sheet-transform child)
                         cleft ctop cright cbottom)
  (let ((first-child? (equal (sheet-child-count record :fast? t) 1))))
  (let ((growing? (and (not first-child?)
      (not (ltrb-contains-ltrb? rleft rtop rright rbottom
                             cleft ctop cright cbottom))))))
  (dylan-case
    first-child? =>
      (setf (funcall ; If this is the first child, we must always set the
      ; bounding rectangle of the parent
      sheet-region record)
        (set-box-edges (sheet-region record)
                         cleft ctop cright cbottom))
    growing? =>
      (setf (funcall ; Don't bother to change the edges if we're not growing
      sheet-region record)
        (set-box-edges (sheet-region record)
                         (min rleft cleft) (min rtop ctop)
                         (max rright cright) (max rbottom cbottom))))
  ; Inform the parent only in the case where we actually grew or
  ; added the initial child
  (let ((parent (sheet-parent record))))
  (when (and parent (or first-child? growing?))
    (transform-coordinates! (sheet-transform record)
                           rleft rtop rright rbottom)
    (update-region-for-changed-child parent record
                                    rleft rtop rright rbottom)))

; Updates the region of RECORD to be reflect the change in the child's size,
; growing or shrinking RECORD's region as necessary, and recursively propagating
; the region change up the output record tree.
; Child's old edges are passed in parent's coordinate system because their
; reference point may have changed.
;---*** Make sure this really works!
(defmethod update-region-for-changed-child
    ((record <output-record-element-mixin>) child
     old-left old-top old-right old-bottom) (declare (dylan-results))
  (multiple-value-bind (rleft rtop rright rbottom) (box-edges record))
  (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
  (transform-coordinates! (sheet-transform child)
                         cleft ctop cright cbottom)
  ; We must recompute the region if the child is not completely contained
  ; or if it used to "define" one of the old edges.
  (when (or (or (or (or (not (ltrb-contains-ltrb? rleft rtop rright rbottom
                             cleft ctop cright cbottom))
        (equal old-left rleft))
        (equal old-top rtop))
        (equal old-right rright))
        (equal old-bottom rbottom))
    (update-region-for-changed-child-1 record)))

;---*** Make sure this really works!
(defmethod update-region-for-changed-child-1
    ((record <output-record-element-mixin>)) (declare (dylan-results))
  (multiple-value-bind (old-left old-top old-right old-bottom) (box-edges record))
  (let ((once? nil)))
  (let ((left $largest-coordinate)) (declare (dylan-type left <integer>)))
  (let ((top $largest-coordinate)) (declare (dylan-type top <integer>)))
  (let ((right $smallest-coordinate)) (declare (dylan-type right <integer>)))
  (let ((bottom $smallest-coordinate)) (declare (dylan-type bottom <integer>)))
  (progn
    (local (local-method compute-child-region (child)
            (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
            (transform-coordinates! (sheet-transform child)
                                   cleft ctop cright cbottom)
            (min! left cleft)
            (min! top ctop)
            (max! right cright)
            (max! bottom cbottom)
            (setf once? t)))
    (unless once?
      (setf left 0)
      (setf top 0)
      (setf right 0)
      (setf bottom 0))
    (funcall ; Compute the box that will hold all of the children
    do-sheet-children compute-child-region record))
  (setf (funcall ;---*** Are left/top/right/bottom in the correct coordinate system here?
  sheet-region record)
    (set-box-edges (sheet-region record) left top right bottom))
  (let ((parent (sheet-parent record))))
  (when parent
    (funcall ; Pass these coordinates in parent's coordinate system
    transform-coordinates! (sheet-transform record)
                           old-left old-top old-right old-bottom)
    (update-region-for-changed-child parent record
                                    old-left old-top old-right old-bottom)))

; This is for adjusting extents after a bunch of leaves have been moved.
; It starts by recomputing all the regions _down_ the output record tree,
; then notifying _up_ the tree if there was a change.
;---*** Make sure this really works!
(defmethod recompute-region ((record <output-record-element-mixin>)) (declare (dylan-results))
  (multiple-value-bind (old-left old-top old-right old-bottom) (box-edges record))
  (do-recompute-region record)
  (let ((parent (sheet-parent record))))
  (when parent
    (transform-coordinates! (sheet-transform record)
                           old-left old-top old-right old-bottom)
    (update-region-for-changed-child parent record
                                    old-left old-top old-right old-bottom)))

(defmethod do-recompute-region
    ((record <output-record-element-mixin>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges record))

;---*** Make sure this really works!
(defmethod do-recompute-region
    ((record <composite-output-record-mixin>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((once? nil)))
  (let ((left $largest-coordinate)) (declare (dylan-type left <integer>)))
  (let ((top $largest-coordinate)) (declare (dylan-type top <integer>)))
  (let ((right $smallest-coordinate)) (declare (dylan-type right <integer>)))
  (let ((bottom $smallest-coordinate)) (declare (dylan-type bottom <integer>)))
  (progn
    (local (local-method recompute-child-region (child)
            (multiple-value-bind (cleft ctop cright cbottom) (do-recompute-region child))
            (transform-coordinates! (sheet-transform child)
                                   cleft ctop cright cbottom)
            (min! left cleft)
            (min! top ctop)
            (max! right cright)
            (max! bottom cbottom)
            (setf once? t)))
    (do-sheet-children recompute-child-region record))
  (unless once?
    (setf left 0)
    (setf top 0)
    (setf right 0)
    (setf bottom 0))
  (setf (funcall ;---*** Are left/top/right/bottom in the correct coordinate system here?
  sheet-region record)
    (set-box-edges (sheet-region record) left top right bottom))
  (values left top right bottom))


;/ Default methods for incremental redisplay

(defmethod copy-display-state ((record <output-record>) old-is-ok?)
  (ignore old-is-ok?)
  nil)

(defmethod recompute-contents-ok ((record <output-record>))
  nil)

(defmethod find-child-output-record
    ((record <output-record>) use-old-children? record-class
     &rest initargs &key)
  (ignore use-old-children? record-class initargs)
  nil)


;/ Basic output record classes

(defclass <basic-leaf-record>
  (<output-record-element-mixin>
   <leaf-output-record>) ((dylan-slot
  sealed slot record-medium-state :: <medium-state> ,
    :required-init-keyword :medium-state)) (declare (dylan-modifiers open abstract primary)))

(defclass <basic-composite-record>
  (<composite-output-record-mixin>
   <output-record-element-mixin>
   <composite-output-record>) () (declare (dylan-modifiers open abstract primary)))


(defclass <medium-state> (<object>) ((dylan-slot
  sealed slot medium-state-brush ,
    :required-init-keyword :brush) (dylan-slot
  sealed slot medium-state-pen ,
    :required-init-keyword :pen) (dylan-slot
  sealed slot medium-state-clipping-region ,
    :required-init-keyword :clipping-region) (dylan-slot
  sealed slot medium-state-text-style ,
    :required-init-keyword :text-style)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<medium-state>))
(define-domain initialize sealed <medium-state>)

;---*** CLIM intersects the medium clipping region with the record clipping record
(define-macro with-record-medium-state
  (dylan-brace (with-record-medium-state ? (equal state:name ?) medium:expression ? record:expression ? : body))
    => (dylan-brace (progn
           (let ((? nil))) (equal state (record-medium-state ? record))
           (dynamic-bind (equal (medium-brush ? medium) (medium-state-brush ? state))
                         (equal (medium-pen ? medium) (medium-state-pen ? state))
                         (equal (medium-clipping-region ? medium)
                           (medium-state-clipping-region ? state))
             ? body)))
  (dylan-brace (with-record-medium-state ? medium:expression ? record:expression ? : body))
    => (dylan-brace (progn
           (let ((_state (record-medium-state ? record))))
           (dynamic-bind (equal (medium-brush ? medium) (medium-state-brush _state))
                         (equal (medium-pen ? medium) (medium-state-pen _state))
                         (equal (medium-clipping-region ? medium)
                           (medium-state-clipping-region _state))
             ? body))))
