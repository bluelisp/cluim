;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(output-record-element-mixin composite-output-record-mixin
          basic-leaf-record basic-composite-record record-state
          note-child-added-1 note-child-removed-1 copy-display-state
          recompute-contents-ok find-child-output-record))

;/ Output record element mixin

; A mixin for output records that can be stored by other output records --
; in practice, _all_ output records use this.
; Note that this must follow <composite-output-record-mixin> in any CPL.
;---*** Do we need a port/graft/sheet slot for use by gadget records, etc?
(defclass output-record-element-mixin (abstract-output-record)
  (; We cache the device transform, but the device region is so rarely
   ; used it's not worth the extra slot
   (record-device-transform :initform nil)
   (record-background :initarg :background :initform nil)
   (record-redisplay-state :initform nil :accessor record-redisplay-state)))

(defmethod do-destroy-sheet ((record output-record-element-mixin))
  (values))

(defmethod default-background ((record output-record-element-mixin))
  (slot-value record 'record-background))

(defmethod (setf default-background) (background (record output-record-element-mixin))
  ; If we're removing background highlighting, fill in the old background by hand
  (setf (slot-value record 'record-background) background)
  ; Portable replay performs the corresponding repaint when a real sheet is attached.
  background)

; Most 'handle-repaint' methods start with this in order to display their
; backgrounds correctly.  Note that this function gets called with the
; medium's transform set up to cause drawing to happen in the right place.
(defmethod repaint-background ((record output-record-element-mixin) (medium medium))
  (when (default-background record)
    ;---*** This is not right, methinks (see 'with-record-medium-state')
    (with-drawing-options (medium :brush (default-background record)
                                  :pen +solid-pen+ :clipping-region +everywhere+)
      (multiple-value-call #'draw-rectangle medium (box-edges record) :filled t))))

(defmethod (setf sheet-parent) ((parent output-record) (record output-record-element-mixin))
  (add-child parent record)
  parent)

(defmethod (setf sheet-parent) ((parent (eql nil)) (record output-record-element-mixin))
  (when (sheet-parent record)
    (remove-child (sheet-parent record) record))
  nil)

; By default, output records have no children
(defmethod sheet-children ((record output-record-element-mixin))
  #())

(defmethod sheet-child-count ((record output-record-element-mixin) &key fast)
  (declare (ignore fast))
  0)

(defmethod sheet-element ((record output-record-element-mixin) index)
  (declare (ignore index))
  nil)

;---*** Shouldn't allow setting the region of a leaf record this way!
(defmethod (setf sheet-region) ((region region) (record output-record-element-mixin))
  (let ((parent (sheet-parent record)))
    (multiple-value-bind (old-left old-top old-right old-bottom)
        (if parent (sheet-edges record) (box-edges record))
      (setf (slot-value record 'region) region)
      (note-region-changed record)
      (when parent
        (update-region-for-changed-child parent record old-left old-top old-right old-bottom))))
  region)

(defmethod note-region-changed ((record output-record-element-mixin))
  ; Don't do anything.  Let the layout protocol take care of notifying
  ; our parent of relevant changes.
  (invalidate-cached-regions record)
  (values))

(defmethod box-edges ((record output-record-element-mixin))
  (box-edges (sheet-region record)))

(defmethod (setf sheet-transform) ((transform transform) (record output-record-element-mixin))
  (let ((parent (sheet-parent record)))
    (multiple-value-bind (old-left old-top old-right old-bottom)
        (if parent (sheet-edges record) (box-edges record))
      (setf (slot-value record 'transform) transform)
      (note-transform-changed record)
      (when parent
        (update-region-for-changed-child parent record old-left old-top old-right old-bottom))))
  transform)

(defmethod note-transform-changed ((record output-record-element-mixin))
  ; Don't do anything.  Let the layout protocol take care of notifying
  ; our parent of relevant changes.
  (invalidate-cached-transforms record)
  (values))

(defmethod sheet-device-region ((record output-record))
  (transform-region (sheet-device-transform record) (sheet-region record)))

(defmethod invalidate-cached-region ((record output-record))
  (values))

(defmethod sheet-device-transform ((record output-record))
  (or (slot-value record 'record-device-transform)
      (let* ((parent (sheet-parent record))
             ; If this record has a parent, transform the (dx,dy) by the
             ; sheet->parent transform
             (transform (if parent
                            (compose-transforms (sheet-device-transform parent)
                                                (sheet-transform record))
                            (sheet-transform record))))
        ; Cache and return the result
        (setf (slot-value record 'record-device-transform) transform))))

(defmethod invalidate-cached-transform ((record output-record))
  (setf (slot-value record 'record-device-transform) nil)
  (values))

(defmethod sheet-delta-transform ((record output-record) (ancestor output-record))
  (cond ((eq record ancestor) +identity-transform+)
        ((eq (sheet-parent record) ancestor) (sheet-transform record))
        ((sheet-parent record)
         (compose-transforms (sheet-delta-transform (sheet-parent record) ancestor)
                             (sheet-transform record)))
        (t (error "The record ~S has no ancestor ~S" record ancestor))))

(defmethod do-sheet-children (function (record output-record) &key z-order)
  (declare (ignore function z-order))
  (values))

; Depth-first preorder (the historical comment called this breadth-first).
(defmethod do-sheet-tree (function (record output-record))
  (funcall function record)
  (values))

; For output records, this returns the sheet that holds the output history
(defmethod top-level-sheet ((record output-record-element-mixin))
  (loop for current = record then (sheet-parent current)
        while current
        when (output-history-p current)
          return (output-history-sheet current)))

(defmethod sheet-attached-p ((record output-record-element-mixin))
  (and (top-level-sheet record) t))

(defmethod sheet-mapped-p ((record output-record-element-mixin))
  (and (top-level-sheet record) t))

(defmethod (setf sheet-mapped-p) (mapped-p (record output-record-element-mixin)
                                  &key do-repaint clear)
  (declare (ignore mapped-p do-repaint clear))
  (error "You can't explicitly set the mapped flag for output records"))

(defmethod sheet-cursor ((record output-record-element-mixin))
  :default)

(defmethod (setf sheet-cursor) (cursor (record output-record-element-mixin))
  cursor)

(defmethod sheet-caret ((record output-record-element-mixin))
  nil)

(defmethod raise-sheet ((record output-record-element-mixin) &key (activate t))
  (let ((parent (sheet-parent record)))
    (when parent (do-raise-sheet parent record :activate activate)))
  record)

(defmethod lower-sheet ((record output-record-element-mixin))
  (let ((parent (sheet-parent record)))
    (when parent (do-lower-sheet parent record)))
  record)

; For specialization by graphics output records, for example
; (X,Y) is in the coordinate system of the record
(defmethod refined-position-test ((record output-record-element-mixin) x y)
  (declare (ignore x y))
  t)

(defparameter +highlighting-pen+ (make-pen :width 1))

; For specialization by graphics output records, for example
; State is HIGHLIGHT: or UNHIGHLIGHT:
; The original XOR brush is still a
; backend placeholder, so both operations draw the same contrasting outline.
(defmethod highlight-output-record
    ((record output-record-element-mixin) sheet state)
  (declare (ignore state))
  (let ((medium (sheet-medium sheet)))
    (when medium
      (multiple-value-bind (left top right bottom) (box-edges record)
        ;--- Would it be better to recursively maintain the proper transform
        ;--- on the medium itself?  This would require 'do-highlight' methods...
        (multiple-value-call #'draw-rectangle medium
          (transform-box (sheet-device-transform record) left top right bottom)
          #| ---*** brush: $xor-brush, |#
          :filled nil))))
  record)

;/ Getting and setting output record positions

; Returns sheet's edges relative to its parent
(defmethod sheet-edges ((record output-record-element-mixin))
  (multiple-value-call #'transform-box (sheet-transform record) (box-edges record)))

; Sets the sheet's edges.  LTRB is relative to parent
(defmethod set-sheet-edges ((record output-record-element-mixin) left top right bottom)
  ; Untransform the edges w.r.t. the parent transform
  ; Modify the existing region (if possible) and note the change
  (multiple-value-call #'(setf sheet-region)
    (multiple-value-call #'set-box-edges (sheet-region record)
      (untransform-box (sheet-transform record) left top right bottom))
    record)
  ; We don't cache regions, but we have to invalidate transforms
  (values))

; Returns the sheet position relative to its parent
(defmethod sheet-position ((record output-record-element-mixin))
  (multiple-value-call #'transform-position (sheet-transform record)
    (box-position (sheet-region record))))

; Sets the sheet's position by hacking its transform.  XY is relative to parent
(defmethod set-sheet-position ((record output-record-element-mixin) x y)
  ; Modify the existing transform (if possible) and note the change.
  ; Note that, since the position is encoded in both the transform and
  ; the region, we need to be a bit careful
  (multiple-value-bind (old-x old-y) (sheet-position record)
    (setf (sheet-transform record)
          (compose-transforms (make-translation-transform (- x old-x) (- y old-y))
                              (sheet-transform record))))
  (values))

(defmethod sheet-size ((record output-record-element-mixin))
  (box-size (sheet-region record)))

(defmethod set-sheet-size ((record output-record-element-mixin) width height)
  ; Modify the existing region (if possible) and note the change.
  ; The new size gets added to the right and bottom
  (multiple-value-bind (left top) (box-edges record)
    (setf (sheet-region record)
          (set-box-edges (sheet-region record) left top (+ left width) (+ top height))))
  (values))

(defmethod sheet-bounds ((record output-record))
  (multiple-value-bind (left top right bottom)
      (multiple-value-call #'transform-box (sheet-device-transform record) (box-edges record))
    (declare (ignore right bottom))
    (multiple-value-bind (width height) (box-size (sheet-region record))
      (values left top width height))))

(defmethod compose-space ((record output-record))
  (box-size record))

(defmethod allocate-space ((record output-record) x y width height)
  (set-sheet-position record x y)
  (set-sheet-size record width height)
  record)

;/ Composite output record mixin

; Note that this must precede <output-record-element-mixin> in any CPL.
(defclass composite-output-record-mixin (abstract-output-record) ())

(defmethod add-child ((record output-record) (child output-record) &rest keys &key index
                      &allow-other-keys)
  (declare (ignore index))
  (assert (null (sheet-parent child)) () "The record ~S already has a parent" child)
  (assert (not (sheet-ancestor-p record child)) ()
          "Adding ~S under ~S would create a cycle" child record)
  (apply #'do-add-child record child keys)
  (note-child-added record child)
  record)

(defgeneric note-child-added-1 (record child))
(defmethod note-child-added ((record output-record) (child output-record))
  (note-child-added-1 record child)
  (invalidate-cached-transforms child)
  (values))

(defmethod note-child-added ((record composite-output-record-mixin) (child output-record))
  (call-next-method)
  (update-region-for-new-child record child))

(defmethod note-child-added-1 ((record output-record) (child output-record))
  (setf (slot-value child 'parent) record)
  (values))

(defmethod remove-child ((record output-record) (child output-record))
  (assert (eq (sheet-parent child) record) ()
          "The record ~S is not a child of ~S" child record)
  (multiple-value-bind (old-left old-top old-right old-bottom) (sheet-edges child)
    (do-remove-child record child)
    (note-child-removed record child)
    (when (typep record 'composite-output-record-mixin)
      (update-region-for-changed-child record child old-left old-top old-right old-bottom)))
  record)

(defmethod note-child-removed ((record output-record) (child output-record))
  (setf (slot-value child 'parent) nil)
  (invalidate-cached-transforms child)
  (values))

(defgeneric note-child-removed-1 (record child))
(defmethod note-child-removed-1 ((record output-record) (child output-record))
  (declare (ignore record child))
  (values))

(defmethod replace-child ((record output-record) (old-child output-record) (new-child output-record))
  (assert (eq (sheet-parent old-child) record) ()
          "The record ~S is not a child of ~S" old-child record)
  (assert (null (sheet-parent new-child)) ()
          "The record ~S already has a parent" new-child)
  (multiple-value-bind (old-left old-top old-right old-bottom) (sheet-edges old-child)
    (do-replace-child record old-child new-child)
    (note-child-removed record old-child)
    (note-child-added record new-child)
    (update-region-for-changed-child record new-child old-left old-top old-right old-bottom))
  record)

(defmethod child-containing-position ((record output-record) x y)
  (do-children-containing-position
   (lambda (child) (return-from child-containing-position child)) record x y)
  nil)

(defmethod children-overlapping-region ((record output-record) (region region))
  (let ((children nil))
    (do-children-overlapping-region (lambda (child) (push child children)) record region)
    (nreverse children)))

;---*** Does setting the edges of a composite need to notify any kids?
;---*** Does setting the edges of a composite need to notify any kids?
;---*** Yes, in order to cause gadget records to move properly...
;---*** Does setting the size of a composite need to notify any kids?
;; Composite records inherit the setters above. Gadget records can
;; specialize NOTE-TRANSFORM-CHANGED for positioning.

(defmethod do-raise-sheet ((parent output-record) (record output-record) &key activate)
  (declare (ignore activate))
  (values))

(defmethod do-lower-sheet ((parent output-record) (record output-record))
  (values))

;/ Repainting

; Repainting an output record first normalizes the drawing state, then
; calls 'handle-repaint'
; This could establish a clipping region for the supplied region, but I
; think it's better to be fast.  The user can easily do that himself.
(defmethod repaint-sheet ((record output-record) (region region))
  (let* ((sheet (top-level-sheet record))
         (medium (and sheet (sheet-medium sheet))))
    ; Put a mutable transform into the sheet's medium so that the
    ; 'handle-repaint' method on composite records can be more efficient
    ;; Replay composes the individual record transforms in CL.
    (when medium (replay-output-record record medium :clip region)))
  record)

;; The original normalizer handled the replay region before dispatch:
; Return a new (mutable) bounding box for the region if possible,
; otherwise just return an immutable bounded region
; If we've been asked to replay everything, set the replay
; region to the viewport
; If the replay region is itself an output record, make a
; new region in the proper coordinate system
(defmethod repaint-sheet-region ((record output-record) (region region)
                                 &key medium force-p)
  (declare (ignore force-p))
  (when medium (replay-output-record record medium :clip region))
  record)

; All we do here is call 'handle-repaint' on the children within the region,
; keeping the medium transform set up correctly.
(defmethod handle-repaint ((record composite-output-record-mixin) (medium medium) (region region))
  ; If there's a non-default background, fill it in now
  ;; REPLAY-OUTPUT-RECORD handles the background and descendants together.
  (replay-output-record record medium :clip region))

;; The original bounding-box specialization relied on the mutable region:
; 'normalize-repaint-region' might have given us a mutable bounding box,
; in which case we can avoid consing intermediate regions

;/ Geometry maintenance

; Updates the region of RECORD to be large enough to hold the new child,
; recursively propagating the region expansion up the output record tree.
(defmethod update-region-for-new-child ((record output-record-element-mixin) child)
  (let ((first-child (zerop (1- (sheet-child-count record :fast t)))))
    ; Get the new child's box into the record's coordinate system
    (multiple-value-bind (cleft ctop cright cbottom) (sheet-edges child)
      ; If this is the first child, we must always set the
      ; bounding rectangle of the parent
      (if first-child
          (setf (slot-value record 'region) (make-bounding-box cleft ctop cright cbottom))
          (multiple-value-bind (rleft rtop rright rbottom) (box-edges record)
            ; Don't bother to change the edges if we're not growing
            (unless (ltrb-contains-ltrb-p rleft rtop rright rbottom cleft ctop cright cbottom)
              (setf (slot-value record 'region)
                    (make-bounding-box (min rleft cleft) (min rtop ctop)
                                       (max rright cright) (max rbottom cbottom)))))))
    (note-region-changed record)
    ;; The original propagation guarded the parent update this way:
    ; Inform the parent only in the case where we actually grew or
    ; added the initial child
    (let ((parent (sheet-parent record)))
      (when parent
        (multiple-value-call #'update-region-for-changed-child parent record
          (sheet-edges record)))))
  (values))

; Updates the region of RECORD to be reflect the change in the child's size,
; growing or shrinking RECORD's region as necessary, and recursively propagating
; the region change up the output record tree.
; Child's old edges are passed in parent's coordinate system because their
; reference point may have changed.
;---*** Make sure this really works!
(defmethod update-region-for-changed-child
    ((record output-record-element-mixin) child old-left old-top old-right old-bottom)
  (declare (ignore child old-left old-top old-right old-bottom))
  ; We must recompute the region if the child is not completely contained
  ; or if it used to "define" one of the old edges.
  ;; The default recomputes from the remaining children in both cases.
  (update-region-for-changed-child-1 record))

;---*** Make sure this really works!
(defgeneric update-region-for-changed-child-1 (record))
(defmethod update-region-for-changed-child-1 ((record output-record-element-mixin))
  ; Compute the box that will hold all of the children
  (let ((old-edges (multiple-value-list (sheet-edges record)))
        (seen nil) (left 0) (top 0) (right 0) (bottom 0))
    (do-sheet-children
     (lambda (child)
       (multiple-value-bind (cl ct cr cb) (sheet-edges child)
         (if seen
             (setf left (min left cl) top (min top ct)
                   right (max right cr) bottom (max bottom cb))
             (setf left cl top ct right cr bottom cb seen t))))
     record)
    (unless seen (setf left 0 top 0 right 0 bottom 0))
    ;---*** Are left/top/right/bottom in the correct coordinate system here?
    (setf (slot-value record 'region) (make-bounding-box left top right bottom))
    (note-region-changed record)
    (let ((parent (sheet-parent record)))
      ; Pass these coordinates in parent's coordinate system
      (when parent (apply #'update-region-for-changed-child parent record old-edges))))
  (values))

; This is for adjusting extents after a bunch of leaves have been moved.
; It starts by recomputing all the regions _down_ the output record tree,
; then notifying _up_ the tree if there was a change.
;---*** Make sure this really works!
(defmethod recompute-region ((record output-record-element-mixin))
  (let ((old-edges (multiple-value-list (sheet-edges record))))
    (do-recompute-region record)
    (let ((parent (sheet-parent record)))
      (when parent (apply #'update-region-for-changed-child parent record old-edges))))
  record)

(defmethod do-recompute-region ((record output-record-element-mixin))
  (box-edges record))

;---*** Make sure this really works!
(defmethod do-recompute-region ((record composite-output-record-mixin))
  (let ((seen nil) (left 0) (top 0) (right 0) (bottom 0))
    (do-sheet-children
     (lambda (child)
       (multiple-value-bind (cl ct cr cb) (do-recompute-region child)
         (multiple-value-bind (cl ct cr cb)
             (transform-box (sheet-transform child) cl ct cr cb)
           (if seen
               (setf left (min left cl) top (min top ct)
                     right (max right cr) bottom (max bottom cb))
               (setf left cl top ct right cr bottom cb seen t)))))
     record)
    (unless seen (setf left 0 top 0 right 0 bottom 0))
    ;---*** Are left/top/right/bottom in the correct coordinate system here?
    (setf (slot-value record 'region) (make-bounding-box left top right bottom))
    (note-region-changed record)
    (values left top right bottom)))

;/ Default methods for incremental redisplay
(defgeneric copy-display-state (record old-is-ok))
(defmethod copy-display-state ((record output-record) old-is-ok)
  (declare (ignore old-is-ok))
  nil)
(defmethod recompute-contents-ok ((record output-record)) nil)
(defgeneric find-child-output-record (record use-old-children record-class &rest initargs))
(defmethod find-child-output-record ((record output-record) use-old-children record-class
                                     &rest initargs &key &allow-other-keys)
  (declare (ignore use-old-children record-class initargs))
  nil)

;/ Basic output record classes

(defclass record-state ()
  ((brush :initarg :brush :initform +foreground+ :reader medium-state-brush)
   (pen :initarg :pen :initform +solid-pen+ :reader medium-state-pen)
   (clipping-region :initarg :clipping-region :initform +everywhere+
                    :reader medium-state-clipping-region)
   (text-style :initarg :text-style :initform +default-text-style+
               :reader medium-state-text-style)))

;; MEDIUM-STATE is already the medium's internal structure in the CL sheets
;; layer, so the immutable recording snapshot is named RECORD-STATE.

(defclass basic-leaf-record (output-record-element-mixin leaf-output-record)
  ((record-state :initarg :medium-state :initarg :record-state
                 :initform (make-instance 'record-state) :reader record-medium-state)))

(defclass basic-composite-record
    (composite-output-record-mixin output-record-element-mixin composite-output-record) ())

;---*** CLIM intersects the medium clipping region with the record clipping record
(defmacro with-record-medium-state ((medium record) &body body)
  (let ((state (gensym "STATE")) (saved (gensym "SAVED")))
    `(let* ((,state (record-medium-state ,record))
            (,saved (medium-merged-text-style ,medium)))
       (unwind-protect
            (with-drawing-options
                (,medium :brush (medium-state-brush ,state)
                         :pen (medium-state-pen ,state)
                         :clipping-region (medium-state-clipping-region ,state))
              (setf (medium-merged-text-style ,medium) (medium-state-text-style ,state))
              ,@body)
         (setf (medium-merged-text-style ,medium) ,saved)))))
