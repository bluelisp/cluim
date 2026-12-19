;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(tree-record tree-output-history index-for-position index-for-child))

;/ "Coordinate sorted sets"

; '%children' kept in "lexicographic" order based on the bottom right corner
; of each child.  '%maximum-height' is the height of the tallest child.
(defclass tree-record (basic-composite-record)
  ((children :initform (make-array 0 :adjustable t :fill-pointer 0))
   (maximum-height :initform 0)))

;; TREE-RECORD is directly instantiable in CLOS; no concrete subclass factory is
;; needed.  Its storage remains separate from SEQUENCE-RECORD's insertion order.
(defmethod record-vector ((record tree-record))
  (slot-value record 'children))

(defmethod initialize-instance :after ((record tree-record) &key children)
  (when children (setf (sheet-children record) children)))

(defmethod sheet-children ((record tree-record))
  (copy-seq (record-vector record)))

;--- Do we need a fast way to clear an output record?
(defmethod (setf sheet-children) (children (record tree-record))
  (loop until (zerop (length (record-vector record))) do
    (remove-child record (aref (record-vector record) 0)))
  ; Reset the region before adding the new children
  (setf (slot-value record 'region) (make-bounding-box 0 0 0 0)
        (slot-value record 'maximum-height) 0)
  (map nil (lambda (child) (add-child record child)) children)
  children)

(defmethod sheet-child-count ((record tree-record) &key fast)
  (declare (ignore fast))
  (length (record-vector record)))

(defmethod sheet-element ((record tree-record) index)
  (aref (record-vector record) index))

(defun tree-bottom-right (child)
  (multiple-value-bind (left top right bottom) (sheet-edges child)
    (declare (ignore left top))
    (values right bottom)))

(defmethod do-add-child ((record tree-record) (child output-record)
                         &key (index :end) &allow-other-keys)
  (let* ((children (record-vector record))
         (count (length children)))
    (setf (slot-value record 'maximum-height)
          (max (slot-value record 'maximum-height) (box-height child)))
    (multiple-value-bind (left top right bottom) (sheet-edges child)
      ; Quick check for doing output at the bottom of the window
      (let ((at (index-for-position children right bottom)))
        (unless (eq index :start)
          ; Make sure that the new child comes after any child it overlaps
          ; so that replaying happens in the right order.
          (loop for i from at below count do
            (multiple-value-bind (ol ot or ob) (sheet-edges (aref children i))
              (when (ltrb-intersects-ltrb-p left top right bottom ol ot or ob)
                (setf at (1+ i))))))
        (sequence-insert-at children child at))))
  (values))

(defmethod do-remove-child ((record tree-record) (child output-record))
  (let* ((children (record-vector record))
         (index (or (index-for-child children child)
                    ; If we couldn't find it with the binary search, try
                    ; again the hard way.  If these things were more
                    ; disciplined with respect to managing overlapping
                    ; records, we wouldn't have to resort to this.
                    (position child children :test #'eq))))
    (when index
      (loop for i from index below (1- (length children)) do
        (setf (aref children i) (aref children (1+ i))))
      (vector-pop children)
      (setf (slot-value record 'maximum-height)
            (reduce #'max children :key #'box-height :initial-value 0))))
  (values))

(defmethod do-replace-child ((record tree-record) (old-child output-record)
                             (new-child output-record))
  ; Sorted replacement is removal followed by insertion, as in the original.
  (do-remove-child record old-child)
  (do-add-child record new-child)
  (values))

;---*** Arg! We don't have our hands on the child at this point!
; (define-method note-transform-changed
;                (child (record <tree-record>))
;   (bind ((children (slot-value record %children))
;          (proper-index (index-for-child children child)))
;     (unless proper-index                                        ;this guy's misfiled now
;       (with-box-edges (left top right bottom) child
;         (ignore left top)
;         (set! proper-index (index-for-position children right bottom)))
;       (bind ((index (find-key children (curry id? child))))
;         (if (> index proper-index)
;             (for ((i+1 = index then i)
;                   (i = (- index 1) then (- i 1))
;                   (until (= i+1 proper-index)))
;               (set! (element children i+1) (element children i)))
;             (for ((i = index then i+1)
;                   (i+1 = (+ index 1) then (+ i+1 1))
;                   (until (= i proper-index)))
;               (set! (element children i) (element children i+1))))
;         (set! (element children proper-index) child)))))
;; RECOMPUTE-REGION now performs the explicit reordering.

(defmethod do-sheet-children (function (record tree-record) &key z-order)
  (check-type z-order z-order)
  (let ((children (record-vector record)))
    (if (eq z-order :top-down)
        (loop for i downfrom (1- (length children)) to 0 do (funcall function (aref children i)))
        (map nil function children)))
  (values))

; Breadth-first recursive...
;; The traversal is depth-first preorder.
(defmethod do-sheet-tree (function (record tree-record))
  (funcall function record)
  (map nil (lambda (child) (do-sheet-tree function child)) (record-vector record))
  (values))

; X and Y are in the coordinate system of the tree record
(defmethod do-children-containing-position (function (record tree-record) x y)
  ; The simple reverse walk is also correct when transforms have changed since
  ; insertion; the old maximum-height early exits could then miss a child.
  (let ((children (record-vector record)))
    (loop for i downfrom (1- (length children)) to 0 do
      (let ((child (aref children i)))
        ; Get the position into the coordinate system of the child
        ;; SHEET-EDGES instead transforms the child's box into the tree's coordinates.
        (multiple-value-bind (left top right bottom) (sheet-edges child)
          (when (ltrb-contains-position-p left top right bottom x y)
            (funcall function child))))))
  (values))

; The region is in the coordinate system of the tree record
(defmethod do-children-overlapping-region (function (record tree-record) (region region))
  (cond ((everywhere-p region) (map nil function (record-vector record)))
        ((not (region-empty-p region))
         (multiple-value-bind (left top right bottom) (box-edges region)
           (map nil (lambda (child)
                      (multiple-value-bind (cleft ctop cright cbottom) (sheet-edges child)
                        (when (ltrb-intersects-ltrb-p left top right bottom
                                                      cleft ctop cright cbottom)
                          (funcall function child))))
                (record-vector record)))))
  (values))

(defmethod do-raise-sheet ((parent tree-record) (record output-record) &key activate)
  (declare (ignore activate))
  (do-remove-child parent record)
  (sequence-insert-at (record-vector parent) record :end)
  (values))

(defmethod do-lower-sheet ((parent tree-record) (record output-record))
  (do-remove-child parent record)
  (sequence-insert-at (record-vector parent) record :start)
  (values))

(defmethod replay-output-record ((record tree-record) medium
                                 &key (transform +identity-transform+) clip)
  (let ((transform (compose-transforms transform (sheet-transform record))))
    (do-sheet-children
     (lambda (child) (replay-output-record child medium :transform transform :clip clip))
     record :z-order :bottom-up))
  record)

(defmethod hit-test-output-record ((record tree-record) x y
                                   &key (transform +identity-transform+) clip medium)
  (let ((transform (compose-transforms transform (sheet-transform record))))
    (do-sheet-children
     (lambda (child)
       (let ((hit (hit-test-output-record child x y :transform transform :clip clip :medium medium)))
         (when hit (return-from hit-test-output-record hit))))
     record :z-order :top-down))
  nil)

(defmethod clear-output-history ((record tree-record))
  (setf (sheet-children record) #())
  record)

;/ Utilities...

; Like 'find-key', but searches coordinate sorted sets for a given child
;; The original used this search sequence:
; Binary search to find where this one goes.
; Search back over things in the same place, accounting for overlap
; Search forward too, also accounting for overlap
;; Use an identity scan because overlap and moved records can make the
;; binary-search neighborhood ambiguous.
(defun index-for-child (vector record)
  (position record vector :test #'eq))

; Binary search; dictionary order Y, X.
; X and Y are in the coordinate space of the tree record
(defun index-for-position (vector right bottom)
  (let ((below 0) (above (length vector)))
    (loop while (< below above) do
      (let ((index (ash (+ above below) -1)))
        (multiple-value-bind (cright cbottom) (tree-bottom-right (aref vector index))
          (if (or (< bottom cbottom) (and (= bottom cbottom) (< right cright)))
              (setf above index)
              (setf below (1+ index))))))
    below))

;/ Tree output history

(defclass tree-output-history (output-history-mixin tree-record) ())
