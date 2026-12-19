;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(sequence-record sequence-output-history output-record-children record-vector))

;/ Sequence output record

; The Z-ordering of the children is that earlier elements are lower in
; the stack.  That is, the last (most recently added) element in '%children'
; is at the top.
(defclass sequence-record (basic-composite-record)
  ((children :initform (make-array 0 :adjustable t :fill-pointer 0) :reader record-vector)))

(defmethod initialize-instance :after ((record sequence-record) &key children)
  (when children (setf (sheet-children record) children)))

(defmethod sheet-children ((record sequence-record))
  (copy-seq (record-vector record)))

(defmethod (setf sheet-children) (children (record sequence-record))
  ;--- Do we need a fast way to clear an output record?
  (loop until (zerop (length (record-vector record))) do
    (remove-child record (aref (record-vector record) 0)))
  ; Reset the region before adding the new children
  (setf (slot-value record 'region) (make-bounding-box 0 0 0 0))
  (map nil (lambda (child) (add-child record child)) children)
  children)

(defmethod sheet-child-count ((record sequence-record) &key fast)
  (declare (ignore fast))
  (length (record-vector record)))

(defmethod sheet-element ((record sequence-record) index)
  (let ((children (record-vector record)))
    (and (<= 0 index) (< index (length children)) (aref children index))))

; Upgrade the single child to a vector, getting the order
; of the (now two) children correct
;; The CL representation starts with an empty vector.
(defun sequence-insert-at (vector item index)
  (let* ((length (length vector))
         (at (case index (:start 0) (:end length) (otherwise index))))
    (check-type at (integer 0 *))
    (assert (<= at length) () "Invalid output-record child index ~S" index)
    (vector-push-extend nil vector)
    (loop for i downfrom (1- (length vector)) above at do
      (setf (aref vector i) (aref vector (1- i))))
    (setf (aref vector at) item))
  vector)

(defmethod do-add-child ((record sequence-record) (child output-record)
                         &key (index :end) &allow-other-keys)
  (sequence-insert-at (record-vector record) child index)
  (values))

(defmethod do-remove-child ((record sequence-record) (child output-record))
  (let* ((children (record-vector record))
         (index (position child children :test #'eq)))
    (when index
      (loop for i from index below (1- (length children)) do
        (setf (aref children i) (aref children (1+ i))))
      (vector-pop children)))
  (values))

(defmethod do-replace-child ((record sequence-record) (old-child output-record)
                             (new-child output-record))
  (let ((index (position old-child (record-vector record) :test #'eq)))
    (assert index () "The record ~S is not a child of ~S" old-child record)
    (setf (aref (record-vector record) index) new-child))
  (values))

(defun output-record-children (record)
  (sheet-children record))

(defmethod do-sheet-children (function (record sequence-record) &key z-order)
  (check-type z-order z-order)
  (let ((children (record-vector record)))
    (if (eq z-order :top-down)
        (loop for i downfrom (1- (length children)) to 0 do (funcall function (aref children i)))
        (map nil function children)))
  (values))

; Breadth-first recursive in the historical comment; actually depth-first preorder.
; Breadth-first recursive...
;; The walk visits the parent followed by each complete subtree.
(defmethod do-sheet-tree (function (record sequence-record))
  (funcall function record)
  (map nil (lambda (child) (do-sheet-tree function child)) (record-vector record))
  (values))

; X and Y are in the coordinate system of the sequence record
(defmethod do-children-containing-position (function (record sequence-record) x y)
  ; Walk from the top to the bottom of the Z-ordering
  (let ((children (record-vector record)))
    (loop for i downfrom (1- (length children)) to 0 do
      (let ((child (aref children i)))
        (multiple-value-bind (left top right bottom) (sheet-edges child)
          (when (ltrb-contains-position-p left top right bottom x y)
            (funcall function child))))))
  (values))

; The region is in the coordinate system of the sequence record
(defmethod do-children-overlapping-region
    (function (record sequence-record) (region region))
  (cond ((everywhere-p region)
         (map nil function (record-vector record)))
        ((not (region-empty-p region))
         (multiple-value-bind (left top right bottom) (box-edges region)
           ; Walk from the bottom to the top of the Z-ordering
           (map nil (lambda (child)
                      (multiple-value-bind (cleft ctop cright cbottom) (sheet-edges child)
                        (when (ltrb-intersects-ltrb-p left top right bottom
                                                      cleft ctop cright cbottom)
                          (funcall function child))))
                (record-vector record)))))
  (values))

(defmethod do-raise-sheet ((parent sequence-record) (record output-record) &key activate)
  (declare (ignore activate))
  ; Earlier children are lower, so raising moves the child to the end.
  (let ((children (record-vector parent)))
    (do-remove-child parent record)
    (vector-push-extend record children))
  (values))

(defmethod do-lower-sheet ((parent sequence-record) (record output-record))
  (let ((children (record-vector parent)))
    (do-remove-child parent record)
    (sequence-insert-at children record :start))
  (values))

(defmethod replay-output-record
    ((record sequence-record) medium &key (transform +identity-transform+) clip)
  (let ((transform (compose-transforms transform (sheet-transform record))))
    (do-sheet-children
     (lambda (child) (replay-output-record child medium :transform transform :clip clip))
     record :z-order :bottom-up))
  record)

(defmethod hit-test-output-record
    ((record sequence-record) x y &key (transform +identity-transform+) clip medium)
  (let ((transform (compose-transforms transform (sheet-transform record))))
    (do-sheet-children
     (lambda (child)
       (let ((hit (hit-test-output-record child x y :transform transform :clip clip :medium medium)))
         (when hit (return-from hit-test-output-record hit))))
     record :z-order :top-down))
  nil)

(defmethod clear-output-history ((record sequence-record))
  (setf (sheet-children record) #())
  record)

;/ Sequence output history

(defclass sequence-output-history (output-history-mixin sequence-record) ())
