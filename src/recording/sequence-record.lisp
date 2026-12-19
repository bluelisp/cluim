;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Sequence output record

; The Z-ordering of the children is that earlier elements are lower in
; the stack.  That is, the last (most recently added) element in '%children'
; is at the top.
(defclass <sequence-record> (<basic-composite-record>) ((dylan-slot
  sealed slot %children = nil)) (declare (dylan-modifiers open abstract)))

(defclass <concrete-sequence-record> (<sequence-record>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <sequence-record>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-sequence-record>)))
  (apply make <concrete-sequence-record> initargs))

(define-domain make sealed singleton (<concrete-sequence-record>))
(define-domain initialize sealed <concrete-sequence-record>)

(define-output-record-constructor <sequence-record>
    &key children , parent , sheet , region , transform
  :children children , :parent parent , :sheet sheet ,
  :region region , :transform transform
end)

(defmethod initialize ((record <sequence-record>) &key sheet children)
  (ignore sheet)
  (next-method)
  (when children
    (loop for child in children do
      (add-child record child))))

(defmethod sheet-children
    ((record <sequence-record>)) (declare (dylan-results (children <vector>)))
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) => (vector)
    (output-record? children) => (vector children)
    otherwise => children))

;--- Do we need a fast way to clear an output record?
(defmethod sheet-children-setter
    ((children <vector>) (record <sequence-record>)) (declare (dylan-results (children <vector>)))
  (loop until (empty? (%children record)) do
    (remove-child record (aref (%children record) 0)))
  (setf (funcall ; Reset the region before adding the new children
  sheet-region record) (set-box-edges (sheet-region record) 0 0 0 0))
  (loop for child in children do
    (add-child record child))
  children)

(defmethod sheet-child-count
    ((record <sequence-record>) &key fast?) (declare (dylan-results (count <integer>)))
  (ignore fast?)
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) => 0
    (output-record? children) => 1
    otherwise => (size children)))

(defmethod sheet-element
    ((record <sequence-record>) index) (declare (dylan-results (record (false-or <output-record>))))
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) => nil
    (output-record? children) => (cond ((zero? index) children) (t nil))
    otherwise => (aref children index)))

(defmethod do-add-child
    ((record <sequence-record>) (child <sheet>) &key (index :|end|)) (declare (dylan-results))
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) =>
      (setf (%children record) child)
    (output-record? children) =>
      (let ((old-child children)))
      (let ((new-children (make <stretchy-vector>))) (declare (dylan-type new-children <stretchy-object-vector>)))
      ; Upgrade the single child to a vector, getting the order
      ; of the (now two) children correct
      (dylan-case
        (or (equal index :|end|) (> index 0)) =>
          (add! new-children old-child)
          (add! new-children child)
        otherwise =>
          (add! new-children child)
          (add! new-children old-child))
      (setf (%children record) new-children)
    otherwise =>
      (insert-at! children child index)))

(defmethod do-remove-child
    ((record <sequence-record>) (child <sheet>)) (declare (dylan-results))
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) =>
      nil
    (output-record? children) =>
      (when (eq children child)
        (setf (%children record) nil))
    otherwise =>
      (remove! (%children record) child)))

(defmethod do-replace-child
    ((record <sequence-record>) (old-child <sheet>) (new-child <sheet>)) (declare (dylan-results))
  (substitute! (%children record) old-child new-child))


(defmethod do-sheet-children
    ((function <function>) (record <sequence-record>)
     &key (z-order <z-order> nil)) (declare (dylan-results))
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) =>
      nil
    (output-record? children) =>
      (function children)
    otherwise =>
      (let ((iteration-protocol (cond ((eq z-order :|top-down|) top-down-iteration-protocol)
          (t bottom-up-iteration-protocol)))))
      (loop for child :: <sheet> in children using iteration-protocol do
        (function child))))

; Breadth-first recursive...
(defmethod do-sheet-tree
    ((function <function>) (record <sequence-record>)) (declare (dylan-results))
  (dynamic-extent function)
  (function record)
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) =>
      nil
    (output-record? children) =>
      (do-sheet-tree function children)
    otherwise =>
      (without-bounds-checks
        (loop for i :: <integer> from 0 below size (children) do
          (let ((child (aref children i))))
          (do-sheet-tree function child)))))


; X and Y are in the coordinate system of the sequence record
(defmethod do-children-containing-position
    ((function <function>) (record <sequence-record>) (x <real>) (y <real>)) (declare (dylan-results))
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) =>
      nil
    (output-record? children) =>
      (let ((child children)))
      (multiple-value-bind (left top right bottom) (box-edges child))
      (transform-coordinates! (sheet-transform child) left top right bottom)
      (when (ltrb-contains-position? left top right bottom x y)
        (function child))
    otherwise =>
      ; Walk from the top to the bottom of the Z-ordering
      (without-bounds-checks
        (loop for i :: <integer> from size (children) - 1 to 0 by -1 do
          (let ((child (aref children i))))
          (multiple-value-bind (left top right bottom) (box-edges child))
          (transform-coordinates! (sheet-transform child) left top right bottom)
          (when (ltrb-contains-position? left top right bottom x y)
            (function child))))))

; The region is in the coordinate system of the sequence record
(defmethod do-children-overlapping-region
    ((function <function>) (record <sequence-record>) (region <region>)) (declare (dylan-results))
  (let ((children (%children record))))
  (dylan-case
    (eq children nil) =>
      nil
    (output-record? children) =>
      (let ((child children)))
      (cond ((everywhere? region)
        (function child))
      (t
        (multiple-value-bind (left top right bottom) (box-edges region))
        (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
        (transform-coordinates! (sheet-transform child)
                               cleft ctop cright cbottom)
        (when (ltrb-intersects-ltrb? left top right bottom
                                    cleft ctop cright cbottom)
          (function child))))
    otherwise =>
      (cond ((everywhere? region)
        (do function children))
      (t
        (multiple-value-bind (left top right bottom) (box-edges region))
        ; Walk from the bottom to the top of the Z-ordering
        (without-bounds-checks
          (loop for i :: <integer> from 0 below size (children) do
            (let ((child (aref children i))))
            (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
            (transform-coordinates! (sheet-transform child)
                                   cleft ctop cright cbottom)
            (when (ltrb-intersects-ltrb? left top right bottom
                                        cleft ctop cright cbottom)
              (function child))))))))

(defmethod do-raise-sheet
    ((parent <sequence-record>) (record <output-record>) &key activate?) (declare (dylan-results))
  (ignore activate?)
  (remove! (%children parent) record)
  (insert-at! (%children parent) record :|start|))

(defmethod do-lower-sheet
    ((parent <sequence-record>) (record <output-record>)) (declare (dylan-results))
  (remove! (%children parent) record)
  (insert-at! (%children parent) record :|end|))


;/ Sequence output history

(defclass <sequence-output-history>
  (<output-history-mixin> <sequence-record>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<sequence-output-history>))
(define-domain initialize sealed <sequence-output-history>)
