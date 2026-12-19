;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ "Coordinate sorted sets"

; '%children' kept in "lexicographic" order based on the bottom right corner
; of each child.  '%maximum-height' is the height of the tallest child.
(defclass <tree-record> (<basic-composite-record>) ((dylan-slot
  sealed slot %children = nil) (dylan-slot
  sealed slot %maximum-height :: <integer> = 0)) (declare (dylan-modifiers open abstract)))

(defclass <concrete-tree-record> (<tree-record>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <tree-record>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-tree-record>)))
  (apply make <concrete-tree-record> initargs))

(define-domain make sealed singleton (<concrete-tree-record>))
(define-domain initialize sealed <concrete-tree-record>)

(define-output-record-constructor <tree-record>
    &key children , parent , sheet , region , transform
  :children children , :parent parent , :sheet sheet ,
  :region region , :transform transform
end)

(defmethod initialize ((record <tree-record>) &key sheet children)
  (ignore sheet)
  (next-method)
  (setf (%children record) (make <stretchy-vector>))
  (when children
    (loop for child in children do
      (add-child record child))))

(defmethod sheet-children
    ((record <tree-record>)) (declare (dylan-results (children <vector>)))
  (%children record))

;--- Do we need a fast way to clear an output record?
(defmethod sheet-children-setter
    ((children <vector>) (record <tree-record>)) (declare (dylan-results (children <vector>)))
  (loop until (empty? (%children record)) do
    (remove-child record (aref (%children record) 0)))
  (setf (funcall ; Reset the region before adding the new children
  sheet-region record) (set-box-edges (sheet-region record) 0 0 0 0))
  (setf (%maximum-height record) 0)
  (loop for child in children do
    (add-child record child))
  children)

(defmethod sheet-child-count
    ((record <tree-record>) &key fast?) (declare (dylan-results (count <integer>)))
  (ignore fast?)
  (size (%children record)))

(defmethod sheet-element
    ((record <tree-record>) index) (declare (dylan-results (record <output-record>)))
  (aref (%children record) index))

(defmethod do-add-child
    ((record <tree-record>) (child <sheet>)
     &key :index (preferred-index :|end|)) (declare (dylan-results))
  (block return
    (let ((children (%children record))))
    (let ((fp (size children))))
    (max! (%maximum-height record) (box-height child))
    (multiple-value-bind (left top right bottom) (box-edges child))
    (transform-coordinates! (sheet-transform child) left top right bottom)
    ; Quick check for doing output at the bottom of the window
    (cond ((or (zero? fp)
        (progn
            (let ((other-child (aref children (- fp 1)))))
            (when (eq other-child child)
              (return))
            (multiple-value-bind (oleft otop oright obottom) (box-edges other-child))
            (ignore oleft otop)
            (transform-coordinates! (sheet-transform other-child) oright obottom)
            (or (> bottom obottom) (and (equal bottom obottom) (>= right oright)))))
      (add! children child))
    (t
      (let ((index (index-for-position children right bottom))))
      (unless (eq preferred-index :|start|)
        ; Make sure that the new child comes after any child it overlaps
        ; so that replaying happens in the right order.
        (block break
          (loop while t do
            (cond ((and (< index fp)
                (progn
                    (let ((other-child (aref children index))))
                    (multiple-value-bind (oleft otop oright obottom) (box-edges other-child))
                    (transform-coordinates! (sheet-transform other-child)
                                           oleft otop oright obottom)
                    (ltrb-intersects-ltrb? left top right bottom
                                          oleft otop oright obottom)))
              (inc! index))
            (t
              (break))))))
      (insert-at! children child index)))))

(defmethod do-remove-child
    ((record <tree-record>) (child <sheet>)) (declare (dylan-results))
  (let ((children (%children record))))
  (let ((index (or (index-for-child children child)
      ; If we couldn't find it with the binary search, try
      ; again the hard way.  If these things were more
      ; disciplined with respect to managing overlapping
      ; records, we wouldn't have to resort to this.
      (position children child)))))
  (when index
    (remove-at! children index)))

(defmethod do-replace-child
    ((record <tree-record>) (old-child <sheet>) (new-child <sheet>)) (declare (dylan-results))
  (remove-child record old-child)
  (add-child record new-child))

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


(defmethod do-sheet-children
    ((function <function>) (record <tree-record>)
     &key (z-order <z-order> nil)) (declare (dylan-results))
  (let ((children (%children record))))
  (let ((iteration-protocol (cond ((eq z-order :|top-down|) top-down-iteration-protocol)
      (t bottom-up-iteration-protocol)))))
  (loop for child :: <sheet> in children using iteration-protocol do
    (function child)))

; Breadth-first recursive...
(defmethod do-sheet-tree
    ((function <function>) (record <tree-record>)) (declare (dylan-results))
  (dynamic-extent function)
  (function record)
  (let ((children (%children record))))
  (without-bounds-checks
    (loop for i :: <integer> from 0 below size (children) do
      (let ((child (aref children i))))
      (do-sheet-tree function child))))


; X and Y are in the coordinate system of the tree record
(defmethod do-children-containing-position
    ((function <function>) (record <tree-record>) (x <real>) (y <real>)) (declare (dylan-results))
  (let ((children (%children record))))
  (let ((fp (size children))))
  (let ((bound (%maximum-height record))))
  (let ((start (index-for-position children 0 (+ (+ y bound) 1)))))
  (let ((limit (- y bound))))
  (block return
    (without-bounds-checks
      (loop for index :: <integer> = min (fp - 1 , start) then index - 1 ,
           :until index < 0 do
        (let ((child (aref children index))))
        ; Get the position into the coordinate system of the child
        (multiple-value-bind (left top right bottom) (box-edges child))
        (transform-coordinates! (sheet-transform child) left top right bottom)
        (when (ltrb-contains-position? left top right bottom x y)
          (function child))
        (when (< bottom limit)
          (return))))))

; The region is in the coordinate system of the tree record
(defmethod do-children-overlapping-region
    ((function <function>) (record <tree-record>) (region <region>)) (declare (dylan-results))
  (let ((children (%children record))))
  (cond ((everywhere? region)
    (do function children))
  (t
    (let ((fp (size children))))
    (multiple-value-bind (left top right bottom) (box-edges region))
    (let ((start (index-for-position children 0 top))))
    (let ((limit (+ bottom (%maximum-height record)))))
    (block return
      (without-bounds-checks
        (loop for index :: <integer> = start then index + 1 ,
             :until index = fp do
          (let ((child (aref children index))))
          (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
          (transform-coordinates! (sheet-transform child)
                                 cleft ctop cright cbottom)
          (when (ltrb-intersects-ltrb? left top right bottom
                                      cleft ctop cright cbottom)
            (function child))
          (when (> cbottom limit)
            (return))))))))


;/ Utilities...

; Like 'find-key', but searches coordinate sorted sets for a given child
(defmethod index-for-child
    ((vector <vector>) (record <output-record>)) (declare (dylan-results (index (false-or <integer>))))
  (block return
    (multiple-value-bind (left top right bottom) (box-edges record))
    (transform-coordinates! (sheet-transform record) left top right bottom)
    ; Binary search to find where this one goes.
    (let ((fp (size vector))))
    (let ((initial-index (index-for-position vector right bottom))))
    ; Search back over things in the same place, accounting for overlap
    (when (< initial-index fp)
      (without-bounds-checks
        (loop for index :: <integer> from initial-index to 0 by -1 do
          (let ((child (aref vector index))))
          (when (eq child record)
            (return index))
          (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
          (transform-coordinates! (sheet-transform child)
                                 cleft ctop cright cbottom)
          (unless (and (equal right cright) (equal bottom cbottom))
            (unless (ltrb-intersects-ltrb? left top right bottom
                                          cleft ctop cright cbottom)
              (return nil))))))
    ; Search forward too, also accounting for overlap
    (without-bounds-checks
      (loop for index :: <integer> from (if (initial-index < fp) initial-index + 1 else 0 end) below fp do
        (let ((child (aref vector index))))
        (when (eq child record)
          (return index))
        (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
        (transform-coordinates! (sheet-transform child)
                               cleft ctop cright cbottom)
        (when (> cbottom bottom)
          (unless (ltrb-intersects-ltrb? left top right bottom
                                        cleft ctop cright cbottom)
            (return nil)))))))

; Binary search; dictionary order Y, X.
; X and Y are in the coordinate space of the tree record
(defmethod index-for-position
    ((vector <vector>) right bottom) (declare (dylan-results (index <integer>)))
  (let ((below 0)) (declare (dylan-type below <integer>)))
  (let ((above (size vector))) (declare (dylan-type above <integer>)))
  (block return
    (loop while t do
      (when (equal above below)
        (return above))
      (let ((index (ash (+ above below) -1))) (declare (dylan-type index <integer>)))
      (let ((child (aref vector index))))
      (multiple-value-bind (cleft ctop cright cbottom) (box-edges child))
      (ignore cleft ctop)
      (transform-coordinates! (sheet-transform child) cright cbottom)
      (dylan-case
        (or (< bottom cbottom) (and (equal bottom cbottom) (< right cright))) =>
          (setf above index)
        (or (> bottom cbottom) (and (equal bottom cbottom) (> right cright))) =>
          (cond ((equal below index)
            (return above))
          (t
            (setf below index)))
        otherwise =>
          (return index)))))


;/ Tree output history

(defclass <tree-output-history>
    (<output-history-mixin> <tree-record>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<tree-output-history>))
(define-domain initialize sealed <tree-output-history>)
