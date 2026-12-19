;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(ltrb-well-formed-p ltrb-equals-ltrb-p ltrb-size-equal-p
          ltrb-contains-position-p ltrb-contains-ltrb-p ltrb-intersects-ltrb-p
          ltrb-union ltrb-intersection ltrb-difference))

;/ Arithmetic on simple regions and region sets

;/ General region union

;;; Compound regions. Keep the operation as well as its operands: a difference
;;; is not a union when testing membership or transforming a clipping region.
(defclass compound-region (region-set) ((parts :initarg :regions :reader %parts)))

(defclass region-union (compound-region) ())

(defun make-region-union (&rest regions)
  (make-instance 'region-union :regions (coerce regions 'simple-vector)))

(defun combine-regions (operation a b)
  ;; Flatten only like operations. For one compound operand DUIM puts the
  ;; single region first, regardless of which argument supplied it.
  (when (and (typep a operation) (not (typep b operation)))
    (rotatef a b))
  (flet ((parts (r) (if (typep r operation) (region-set-regions r) (vector r))))
    (make-instance operation :regions (concatenate 'vector (parts a) (parts b)))))

(defmethod region-set-regions ((r compound-region) &key normalize)
  (declare (ignore normalize)) (%parts r))

(defmethod transform-region ((tr transform) (r compound-region))
  (make-instance (class-of r) :regions (map 'vector (lambda (part) (transform-region tr part))
                                            (%parts r))))

; Take the region of maximum dimensionality
(defun higher-dimension-p (a b)
  (or (and (typep a 'area) (typep b '(or path point)))
      (and (typep a 'path) (typep b 'point))))

(defmethod region-union ((a region) (b region))
  (cond ((or (typep a 'everywhere) (typep b 'everywhere)) +everywhere+)
        ((or (typep a 'nowhere) (higher-dimension-p b a)) b)
        ((or (typep b 'nowhere) (higher-dimension-p a b) (region-equal a b)) a)
        ((or (typep a 'region-union) (typep b 'region-union))
         (combine-regions 'region-union a b))
        ((region-contains-region-p a b) a)
        ((region-contains-region-p b a) b)
        (t (make-region-union a b))))


;/ General region intersection

(defclass region-intersection (compound-region) ())

(defun make-region-intersection (&rest regions)
  (make-instance 'region-intersection :regions (coerce regions 'simple-vector)))

(defmethod region-set-function ((r region-intersection)) #'region-intersection)

(defmethod region-empty-p ((r region-intersection)) (some #'region-empty-p (%parts r)))

(defmethod region-contains-position-p ((r region-intersection) x y)
  (every (lambda (part) (region-contains-position-p part x y)) (%parts r)))

(defmethod region-contains-region-p ((a region-intersection) (b region))
  (every (lambda (part) (region-contains-region-p part b)) (%parts a)))

(defmethod region-intersects-region-p ((a region-intersection) (b region))
  (every (lambda (part) (region-intersects-region-p part b)) (%parts a)))

; Take the region of minumum dimensionality
(defmethod region-intersection ((a region) (b region))
  (cond ((or (typep a 'nowhere) (typep b 'nowhere)) +nowhere+)
        ((typep a 'everywhere) b)
        ((typep b 'everywhere) a)
        ((not (region-intersects-region-p a b)) +nowhere+)
        ((or (typep a 'point) (higher-dimension-p b a)) a)
        ((or (typep b 'point) (higher-dimension-p a b)) b)
        ; This catches paths and areas, too
        ((or (typep a 'region-intersection) (typep b 'region-intersection))
         (combine-regions 'region-intersection a b))
        (t (make-region-intersection a b))))

(defmethod region-intersection ((a rectangle) (b bounding-box))
  (region-intersection a (multiple-value-call #'make-rectangle (box-edges b))))

(defmethod region-intersection ((a bounding-box) (b rectangle)) (region-intersection b a))

(defmethod region-intersection ((a rectangle) (b rectangle))
  (multiple-value-bind (hit l u r bottom)
      (multiple-value-call #'ltrb-intersects-ltrb-p (rectangle-edges a) (rectangle-edges b))
    (if hit (make-rectangle l u r bottom) +nowhere+)))


;/ General region difference

(defclass region-difference (compound-region) ())

(defun make-region-difference (region1 region2)
  (make-instance 'region-difference :regions (vector region1 region2)))

(defmethod region-set-function ((r region-difference)) #'region-difference)

(defmethod box-edges ((r region-difference)) (box-edges (aref (%parts r) 0)))

(defmethod region-empty-p ((r region-difference))
  (let ((first (aref (%parts r) 0)) (second (aref (%parts r) 1)))
    (or (region-empty-p first) (region-contains-region-p second first))))

(defmethod region-contains-position-p ((r region-difference) x y)
  (and (region-contains-position-p (aref (%parts r) 0) x y)
       (not (region-contains-position-p (aref (%parts r) 1) x y))))

(defmethod region-contains-region-p ((a region-difference) (b region))
  (and (region-contains-region-p (aref (%parts a) 0) b)
       (not (region-intersects-region-p (aref (%parts a) 1) b))))

(defmethod region-intersects-region-p ((a region-difference) (b region))
  (and (region-intersects-region-p (aref (%parts a) 0) b)
       (not (region-contains-region-p (aref (%parts a) 1) b))))

; For the case where the first region has higher dimensionality, the
; first region is the result.
(defmethod region-difference ((a region) (b region))
  (cond ((or (typep a 'nowhere) (typep b 'everywhere) (region-equal a b)) +nowhere+)
        ((or (typep b 'nowhere) (higher-dimension-p a b)) a)
        (t (make-region-difference a b))))


;/ Simple box (LTRB) arithmetic
;/ These operate only on <integer>'s, so be careful!

;--- Should we really allow zero-sized LTRBs?
(defun ltrb-well-formed-p
    (left top right bottom)
  (and (>= right left) (>= bottom top)))

(defun ltrb-equals-ltrb-p
    (left1 top1 right1 bottom1
     left2 top2 right2 bottom2)
  (and (= left1 left2) (= top1 top2)
       (= right1 right2) (= bottom1 bottom2)))

(defun ltrb-size-equal-p
    (left1 top1 right1 bottom1
     left2 top2 right2 bottom2)
  (and (= (- right1 left1) (- right2 left2))
       (= (- bottom1 top1) (- bottom2 top2))))

(defun ltrb-contains-position-p
    (left top right bottom x y)
  (and (<= left x right) (<= top y bottom)))

; Returns #t iff LTRB1 wholly contains LTRB2
(defun ltrb-contains-ltrb-p
    (left1 top1 right1 bottom1
     left2 top2 right2 bottom2)
  (and (<= left1 left2) (<= top1 top2)
       (>= right1 right2) (>= bottom1 bottom2)))

(defun ltrb-intersects-ltrb-p
    (left1 top1 right1 bottom1
     left2 top2 right2 bottom2)
  "Return a boolean and four clipped edges (all zero for a miss)."
  (let ((left (max left1 left2))
        (top (max top1 top2))
        (right (min right1 right2))
        (bottom (min bottom1 bottom2)))
    (cond ((ltrb-well-formed-p left top right bottom)
           (values t left top right bottom))
          (t
           (values nil 0 0 0 0)))))

; Returns a sequence of bounding boxes that represent the union
(defun ltrb-union (l u r b l2 u2 r2 b2 &key (banding :x-banding))
  (let ((a (make-bounding-box l u r b)) (other (make-bounding-box l2 u2 r2 b2)))
    (cond ((ltrb-contains-ltrb-p l u r b l2 u2 r2 b2) (vector a))
          ((ltrb-contains-ltrb-p l2 u2 r2 b2 l u r b) (vector other))
          ;; Normalization drops empty bands, but a raw union must retain
          ;; isolated points and lines, just as a disjoint union does.
          ((or (null banding) (region-empty-p a) (region-empty-p other)
               (not (ltrb-intersects-ltrb-p l u r b l2 u2 r2 b2)))
           (vector a other))
          (t (band-boxes (vector a other) banding)))))

; Returns a single bounding box that represents the intersection, or #f.
(defun ltrb-intersection (l u r b l2 u2 r2 b2)
  (multiple-value-bind (hit x y xx yy) (ltrb-intersects-ltrb-p l u r b l2 u2 r2 b2)
    (when hit (make-bounding-box x y xx yy))))

; Returns a sequence of bounding boxes that represent the difference, or #f.
; Diagrams of box differences:
;
;     111111111111111111
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1cccccc222222222232222222222
;     1cccccc2         1         2
;     1cccccc2         1         2
;     1cccccc2         1         2
;     111111131111111111         2
;            2                   2
;            2                   2
;            222222222222222222222
;
;
;     111111111111111111
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
; 2222322222222222222dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2222322222222222222dd1
;     1bbbbbbbbbbbbbbbb1
;     1bbbbbbbbbbbbbbbb1
;     111111111111111111
(defun ltrb-difference
    (left1 top1 right1 bottom1
     left2 top2 right2 bottom2)
  ; If the second ltrb contains the first ltrb, the difference is #f
  (multiple-value-bind (hit left top right bottom)
      (ltrb-intersects-ltrb-p left1 top1 right1 bottom1
                              left2 top2 right2 bottom2)
    (unless hit
      (return-from ltrb-difference (vector (make-bounding-box left1 top1 right1 bottom1))))
    (let (result)
      (when (< top1 top)
        (push ; Area A above
         (make-bounding-box left1 top1 right1 top) result))
      (when (> bottom1 bottom)
        (push ; Area B above
         (make-bounding-box left1 bottom right1 bottom1) result))
      (when (< left1 left)
        ; Area C above
        ;; Keep horizontal remainders for a zero-height minuend. An ordinary
        ;; box touching only the clipping edge needs no extra strip.
        (when (or (> bottom top) (= top1 bottom1))
          (push (make-bounding-box left1 top left bottom) result)))
      (when (> right1 right)
        ; Area D above
        (when (or (> bottom top) (= top1 bottom1))
          (push (make-bounding-box right top right1 bottom) result)))
      (when result
        (coerce (nreverse result) 'vector)))))


;/ Special cases for sets of boxes

(defclass box-set (box-region region-union)
  ((edges :initform nil :accessor %box-set-edges)
   (x-banded-boxes :initform nil :accessor %x-banded-boxes)
   (y-banded-boxes :initform nil :accessor %y-banded-boxes)))

(defun box-set-boxes (set)
  (%parts set))

(defun make-box-set (&rest boxes)
  (box-set-from-sequence boxes))

(defun box-set-from-sequence (boxes)
  ;; Keep the raw order, but flatten nested sets so that arithmetic never
  ;; mistakes the enclosing bounds of a disconnected set for a solid box.
  (when (every #'bounding-box-p boxes)
    (return-from box-set-from-sequence
      (make-instance 'box-set :regions (coerce boxes 'simple-vector))))
  (let ((parts (make-array 0 :adjustable t :fill-pointer 0)))
    (labels ((collect-boxes (box)
               (etypecase box
                 (bounding-box (vector-push-extend box parts))
                 (box-set (map nil #'collect-boxes (box-set-boxes box))))))
      (map nil #'collect-boxes boxes))
    (make-instance 'box-set :regions (coerce parts 'simple-vector))))

(defun boxes-region (boxes &key preserve-set)
  (cond ((zerop (length boxes)) +nowhere+)
        ((and (not preserve-set) (= (length boxes) 1)) (elt boxes 0))
        (t (box-set-from-sequence boxes))))

;; Unlike a frozen snapshot, the boxes exposed by REGION-SET-REGIONS can
;; change. Use the live REGION-SET bounds and invalidate both band caches
;; together when any component changes, even if the outer bounds do not.
(defun refresh-box-set-bands (set)
  (let ((edges (map 'vector (lambda (box) (multiple-value-list (box-edges box)))
                    (box-set-boxes set))))
    (unless (equalp edges (%box-set-edges set))
      (setf (%box-set-edges set) edges
            (%x-banded-boxes set) nil
            (%y-banded-boxes set) nil))))

(defmethod region-set-regions ((region box-set) &key normalize)
  (ecase normalize
    ((nil) (box-set-boxes region))
    (:x-banding (region-set-x-banded-boxes region))
    (:y-banding (region-set-y-banded-boxes region))))

(defun region-set-x-banded-boxes (region)
  (refresh-box-set-bands region)
  (or (%x-banded-boxes region)
      (setf (%x-banded-boxes region) (normalize-box-set region :x-banding))))

(defun region-set-y-banded-boxes (region)
  (refresh-box-set-bands region)
  (or (%y-banded-boxes region)
      (setf (%y-banded-boxes region) (normalize-box-set region :y-banding))))

(defmethod region-union ((a bounding-box) (b bounding-box))
  (boxes-region (multiple-value-call #'ltrb-union (box-edges a) (box-edges b))))

(defmethod region-union ((a box-region) (b box-region))
  (when (typep b 'bounding-box) (rotatef a b))
  (box-set-from-sequence (concatenate 'vector (region-set-regions a)
                                               (region-set-regions b))))

(defmethod region-intersection ((a rectangle) (b box-set))
  (reduce #'region-union (%parts b) :key (lambda (box) (region-intersection a box))
          :initial-value +nowhere+))

(defmethod region-intersection ((a box-set) (b rectangle)) (region-intersection b a))

(defmethod region-intersection ((a box-region) (b box-region))
  (let (pieces)
    (loop for x across (region-set-regions a) do
      (loop for y across (region-set-regions b)
            for piece = (multiple-value-call #'ltrb-intersection (box-edges x) (box-edges y))
            when piece do (push piece pieces)))
    (boxes-region (nreverse pieces) :preserve-set (or (region-set-p a) (region-set-p b)))))

(defmethod region-difference ((a box-region) (b box-region))
  ;; Subtract successive clips from the surviving strips, not from the original.
  (let ((pieces (coerce (region-set-regions a) 'list)))
    (loop for clip across (region-set-regions b) while pieces do
      (setf pieces
            (loop for part in pieces append
              (coerce (multiple-value-call #'ltrb-difference (box-edges part) (box-edges clip))
                      'list))))
    (boxes-region pieces :preserve-set (or (region-set-p a) (region-set-p b)))))

(defmethod region-contains-region-p ((a box-region) (b box-region))
  (eq (region-difference b a) +nowhere+))

(defun normalize-box-set (set banding)
  (band-boxes (box-set-boxes set) banding))

(defun band-boxes (boxes banding)
  "Sweep across sorted edges, merging overlapping intervals in each band.
Transpose the input and output for vertical bands. Never mutate the inputs."
  (let ((transpose (ecase banding (:x-banding nil) (:y-banding t)))
        (spans nil) (cuts nil) (result nil))
    (loop for box across boxes do
      (multiple-value-bind (l u r b) (box-edges box)
        (when transpose (rotatef l u) (rotatef r b))
        (when (and (< l r) (< u b))
          (push (list l u r b) spans)
          (push u cuts) (push b cuts))))
    (setf spans (sort spans #'< :key #'first))
    (loop for (y yy) on (sort (remove-duplicates cuts) #'<) while yy do
      (let (x xx)
        (flet ((emit ()
                 (push (if transpose (make-bounding-box y x yy xx)
                           (make-bounding-box x y xx yy)) result)))
          ; Don't use 'region-union', because we are only prepared
          ; to deal with bounding boxes
          (loop for (l u r b) in spans when (<= u y yy b) do
            (cond ((null x) (setf x l xx r))
                  ((<= l xx) (setf xx (max xx r)))
                  (t (emit) (setf x l xx r))))
          (when x (emit)))))
    (coerce (nreverse result) 'vector)))
