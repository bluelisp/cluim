;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Figure graphics output recording

; The base class for graphical displayed output records
; NB: we overload 'medium-state-pen' to indicate whether a figure is filled or not
(defclass <graphics-record> (<basic-leaf-record>) () (declare (dylan-modifiers open abstract)))

(define-protocol-predicate graphics-record)


;/ 'draw-point'

(defclass <point-record> (<graphics-record>) ((dylan-slot
  sealed slot %x , :required-init-keyword :x) (dylan-slot
  sealed slot %y , :required-init-keyword :y)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<point-record>))
(define-domain initialize sealed <point-record>)

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-point
    ((sheet <output-recording-mixin>) x y) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (transform-coordinates! (medium-transform medium) x y)
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
          (let ((thickness (pen-width (medium-pen medium)))))
          (fix-box x y (+ x thickness) (+ y thickness))))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (setf record (make <point-record>
                   :x (- x left) :y (- y top)
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <point-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-point medium (%x record) (%y record))))


;/ 'draw-points'

(defclass <points-record> (<graphics-record>) ((dylan-slot
  sealed slot %coord-seq , :required-init-keyword :coord-seq)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<points-record>))
(define-domain initialize sealed <points-record>)

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-points
    ((sheet <output-recording-mixin>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (let ((coord-seq (transform-coordinate-sequence
          (medium-transform medium) coord-seq :copy? t))))
    (loop for i from 0 below size (coord-seq) do        (setf (aref ;---*** until 'coordinate-sequence-box' is fixed
      coord-seq i) (floor (aref coord-seq i))))
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
          (let ((thickness (pen-width (medium-pen medium)))))
          (coordinate-sequence-box coord-seq :thickness thickness)))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (translate-coordinate-sequence! (- left) (- top) coord-seq)
    (setf record (make <points-record>
                   :coord-seq coord-seq
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <points-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-points medium (%coord-seq record))))

(defmethod refined-position-test
    ((record <points-record>) x y) (declare (dylan-results (true? <boolean>)))
  (block return
    (let ((pen (medium-state-pen (record-medium-state record)))))
    (let ((thickness (pen-width pen))))
    (local (local-method position-in-ltrb? (px py) (declare (dylan-results))
            (when (ltrb-contains-position? (- px thickness) (- py thickness) px py
                                          x y)
              (return t))))
    (do-coordinates position-in-ltrb? (%coord-seq record))
    nil))

(defmethod highlight-output-record
    ((record <points-record>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (ignore state)
  (let ((medium (sheet-medium sheet))))
  (let ((pen (medium-state-pen (record-medium-state record)))))
  (let ((thickness (pen-width pen))))
  (let ((transform (sheet-device-transform record))))
  (with-drawing-options medium #| ---*** brush: $xor-brush, |# :pen $highlighting-pen
    (local (local-method highlight (px py) (declare (dylan-results))
            (transform-coordinates! transform px py)
            (draw-rectangle medium
                           (- px thickness) (- py thickness) px py
                           :filled? nil)))
    (do-coordinates highlight (%coord-seq record))))


;/ 'draw-line'

(defclass <line-record> (<graphics-record>) ((dylan-slot
  sealed slot %x1 , :required-init-keyword :x1) (dylan-slot
  sealed slot %y1 , :required-init-keyword :y1) (dylan-slot
  sealed slot %x2 , :required-init-keyword :x2) (dylan-slot
  sealed slot %y2 , :required-init-keyword :y2)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<line-record>))
(define-domain initialize sealed <line-record>)

(defmethod draw-line
    ((sheet <output-recording-mixin>) x1 y1 x2 y2) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (funcall ; Apply the medium transform to user-supplied coordinates
    transform-coordinates! (medium-transform medium) x1 y1 x2 y2)
    ; Compute the bounding box in the sheet's coordinate system
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
          (let ((thickness (- (pen-width (medium-pen medium)) 1))))
          (funcall ; The convention is that we stroke paths on the outside,
          ; where "outside" is biased to the left and top
          fix-box (- (min x1 x2) thickness) (- (min y1 y2) thickness)
                  (- (max x1 x2) thickness) (- (max y1 y2) thickness))))
    ; Get the position of the parent record
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    ; Now compute the region and transform for this record, making
    ; them be 0-based to get the most efficient representation, with
    ; the bounding box coordinates relative to the parent record
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (setf ; Create the record with all user-supplied coordinates relative
    ; to the bounding box
    record (make <line-record>
                   :x1 (- x1 left) :y1 (- y1 top) :x2 (- x2 left) :y2 (- y2 top)
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <line-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-line medium (%x1 record) (%y1 record) (%x2 record) (%y2 record))))

(defmethod refined-position-test
    ((record <line-record>) x y) (declare (dylan-results (true? <boolean>)))
  (let ((pen (medium-state-pen (record-medium-state record)))))
  (position-close-to-line? x y
                          (%x1 record) (%y1 record) (%x2 record) (%y2 record)
                          :thickness (pen-width pen)))

(defmethod highlight-output-record
    ((record <line-record>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (ignore state)
  (let ((medium (sheet-medium sheet))))
  (let ((pen (medium-state-pen (record-medium-state record)))))
  (let ((transform (sheet-device-transform record))))
  (multiple-value-bind (x1 y1) (transform-position transform (%x1 record) (%y1 record)))
  (multiple-value-bind (x2 y2) (transform-position transform (%x2 record) (%y2 record)))
  (outline-line-with-hexagon medium x1 y1 x2 y2
                            :thickness (pen-width pen)))

(defmethod outline-line-with-hexagon
    (drawable x1 y1 x2 y2 &key (thickness 1))
  (let ((distance (+ (round/ thickness 2) 1))))
  (multiple-value-bind (x1 y1 x2 y2 x3 y3 x4 y4 x5 y5 x6 y6) (dylan-case
        (eq (negative? (- x2 x1)) (negative? (- y2 y1))) =>
          (values
            (- x1 distance) (- y1 distance) (- x1 distance) (+ y1 distance)
             (- x2 distance) (+ y2 distance) (+ x2 distance) (+ y2 distance)
             (+ x2 distance) (- y2 distance) (+ x1 distance) (- y1 distance))
        otherwise =>
          (when (> y2 y1)
            (funcall ; Make line go down and to the right
            swap! x2 x1)
            (swap! y2 y1))
          (values
            (- x1 distance) (+ y1 distance) (- x1 distance) (- y1 distance)
             (- x2 distance) (- y2 distance) (+ x2 distance) (- y2 distance)
             (+ x2 distance) (+ y2 distance) (+ x1 distance) (+ y1 distance))))
  (with-drawing-options drawable #| ---*** brush: $xor-brush, |# :pen $highlighting-pen
    (draw-line drawable x1 y1 x2 y2)
    (draw-line drawable x2 y2 x3 y3)
    (draw-line drawable x3 y3 x4 y4)
    (draw-line drawable x4 y4 x5 y5)
    (draw-line drawable x5 y5 x6 y6)
    (draw-line drawable x6 y6 x1 y1)))


; Group all the bits of the arrow together
(defmethod draw-arrow
    ((sheet <output-recording-mixin>) x1 y1 x2 y2
     &key from-head? (to-head? t) head-length head-width) (declare (dylan-results record))
  (ignore from-head? to-head? head-length head-width)
  (with-new-output-record sheet
    (next-method)))


;/ 'draw-lines'

(defclass <lines-record> (<graphics-record>) ((dylan-slot
  sealed slot %coord-seq , :required-init-keyword :coord-seq)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<lines-record>))
(define-domain initialize sealed <lines-record>)

(defmethod draw-lines
    ((sheet <output-recording-mixin>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    ; Apply the medium transform to user-supplied coordinates
    (let ((coord-seq (transform-coordinate-sequence
          (medium-transform medium) coord-seq :copy? t))))
    (loop for i from 0 below size (coord-seq) do        (setf (aref ;---*** until 'coordinate-sequence-box' is fixed
      coord-seq i) (floor (aref coord-seq i))))
    ; Compute the bounding box in the sheet's coordinate system
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
          (let ((thickness (pen-width (medium-pen medium)))))
          (funcall ; The convention is that we stroke paths on the outside,
          ; where "outside" is biased to the left and top
          coordinate-sequence-box coord-seq :thickness thickness)))
    ; Get the position of the parent record
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    ; Now compute the region and transform for this record, making
    ; them be 0-based to get the most efficient representation, with
    ; the bounding box coordinates relative to the parent record
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (funcall ; Make all user-supplied coordinates relative to bounding box
    translate-coordinate-sequence! (- left) (- top) coord-seq)
    (setf record (make <lines-record>
                   :coord-seq coord-seq
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <lines-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-lines medium (%coord-seq record))))

(defmethod refined-position-test
    ((record <lines-record>) x y) (declare (dylan-results (true? <boolean>)))
  (block return
    (let ((pen (medium-state-pen (record-medium-state record)))))
    (let ((thickness (pen-width pen))))
    (local (local-method position-in-ltrb? (x1 y1 x2 y2) (declare (dylan-results))
            (when (and (ltrb-contains-position?
                    (- (min x1 x2) thickness) (- (min y1 y2) thickness)
                     (max x1 x2) (max y1 y2) x y)
                  (position-close-to-line? x y x1 y1 x2 y2
                                            :thickness thickness))
              (return t))))
    (do-endpoint-coordinates position-in-ltrb? (%coord-seq record))
    nil))

(defmethod highlight-output-record
    ((record <lines-record>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (ignore state)
  (let ((medium (sheet-medium sheet))))
  (let ((pen (medium-state-pen (record-medium-state record)))))
  (let ((thickness (pen-width pen))))
  (let ((transform (sheet-device-transform record))))
  (with-drawing-options medium #| ---*** brush: $xor-brush, |# :pen $highlighting-pen
    (local (local-method highlight (x1 y1 x2 y2) (declare (dylan-results))
            (transform-coordinates! transform x1 y1 x2 y2)
            (outline-line-with-hexagon medium x1 y1 x2 y2
                                      :thickness thickness)))
    (do-endpoint-coordinates highlight (%coord-seq record))))


;/ 'draw-rectangle'

(defclass <rectangle-record> (<graphics-record>) ((dylan-slot
  sealed slot %x1 , :required-init-keyword :x1) (dylan-slot
  sealed slot %y1 , :required-init-keyword :y1) (dylan-slot
  sealed slot %x2 , :required-init-keyword :x2) (dylan-slot
  sealed slot %y2 , :required-init-keyword :y2) (dylan-slot
  sealed slot %filled? = t , :init-keyword :filled?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<rectangle-record>))
(define-domain initialize sealed <rectangle-record>)

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-rectangle
    ((sheet <output-recording-mixin>) x1 y1 x2 y2
     &key (filled? t)) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))))
  (cond ((not (rectilinear-transform? (medium-transform medium)))
    (with-stack-vector (equal coords x1) y1 x2 y1 x2 y2 x1 y2
      (draw-polygon sheet coords :closed? t :filled? filled?)))
  (t
    (let ((record nil)))
    (when (sheet-recording? sheet)
      (let ((medium-state (sheet-medium-state sheet))))
      (transform-coordinates! (medium-transform medium) x1 y1 x2 y2)
      (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
            (let ((thickness (cond (filled? 0) (t (pen-width (medium-pen medium)))))))
            (fix-box (- (min x1 x2) thickness) (- (min y1 y2) thickness)
                    (+ (max x1 x2) thickness) (+ (max y1 y2) thickness))))
      (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
      (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
      (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
      (setf record
        (make <rectangle-record>
                :x1 (- x1 left) :y1 (- y1 top) :x2 (- x2 left) :y2 (- y2 top)
                :filled? filled?
                :region region :transform transform
                :medium-state medium-state))
      (add-output-record sheet record))
    (when (sheet-drawing? sheet)
      (next-method))
    record)))

(defmethod handle-repaint
    ((record <rectangle-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-rectangle medium
                    (%x1 record) (%y1 record) (%x2 record) (%y2 record)
                    :filled? (%filled? record))))

(defmethod refined-position-test
    ((record <rectangle-record>) x y) (declare (dylan-results (true? <boolean>)))
  (or (%filled? record)
  (progn
      (let ((thickness (pen-width (medium-state-pen (record-medium-state record))))))
      (not (and (and (and (<= (+ (%x1 record) thickness) x)
        (<= (+ (%y1 record) thickness) y))
        (>= (- (%x2 record) thickness) x))
        (>= (- (%y2 record) thickness) y))))))

(defmethod highlight-output-record
    ((record <rectangle-record>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (ignore state)
  (let ((medium (sheet-medium sheet))))
  (let ((thickness (cond ((%filled? record) 0) (t (pen-width (medium-state-pen (record-medium-state record))))))))
  (let ((transform (sheet-device-transform record))))
  (multiple-value-bind (x1 y1) (transform-position transform (%x1 record) (%y1 record)))
  (multiple-value-bind (x2 y2) (transform-position transform (%x2 record) (%y2 record)))
  (with-drawing-options medium #| ---*** brush: $xor-brush, |# :pen $highlighting-pen
    (draw-rectangle medium
                   (- (- x1 thickness) 1) (- (- y1 thickness) 1)
                   (+ (+ x2 thickness) 1) (+ (+ y2 thickness) 1)
                   :filled? nil)))


;/ 'draw-rectangles'

(defclass <rectangles-record> (<graphics-record>) ((dylan-slot
  sealed slot %coord-seq , :required-init-keyword :coord-seq) (dylan-slot
  sealed slot %filled? = t , :init-keyword :filled?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<rectangles-record>))
(define-domain initialize sealed <rectangles-record>)

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-rectangles
    ((sheet <output-recording-mixin>) (coord-seq <coordinate-sequence>)
     &key (filled? t)) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))))
  (cond ((not (rectilinear-transform? (medium-transform medium)))
    (do-endpoint-coordinates
      (lambda (x1 y1 x2 y2)
         (with-stack-vector (equal coords x1) y1 x2 y1 x2 y2 x1 y2
           (draw-polygon sheet coords :closed? t :filled? filled?)))
      coord-seq))
  (t
    (let ((record nil)))
    (when (sheet-recording? sheet)
      (let ((medium-state (sheet-medium-state sheet))))
      (let ((coord-seq (transform-coordinate-sequence
            (medium-transform medium) coord-seq :copy? t))))
      (loop for i from 0 below size (coord-seq) do        (setf (aref ;---*** until 'coordinate-sequence-box' is fixed
        coord-seq i) (floor (aref coord-seq i))))
      (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
            (let ((thickness (cond (filled? 0) (t (pen-width (medium-pen medium)))))))
            (coordinate-sequence-box coord-seq :thickness thickness)))
      (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
      (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
      (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
      (translate-coordinate-sequence! (- left) (- top) coord-seq)
      (setf record (make <rectangles-record>
                     :coord-seq coord-seq
                     :filled? filled?
                     :region region :transform transform
                     :medium-state medium-state))
      (add-output-record sheet record))
    (when (sheet-drawing? sheet)
      (next-method))
    record)))

(defmethod handle-repaint
    ((record <rectangles-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-rectangles medium (%coord-seq record) :filled? (%filled? record))))

(defmethod refined-position-test
    ((record <rectangles-record>) x y) (declare (dylan-results (true? <boolean>)))
  (block return
    (let ((thickness (pen-width (medium-state-pen (record-medium-state record))))))
    (local (local-method position-in-ltrb? (x1 y1 x2 y2) (declare (dylan-results))
            (when (cond ((%filled? record)
                    (ltrb-contains-position? x1 y1 x2 y2 x y))
                  (t
                    (not (and (and (and (<= (+ x1 thickness) x)
                      (<= (+ y1 thickness) y))
                      (>= (- x2 thickness) x))
                      (>= (- y2 thickness) y)))))
              (return t))))
    (do-endpoint-coordinates position-in-ltrb? (%coord-seq record))
    nil))

(defmethod highlight-output-record
    ((record <rectangles-record>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (ignore state)
  (let ((medium (sheet-medium sheet))))
  (let ((thickness (cond ((%filled? record) 0) (t (pen-width (medium-state-pen (record-medium-state record))))))))
  (let ((transform (sheet-device-transform record))))
  (with-drawing-options medium #| ---*** brush: $xor-brush, |# :pen $highlighting-pen
    (local (local-method highlight (x1 y1 x2 y2) (declare (dylan-results))
            (transform-coordinates! transform x1 y1 x2 y2)
            (draw-rectangle medium
                           (- (- x1 thickness) 1) (- (- y1 thickness) 1)
                           (+ (+ x2 thickness) 1) (+ (+ y2 thickness) 1)
                           :filled? nil)))
    (do-endpoint-coordinates highlight (%coord-seq record))))


;/ 'draw-polygon'

(defclass <polygon-record> (<graphics-record>) ((dylan-slot
  sealed slot %coord-seq , :required-init-keyword :coord-seq) (dylan-slot
  sealed slot %filled? = t , :init-keyword :filled?) (dylan-slot
  sealed slot %closed? = t , :init-keyword :closed?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<polygon-record>))
(define-domain initialize sealed <polygon-record>)

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-polygon
    ((sheet <output-recording-mixin>) (coord-seq <coordinate-sequence>)
     &key (filled? t) (closed? t)) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (let ((coord-seq (transform-coordinate-sequence
          (medium-transform medium) coord-seq :copy? t))))
    (loop for i from 0 below size (coord-seq) do        (setf (aref ;---*** until 'coordinate-sequence-box' is fixed
      coord-seq i) (floor (aref coord-seq i))))
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
          (let ((thickness (cond (filled? 0) (t (pen-width (medium-pen medium)))))))
          (coordinate-sequence-box coord-seq :thickness thickness)))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (translate-coordinate-sequence! (- left) (- top) coord-seq)
    (setf record (make <polygon-record>
                   :coord-seq coord-seq
                   :filled? filled? :closed? closed?
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <polygon-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-polygon medium
                 (%coord-seq record)
                 :filled? (%filled? record) :closed? (%closed? record))))

(defmethod refined-position-test
    ((record <polygon-record>) x y) (declare (dylan-results (true? <boolean>)))
  (block return
    (cond ((%filled? record)
      (position-inside-polygon? x y (%coord-seq record)
                               :closed? (%closed? record)))
    (t
      (let ((thickness (pen-width (medium-state-pen (record-medium-state record))))))
      (local (local-method position-on-line? (x1 y1 x2 y2) (declare (dylan-results))
              (when (and (ltrb-contains-position?
                      (- (min x1 x2) thickness) (- (min y1 y2) thickness)
                       (+ (max x1 x2) thickness) (+ (max y1 y2) thickness) x y)
                    (position-close-to-line? x y x1 y1 x2 y2
                                              :thickness thickness))
                (return t))))
      (let ((ncoords (- (size (%coord-seq record)) 1))))
      (let ((x1 (aref (%coord-seq record) 0))))
      (let ((y1 (aref (%coord-seq record) 1))))
      (let ((x x1)))
      (let ((y y1)))
      (let ((i 1)))
      (loop while t do
        (position-on-line? x y
                          (setf x (aref (%coord-seq record) (inc! i))) (setf y (aref (%coord-seq record) (inc! i))))
        (when (equal i ncoords)
          (return (when (%closed? record)
                   (position-on-line? x y x1 y1)))))))
    nil))

;--- This needs a proper highlighting function
(defmethod highlight-output-record
    ((record <polygon-record>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (ignore state)
  (next-method))


;/ 'draw-ellipse'

(defclass <ellipse-record> (<graphics-record>) ((dylan-slot
  sealed slot %center-x , :required-init-keyword :center-x) (dylan-slot
  sealed slot %center-y , :required-init-keyword :center-y) (dylan-slot
  sealed slot %radius-1-dx , :required-init-keyword :radius-1-dx) (dylan-slot
  sealed slot %radius-1-dy , :required-init-keyword :radius-1-dy) (dylan-slot
  sealed slot %radius-2-dx , :required-init-keyword :radius-2-dx) (dylan-slot
  sealed slot %radius-2-dy , :required-init-keyword :radius-2-dy) (dylan-slot
  sealed slot %start-angle = nil , :init-keyword :start-angle) (dylan-slot
  sealed slot %end-angle = nil , :init-keyword :end-angle) (dylan-slot
  sealed slot %filled? = t , :init-keyword :filled?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<ellipse-record>))
(define-domain initialize sealed <ellipse-record>)

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-ellipse
    ((sheet <output-recording-mixin>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle (filled? t)) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (let ((transform (medium-transform medium))))
    (transform-coordinates! transform center-x center-y)
    (transform-distances! transform
                         radius-1-dx radius-1-dy radius-2-dx radius-2-dy)
    (when (or start-angle end-angle)
      (multiple-value-bind (_start-angle _end-angle) (transform-angles transform (or start-angle 0.0) (or end-angle $2pi)))
      (setf start-angle _start-angle)
      (setf end-angle _end-angle))
    (let ((thickness (cond (filled? 0) (t (pen-width (medium-pen medium)))))))
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (elliptical-arc-box center-x center-y
                           radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                           :start-angle start-angle :end-angle end-angle
                           :thickness thickness))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (setf record (make <ellipse-record>
                   :center-x (- center-x left) :center-y (- center-y top)
                   :radius-1-dx radius-1-dx :radius-1-dy radius-1-dy
                   :radius-2-dx radius-2-dx :radius-2-dy radius-2-dy
                   :start-angle start-angle :end-angle end-angle
                   :filled? filled?
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <ellipse-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-ellipse medium
                 (%center-x record) (%center-y record)
                 (%radius-1-dx record) (%radius-1-dy record)
                 (%radius-2-dx record) (%radius-2-dy record)
                 :start-angle (%start-angle record) :end-angle (%end-angle record)
                 :filled? (%filled? record))))

(defmethod refined-position-test
    ((record <ellipse-record>) x y) (declare (dylan-results (true? <boolean>)))
  (cond ((%filled? record)
    (position-inside-ellipse? (- x (%center-x record)) (- y (%center-y record))
                             (%radius-1-dx record) (%radius-1-dy record)
                             (%radius-2-dx record) (%radius-2-dy record)))
  (t
    (let ((thickness (pen-width (medium-state-pen (record-medium-state record))))))
    (position-on-thick-ellipse? (- x (%center-x record)) (- y (%center-y record))
                               (%radius-1-dx record) (%radius-1-dy record)
                               (%radius-2-dx record) (%radius-2-dy record)
                               :thickness thickness))))

(defmethod highlight-output-record
    ((record <ellipse-record>) (sheet <output-recording-mixin>) state) (declare (dylan-results))
  (ignore state)
  (let ((medium (sheet-medium sheet))))
  (let ((delta 2)))
  (let ((radius-1 (sqrt (+ (* (%radius-1-dx record) (%radius-1-dx record))
           (* (%radius-1-dy record) (%radius-1-dy record)))))))
  (let ((radius-2 (sqrt (+ (* (%radius-2-dx record) (%radius-2-dx record))
           (* (%radius-2-dy record) (%radius-2-dy record)))))))
  (unless (%filled? record)
    (inc! delta (pen-width (medium-state-pen (record-medium-state record)))))
  (let ((transform (sheet-device-transform record))))
  (with-drawing-options medium #| ---*** brush: $xor-brush, |# :pen $highlighting-pen
    (let ((r1dx (+ (%radius-1-dx record) (round/ (* delta (%radius-1-dx record)) radius-1)))))
    (let ((r1dy (+ (%radius-1-dy record) (round/ (* delta (%radius-1-dy record)) radius-1)))))
    (let ((r2dx (+ (%radius-2-dx record) (round/ (* delta (%radius-2-dx record)) radius-2)))))
    (let ((r2dy (+ (%radius-2-dy record) (round/ (* delta (%radius-2-dy record)) radius-2)))))
    (multiple-value-bind (cx cy) (transform-position transform (%center-x record) (%center-y record)))
    (draw-ellipse medium cx cy r1dx r1dy r2dx r2dy
                 :start-angle (%start-angle record) :end-angle (%end-angle record)
                 :filled? nil)))


; Group all the bits of the oval together
(defmethod draw-oval
    ((sheet <output-recording-mixin>) center-x center-y x-radius y-radius
     &rest keys &key (filled? t) &allow-other-keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (with-new-output-record sheet
    (next-method)))


;/ 'draw-text'

(defclass <text-record> (<graphics-record>) ((dylan-slot
  sealed slot %text , :required-init-keyword :text) (dylan-slot
  sealed slot %x , :required-init-keyword :x) (dylan-slot
  sealed slot %y , :required-init-keyword :y)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<text-record>))
(define-domain initialize sealed <text-record>)

(defclass <aligned-text-record> (<text-record>) ((dylan-slot
  sealed slot %align-x = :|left| , :init-keyword :align-x) (dylan-slot
  sealed slot %align-y = :|baseline| , :init-keyword :align-y)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<aligned-text-record>))
(define-domain initialize sealed <aligned-text-record>)

(defclass <oriented-text-record> (<aligned-text-record>) ((dylan-slot
  ; Baseline runs from (X,Y) to (TOWARDS-X, TOWARDS-Y)
  sealed slot %towards-x , :required-init-keyword :towards-x) (dylan-slot
  sealed slot %towards-y , :required-init-keyword :towards-y) (dylan-slot
  sealed slot %transform-glyphs? , :required-init-keyword :transform-glyphs?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<oriented-text-record>))
(define-domain initialize sealed <oriented-text-record>)

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-text
    ((sheet <output-recording-mixin>) text x y
     &key :start _start :end _end align-x align-y (do-tabs? nil)
          towards-x towards-y transform-glyphs?) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    ; Copy iff it's a substring, otherwise ensure it's a string
    (let ((text (cond ((or _start _end)
          (copy-sequence text :start (or _start 0) :end _end))
        (t
          (as <string> text))))))
    (transform-coordinates! (medium-transform medium) x y)
    (when (or towards-x towards-y)
      (transform-coordinates! (medium-transform medium) towards-x towards-y))
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (text-bounding-box medium text x y
                          :align-x (or align-x :|left|) :align-y (or align-y :|baseline|)
                          :do-tabs? do-tabs?
                          :towards-x towards-x :towards-y towards-y
                          :transform-glyphs? transform-glyphs?))
    (when (or towards-x towards-y)
      (translate-coordinates! (- left) (- top) towards-x towards-y))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (setf record (dylan-case
                (or (or towards-x towards-y) transform-glyphs?) =>
                  (make <oriented-text-record>
                       :text text :x (- x left) :y (- y top)
                       :towards-x towards-x :towards-y towards-y
                       :transform-glyphs? transform-glyphs?
                       :align-x (or align-x :|left|) :align-y (or align-y :|baseline|)
                       :region region :transform transform
                       :medium-state medium-state)
                (or align-x align-y) =>
                  (make <aligned-text-record>
                       :text text :x (- x left) :y (- y top)
                       :align-x (or align-x :|left|) :align-y (or align-y :|baseline|)
                       :region region :transform transform
                       :medium-state medium-state)
                otherwise =>
                  (make <text-record>
                       :text text :x (- x left) :y (- y top)
                       :region region :transform transform
                       :medium-state medium-state)))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <text-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state (equal state medium) record
    (dynamic-bind (equal (medium-merged-text-style medium) (medium-state-text-style state))
      (draw-text medium (%text record) (%x record) (%y record)
                :align-x :|left| :align-y :|baseline|))))

(defmethod handle-repaint
    ((record <aligned-text-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state (equal state medium) record
    (dynamic-bind (equal (medium-merged-text-style medium) (medium-state-text-style state))
      (draw-text medium
                (%text record) (%x record) (%y record)
                :align-x (%align-x record) :align-y (%align-y record)))))

(defmethod handle-repaint
    ((record <oriented-text-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state (equal state medium) record
    (dynamic-bind (equal (medium-merged-text-style medium) (medium-state-text-style state))
      (draw-text medium
                (%text record) (%x record) (%y record)
                :align-x (%align-x record) :align-y (%align-y record)
                :towards-x (%towards-x record) :towards-y (%towards-y record)
                :transform-glyphs? (%transform-glyphs? record)))))

(defmethod text-bounding-box
    ((medium <basic-medium>) string x y
     &key (text-style (medium-merged-text-style medium))
          (align-x :|left|) (align-y :|baseline|) (do-tabs? nil) (do-newlines? nil)
          towards-x towards-y transform-glyphs?)
  (multiple-value-bind (font width height ascent descent) (font-metrics text-style (port medium)))
  (ignore width height)
  (let ((width (text-size medium string :text-style text-style
                        :do-newlines? do-newlines? :do-tabs? do-tabs?))))
  (let ((height (+ ascent descent))))
  (let ((vl nil)))
  (let ((vt nil)))
  (let ((vr nil)))
  (let ((vb nil)))
  (dylan-select align-x
    :|left| =>
      (setf vl x)
      (setf vr (+ x width))
    :|right| =>
      (setf vl (- x width))
      (setf vr x)
    :|center| =>
      (setf vl (- x (floor/ width 2)))
      (setf vr (+ x (ceiling/ width 2))))
  (dylan-select align-y
    :|baseline| =>
      (setf vt (- y height))
      (setf vb (+ y descent))
    :|top| =>
      (setf vt y)
      (setf vb (+ y height))
    :|bottom| =>
      (setf vt (- y height))
      (setf vb y)
    :|center| =>
      (setf vt (- y (floor/ height 2)))
      (setf vb (+ y (ceiling/ height 2))))
  (fix-box vl vt vr vb))


;/ 'draw-bezier-curve'

(defclass <bezier-curve-record> (<graphics-record>) ((dylan-slot
  sealed slot %coord-seq , :required-init-keyword :coord-seq) (dylan-slot
  sealed slot %filled? = t , :init-keyword :filled?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<bezier-curve-record>))
(define-domain initialize sealed <bezier-curve-record>)

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-bezier-curve
    ((sheet <output-recording-mixin>) (coord-seq <coordinate-sequence>)
     &key (filled? t)) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (let ((coord-seq (transform-coordinate-sequence
          (medium-transform medium) coord-seq :copy? t))))
    (loop for i from 0 below size (coord-seq) do        (setf (aref ;---*** until 'coordinate-sequence-box' is fixed
      coord-seq i) (floor (aref coord-seq i))))
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (progn
          (let ((thickness (cond (filled? 0) (t (pen-width (medium-pen medium)))))))
          (coordinate-sequence-box coord-seq :thickness thickness)))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (translate-coordinate-sequence! (- left) (- top) coord-seq)
    (setf record (make <bezier-curve-record>
                   :coord-seq coord-seq
                   :filled? filled?
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <bezier-curve-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-bezier-curve medium (%coord-seq record) :filled? (%filled? record))))


;/ 'draw-image'

(defclass <image-record> (<graphics-record>) ((dylan-slot
  sealed slot %image , :required-init-keyword :image) (dylan-slot
  sealed slot %x , :required-init-keyword :x) (dylan-slot
  sealed slot %y , :required-init-keyword :y)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<image-record>))
(define-domain initialize sealed <image-record>)

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-image
    ((sheet <output-recording-mixin>) (image <image>) x y) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (transform-coordinates! (medium-transform medium) x y)
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (fix-box x y (+ x (image-width image)) (+ y (image-height image))))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (setf record (make <image-record>
                   :image image :x (- x left) :y (- y top)
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <image-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-image medium (%image record) (%x record) (%y record))))


;/ 'draw-pixmap'

(defclass <pixmap-record> (<graphics-record>) ((dylan-slot
  sealed slot %pixmap , :required-init-keyword :pixmap) (dylan-slot
  sealed slot %x , :required-init-keyword :x) (dylan-slot
  sealed slot %y , :required-init-keyword :y) (dylan-slot
  sealed slot %function = $boole-1 , :init-keyword :function)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<pixmap-record>))
(define-domain initialize sealed <pixmap-record>)

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-pixmap
    ((sheet <output-recording-mixin>) (pixmap <pixmap>) x y
     &key (function $boole-1)) (declare (dylan-results record))
  (let ((record nil)))
  (when (sheet-recording? sheet)
    (let ((medium (sheet-medium sheet))))
    (let ((medium-state (sheet-medium-state sheet))))
    (transform-coordinates! (medium-transform medium) x y)
    (multiple-value-bind ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (fix-box x y (+ x (image-width pixmap)) (+ y (image-height pixmap))))
    (multiple-value-bind (rx ry) (point-position (sheet-output-record-position sheet)))
    (let ((transform (make <mutable-translation-transform> :tx (- left rx) :ty (- top ry)))))
    (let ((region (make-bounding-box 0 0 (- right left) (- bottom top)))))
    (setf record (make <pixmap-record>
                   :pixmap pixmap :x (- x left) :y (- y top)
                   :function function
                   :region region :transform transform
                   :medium-state medium-state))
    (add-output-record sheet record))
  (when (sheet-drawing? sheet)
    (next-method))
  record)

(defmethod handle-repaint
    ((record <pixmap-record>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (when (default-background record)
    (repaint-background record medium))
  (with-record-medium-state medium record
    (draw-pixmap medium
                (%pixmap record) (%x record) (%y record)
                :function (%function record))))
