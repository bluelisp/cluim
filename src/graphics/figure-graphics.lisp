;;; Module:       duim-graphics-internals
;;; Synopsis:     DUIM graphics
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Figure-based Graphics

;--- These could become limited collections...
(defconstant <coordinate-sequence> <sequence>)
(defconstant <point-sequence> <sequence>)

(define-protocol <<figure-graphics-protocol>>
  ; API level functions
  function (draw-point
    drawable :: <drawable> x y) (=> record)
  function (draw-points
    drawable :: <drawable> coord-seq :: <coordinate-sequence>) (=> record)
  function (draw-line
    drawable :: <drawable> x1 y1 x2 y2) (=> record)
  function (draw-lines
    drawable :: <drawable> coord-seq :: <coordinate-sequence>) (=> record)
  function (draw-arrow
    drawable :: <drawable> x1 y1 x2 y2
     &key from-head? to-head? head-length head-width) (=> record)
  function (draw-rectangle
    drawable :: <drawable> x1 y1 x2 y2
     &key filled?) (=> record)
  function (draw-rectangles
    drawable :: <drawable> coord-seq :: <coordinate-sequence>
     &key filled?) (=> record)
  function (draw-rounded-rectangle
    drawable :: <drawable> x1 y1 x2 y2
     &key filled? radius) (=> record)
  function (draw-polygon
    drawable :: <drawable> coord-seq :: <coordinate-sequence>
     &key closed? filled?) (=> record)
  function (draw-triangle
    drawable :: <drawable> x1 y1 x2 y2 x3 y3
     &key filled?) (=> record)
  function (draw-ellipse
    drawable :: <drawable> center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle filled?) (=> record)
  function (draw-oval
    drawable :: <drawable> center-x center-y x-radius y-radius
     &rest keys &key (equal filled? t) &allow-other-keys) (=> record)
  function (draw-bezier-curve
    drawable :: <drawable> coord-seq :: <coordinate-sequence>
     &key (equal filled? t)) (=> record)
  ; Image drawing
  function (draw-image
    drawable :: <drawable> image :: <image> x y) (=> record)
  ; Text drawing
  function (draw-text
    drawable :: <drawable> string-or-char x y
     &key start :end _end align-x align-y do-tabs?
          towards-x towards-y transform-glyphs?) (=> record)
  ; Pixel drawing
  function (set-pixel
    drawable :: <drawable> color :: <rgb-color> x y) (=> record)
  function (set-pixels
    drawable :: <drawable> color :: <rgb-color> coord-seq :: <coordinate-sequence>) (=> record))


;/ DRAW-POINT

(defmethod draw-point
    ((sheet <basic-sheet>) x y) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (draw-point medium x y)))

(defmethod draw-point
    ((sheet <permanent-medium-mixin>) x y) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (draw-point medium x y))

(defun draw-point*
    ((drawable <drawable>) (point <standard-point>)) (declare (dylan-results record))
  (draw-point drawable (point-x point) (point-y point)))


;/ DRAW-POINTS

(defmethod draw-points
    ((sheet <basic-sheet>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (draw-points medium coord-seq)))

(defmethod draw-points
    ((sheet <permanent-medium-mixin>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (draw-points medium coord-seq))

(defun draw-points*
    ((drawable <drawable>) (points <point-sequence>)) (declare (dylan-results record))
  (draw-points drawable (spread-point-sequence points)))


;/ DRAW-LINE and friends

(defmethod draw-line
    ((sheet <basic-sheet>) x1 y1 x2 y2) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (draw-line medium x1 y1 x2 y2)))

(defmethod draw-line
    ((sheet <permanent-medium-mixin>) x1 y1 x2 y2) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (draw-line medium x1 y1 x2 y2))

(defun draw-line*
    ((drawable <drawable>) (point1 <standard-point>) (point2 <standard-point>)) (declare (dylan-results record))
  (draw-line drawable (point-x point1) (point-y point1)
                      (point-x point2) (point-y point2)))


(defmethod draw-arrow
    ((sheet <basic-sheet>) x1 y1 x2 y2
     &rest keys &key from-head? (to-head? t) head-length head-width) (declare (dylan-results record))
  (ignore from-head? to-head? head-length head-width)
  (with-sheet-medium (equal medium sheet)
    (apply draw-arrow medium x1 y1 x2 y2 keys)))

(defmethod draw-arrow
    ((sheet <permanent-medium-mixin>) x1 y1 x2 y2
     &rest keys &key from-head? (to-head? t) head-length head-width) (declare (dylan-results record))
  (ignore from-head? to-head? head-length head-width)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-arrow medium x1 y1 x2 y2 keys))

(defmethod draw-arrow
    ((medium <basic-medium>) x1 y1 x2 y2
     &key from-head? (to-head? t) head-length head-width) (declare (dylan-results record))
  (dylan-case
    (and (not head-length) (not head-width)) =>
      (let ((pw (max (pen-width (medium-pen medium)) 1))))
      (setf head-width (+ (* pw 4) pw))
      (setf head-length (* head-width 2))
    (not head-length) =>
      (setf head-length (* head-width 2))
    (not head-width) =>
      (setf head-width (truncate/ head-length 2)))
  (let ((dx (- x2 x1))))
  (let ((dy (- y2 y1))))
  (let ((norm (cond ((zero? dx)
        (cond ((zero? dy) 0.0) (t (/ 1.0 (abs dy)))))
      (t
        (cond ((zero? dy) (/ 1.0 (abs dx))) (t (/ 1.0 (sqrt (+ (* dx dx) (* dy dy)))))))))))
  (when (> norm 0)
    (let ((length-norm (* head-length norm))))
    (let ((ldx (* dx length-norm))))
    (let ((ldy (* dy length-norm))))
    (let ((base-norm (* (* head-width norm) 0.5))))
    (let ((bdx (* dy base-norm))))
    (let ((bdy (* dx base-norm))))
    (when from-head?
      (let ((xa (+ x1 ldx))))
      (let ((ya (+ y1 ldy))))
      (with-stack-vector (equal coords x1) y1 (+ xa bdx) (- ya bdy) (- xa bdx) (+ ya bdy)
        (draw-polygon medium coords :filled? t))
      (setf x1 xa)
      (setf y1 ya))
    (when to-head?
      (let ((xa (- x2 ldx))))
      (let ((ya (- y2 ldy))))
      (with-stack-vector (equal coords x2) y2 (+ xa bdx) (- ya bdy) (- xa bdx) (+ ya bdy)
        (draw-polygon medium coords :filled? t))
      (setf x2 xa)
      (setf y2 ya))
    (funcall ; Draw the line after drawing the arrowheads so that the shortening
    ; by the length of the heads has its useful effect
    draw-line medium x1 y1 x2 y2)))

(defun draw-arrow*
    ((drawable <drawable>) (point1 <standard-point>) (point2 <standard-point>)
     &rest keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (apply draw-arrow drawable
        (point-x point1) (point-y point1)
        (point-x point2) (point-y point2) keys))


;/ DRAW-LINES

(defmethod draw-lines
    ((sheet <basic-sheet>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (draw-lines medium coord-seq)))

(defmethod draw-lines
    ((sheet <permanent-medium-mixin>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (draw-lines medium coord-seq))

(defun draw-lines*
    ((drawable <drawable>) (points <point-sequence>)) (declare (dylan-results record))
  (draw-lines drawable (spread-point-sequence points)))


;/ DRAW-RECTANGLE

(defmethod draw-rectangle
    ((sheet <basic-sheet>) x1 y1 x2 y2
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (with-sheet-medium (equal medium sheet)
    (apply draw-rectangle medium x1 y1 x2 y2 keys)))

(defmethod draw-rectangle
    ((sheet <permanent-medium-mixin>) x1 y1 x2 y2
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-rectangle medium x1 y1 x2 y2 keys))

(defun draw-rectangle*
    ((drawable <drawable>) (point1 <standard-point>) (point2 <standard-point>)
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (apply draw-rectangle drawable
        (point-x point1) (point-y point1)
        (point-x point2) (point-y point2) keys))


;/ DRAW-RECTANGLES

(defmethod draw-rectangles
    ((sheet <basic-sheet>) (coord-seq <coordinate-sequence>)
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (with-sheet-medium (equal medium sheet)
    (apply draw-rectangles medium coord-seq keys)))

(defmethod draw-rectangles
    ((sheet <permanent-medium-mixin>) (coord-seq <coordinate-sequence>)
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-rectangles medium coord-seq keys))

(defun draw-rectangles*
    ((drawable <drawable>) (points <point-sequence>)
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (apply draw-rectangles drawable (spread-point-sequence points) keys))


;/ DRAW-ROUNDED-RECTANGLE

(defmethod draw-rounded-rectangle
    ((sheet <basic-sheet>) x1 y1 x2 y2
     &rest keys &key (filled? t) radius) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled? radius)
  (with-sheet-medium (equal medium sheet)
    (apply draw-rounded-rectangle medium x1 y1 x2 y2 keys)))

(defmethod draw-rounded-rectangle
    ((sheet <permanent-medium-mixin>) x1 y1 x2 y2
     &rest keys &key (filled? t) radius) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled? radius)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-rounded-rectangle medium x1 y1 x2 y2 keys))

(defun draw-rounded-rectangle*
    ((drawable <drawable>) (point1 <standard-point>) (point2 <standard-point>)
     &rest keys &key (filled? t) radius) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled? radius)
  (apply draw-rounded-rectangle drawable
        (point-x point1) (point-y point1)
        (point-x point2) (point-y point2) keys))


;/ DRAW-POLYGON and friends

(defmethod draw-polygon
    ((sheet <basic-sheet>) (coord-seq <coordinate-sequence>)
     &rest keys &key (closed? t) (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore closed? filled?)
  (with-sheet-medium (equal medium sheet)
    (apply draw-polygon medium coord-seq keys)))

(defmethod draw-polygon
    ((sheet <permanent-medium-mixin>) (coord-seq <coordinate-sequence>)
     &rest keys &key (closed? t) (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore closed? filled?)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-polygon medium coord-seq keys))

(defun draw-polygon*
    ((drawable <drawable>) (points <point-sequence>)
     &rest keys &key (closed? t) (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore closed? filled?)
  (apply draw-polygon drawable (spread-point-sequence points) keys))


(defmethod draw-regular-polygon
    ((drawable <drawable>) x1 y1 x2 y2 (nsides <integer>)
     &rest keys
     &key (handedness :|left|) (closed? t) (filled? t)
     &allow-other-keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (let ((theta (* (/ $2pi nsides)
        (dylan-select handedness
            :|left| => 1
            :|right| => -1)))))
  (let ((transform (make-rotation-transform theta))))
  (let ((coords (make <simple-vector> (* (:size (cond (closed? (+ nsides 1)) (t nsides))) 2)))) (declare (dylan-type coords <simple-object-vector>)))
  (let ((index 4)))
  (without-bounds-checks
    (setf (aref coords 0) x1) (setf (aref coords 1) y1)
    (setf (aref coords 2) x2) (setf (aref coords 3) y2)
    (let ((dx (- x2 x1))))
    (let ((dy (- y2 y1))))
    (let ((next-x x2)))
    (let ((next-y y2)))
    (loop for i :: <integer> from 0 below nsides - 2 do
      (transform-distances! transform dx dy)
      (inc! next-x dx)
      (inc! next-y dy)
      (setf (aref coords (+ index 0)) next-x)
      (setf (aref coords (+ index 1)) next-y)
      (inc! index 2))
    (when closed?
      (setf (aref coords (+ index 0)) x1)
      (setf (aref coords (+ index 1)) y1)))
  (with-keywords-removed (equal keys keys) (vector :handedness)
    (apply draw-polygon drawable coords keys)))

(defun draw-regular-polygon*
    ((drawable <drawable>) (point1 <standard-point>) (point2 <standard-point>)
     (nsides <integer>)
     &rest keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (apply draw-regular-polygon drawable
        (point-x point1) (point-y point1)
        (point-x point2) (point-y point2) nsides keys))


(defmethod draw-triangle
    ((drawable <drawable>) x1 y1 x2 y2 x3 y3
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (with-stack-vector (equal coords x1) y1 x2 y2 x3 y3
    (apply draw-polygon drawable coords :closed? t keys)))

(defun draw-triangle*
    ((drawable <drawable>)
     (p1 <standard-point>) (p2 <standard-point>) (p3 <standard-point>)
     &rest keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (with-stack-vector (equal points p1) p2 p3
    (apply draw-polygon* drawable points :closed? t keys)))


;/ DRAW-ELLIPSE and friends

(defmethod draw-ellipse
    ((sheet <basic-sheet>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &rest keys &key start-angle end-angle (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start-angle end-angle filled?)
  (with-sheet-medium (equal medium sheet)
    (apply draw-ellipse medium center-x center-y
          radius-1-dx radius-1-dy radius-2-dx radius-2-dy keys)))

(defmethod draw-ellipse
    ((sheet <permanent-medium-mixin>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &rest keys &key start-angle end-angle (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start-angle end-angle filled?)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-ellipse medium center-x center-y
        radius-1-dx radius-1-dy radius-2-dx radius-2-dy keys))

(defun draw-ellipse*
    ((drawable <drawable>) (center <standard-point>)
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &rest keys &key start-angle end-angle (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start-angle end-angle filled?)
  (apply draw-ellipse drawable (point-x center) (point-y center)
        radius-1-dx radius-1-dy radius-2-dx radius-2-dy keys))


(defmethod draw-circle
    ((drawable <drawable>) center-x center-y radius &rest keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (apply draw-ellipse drawable center-x center-y
        radius 0 0 radius keys))

(defun draw-circle*
    ((drawable <drawable>) (center <standard-point>) radius &rest keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (apply draw-ellipse drawable (point-x center) (point-y center)
        radius 0 0 radius keys))


(defmethod draw-oval
    ((drawable <drawable>) center-x center-y x-radius y-radius
     &rest keys &key (filled? t) &allow-other-keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (let ((left (- center-x x-radius))))
  (let ((right (+ center-x x-radius))))
  (let ((top (- center-y y-radius))))
  (let ((bottom (+ center-y y-radius))))
  (dylan-case
    (or (equal x-radius y-radius) (zero? x-radius)) =>
      (apply draw-ellipse drawable center-x center-y
            y-radius 0 0 y-radius keys)
    (zero? y-radius) =>
      (apply draw-ellipse drawable center-x center-y
            x-radius 0 0 x-radius keys)
    (> x-radius y-radius) =>
      (let ((rect-left (+ left y-radius))))
      (let ((rect-right (- right y-radius))))
      (dylan-case
        filled? =>
          (draw-rectangle
            drawable rect-left top rect-right bottom :filled? t)
        otherwise =>
          (draw-line drawable rect-left top rect-right top)
          (draw-line drawable rect-left bottom rect-right bottom))
      (let ((north $pi/2)))
      (let ((south (* $pi/2 3))))
      (apply draw-ellipse drawable rect-left center-y
            y-radius 0 0 y-radius :start-angle north :end-angle south keys)
      (apply draw-ellipse drawable rect-right center-y
            y-radius 0 0 y-radius :start-angle south :end-angle north keys)
    otherwise =>
      (let ((rect-top (+ top x-radius))))
      (let ((rect-bottom (- bottom x-radius))))
      (dylan-case
        filled? =>
          (draw-rectangle
            drawable left rect-top right rect-bottom :filled? t)
        otherwise =>
          (draw-line drawable left rect-top left rect-bottom)
          (draw-line drawable right rect-top right rect-bottom))
      (let ((east 0.0)))
      (let ((west $pi)))
      (apply draw-ellipse drawable center-x rect-top
            x-radius 0 0 x-radius :start-angle west :end-angle east keys)
      (apply draw-ellipse drawable center-x rect-bottom
            x-radius 0 0 x-radius :start-angle east :end-angle west keys)))

(defun draw-oval*
    ((drawable <drawable>) (center <standard-point>) x-radius y-radius
     &rest keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (apply draw-oval drawable (point-x center) (point-y center)
        x-radius y-radius keys))


;/ DRAW-IMAGE

(defmethod draw-image
    ((sheet <basic-sheet>) (image <image>) x y) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (apply draw-image medium image x y)))

(defmethod draw-image
    ((sheet <permanent-medium-mixin>) (image <image>) x y) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (draw-image medium image x y))

(defun draw-image*
    ((drawable <drawable>) (image <image>) (point <standard-point>)) (declare (dylan-results record))
  (draw-image drawable image (point-x point) (point-y point)))

; The default implementation of 'draw-image' is just a special case of
; 'draw-rectangle', believe it or not...
(defmethod draw-image
    ((medium <basic-medium>) (image <image>) x y) (declare (dylan-results record))
  (let ((width (image-width image))))
  (let ((height (image-height image))))
  (with-drawing-options medium :brush image
    (draw-rectangle medium x y (+ x width) (+ y height) :filled? t)))


;/ The rest of CLEAR-BOX

; Some mediums can do better than this...
; Note that the coordinates are unaffected by the medium transformation!
(defmethod clear-box
    ((medium <basic-medium>) left top right bottom) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (dynamic-bind (equal (medium-brush medium) (medium-background medium))
                (equal (medium-transform medium) $identity-transform)
    (draw-rectangle medium left top right bottom :filled? t)))


;/ DRAW-TEXT

(defmethod draw-text
    ((sheet <basic-sheet>) string-or-char x y
     &rest keys
     &key start :end _end
          (align-x :|left|) (align-y :|baseline|) do-tabs?
          towards-x towards-y transform-glyphs?) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start _end align-x align-y towards-x towards-y transform-glyphs? do-tabs?)
  (with-sheet-medium (equal medium sheet)
    (apply draw-text medium string-or-char x y keys)))

(defmethod draw-text
    ((sheet <permanent-medium-mixin>) string-or-char x y
     &rest keys
     &key start :end _end
          (align-x :|left|) (align-y :|baseline|) do-tabs?
          towards-x towards-y transform-glyphs?) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start _end align-x align-y towards-x towards-y transform-glyphs? do-tabs?)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-text medium string-or-char x y keys))

(defun draw-text*
    ((drawable <drawable>) string-or-char (point <standard-point>)
     &rest keys &key towards-point &allow-other-keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (with-keywords-removed (equal keys keys) (vector :towards-point)
    (apply draw-text drawable string-or-char (point-x point) (point-y point)
          :towards-x (and towards-point (point-x towards-point))
          :towards-y (and towards-point (point-y towards-point)) keys)))


;/ DRAW-BEZIER-CURVE

(defmethod draw-bezier-curve
    ((sheet <basic-sheet>) (coord-seq <coordinate-sequence>)
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (with-sheet-medium (equal medium sheet)
    (apply draw-bezier-curve medium coord-seq keys)))

(defmethod draw-bezier-curve
    ((sheet <permanent-medium-mixin>) (coord-seq <coordinate-sequence>)
     &rest keys &key (filled? t)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (apply draw-bezier-curve medium coord-seq keys))

(defun draw-bezier-curve*
    ((drawable <drawable>) (points <point-sequence>) &rest keys) (declare (dylan-results record))
  (dynamic-extent keys)
  (apply draw-bezier-curve drawable (spread-point-sequence points) keys))

; Primary method for mediums that can't do this natively...
(defmethod draw-bezier-curve
    ((medium <basic-medium>) (coord-seq <coordinate-sequence>)
     &key (filled? t)) (declare (dylan-results record))
  (let ((npoints (size coord-seq))) (declare (dylan-type npoints <integer>)))
  (let ((points (make <stretchy-vector>))) (declare (dylan-type points <stretchy-object-vector>)))
  (let ((distance 1)))
  (assert (zero? (modulo (- (truncate/ npoints 2) 4) 3))
         "Incorrect number of points for Bezier curve drawing")
  (local (local-method collect (x y) (declare (dylan-results))
          (add! points x)
          (add! points y)))
  (dynamic-extent collect)
  (collect (aref coord-seq 0) (aref coord-seq 1))
  (loop for i :: <integer> = 0 then i + 6 ,
       :until i = npoints - 2 do
    (render-bezier-curve
      collect
       (aref coord-seq (+ i 0)) (aref coord-seq (+ i 1))
       (aref coord-seq (+ i 2)) (aref coord-seq (+ i 3))
       (aref coord-seq (+ i 4)) (aref coord-seq (+ i 5))
       (aref coord-seq (+ i 6)) (aref coord-seq (+ i 7)) distance)
    (collect (aref coord-seq (+ i 6)) (aref coord-seq (+ i 7))))
  (draw-polygon medium points :closed? nil :filled? filled?))

(defmethod render-bezier-curve
    ((function <function>) x0 y0 x1 y1 x2 y2 x3 y3 distance) (declare (dylan-results))
  (local (local-method split-bezier-curve (x0 y0 x1 y1 x2 y2 x3 y3)
          (let ((r1/2 (/ 1.0 2.0))) (declare (dylan-type r1/2 <single-float>)))
          (let ((r1/4 (/ 1.0 4.0))) (declare (dylan-type r1/4 <single-float>)))
          (let ((r1/8 (/ 1.0 8.0))) (declare (dylan-type r1/8 <single-float>)))
          (let ((r3/8 (/ 3.0 8.0))) (declare (dylan-type r3/8 <single-float>)))
          (funcall ; We should write a matrix multiplication macro
          values
            ; The first 1/2
             x0 y0
             (+ (* x0 r1/2) (* x1 r1/2)) (+ (* y0 r1/2) (* y1 r1/2))
             (+ (+ (* x0 r1/4) (* x1 r1/2)) (* x2 r1/4)) (+ (+ (* y0 r1/4) (* y1 r1/2)) (* y2 r1/4))
             (+ (+ (+ (* x0 r1/8) (* x1 r3/8)) (* x2 r3/8)) (* x3 r1/8))
             (+ (+ (+ (* y0 r1/8) (* y1 r3/8)) (* y2 r3/8)) (* y3 r1/8))
             (+ (+ (+ (* ; The second 1/2
             x0 r1/8) (* x1 r3/8)) (* x2 r3/8)) (* x3 r1/8))
             (+ (+ (+ (* y0 r1/8) (* y1 r3/8)) (* y2 r3/8)) (* y3 r1/8))
             (+ (+ (* x1 r1/4) (* x2 r1/2)) (* x3 r1/4)) (+ (+ (* y1 r1/4) (* y2 r1/2)) (* y3 r1/4))
             (+ (* x2 r1/2) (* x3 r1/2)) (+ (* y2 r1/2) (* y3 r1/2))
             x3 y3))
        (local-method distance-from-line (x0 y0 x1 y1 x y)
          (let ((dx (- x1 x0))))
          (let ((dy (- y1 y0))))
          (let ((r-p-x (- x x0))))
          (let ((r-p-y (- y y0))))
          (let ((dot-v (+ (* dx dx) (* dy dy)))))
          (let ((dot-r-v (+ (* r-p-x dx) (* r-p-y dy)))))
          (let ((dp (/ (as <single-float> dot-r-v) (as <single-float> dot-v)))))
          (let ((closest-x (+ x0 (* dp dx)))))
          (let ((closest-y (+ y0 (* dp dy)))))
          (let ((ax (- x closest-x))))
          (let ((ay (- y closest-y))))
          (values (+ (* ax ax) (* ay ay)) closest-x closest-y)))
  (dynamic-extent split-bezier-curve distance-from-line)
  (let ((d1 (distance-from-line x0 y0 x3 y3 x1 y1))))
  (let ((d2 (distance-from-line x0 y0 x3 y3 x2 y2))))
  (when (or (>= d1 distance) (>= d2 distance))
    (multiple-value-bind (x00 y00 x10 y10 x20 y20 x30 y30
         x01 y01 x11 y11 x21 y21 x31 y31) (split-bezier-curve x0 y0 x1 y1 x2 y2 x3 y3))
    (render-bezier-curve
      function x00 y00 x10 y10 x20 y20 x30 y30 distance)
    (function x30 y30)
    (render-bezier-curve
      function x01 y01 x11 y11 x21 y21 x31 y31 distance)))


;/ SET-PIXEL

(defmethod set-pixel
    ((sheet <basic-sheet>) (color <rgb-color>) x y) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (set-pixel medium color x y)))

(defmethod set-pixel
    ((sheet <permanent-medium-mixin>) (color <rgb-color>) x y) (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (set-pixel medium color x y))

(defun set-pixel*
    ((drawable <drawable>) (color <rgb-color>) (point <standard-point>)) (declare (dylan-results record))
  (set-pixel drawable color (point-x point) (point-y point)))


;/ SET-PIXELS

(defmethod set-pixels
    ((sheet <basic-sheet>) (color <rgb-color>) (coord-seq <coordinate-sequence>))
 (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (set-pixels medium color coord-seq)))

(defmethod set-pixels
    ((sheet <permanent-medium-mixin>) (color <rgb-color>) (coord-seq <coordinate-sequence>))
 (declare (dylan-results record))
  (let ((medium (sheet-medium sheet))) (declare (dylan-type medium <basic-medium>)))
  (set-pixels medium color coord-seq))

(defun set-pixels*
    ((drawable <drawable>) (color <rgb-color>) (points <point-sequence>))
 (declare (dylan-results record))
  (set-pixels drawable color (spread-point-sequence points)))
