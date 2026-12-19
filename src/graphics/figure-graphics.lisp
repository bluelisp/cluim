;;; Module:       duim-graphics-internals
;;; Synopsis:     DUIM graphics
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(coordinate-sequence point-sequence draw-line draw-lines draw-rectangle draw-polygon
          draw-text draw-line* draw-lines* draw-rectangle* draw-polygon* medium-text-style
          with-drawing-options text-size draw-clipped-text))

;/ Figure-based Graphics

;--- These could become limited collections...
(deftype coordinate-sequence () 'sequence)
(deftype point-sequence () 'sequence)

(progn
  ; API level functions
  (defgeneric draw-line (medium x1 y1 x2 y2 &key color line-width dashes))
  (defgeneric draw-lines (medium coordinates &rest options))
  (defgeneric draw-rectangle (medium left top right bottom &key color filled))
  (defgeneric draw-polygon (medium coordinates &rest options &key closed filled &allow-other-keys))
  ; Text drawing
  (defgeneric draw-text (medium text x y &key color)))

;;; Resolve options before entering a backend's existing primary methods. Dynamic
;;; scopes are per medium, including when a drawing callback draws elsewhere.
(export '(drawing-option drawing-color))

(defgeneric drawing-color (medium ink)
  (:documentation "Return the backend's :COLOR argument. Specialize to return INK
unchanged for a backend that supports alpha and non-solid brushes. During the
primary call (drawing-option medium :color) retains the original ink, :brush
and :pen expose drawing state including a per-line pen override."))
(defmethod drawing-color ((medium medium) ink)
  (color-pixel ink))

(defvar *primitive-options* nil)
(defun drawing-option (medium key &optional default)
  (let ((options (cdr (assoc medium *primitive-options*))))
    (case key
      ((:color :transform-glyphs) (getf options key default))
      (:brush (medium-brush medium))
      (:pen (getf options :pen (medium-pen medium)))
      (:text-style (medium-text-style medium))
      (otherwise default))))

(defun drawing-ink (medium)
  (let ((brush (medium-brush medium)))
    (cond ((eq brush +foreground+) (or (medium-foreground medium) +default-foreground+))
          ((eq brush +background+) (or (medium-background medium) +default-background+))
          (t brush))))


;/ DRAW-LINE and friends

(defmethod draw-line :around ((m medium) x1 y1 x2 y2
                              &key (color (drawing-ink m))
                                (pen (medium-pen m))
                                (line-width (pen-width pen)) (dashes (pen-dashes pen)))
  (check-type line-width (real 0 *))
  (let ((*primitive-options* (acons m (list :color color :pen pen) *primitive-options*)))
    (call-next-method m x1 y1 x2 y2 :color (drawing-color m color)
                      :line-width line-width :dashes (if (eq dashes t) '(4 4) dashes))))

(defun draw-line*
    (drawable point1 point2 &rest keys)
  (apply #'draw-line drawable (point-x point1) (point-y point1)
                             (point-x point2) (point-y point2) keys))


;/ DRAW-LINES

(defmethod draw-lines ((medium medium) coordinates &rest options)
  "Draw independent segments from a flat sequence of X1 Y1 X2 Y2 groups."
  (let ((coords (coerce coordinates 'vector)))
    (unless (zerop (mod (length coords) 4)) (error "Incomplete line coordinates."))
    (loop for i below (length coords) by 4 do
      (apply #'draw-line medium (aref coords i) (aref coords (+ i 1))
             (aref coords (+ i 2)) (aref coords (+ i 3)) options))))

(defun draw-lines*
    (drawable points &rest keys)
  (apply #'draw-lines drawable (spread-point-sequence points) keys))


;/ DRAW-RECTANGLE

(defmethod draw-rectangle :around ((m medium) left top right bottom
                                   &key (color (drawing-ink m)) (filled t))
  (let ((*primitive-options* (acons m (list :color color) *primitive-options*)))
    (call-next-method m left top right bottom :color (drawing-color m color) :filled filled)))

(defun draw-rectangle*
    (drawable point1 point2
     &rest keys &key (filled t) &allow-other-keys)
  (declare (dynamic-extent keys))
  (apply #'draw-rectangle drawable
        (point-x point1) (point-y point1)
        (point-x point2) (point-y point2) :filled filled keys))


;/ DRAW-POLYGON and friends

(defun fill-polygon-fallback (medium coords options)
  ;; Pixel-center scan conversion for media with only rectangle primitives.
  ;; Preserve winding by counting oriented edge crossings, or parity when
  ;; the brush requests an even-odd fill.
  (let* ((n (length coords)) (brush (getf options :color (medium-brush medium)))
         (color (getf options :color (drawing-ink medium)))
         (even-odd (and (typep brush 'brush) (eq (brush-fill-rule brush) :even-odd)))
         (min-y (loop for i from 1 below n by 2 minimize (aref coords i)))
         (max-y (loop for i from 1 below n by 2 maximize (aref coords i))))
    (loop for row from (ceiling (- min-y 1/2)) below (ceiling (- max-y 1/2))
          for y = (+ row 1/2) do
      (let ((crossings nil) (count 0) (previous nil))
        (loop for i from 0 below n by 2 for j = (mod (+ i 2) n)
              for x1 = (aref coords i) for y1 = (aref coords (1+ i))
              for x2 = (aref coords j) for y2 = (aref coords (1+ j)) do
          (unless (eq (< y y1) (< y y2))
            (push (cons (+ x1 (* (- x2 x1) (/ (- y y1) (- y2 y1))))
                        (if (< y1 y2) 1 -1)) crossings)))
        (dolist (crossing (sort crossings #'< :key #'car))
          (let ((x (car crossing)))
            (when (if even-odd (oddp count) (not (zerop count)))
              (let ((left (ceiling (- previous 1/2))) (right (ceiling (- x 1/2))))
                (when (< left right)
                  (draw-rectangle medium left row right (1+ row) :color color :filled t))))
            (incf count (cdr crossing))
            (setf previous x)))))))

(defmethod draw-polygon ((medium medium) coordinates &rest options
                         &key (closed t) (filled t) &allow-other-keys)
  (let* ((coords (coerce coordinates 'vector)) (n (length coords)))
    (unless (and (evenp n) (>= n 4)) (error "Expected at least two X,Y pairs."))
    (if filled
        (fill-polygon-fallback medium coords options)
        (let ((options (copy-list options)))
          (loop while (remf options :closed))
          (loop while (remf options :filled))
          (loop for i from 2 below (if closed (+ n 2) n) by 2
                for j = (mod i n) do
                  (apply #'draw-line medium (aref coords (- i 2)) (aref coords (1- i))
                         (aref coords j) (aref coords (1+ j)) options))))))

(defun draw-polygon*
    (drawable points
     &rest keys &key (closed t) &allow-other-keys)
  (declare (dynamic-extent keys) (ignore closed))
  (apply #'draw-polygon drawable (spread-point-sequence points) keys))


;/ The rest of CLEAR-BOX

; Some mediums can do better than this...
; Note that the coordinates are unaffected by the medium transformation!
(defmethod clear-box
    ((medium medium) left top right bottom)
  (let ((brush (medium-brush medium))
        (transform (medium-transform medium))
        (device-transform (medium-device-transform medium)))
    (unwind-protect
         (progn
           (setf (medium-brush medium) (or (medium-background medium) +background+)
                 (medium-transform medium) +identity-transform+)
           (draw-rectangle medium left top right bottom :filled t))
      (setf (medium-transform medium) transform
            (medium-device-transform medium) device-transform
            (medium-brush medium) brush)))
  (values))


;/ DRAW-TEXT

(defmethod draw-text :around ((m medium) text x y
                              &key (color (drawing-ink m)) text-style start end
                                (align-x :left) (align-y :baseline) do-tabs
                                towards-x towards-y transform-glyphs)
  (let ((*primitive-options* (acons m (list :color color :transform-glyphs transform-glyphs)
                                    *primitive-options*)))
    (with-drawing-options (m :text-style text-style)
      (let* ((actual (if (or start end) (subseq (string text) (or start 0) end) text))
             (actual (if (and (not do-tabs) (stringp actual))
                         (substitute #\Space #\Tab actual)
                         actual))
             (layout (or do-tabs (not (eq align-x :left)) (not (eq align-y :baseline))))
             (dx (and towards-x (- towards-x x)))
             (dy (and towards-y (- towards-y y))))
        (labels ((emit (s u v) (call-next-method m s u v :color (drawing-color m color)))
                 (vertical-offset (baseline height)
                   (ecase align-y
                     (:baseline 0) (:top baseline)
                     (:center (- baseline (/ height 2))) (:bottom (- baseline height))))
                 (draw (u v)
                   (if do-tabs
                       (let* ((string (string actual)) (from 0) (offset 0)
                              (tab (* 8 (nth-value 2 (text-size m " ")))))
                         (loop for at = (position #\Tab string :start from) do
                           (let ((run (subseq string from at)))
                             (unless (zerop (length run))
                               (emit run (+ u offset) v)
                               (incf offset (nth-value 2 (text-size m run)))))
                           (unless at (return))
                           (when (plusp tab) (setf offset (* tab (1+ (floor offset tab)))))
                           (setf from (1+ at))))
                       (emit actual u v))))
          (if (and dx dy (not (= dx dy 0)))
              (multiple-value-bind (width height last-x last-y baseline)
                  (text-size m actual :do-tabs do-tabs)
                (declare (ignore last-x last-y))
                (let* ((distance (sqrt (+ (* dx dx) (* dy dy))))
                       (offset (ecase align-x
                                 (:left 0) (:center (/ (- distance width) 2))
                                 (:right (- distance width))))
                       (reverse (and (not transform-glyphs) (minusp dx)))
                       (origin-offset (+ offset (if reverse width 0)))
                       (angle (atan dy dx)))
                  (with-drawing-options
                      (m :transform (compose-transforms
                                     (make-translation-transform (+ x (* origin-offset dx (/ 1 distance)))
                                                                (+ y (* origin-offset dy (/ 1 distance))))
                                     (make-rotation-transform (if reverse (+ angle pi) angle))))
                    (draw 0 (vertical-offset baseline height)))))
              (progn
                (when layout
                  (multiple-value-bind (width height last-x last-y baseline)
                      (text-size m actual :do-tabs do-tabs)
                    (declare (ignore last-x last-y))
                    (decf x (ecase align-x (:left 0) (:center (/ width 2)) (:right width)))
                    (incf y (vertical-offset baseline height))))
                (draw x y))))))))

(defun draw-text* (drawable text point &rest options &key towards-point &allow-other-keys)
  (let ((options (copy-list options)))
    (remf options :towards-point)
    (when towards-point
      (setf (getf options :towards-x) (point-x towards-point)
            (getf options :towards-y) (point-y towards-point)))
    (apply #'draw-text drawable text (point-x point) (point-y point) options)))

(defgeneric draw-clipped-text (medium text x y clip &key color)
  (:documentation "Backend hook for text partially intersecting a rectangular clip."))
(defmethod draw-clipped-text ((m medium) text x y clip &key color)
  (declare (ignore text x y clip color))
  (error "~S does not implement partial text clipping." m))

;; Shared with the figure and pixmap protocols. Acquire the sheet's medium
;; exactly once per operation, including for permanent and shared media.
(defmacro define-sheet-graphics-method (name arguments &optional options)
  (let ((sheet (gensym "SHEET")) (medium (gensym "MEDIUM")) (keys (gensym "OPTIONS")))
    `(defmethod ,name ((,sheet sheet) ,@arguments ,@(when options `(&rest ,keys &key &allow-other-keys)))
       (with-sheet-medium (,medium ,sheet)
         ,(if options `(apply #',name ,medium ,@arguments ,keys)
              `(,name ,medium ,@arguments))))))

(export '(draw-point draw-point* draw-points draw-points* draw-arrow draw-arrow*
          draw-rectangles draw-rectangles* draw-rounded-rectangle draw-rounded-rectangle*
          draw-regular-polygon draw-regular-polygon* draw-triangle draw-triangle*
          draw-ellipse draw-ellipse* draw-circle draw-circle* draw-oval draw-oval*
          draw-image draw-image* draw-text* draw-bezier-curve draw-bezier-curve*
          set-pixel set-pixel* set-pixels set-pixels*))

(defgeneric draw-point (drawable x y &key color))
(defgeneric draw-points (drawable coordinates &key color))
(defgeneric draw-arrow (drawable x1 y1 x2 y2 &key from-head to-head head-length head-width))
(defgeneric draw-rectangles (drawable coordinates &key filled))
(defgeneric draw-rounded-rectangle (drawable left top right bottom &key filled radius))
(defgeneric draw-ellipse (drawable cx cy ax ay bx by &key start-angle end-angle filled))
(defgeneric draw-bezier-curve (drawable coordinates &key filled))
(defgeneric draw-image (drawable image x y))
(defgeneric set-pixel (drawable color x y))
(defgeneric set-pixels (drawable color coordinates))

(define-sheet-graphics-method draw-point (x y) t)
(define-sheet-graphics-method draw-points (coordinates) t)
(define-sheet-graphics-method draw-line (x1 y1 x2 y2) t)
(define-sheet-graphics-method draw-arrow (x1 y1 x2 y2) t)
;; DRAW-LINES predates the keyword-bearing figure protocol.
(defmethod draw-lines ((sheet sheet) coordinates &rest options)
  (with-sheet-medium (medium sheet) (apply #'draw-lines medium coordinates options)))
(define-sheet-graphics-method draw-rectangle (left top right bottom) t)
(define-sheet-graphics-method draw-rectangles (coordinates) t)
(define-sheet-graphics-method draw-rounded-rectangle (left top right bottom) t)
(define-sheet-graphics-method draw-polygon (coordinates) t)
(define-sheet-graphics-method draw-ellipse (cx cy ax ay bx by) t)
(define-sheet-graphics-method draw-bezier-curve (coordinates) t)
(define-sheet-graphics-method draw-image (image x y))
(define-sheet-graphics-method draw-text (text x y) t)
(define-sheet-graphics-method set-pixel (color x y))
(define-sheet-graphics-method set-pixels (color coordinates))

(defun map-coordinate-groups (function coordinates stride)
  (let ((coords (coerce coordinates 'vector)))
    (unless (zerop (mod (length coords) stride))
      (error "Expected coordinates in groups of ~D, got ~D." stride (length coords)))
    (loop for i below (length coords) by stride do
      (apply function (loop for j from i below (+ i stride) collect (aref coords j))))))

(defmethod draw-point ((m medium) x y &rest options &key &allow-other-keys)
  (apply #'draw-rectangle m x y (1+ x) (1+ y) :filled t options))

(defmethod draw-points ((m medium) coordinates &rest options &key &allow-other-keys)
  (map-coordinate-groups (lambda (x y) (apply #'draw-point m x y options)) coordinates 2))

(defmethod draw-rectangles ((m medium) coordinates &rest options &key (filled t) &allow-other-keys)
  (map-coordinate-groups (lambda (l u r b) (apply #'draw-rectangle m l u r b :filled filled options))
                         coordinates 4))

(defmethod set-pixel ((m medium) color x y)
  (draw-rectangle m x y (1+ x) (1+ y) :color color :filled t))

(defmethod set-pixels ((m medium) color coordinates)
  (map-coordinate-groups (lambda (x y) (set-pixel m color x y)) coordinates 2))

(defun draw-point* (drawable point &rest options)
  (apply #'draw-point drawable (point-x point) (point-y point) options))
(defun draw-points* (drawable points &rest options)
  (apply #'draw-points drawable (spread-point-sequence points) options))
(defun draw-rectangles* (drawable points &rest options)
  (apply #'draw-rectangles drawable (spread-point-sequence points) options))
(defun set-pixel* (drawable color point)
  (set-pixel drawable color (point-x point) (point-y point)))
(defun set-pixels* (drawable color points)
  (set-pixels drawable color (spread-point-sequence points)))

(defmethod draw-arrow ((m medium) x1 y1 x2 y2 &rest options
                       &key from-head (to-head t) head-length head-width &allow-other-keys)
  (let* ((dx (- x2 x1)) (dy (- y2 y1)) (length (sqrt (+ (* dx dx) (* dy dy))))
         (options (copy-list options)))
    (unless (zerop length)
      (unless head-width
        (setf head-width (if head-length (truncate head-length 2)
                             (* 5 (max 1 (pen-width (getf options :pen (medium-pen m))))))))
      (unless head-length (setf head-length (* 2 head-width)))
      (dolist (key '(:from-head :to-head :head-width :head-length)) (remf options key))
      (let ((ldx (* dx (/ head-length length))) (ldy (* dy (/ head-length length)))
            (bdx (* dy (/ head-width (* 2 length)))) (bdy (* dx (/ head-width (* 2 length)))))
        (flet ((head (x y bx by)
                 (apply #'draw-polygon m (vector x y (+ bx bdx) (- by bdy) (- bx bdx) (+ by bdy))
                        :closed t :filled t options)))
          (when from-head
            (head x1 y1 (+ x1 ldx) (+ y1 ldy))
            (incf x1 ldx) (incf y1 ldy))
          (when to-head
            (head x2 y2 (- x2 ldx) (- y2 ldy))
            (decf x2 ldx) (decf y2 ldy))
          (apply #'draw-line m x1 y1 x2 y2 options))))))

(defun draw-arrow* (drawable p1 p2 &rest options)
  (apply #'draw-arrow drawable (point-x p1) (point-y p1) (point-x p2) (point-y p2) options))

(defun draw-regular-polygon (drawable x1 y1 x2 y2 nsides &rest options
                             &key (handedness :left) (closed t) (filled t) &allow-other-keys)
  (check-type nsides (integer 3 *))
  (let ((coords (make-array (* 2 (+ nsides (if closed 1 0)))))
        (turn (make-rotation-transform (* (/ (* 2 pi) nsides) (ecase handedness (:left 1) (:right -1)))))
        (dx (- x2 x1)) (dy (- y2 y1)) (x x2) (y y2)
        (options (copy-list options)))
    (setf (aref coords 0) x1 (aref coords 1) y1 (aref coords 2) x2 (aref coords 3) y2)
    (loop for i from 4 below (* 2 nsides) by 2 do
      (multiple-value-setq (dx dy) (transform-distance turn dx dy))
      (setf (aref coords i) (incf x dx) (aref coords (1+ i)) (incf y dy)))
    (when closed (setf (aref coords (* 2 nsides)) x1 (aref coords (1+ (* 2 nsides))) y1))
    (remf options :handedness)
    (apply #'draw-polygon drawable coords :closed closed :filled filled options)))

(defun draw-regular-polygon* (drawable p1 p2 nsides &rest options)
  (apply #'draw-regular-polygon drawable (point-x p1) (point-y p1)
         (point-x p2) (point-y p2) nsides options))

(defun draw-triangle (drawable x1 y1 x2 y2 x3 y3 &rest options &key (filled t) &allow-other-keys)
  (apply #'draw-polygon drawable (vector x1 y1 x2 y2 x3 y3) :closed t :filled filled options))
(defun draw-triangle* (drawable p1 p2 p3 &rest options)
  (apply #'draw-triangle drawable (point-x p1) (point-y p1) (point-x p2) (point-y p2)
         (point-x p3) (point-y p3) options))

(defun figure-arc-sweep (start end)
  (let ((span (mod (- end start) (* 2 pi)))) (if (zerop span) (* 2 pi) span)))

(defun map-figure-arc (emit cx cy ax ay bx by start span &key (include-end t))
  (let* ((scale (+ (abs ax) (abs ay) (abs bx) (abs by)))
         (steps (max 4 (ceiling (* span (sqrt scale))))))
    (dotimes (i (+ steps (if include-end 1 0)))
      (let* ((angle (+ start (* span (/ i steps)))) (co (cos angle)) (si (sin angle)))
        (funcall emit (+ cx (* ax co) (* bx si)) (+ cy (* ay co) (* by si)))))))

(defmethod draw-ellipse ((m medium) cx cy ax ay bx by &rest options
                         &key start-angle end-angle (filled t) &allow-other-keys)
  (let* ((start (or start-angle 0)) (span (figure-arc-sweep start (or end-angle (* 2 pi))))
         (full (= span (* 2 pi))) (coords (make-array 0 :adjustable t :fill-pointer 0))
         (options (copy-list options)))
    (remf options :start-angle) (remf options :end-angle)
    (flet ((emit (x y) (vector-push-extend x coords) (vector-push-extend y coords)))
      (when (and filled (not full)) (emit cx cy))
      (map-figure-arc #'emit cx cy ax ay bx by start span :include-end (not full)))
    (apply #'draw-polygon m coords :closed (or filled full) :filled filled options)))

(defun draw-ellipse* (drawable center ax ay bx by &rest options)
  (apply #'draw-ellipse drawable (point-x center) (point-y center) ax ay bx by options))
(defun draw-circle (drawable cx cy radius &rest options)
  (apply #'draw-ellipse drawable cx cy radius 0 0 radius options))
(defun draw-circle* (drawable center radius &rest options)
  (apply #'draw-ellipse* drawable center radius 0 0 radius options))

(defun draw-oval (drawable cx cy rx ry &rest options &key (filled t) &allow-other-keys)
  (cond ((or (= rx ry) (zerop rx) (zerop ry))
         (apply #'draw-circle drawable cx cy (max rx ry) :filled filled options))
        (t
         ;; One contour avoids seams and repeated blending where the caps meet
         ;; the straight sides. The unequal radii describe a stadium, not an ellipse.
         (let* ((r (min rx ry)) (dx (- rx r)) (dy (- ry r))
                (angle (if (> rx ry) (- (/ pi 2)) 0))
                (coords (make-array 0 :adjustable t :fill-pointer 0)))
           (flet ((emit (x y) (vector-push-extend x coords) (vector-push-extend y coords)))
             (map-figure-arc #'emit (+ cx dx) (+ cy dy) r 0 0 r angle pi)
             (map-figure-arc #'emit (- cx dx) (- cy dy) r 0 0 r (+ angle pi) pi))
           (apply #'draw-polygon drawable coords :closed t :filled filled options)))))

(defun draw-oval* (drawable center rx ry &rest options)
  (apply #'draw-oval drawable (point-x center) (point-y center) rx ry options))

(defmethod draw-rounded-rectangle ((m medium) left top right bottom &rest options
                                   &key (filled t) radius &allow-other-keys)
  (let* ((radius (min (or radius (max (truncate (min (- right left) (- bottom top)) 3) 2))
                      (/ (- right left) 2) (/ (- bottom top) 2)))
         (options (copy-list options)))
    (remf options :radius)
    (if (<= radius 0)
        (apply #'draw-rectangle m left top right bottom :filled filled options)
        (let ((coords (make-array 0 :adjustable t :fill-pointer 0)) (quarter (/ pi 2)))
          (flet ((emit (x y) (vector-push-extend x coords) (vector-push-extend y coords)))
            (loop for (x y) in (list (list (- right radius) (+ top radius))
                                    (list (- right radius) (- bottom radius))
                                    (list (+ left radius) (- bottom radius))
                                    (list (+ left radius) (+ top radius)))
                  for turn from -1 do
                    (map-figure-arc #'emit x y radius 0 0 radius (* turn quarter) quarter)))
          (apply #'draw-polygon m coords :closed t :filled filled options)))))

(defun draw-rounded-rectangle* (drawable p1 p2 &rest options)
  (apply #'draw-rounded-rectangle drawable (point-x p1) (point-y p1) (point-x p2) (point-y p2) options))

(defmethod draw-image ((m medium) (image image) x y)
  (with-drawing-options (m :brush image)
    (draw-rectangle m x y (+ x (image-width image)) (+ y (image-height image)) :filled t)))

(defun draw-image* (drawable image point)
  (draw-image drawable image (point-x point) (point-y point)))

(defun render-bezier-curve (emit x0 y0 x1 y1 x2 y2 x3 y3 distance)
  (labels ((distance-squared (x y)
             (let* ((dx (- x3 x0)) (dy (- y3 y0)) (len (+ (* dx dx) (* dy dy)))
                    (px (- x x0)) (py (- y y0))
                    (u (if (zerop len) 0 (/ (+ (* px dx) (* py dy)) len))))
               (+ (expt (- px (* u dx)) 2) (expt (- py (* u dy)) 2))))
           (half (a b) (/ (+ a b) 2)))
    (when (or (>= (distance-squared x1 y1) distance) (>= (distance-squared x2 y2) distance))
      (let* ((a (half x0 x1)) (b (half y0 y1)) (c (half x1 x2)) (d (half y1 y2))
             (e (half x2 x3)) (f (half y2 y3)) (g (half a c)) (h (half b d))
             (i (half c e)) (j (half d f)) (x (half g i)) (y (half h j)))
        (render-bezier-curve emit x0 y0 a b g h x y distance)
        (funcall emit x y)
        (render-bezier-curve emit x y i j e f x3 y3 distance)))))

(defmethod draw-bezier-curve ((m medium) coordinates &rest options &key (filled t) &allow-other-keys)
  (let* ((input (coerce coordinates 'vector)) (n (length input))
         (coords (make-array 0 :adjustable t :fill-pointer 0)))
    (unless (and (>= n 8) (= (mod n 6) 2)) (error "Expected one or more cubic Bézier segments."))
    (flet ((emit (x y) (vector-push-extend x coords) (vector-push-extend y coords)))
      (emit (aref input 0) (aref input 1))
      (loop for i below (- n 2) by 6 do
        (apply #'render-bezier-curve #'emit
               (append (loop for j from i below (+ i 8) collect (aref input j)) '(1)))
        (emit (aref input (+ i 6)) (aref input (+ i 7)))))
    (apply #'draw-polygon m coords :closed nil :filled filled options)))

(defun draw-bezier-curve* (drawable points &rest options)
  (apply #'draw-bezier-curve drawable (spread-point-sequence points) options))
