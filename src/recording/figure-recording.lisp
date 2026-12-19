;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(graphics-record graphics-record-p record-kind record-arguments record-style
          point-record points-record line-record lines-record rectangle-record rectangles-record
          polygon-record ellipse-record text-record aligned-text-record oriented-text-record
          bezier-curve-record image-record pixmap-record outline-line-with-hexagon
          text-bounding-box))

;/ Figure graphics output recording

; The base class for graphical displayed output records
; NB: we overload 'medium-state-pen' to indicate whether a figure is filled or not
;; The CL call snapshot stores :FILLED directly, not in the pen.
(defclass graphics-record (basic-leaf-record)
  ((kind :initarg :kind :reader record-kind)
   (arguments :initarg :arguments :initform nil :reader %record-arguments)
   (style :initarg :style :initform nil :reader record-style)
   (drawing-transform :initarg :drawing-transform :initform +identity-transform+
                      :reader record-transform)))

(defun graphics-record-p (object) (typep object 'graphics-record))

(defun copy-drawing-arguments (args)
  (mapcar (lambda (arg) (if (typep arg 'sequence) (copy-seq arg) arg)) args))

(defun record-arguments (record)
  (copy-drawing-arguments (%record-arguments record)))

(defun recording-target-medium (target)
  (etypecase target
    (recording-medium target)
    (output-recording-mixin (sheet-medium target))))

(defun option-value (arguments key default)
  (let ((tail (member key arguments)))
    (if tail (second tail) default)))

(defun transformed-coordinate-sequence (transform coordinates)
  (transform-coordinate-sequence transform coordinates :copy t))

(defun graphic-bounds (medium kind arguments drawing-transform)
  (flet ((stroke-width () (pen-width (if medium (medium-pen medium) +solid-pen+)))
         (box (left top right bottom)
           (multiple-value-call #'make-bounding-box
             (coordinate-sequence-box
              (transformed-coordinate-sequence drawing-transform
                                               (vector left top right top right bottom left bottom))))))
    (ecase kind
      (:point
       (destructuring-bind (x y &rest options) arguments
         (declare (ignore options))
         (let ((width (stroke-width)))
           (box x y (+ x width) (+ y width)))))
      ((:points :lines :rectangles :polygon :bezier-curve)
       (let* ((coordinates (first arguments))
              (filled (option-value (rest arguments) :filled
                                    (option-value (rest arguments) :filled? nil)))
              (width (if (or filled (eq kind :points)) 0 (stroke-width)))
              (transformed (transformed-coordinate-sequence drawing-transform coordinates)))
         (multiple-value-call #'make-bounding-box
           (coordinate-sequence-box transformed :thickness width))))
      ((:line :arrow)
       (destructuring-bind (x1 y1 x2 y2 &rest options) arguments
         (let* ((width (option-value options :line-width (stroke-width)))
                (margin (if (eq kind :arrow)
                            (max (/ width 2) (or (getf options :head-length)
                                                 (* 2 (or (getf options :head-width)
                                                          (* 5 (max 1 width))))))
                            (/ width 2))))
           (box (- (min x1 x2) margin) (- (min y1 y2) margin)
                (+ (max x1 x2) margin) (+ (max y1 y2) margin)))))
      (:rectangle
       (destructuring-bind (x1 y1 x2 y2 &rest options) arguments
         (let* ((filled (option-value options :filled (option-value options :filled? t)))
                (width (if filled 0 (stroke-width))))
           (box (- (min x1 x2) width) (- (min y1 y2) width)
                (+ (max x1 x2) width) (+ (max y1 y2) width)))))
      (:ellipse
       (destructuring-bind (cx cy ax ay bx by &rest options) arguments
         (multiple-value-bind (cx cy) (transform-position drawing-transform cx cy)
           (multiple-value-bind (ax ay) (transform-distance drawing-transform ax ay)
             (multiple-value-bind (bx by) (transform-distance drawing-transform bx by)
               (let ((width (if (option-value options :filled
                                               (option-value options :filled? t))
                                0 (stroke-width))))
                 (multiple-value-call #'make-bounding-box
                   (elliptical-arc-box cx cy ax ay bx by
                                       :start-angle (option-value options :start-angle nil)
                                       :end-angle (option-value options :end-angle nil)
                                       :thickness width))))))))
      (:text
       (destructuring-bind (text x y &rest options) arguments
         (if (or (null medium)
                 (and (typep medium 'recording-medium) (not (recording-metrics medium))))
             ;; An unmeasured text record still replays on a medium with fonts.
             (box x y x y)
             (multiple-value-bind (left top right bottom)
                 (text-bounding-box medium text x y
                                    :text-style (or (medium-text-style medium)
                                                    (medium-merged-text-style medium))
                                    :align-x (option-value options :align-x :left)
                                    :align-y (option-value options :align-y :baseline)
                                    :do-tabs (option-value options :do-tabs nil)
                                    :towards-x (option-value options :towards-x nil)
                                    :towards-y (option-value options :towards-y nil)
                                    :transform-glyphs (option-value options :transform-glyphs nil))
               (box left top right bottom)))))
      ((:image :pixmap)
       (destructuring-bind (image x y &rest options) arguments
         (declare (ignore options))
         (box x y (+ x (image-width image)) (+ y (image-height image))))))))

(defun record-drawing (target class kind &rest args)
  (when (sheet-recording-p target)
    (let* ((medium (recording-target-medium target))
           (state (if medium (sheet-medium-state target) (make-instance 'record-state)))
           (transform (if medium (medium-transform medium) +identity-transform+))
           ;; Per-line pen overrides are part of the replay state as well as
           ;; the legacy :LINE-WIDTH/:DASHES argument snapshot.
           (pen (option-value args :pen (and state (medium-state-pen state))))
           (state (if (and pen state (not (eq pen (medium-state-pen state))))
                      (make-instance 'record-state
                                     :brush (medium-state-brush state) :pen pen
                                     :text-style (medium-state-text-style state)
                                     :clipping-region (medium-state-clipping-region state))
                      state))
           (record (make-instance
                    class :kind kind :arguments (copy-drawing-arguments args)
                    :style (and medium (medium-text-style medium))
                    :drawing-transform transform :medium-state state
                    :region (graphic-bounds medium kind args transform))))
      (add-output-record target record)
      record)))


;/ 'draw-point'

(defclass point-record (graphics-record) ())

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-point ((m recording-medium) x y &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'point-record :point x y options))

(defmethod draw-point ((sheet output-recording-mixin) x y &rest options &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'point-record :point x y options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record point-record) x y)
  (destructuring-bind (px py &rest options) (%record-arguments record)
    (declare (ignore options))
    (let ((width (pen-width (medium-state-pen (record-medium-state record)))))
      (ltrb-contains-position-p px py (+ px width) (+ py width) x y))))


;/ 'draw-points'

(defclass points-record (graphics-record) ())

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-points ((m recording-medium) coordinates &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'points-record :points coordinates options))

;---*** until 'coordinate-sequence-box' is fixed
(defmethod draw-points ((sheet output-recording-mixin) coordinates &rest options
                        &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'points-record :points coordinates options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record points-record) x y)
  (let ((thickness (pen-width (medium-state-pen (record-medium-state record)))))
    (loop for (px py) on (coerce (first (%record-arguments record)) 'list) by #'cddr
          thereis (ltrb-contains-position-p (- px thickness) (- py thickness) px py x y))))

(defmethod highlight-output-record ((record points-record) sheet state)
  (declare (ignore state))
  (let ((medium (sheet-medium sheet))
        (thickness (pen-width (medium-state-pen (record-medium-state record))))
        (transform (compose-transforms (sheet-device-transform record)
                                       (record-transform record))))
    (when medium
      #| ---*** brush: $xor-brush, |#
      (with-drawing-options (medium :pen +highlighting-pen+)
        (loop for (px py) on (coerce (first (%record-arguments record)) 'list) by #'cddr do
          (multiple-value-bind (px py) (transform-position transform px py)
            (draw-rectangle medium (- px thickness) (- py thickness) px py :filled nil))))))
  record)


;/ 'draw-line'

(defclass line-record (graphics-record) ())

; Apply the medium transform at replay as well as at recording time.  The
; original arguments remain intact for compatibility and inspection.
(defmethod draw-line ((m recording-medium) x1 y1 x2 y2 &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'line-record :line x1 y1 x2 y2 options))

;; The original used this coordinate conversion. RECORD-DRAWING now saves the
;; drawing transform with the argument snapshot.
; Apply the medium transform to user-supplied coordinates
; Compute the bounding box in the sheet's coordinate system
; The convention is that we stroke paths on the outside,
; where "outside" is biased to the left and top
; Get the position of the parent record
; Now compute the region and transform for this record, making
; them be 0-based to get the most efficient representation, with
; the bounding box coordinates relative to the parent record
; Create the record with all user-supplied coordinates relative
; to the bounding box
(defmethod draw-line ((sheet output-recording-mixin) x1 y1 x2 y2 &rest options
                      &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'line-record :line x1 y1 x2 y2 options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defun line-hit-p (x y x1 y1 x2 y2 width)
  (let* ((dx (- x2 x1)) (dy (- y2 y1)) (length2 (+ (* dx dx) (* dy dy)))
         (fraction (if (zerop length2) 0
                       (min 1 (max 0 (/ (+ (* dx (- x x1)) (* dy (- y y1))) length2))))))
    (<= (+ (expt (- x x1 (* dx fraction)) 2) (expt (- y y1 (* dy fraction)) 2))
        (expt (/ (max 1 width) 2) 2))))

(defmethod refined-position-test ((record line-record) x y)
  (destructuring-bind (x1 y1 x2 y2 &rest options) (%record-arguments record)
    (line-hit-p x y x1 y1 x2 y2
                (option-value options :line-width
                              (pen-width (medium-state-pen (record-medium-state record)))))))

(defmethod highlight-output-record ((record line-record) sheet state)
  (declare (ignore state))
  (let ((medium (sheet-medium sheet))
        (transform (compose-transforms (sheet-device-transform record)
                                       (record-transform record))))
    (when medium
      (destructuring-bind (x1 y1 x2 y2 &rest options) (%record-arguments record)
        (multiple-value-bind (x1 y1) (transform-position transform x1 y1)
          (multiple-value-bind (x2 y2) (transform-position transform x2 y2)
            (outline-line-with-hexagon
             medium x1 y1 x2 y2
             :thickness (option-value options :line-width
                                      (pen-width (medium-state-pen
                                                  (record-medium-state record))))))))))
  record)

(defmethod outline-line-with-hexagon (drawable x1 y1 x2 y2 &key (thickness 1))
  (let ((distance (+ (round thickness 2) 1)))
    (multiple-value-bind (coords)
        (if (eq (minusp (- x2 x1)) (minusp (- y2 y1)))
            (vector (- x1 distance) (- y1 distance)
                    (- x1 distance) (+ y1 distance)
                    (- x2 distance) (+ y2 distance)
                    (+ x2 distance) (+ y2 distance)
                    (+ x2 distance) (- y2 distance)
                    (+ x1 distance) (- y1 distance))
            (progn
              ; Make line go down and to the right
              (when (> y2 y1)
                (rotatef x1 x2) (rotatef y1 y2))
              (vector (- x1 distance) (+ y1 distance)
                      (- x1 distance) (- y1 distance)
                      (- x2 distance) (- y2 distance)
                      (+ x2 distance) (- y2 distance)
                      (+ x2 distance) (+ y2 distance)
                      (+ x1 distance) (+ y1 distance))))
      #| ---*** brush: $xor-brush, |#
      (with-drawing-options (drawable :pen +highlighting-pen+)
        (draw-polygon drawable coords :closed t :filled nil))))
  (values))

; Group all the bits of the arrow together
(defmethod draw-arrow ((m recording-medium) x1 y1 x2 y2 &rest options
                       &key &allow-other-keys)
  (declare (ignore x1 y1 x2 y2 options))
  (if (sheet-recording-p m)
      (do-with-new-output-record
       m (lambda (record) (declare (ignore record)) (call-next-method))
       :record-class 'sequence-record)
      (call-next-method)))

(defmethod draw-arrow ((sheet output-recording-mixin) x1 y1 x2 y2 &rest options
                       &key &allow-other-keys)
  (declare (ignore x1 y1 x2 y2 options))
  (if (sheet-recording-p sheet)
      (do-with-new-output-record
       sheet (lambda (record) (declare (ignore record)) (call-next-method))
       :record-class 'sequence-record)
      (call-next-method)))


;/ 'draw-lines'

(defclass lines-record (graphics-record) ())

(defmethod draw-lines ((m recording-medium) coordinates &rest options)
  (apply #'record-drawing m 'lines-record :lines coordinates options))

;; The same coordinate conversion applied to batches of lines:
; Apply the medium transform to user-supplied coordinates
;---*** until 'coordinate-sequence-box' is fixed
; Compute the bounding box in the sheet's coordinate system
; The convention is that we stroke paths on the outside,
; where "outside" is biased to the left and top
; Get the position of the parent record
; Now compute the region and transform for this record, making
; them be 0-based to get the most efficient representation, with
; the bounding box coordinates relative to the parent record
; Make all user-supplied coordinates relative to bounding box
(defmethod draw-lines ((sheet output-recording-mixin) coordinates &rest options)
  (let ((record (apply #'record-drawing sheet 'lines-record :lines coordinates options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record lines-record) x y)
  (let ((thickness (pen-width (medium-state-pen (record-medium-state record))))
        (coordinates (coerce (first (%record-arguments record)) 'vector)))
    (loop for i below (length coordinates) by 4
          thereis (line-hit-p x y (aref coordinates i) (aref coordinates (+ i 1))
                              (aref coordinates (+ i 2)) (aref coordinates (+ i 3)) thickness))))

(defmethod highlight-output-record ((record lines-record) sheet state)
  (declare (ignore state))
  (let ((medium (sheet-medium sheet))
        (thickness (pen-width (medium-state-pen (record-medium-state record))))
        (coordinates (coerce (first (%record-arguments record)) 'vector))
        (transform (compose-transforms (sheet-device-transform record)
                                       (record-transform record))))
    (when medium
      #| ---*** brush: $xor-brush, |#
      (with-drawing-options (medium :pen +highlighting-pen+)
        (loop for i below (length coordinates) by 4 do
          (multiple-value-bind (x1 y1)
              (transform-position transform (aref coordinates i) (aref coordinates (+ i 1)))
            (multiple-value-bind (x2 y2)
                (transform-position transform (aref coordinates (+ i 2)) (aref coordinates (+ i 3)))
              (outline-line-with-hexagon medium x1 y1 x2 y2 :thickness thickness)))))))
  record)


;/ 'draw-rectangle'

(defclass rectangle-record (graphics-record) ())

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-rectangle ((m recording-medium) left top right bottom &rest options
                           &key &allow-other-keys)
  (apply #'record-drawing m 'rectangle-record :rectangle left top right bottom options))

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-rectangle ((sheet output-recording-mixin) left top right bottom &rest options
                           &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'rectangle-record :rectangle
                       left top right bottom options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record rectangle-record) x y)
  (destructuring-bind (left top right bottom &rest options) (%record-arguments record)
    (let ((filled (option-value options :filled (option-value options :filled? t))))
      (if filled
          (ltrb-contains-position-p (min left right) (min top bottom)
                                    (max left right) (max top bottom) x y)
          (let ((thickness (pen-width (medium-state-pen (record-medium-state record)))))
            (and (ltrb-contains-position-p (- (min left right) thickness)
                                           (- (min top bottom) thickness)
                                           (+ (max left right) thickness)
                                           (+ (max top bottom) thickness) x y)
                 (not (ltrb-contains-position-p (+ (min left right) thickness)
                                                (+ (min top bottom) thickness)
                                                (- (max left right) thickness)
                                                (- (max top bottom) thickness) x y))))))))

(defmethod highlight-output-record ((record rectangle-record) sheet state)
  (declare (ignore state))
  (let ((medium (sheet-medium sheet))
        (transform (compose-transforms (sheet-device-transform record)
                                       (record-transform record))))
    (when medium
      (destructuring-bind (x1 y1 x2 y2 &rest options) (%record-arguments record)
        (let ((thickness (if (option-value options :filled (option-value options :filled? t))
                             0 (pen-width (medium-state-pen (record-medium-state record))))))
          (multiple-value-bind (x1 y1) (transform-position transform x1 y1)
            (multiple-value-bind (x2 y2) (transform-position transform x2 y2)
              #| ---*** brush: $xor-brush, |#
              (with-drawing-options (medium :pen +highlighting-pen+)
                (draw-rectangle medium (- x1 thickness 1) (- y1 thickness 1)
                                (+ x2 thickness 1) (+ y2 thickness 1) :filled nil))))))))
  record)


;/ 'draw-rectangles'

(defclass rectangles-record (graphics-record) ())

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-rectangles ((m recording-medium) coordinates &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'rectangles-record :rectangles coordinates options))

;---*** until 'coordinate-sequence-box' is fixed
(defmethod draw-rectangles ((sheet output-recording-mixin) coordinates &rest options
                            &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'rectangles-record :rectangles coordinates options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record rectangles-record) x y)
  (let* ((arguments (%record-arguments record))
         (coordinates (coerce (first arguments) 'vector))
         (options (rest arguments))
         (filled (option-value options :filled (option-value options :filled? t)))
         (thickness (pen-width (medium-state-pen (record-medium-state record)))))
    (loop for i below (length coordinates) by 4
          for left = (aref coordinates i) for top = (aref coordinates (+ i 1))
          for right = (aref coordinates (+ i 2)) for bottom = (aref coordinates (+ i 3))
          thereis (if filled
                      (ltrb-contains-position-p left top right bottom x y)
                      (and (ltrb-contains-position-p (- left thickness) (- top thickness)
                                                     (+ right thickness) (+ bottom thickness) x y)
                           (not (ltrb-contains-position-p (+ left thickness) (+ top thickness)
                                                          (- right thickness) (- bottom thickness)
                                                          x y)))))))


;; Multiple rectangles use the generic bounding outline.
#| ---*** brush: $xor-brush, |#

;/ 'draw-polygon'

(defclass polygon-record (graphics-record) ())

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-polygon ((m recording-medium) coordinates &rest options
                         &key &allow-other-keys)
  (apply #'record-drawing m 'polygon-record :polygon coordinates options))

;---*** until 'coordinate-sequence-box' is fixed
(defmethod draw-polygon ((sheet output-recording-mixin) coordinates &rest options
                         &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'polygon-record :polygon coordinates options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record polygon-record) x y)
  (let* ((arguments (%record-arguments record))
         (coordinates (coerce (first arguments) 'vector))
         (options (rest arguments))
         (filled (option-value options :filled (option-value options :filled? t)))
         (closed (option-value options :closed (option-value options :closed? t))))
    (if filled
        (position-inside-polygon-p x y coordinates :closed closed)
        (let ((thickness (pen-width (medium-state-pen (record-medium-state record))))
              (n (length coordinates)))
          (loop for i from 0 below (- n 2) by 2
                thereis (line-hit-p x y (aref coordinates i) (aref coordinates (+ i 1))
                                    (aref coordinates (+ i 2)) (aref coordinates (+ i 3)) thickness)
                finally (return (and closed
                                     (line-hit-p x y (aref coordinates (- n 2))
                                                 (aref coordinates (- n 1))
                                                 (aref coordinates 0) (aref coordinates 1)
                                                 thickness))))))))

;--- This needs a proper highlighting function


;/ 'draw-ellipse'

(defclass ellipse-record (graphics-record) ())

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-ellipse ((m recording-medium) center-x center-y
                         radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                         &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'ellipse-record :ellipse center-x center-y
         radius-1-dx radius-1-dy radius-2-dx radius-2-dy options))

(defmethod draw-ellipse ((sheet output-recording-mixin) center-x center-y
                         radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                         &rest options &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'ellipse-record :ellipse center-x center-y
                       radius-1-dx radius-1-dy radius-2-dx radius-2-dy options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record ellipse-record) x y)
  (destructuring-bind (cx cy ax ay bx by &rest options) (%record-arguments record)
    (if (option-value options :filled (option-value options :filled? t))
        (position-inside-ellipse-p (- x cx) (- y cy) ax ay bx by)
        (position-on-thick-ellipse-p
         (- x cx) (- y cy) ax ay bx by
         :thickness (pen-width (medium-state-pen (record-medium-state record)))))))

(defmethod highlight-output-record ((record ellipse-record) sheet state)
  (declare (ignore state))
  (let ((medium (sheet-medium sheet)))
    (when medium
      (destructuring-bind (cx cy ax ay bx by &rest options) (%record-arguments record)
        (let* ((delta (+ 2 (if (option-value options :filled (option-value options :filled? t))
                               0 (pen-width (medium-state-pen (record-medium-state record))))))
               (radius-1 (sqrt (+ (* ax ax) (* ay ay))))
               (radius-2 (sqrt (+ (* bx bx) (* by by))))
               (r1dx (if (zerop radius-1) ax (+ ax (round (* delta ax) radius-1))))
               (r1dy (if (zerop radius-1) ay (+ ay (round (* delta ay) radius-1))))
               (r2dx (if (zerop radius-2) bx (+ bx (round (* delta bx) radius-2))))
               (r2dy (if (zerop radius-2) by (+ by (round (* delta by) radius-2))))
               (transform (compose-transforms (sheet-device-transform record)
                                              (record-transform record))))
          (multiple-value-bind (cx cy) (transform-position transform cx cy)
            (multiple-value-bind (r1dx r1dy) (transform-distance transform r1dx r1dy)
              (multiple-value-bind (r2dx r2dy) (transform-distance transform r2dx r2dy)
                #| ---*** brush: $xor-brush, |#
                (with-drawing-options (medium :pen +highlighting-pen+)
                  (draw-ellipse medium cx cy r1dx r1dy r2dx r2dy
                                :start-angle (option-value options :start-angle nil)
                                :end-angle (option-value options :end-angle nil)
                                :filled nil)))))))))
  record)

; Group all the bits of the oval together
;; DRAW-OVAL in the graphics layer uses the same ELLIPSE-RECORD.


;/ 'draw-text'

(defclass text-record (graphics-record) ())
(defclass aligned-text-record (text-record) ())
; Baseline runs from (X,Y) to (TOWARDS-X, TOWARDS-Y)
(defclass oriented-text-record (aligned-text-record) ())

; The medium's DRAW-TEXT around method has already applied substrings, tabs,
; alignment and glyph orientation when these primary methods are entered.
(defmethod draw-text ((m recording-medium) text x y &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'text-record :text
         (if (stringp text) (copy-seq text) (string text)) x y options))

; Copy iff it's a substring, otherwise ensure it's a string
(defmethod draw-text ((sheet output-recording-mixin) text x y &rest options &key &allow-other-keys)
  (let* ((aligned (or (option-value options :align-x nil) (option-value options :align-y nil)))
         (oriented (or (option-value options :towards-x nil)
                       (option-value options :towards-y nil)
                       (option-value options :transform-glyphs nil)
                       (option-value options :transform-glyphs? nil)))
         (class (cond (oriented 'oriented-text-record) (aligned 'aligned-text-record) (t 'text-record)))
         (record (apply #'record-drawing sheet class :text
                        (if (stringp text) (copy-seq text) (string text)) x y options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

(defmethod refined-position-test ((record text-record) x y)
  (destructuring-bind (text px py &rest options) (%record-arguments record)
    (let ((medium (and (top-level-sheet record) (sheet-medium (top-level-sheet record)))))
      (when medium
        (multiple-value-bind (width height last-x last-y baseline)
            (text-size medium text :text-style (medium-state-text-style
                                                (record-medium-state record)))
          (declare (ignore last-x last-y))
          (let* ((align-x (option-value options :align-x :left))
                 (align-y (option-value options :align-y :baseline))
                 (left (- px (ecase align-x (:left 0) (:center (floor width 2)) (:right width))))
                 (top (ecase align-y
                        (:baseline (- py baseline)) (:top py)
                        (:center (- py (floor height 2))) (:bottom (- py height)))))
            (ltrb-contains-position-p left top (+ left width) (+ top height) x y)))))))
(defgeneric text-bounding-box
    (medium string x y &key text-style align-x align-y do-tabs do-newlines
                            towards-x towards-y transform-glyphs))

(defmethod text-bounding-box
    ((medium medium) string x y
     &key (text-style (medium-merged-text-style medium))
       (align-x :left) (align-y :baseline) do-tabs do-newlines
       towards-x towards-y transform-glyphs)
  (declare (ignore towards-x towards-y transform-glyphs))
  (multiple-value-bind (width height last-x last-y baseline)
      (text-size medium string :text-style text-style :do-newlines do-newlines :do-tabs do-tabs)
    (declare (ignore last-x last-y))
    (let ((left (ecase align-x
                  (:left x) (:right (- x width)) (:center (- x (floor width 2)))))
          (top (ecase align-y
                 (:baseline (- y baseline)) (:top y)
                 (:bottom (- y height)) (:center (- y (floor height 2))))))
      (multiple-value-call #'fix-box left top (+ left width) (+ top height)))))


;/ 'draw-bezier-curve'

(defclass bezier-curve-record (graphics-record) ())

; See 'draw-lines' for commentary on what exactly is happening here
(defmethod draw-bezier-curve ((m recording-medium) coordinates &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'bezier-curve-record :bezier-curve coordinates options))

;---*** until 'coordinate-sequence-box' is fixed
(defmethod draw-bezier-curve ((sheet output-recording-mixin) coordinates &rest options
                              &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'bezier-curve-record :bezier-curve
                       coordinates options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))

; The graphics protocol tessellates Bézier curves before display.  Selection
; uses the same control-point envelope and thick polygonal approximation.
(defmethod refined-position-test ((record bezier-curve-record) x y)
  (let ((coordinates (coerce (first (%record-arguments record)) 'vector))
        (thickness (pen-width (medium-state-pen (record-medium-state record)))))
    (loop for i from 0 below (- (length coordinates) 2) by 2
          thereis (line-hit-p x y (aref coordinates i) (aref coordinates (+ i 1))
                              (aref coordinates (+ i 2)) (aref coordinates (+ i 3)) thickness))))


;/ 'draw-image'

(defclass image-record (graphics-record) ())

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-image ((m recording-medium) (image image) x y)
  (record-drawing m 'image-record :image image x y))

(defmethod draw-image ((sheet output-recording-mixin) (image image) x y)
  (let ((record (record-drawing sheet 'image-record :image image x y)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))


;/ 'draw-pixmap'

(defclass pixmap-record (graphics-record) ())

; See 'draw-line' for commentary on what exactly is happening here
(defmethod draw-pixmap ((m recording-medium) (pixmap pixmap) x y
                        &rest options &key &allow-other-keys)
  (apply #'record-drawing m 'pixmap-record :pixmap pixmap x y options))

(defmethod draw-pixmap ((sheet output-recording-mixin) (pixmap pixmap) x y
                        &rest options &key &allow-other-keys)
  (let ((record (apply #'record-drawing sheet 'pixmap-record :pixmap pixmap x y options)))
    (when (sheet-drawing-p sheet) (call-next-method))
    record))


;;; Coordinates are transformed before clipping. Widths, dash lengths and fonts
;;; are device units. The clip is a rectangle or a bounding box in target space.
(defun drawing-clip (clip)
  (cond ((or (null clip) (eq clip +everywhere+)) nil)
        ((eq clip +nowhere+) '(0 0 0 0))
        ((typep clip 'rectangle) (multiple-value-list (rectangle-edges clip)))
        ((typep clip 'bounding-box) (multiple-value-list (box-edges clip)))
        (t (error "Expected a rectangular clip, got ~S." clip))))

(defun clip-segment (x y end-x end-y clip emit)
  ;; Intersect the parameter interval [0,1] with both coordinate slabs.
  (if (null clip) (funcall emit x y end-x end-y)
      (destructuring-bind (l u r b) clip
        (let ((lo 0) (hi 1) (dx (- end-x x)) (dy (- end-y y)))
          (flet ((slab (origin delta lower upper)
                   (if (zerop delta) (<= lower origin upper)
                       (let ((a (/ (- lower origin) delta)) (z (/ (- upper origin) delta)))
                         (setf lo (max lo (min a z)) hi (min hi (max a z)))
                         (<= lo hi)))))
            (when (and (slab x dx l r) (slab y dy u b))
              (funcall emit (+ x (* lo dx)) (+ y (* lo dy))
                            (+ x (* hi dx)) (+ y (* hi dy)))))))))

(defun empty-drawing-clip-p (edges)
  (and edges (or (>= (first edges) (third edges)) (>= (second edges) (fourth edges)))))

(defun clipped-region-option (clip)
  (when clip (apply #'make-rectangle clip)))

(defun call-with-replay-clip (medium clip continuation)
  (if clip
      (with-drawing-options (medium :clipping-region (clipped-region-option clip))
        (funcall continuation))
      (funcall continuation)))

(defun visit-graphic (record medium transform clip hit-x hit-y)
  ;; Use exactly the same transform for hit tests and replay.  A non-NIL HIT-X
  ;; selects query mode; the medium is then needed only for text measurement.
  (let ((args (record-arguments record)))
    (labels ((segment (x y xx yy &rest options)
               (multiple-value-bind (a b) (transform-position transform x y)
                 (multiple-value-bind (c d) (transform-position transform xx yy)
                   (clip-segment
                    a b c d clip
                    (lambda (x1 y1 x2 y2)
                      (if hit-x
                          (when (line-hit-p hit-x hit-y x1 y1 x2 y2
                                            (getf options :line-width 1))
                            (return-from visit-graphic record))
                          (apply #'draw-line medium x1 y1 x2 y2 options)))))))
             (rectangle-command (x y xx yy &rest options)
               (let* ((color (option-value options :color (and medium (drawing-ink medium))))
                      (filled (option-value options :filled (option-value options :filled? t)))
                      (aligned (rectilinear-transform-p transform)))
                 (when (and filled (not aligned))
                   (error "Filled rectangles need a rectilinear transform."))
                 (multiple-value-bind (a b) (transform-position transform x y)
                   (multiple-value-bind (c d) (transform-position transform xx yy)
                     (let ((l (min a c)) (u (min b d)) (r (max a c)) (bottom (max b d)))
                       (cond
                         ;; Do not introduce artificial edges along a clip boundary.
                         ((and (not filled)
                               (or hit-x (not aligned)
                                   (and clip (not (apply #'ltrb-contains-ltrb-p
                                                         (append clip (list l u r bottom)))))))
                          (segment x y xx y :color color)
                          (segment xx y xx yy :color color)
                          (segment xx yy x yy :color color)
                          (segment x yy x y :color color))
                         (hit-x
                          (when (and (< l r) (< u bottom)
                                     (ltrb-contains-position-p l u r bottom hit-x hit-y))
                            (return-from visit-graphic record)))
                         (t
                          (when clip
                            (setf l (max l (first clip)) u (max u (second clip))
                                  r (min r (third clip)) bottom (min bottom (fourth clip))))
                          (when (and (< l r) (< u bottom))
                            (draw-rectangle medium l u r bottom :color color :filled filled)))))))))
             (text-command (text x y &rest options)
               (multiple-value-bind (a b) (transform-position transform x y)
                 (with-drawing-options (medium :text-style (record-style record))
                   (when (or clip hit-x)
                     (multiple-value-bind (w h last-x last-y baseline)
                         (text-size medium text :text-style (medium-text-style medium))
                       (declare (ignore last-x last-y))
                       (let ((u (- b baseline)) (r (+ a w)) (bottom (+ (- b baseline) h)))
                         (when hit-x
                           (return-from visit-graphic
                             (and (plusp w) (plusp h)
                                  (ltrb-contains-position-p a u r bottom hit-x hit-y) record)))
                         (when clip
                           (destructuring-bind (cl ct cr cb) clip
                             (unless (and (< a cr) (< cl r) (< u cb) (< ct bottom))
                               (return-from visit-graphic nil))
                             (unless (ltrb-contains-ltrb-p cl ct cr cb a u r bottom)
                               (draw-clipped-text medium text a b (apply #'make-rectangle clip)
                                                  :color (option-value options :color (and medium (drawing-ink medium))))
                               (return-from visit-graphic nil)))))))
                   (draw-text medium text a b :color (option-value options :color (and medium (drawing-ink medium)))))))
             (coordinates-command (kind coordinates &rest options)
               (let ((transformed (transformed-coordinate-sequence transform coordinates)))
                 (ecase kind
                   (:points (apply #'draw-points medium transformed options))
                   (:rectangles (apply #'draw-rectangles medium transformed options))
                   (:polygon (apply #'draw-polygon medium transformed options))
                   (:bezier-curve (apply #'draw-bezier-curve medium transformed options)))))
             (lines-command (coordinates &rest options)
               (let ((coordinates (coerce coordinates 'vector)))
                 (loop for i below (length coordinates) by 4 do
                   (apply #'segment (aref coordinates i) (aref coordinates (+ i 1))
                          (aref coordinates (+ i 2)) (aref coordinates (+ i 3)) options)))))
      (if hit-x
          (multiple-value-bind (x y) (untransform-position transform hit-x hit-y)
            (when (refined-position-test record x y)
              (return-from visit-graphic record)))
          (call-with-replay-clip
           medium clip
           (lambda ()
             (ecase (record-kind record)
               (:line (apply #'segment args))
               (:rectangle (apply #'rectangle-command args))
               (:text (apply #'text-command args))
               (:point
                (destructuring-bind (x y &rest options) args
                  (multiple-value-bind (x y) (transform-position transform x y)
                    (apply #'draw-point medium x y options))))
               ((:points :rectangles :polygon :bezier-curve)
                (apply #'coordinates-command (record-kind record) args))
               (:lines (apply #'lines-command args))
               (:ellipse
                (destructuring-bind (cx cy ax ay bx by &rest options) args
                  (multiple-value-bind (cx cy) (transform-position transform cx cy)
                    (multiple-value-bind (ax ay) (transform-distance transform ax ay)
                      (multiple-value-bind (bx by) (transform-distance transform bx by)
                        (multiple-value-bind (start end)
                            (if (or (option-value options :start-angle nil)
                                    (option-value options :end-angle nil))
                                (transform-angles transform
                                                  (or (option-value options :start-angle nil) 0)
                                                  (or (option-value options :end-angle nil) (* 2 pi)))
                                (values (option-value options :start-angle nil)
                                        (option-value options :end-angle nil)))
                          (let ((options (copy-list options)))
                            (setf (getf options :start-angle) start (getf options :end-angle) end)
                            (apply #'draw-ellipse medium cx cy ax ay bx by options))))))))
               (:arrow
                (destructuring-bind (x1 y1 x2 y2 &rest options) args
                  (multiple-value-bind (x1 y1) (transform-position transform x1 y1)
                    (multiple-value-bind (x2 y2) (transform-position transform x2 y2)
                      (apply #'draw-arrow medium x1 y1 x2 y2 options)))))
               (:image
                (destructuring-bind (image x y) args
                  (multiple-value-bind (x y) (transform-position transform x y)
                    (draw-image medium image x y))))
               (:pixmap
                (destructuring-bind (pixmap x y &rest options) args
                  (multiple-value-bind (x y) (transform-position transform x y)
                    (apply #'draw-pixmap medium pixmap x y options)))))))))
  nil))

(defmethod replay-output-record ((record graphics-record) medium
                                 &key (transform +identity-transform+) clip)
  (let ((edges (drawing-clip clip))
        (transform (compose-transforms (compose-transforms transform (sheet-transform record))
                                       (record-transform record))))
    (unless (empty-drawing-clip-p edges)
      (with-record-medium-state (medium record)
        (visit-graphic record medium transform edges nil nil))))
  record)

(defmethod hit-test-output-record ((record graphics-record) x y
                                   &key (transform +identity-transform+) clip medium)
  (let ((edges (drawing-clip clip))
        (transform (compose-transforms (compose-transforms transform (sheet-transform record))
                                       (record-transform record))))
    (when (or (null edges)
              (and (not (empty-drawing-clip-p edges))
                   (apply #'ltrb-contains-position-p (append edges (list x y)))))
      (let ((metrics (or medium (and (top-level-sheet record)
                                     (sheet-medium (top-level-sheet record))))))
        (visit-graphic record metrics transform edges x y)))))
