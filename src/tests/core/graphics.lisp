;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-graphics-tests)

;/ Graphic classes

(defun test-<pixmap> ()
  ;---*** Fill this in...
  (values))

(defun test-<pixmap-medium> ()
  ;---*** Fill this in...
  (values))


(defclass test-pixmap (pixmap)
  ((width :initarg :width :reader image-width)
   (height :initarg :height :reader image-height)))

(defmethod do-make-pixmap
    ((port test-port) (medium test-medium) width height)
  (make-instance 'test-pixmap :width width :height height))


;/ Graphic modelling

(defmethod record-operation
    ((medium test-medium) type &rest args)
  (vector-push-extend (apply #'list type args) (graphic-operations medium))
  (values))


(defmethod draw-point
    ((medium test-medium) x y &rest options &key color &allow-other-keys)
  (declare (ignore options color))
  (record-operation medium :point x y)
  nil)

(defmethod draw-points
    ((medium test-medium) coord-seq &rest options &key color &allow-other-keys)
  (declare (ignore options color))
  (record-operation medium :points coord-seq)
  nil)

(defmethod draw-line
    ((medium test-medium) x1 y1 x2 y2 &key color line-width dashes)
  (declare (ignore color line-width dashes))
  (record-operation medium :line x1 y1 x2 y2)
  nil)

(defmethod draw-lines
    ((medium test-medium) coord-seq &rest options)
  (declare (ignore options))
  (record-operation medium :lines coord-seq)
  nil)

(defmethod draw-rectangle
    ((medium test-medium) left top right bottom &key color (filled t))
  (declare (ignore color))
  (record-operation medium :rectangle left top right bottom filled)
  nil)

(defmethod draw-rectangles
    ((medium test-medium) coord-seq &rest options &key (filled t) &allow-other-keys)
  (declare (ignore options))
  (record-operation medium :rectangles coord-seq filled)
  nil)

(defmethod draw-rounded-rectangle
    ((medium test-medium) left top right bottom
     &rest options &key (filled t) radius &allow-other-keys)
  (declare (ignore options))
  (record-operation medium :rectangle left top right bottom filled radius)
  nil)

(defmethod draw-polygon
    ((medium test-medium) coord-seq &rest options
     &key (closed t) (filled t) &allow-other-keys)
  (declare (ignore options))
  (record-operation medium :polygon coord-seq closed filled)
  nil)

(defmethod draw-ellipse
    ((medium test-medium) center-x center-y radius-1-dx
     radius-1-dy radius-2-dx radius-2-dy
     &rest options &key start-angle end-angle (filled t) &allow-other-keys)
  (declare (ignore options))
  (record-operation medium :ellipse center-x center-y
                    radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                    (or start-angle 0.0) (or end-angle (* 2 pi)) filled)
  nil)

(defmethod draw-pixmap
    ((medium test-medium) (pixmap pixmap) (x real) (y real)
     &key (function +boole-1+))
  (declare (ignore function))
  (record-operation medium :pixmap pixmap x y)
  nil)

(defmethod draw-text
    ((medium test-medium) (string string) x y
     &rest options &key color &allow-other-keys)
  (declare (ignore options color))
  (record-operation medium :text string x y)
  nil)

(defmethod draw-text
    ((medium test-medium) (character character) x y
     &rest options &key color &allow-other-keys)
  (declare (ignore options color))
  (record-operation medium :character character x y)
  nil)


(defmethod start-path ((medium test-medium))
  (record-operation medium :start-path))

(defmethod end-path ((medium test-medium))
  (record-operation medium :end-path))

(defmethod abort-path ((medium test-medium))
  (record-operation medium :abort-path))

(defmethod close-path ((medium test-medium))
  (record-operation medium :close-path))

(defmethod stroke-path ((medium test-medium) &key filled)
  (declare (ignore filled))
  (record-operation medium :stroke-path))

(defmethod fill-path ((medium test-medium))
  (record-operation medium :fill-path))

(defmethod clip-from-path
    ((medium test-medium) &key (function +boole-and+))
  (declare (ignore function))
  (record-operation medium :clip-from-path))

(defmethod save-clipping-region ((medium test-medium))
  (record-operation medium :save-clipping-region))

(defmethod restore-clipping-region ((medium test-medium))
  (record-operation medium :restore-clipping-region))

(defmethod move-to ((medium test-medium) x y)
  (record-operation medium :move-to x y))

(defmethod line-to ((medium test-medium) x y)
  (record-operation medium :line-to x y))

(defmethod arc-to
    ((medium test-medium) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle)
  (declare (ignore start-angle end-angle))
  (record-operation medium :arc-to center-x center-y
                    radius-1-dx radius-1-dy radius-2-dx radius-2-dy))

(defmethod curve-to
    ((medium test-medium) x1 y1 x2 y2 x3 y3)
  (record-operation medium :curve-to x1 y1 x2 y2 x3 y3))


;/ Graphic tests

(defun make-graphics-test-sheet ()
  (let ((sheet (make-instance 'drawing-pane :port (find-test-port))))
    (setf (sheet-medium sheet) (make-medium (find-test-port) sheet))
    sheet))

(defmethod check-operation
    (name (medium test-medium) type &rest args)
  (let ((operations (graphic-operations medium)))
    (check-equal (concatenate 'string name " caused correct number of operations")
                 (length operations) 1)
    (check-equal name
                 (and (> (length operations) 0) (aref operations 0))
                 (apply #'list type args))))

(defmethod check-operations-happened (name (medium test-medium))
  (check-true name (> (length (graphic-operations medium)) 0)))

(defmethod check-ellipse-operation
    (name (medium test-medium) type &rest args)
  (let* ((operations (graphic-operations medium))
         (operation (aref operations 0)))
    (check-equal name
                 (normalize-ellipse-operation operation)
                 (normalize-ellipse-operation (apply #'list type args)))))

(defun normalize-ellipse-angle (angle)
  (let ((new-angle (mod angle pi)))
    (floor (* new-angle 10000))))

(defun normalize-ellipse-operation (operation)
  (when (equal (elt operation 0) :ellipse)
    (setf (elt operation 7) (normalize-ellipse-angle (elt operation 7)))
    (setf (elt operation 8) (normalize-ellipse-angle (elt operation 8))))
  operation)

(defun test-draw-rectangle (&key filled)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name (if filled "Draw Filled Rectangle" "Draw Rectangle")))
        (draw-rectangle* medium (make-point 100 100) (make-point 200 200)
                         :filled filled)
        (check-operation name medium :rectangle 100 100 200 200 filled)
        (clear-graphic-operations medium)
        (draw-rectangle medium 100 100 200 200 :filled filled)
        (check-operation (concatenate 'string "Split " name) medium
                         :rectangle 100 100 200 200 filled)
        medium))))

(defun test-draw-rectangles (&key filled)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name (if filled "Draw Filled Rectangles" "Draw Rectangles"))
            (points (vector (make-point 100 150) (make-point 200 250)
                            (make-point 300 350) (make-point 400 450))))
        (draw-rectangles* medium points :filled filled)
        (check-operation name medium :rectangles
                         (vector 100 150 200 250 300 350 400 450) filled)
        (clear-graphic-operations medium)
        (let ((coordinates (vector 100 150 200 250 300 350 400 450)))
          (draw-rectangles medium coordinates :filled filled)
          (check-operation (concatenate 'string "Split " name) medium
                           :rectangles coordinates filled))))))

(defun test-polygons (&key filled closed)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name "Polygon"))
        (when filled (setf name (concatenate 'string "Filled " name)))
        (when closed (setf name (concatenate 'string "Closed " name)))
        (draw-polygon* medium
                       (vector (make-point 100 100)
                               (make-point 200 200)
                               (make-point 100 300))
                       :closed closed :filled filled)
        (check-operation name medium :polygon
                         (vector 100 100 200 200 100 300) closed filled)
        (clear-graphic-operations medium)
        (draw-polygon medium (vector 100 100 200 200 100 300)
                      :closed closed :filled filled)
        (check-operation (concatenate 'string "Split " name) medium :polygon
                         (vector 100 100 200 200 100 300) closed filled)
        medium))))

(defun test-ellipses (&key filled start-angle end-angle)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name "Ellipse"))
        (when filled (setf name (concatenate 'string "Filled " name)))
        (when start-angle (setf name (concatenate 'string name " [start]")))
        (when end-angle (setf name (concatenate 'string name " [end]")))
        (draw-ellipse* medium (make-point 100 100) 100 150 200 250
                       :start-angle start-angle :end-angle end-angle :filled filled)
        (check-ellipse-operation name medium :ellipse 100 100 100 150 200 250
                                 (or start-angle 0.0) (or end-angle (* 2 pi)) filled)
        (clear-graphic-operations medium)
        (draw-ellipse medium 100 100 100 150 200 250
                      :start-angle start-angle :end-angle end-angle :filled filled)
        (check-ellipse-operation (concatenate 'string "Split " name) medium
                                 :ellipse 100 100 100 150 200 250
                                 (or start-angle 0.0) (or end-angle (* 2 pi)) filled)
        medium))))

(defun test-circles (&key filled start-angle end-angle)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name "Circle"))
        (when filled (setf name (concatenate 'string "Filled " name)))
        (when start-angle (setf name (concatenate 'string name " [start]")))
        (when end-angle (setf name (concatenate 'string name " [end]")))
        (draw-circle* medium (make-point 50 100) 150
                      :start-angle start-angle :end-angle end-angle :filled filled)
        (check-ellipse-operation name medium :ellipse 50 100 150 0 0 150
                                 (or start-angle 0.0) (or end-angle (* 2 pi)) filled)
        (clear-graphic-operations medium)
        (draw-circle medium 50 100 150
                     :start-angle start-angle :end-angle end-angle :filled filled)
        (check-ellipse-operation (concatenate 'string "Split " name) medium
                                 :ellipse 50 100 150 0 0 150
                                 (or start-angle 0.0) (or end-angle (* 2 pi)) filled)
        medium))))

(defun test-ovals (&key filled start-angle end-angle)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name "Ellipse"))
        (when filled (setf name (concatenate 'string "Filled " name)))
        (when start-angle (setf name (concatenate 'string name " [start]")))
        (when end-angle (setf name (concatenate 'string name " [end]")))
        (draw-oval* medium (make-point 200 200) 100 150
                    :start-angle start-angle :end-angle end-angle :filled filled)
        (check-operations-happened name medium)
        (clear-graphic-operations medium)
        (draw-oval medium 200 200 100 150
                   :start-angle start-angle :end-angle end-angle :filled filled)
        (check-operations-happened (concatenate 'string "Split " name) medium)
        medium))))

(defun test-text-drawing (string-or-char)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name (if (stringp string-or-char) "Text" "Character"))
            (type (if (stringp string-or-char) :text :character)))
        (draw-text* medium string-or-char (make-point 100 100))
        (check-operation name medium type string-or-char 100 100)
        (clear-graphic-operations medium)
        (draw-text medium string-or-char 100 100)
        (check-operation (concatenate 'string "Split " name) medium type
                         string-or-char 100 100)
        medium))))

(defun test-pixmaps ()
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name "Pixmap")
            (pixmap (make-pixmap medium 100 100)))
        (draw-pixmap* medium pixmap (make-point 100 100))
        (check-operation name medium :pixmap pixmap 100 100)
        (clear-graphic-operations medium)
        (draw-pixmap medium pixmap 100 100)
        (check-operation (concatenate 'string "Split " name) medium
                         :pixmap pixmap 100 100)
        medium))))

(defun test-arrow-drawing (name &rest args)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (apply #'draw-arrow* medium (make-point 100 150) (make-point 200 250) args)
      (check-operations-happened name medium)
      (clear-graphic-operations medium)
      (apply #'draw-arrow medium 100 150 200 250 args)
      (check-operations-happened (concatenate 'string "Split " name) medium)
      medium)))

(defun test-triangle-drawing (name &rest args)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (apply #'draw-triangle* medium
             (make-point 100 150) (make-point 200 250) (make-point 300 350) args)
      (check-operations-happened name medium)
      (clear-graphic-operations medium)
      (apply #'draw-triangle medium 100 150 200 250 300 350 args)
      (check-operations-happened (concatenate 'string "Split " name) medium)
      medium)))

(defun test-bezier-curves (name &rest args)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (apply #'draw-bezier-curve* medium
             (vector (make-point 100 150) (make-point 200 250)
                     (make-point 300 350) (make-point 400 450)) args)
      (check-operations-happened name medium)
      (clear-graphic-operations medium)
      (apply #'draw-bezier-curve medium
             (vector 100 150 200 250 300 350 400 450) args)
      (check-operations-happened (concatenate 'string "Split " name) medium)
      medium)))

(defun test-draw-regular-polygon (name edges &rest args)
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (apply #'draw-regular-polygon* medium
             (make-point 100 150) (make-point 200 250) edges args)
      (check-operations-happened name medium)
      (clear-graphic-operations medium)
      (apply #'draw-regular-polygon medium 100 150 200 250 edges args)
      (check-operations-happened (concatenate 'string "Split " name) medium)
      medium)))

(defun test-draw-lines ()
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name "Draw Lines"))
        (draw-lines* medium
                     (vector (make-point 100 150) (make-point 200 250)
                             (make-point 300 350) (make-point 400 450)))
        (check-operation name medium :lines
                         (vector 100 150 200 250 300 350 400 450))
        (clear-graphic-operations medium)
        (draw-lines medium (vector 100 150 200 250 300 350 400 450))
        (check-operation (concatenate 'string "Split " name) medium :lines
                         (vector 100 150 200 250 300 350 400 450))
        medium))))

(defun test-draw-points ()
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (let ((name "Draw Points"))
        (draw-points* medium
                      (vector (make-point 100 150) (make-point 200 250)
                              (make-point 300 350) (make-point 400 450)))
        (check-operation name medium :points
                         (vector 100 150 200 250 300 350 400 450))
        (clear-graphic-operations medium)
        (draw-points medium (vector 100 150 200 250 300 350 400 450))
        (check-operation (concatenate 'string "Split " name) medium :points
                         (vector 100 150 200 250 300 350 400 450))
        medium))))

(defun simple-graphics-test ()
  (let ((sheet (make-graphics-test-sheet)))
    (with-sheet-medium (medium sheet)
      (draw-point* medium (make-point 100 100))
      (check-operation "Draw Point" medium :point 100 100)
      (clear-graphic-operations medium)
      (draw-point medium 100 100)
      (check-operation "Split Draw Point" medium :point 100 100)
      (clear-graphic-operations medium)
      (draw-line* medium (make-point 100 100) (make-point 200 200))
      (check-operation "Draw Line" medium :line 100 100 200 200)
      (clear-graphic-operations medium)
      (draw-line medium 100 100 200 200)
      (check-operation "Split Draw Line" medium :line 100 100 200 200)
      (clear-graphic-operations medium))))

;; Upstream :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
(defun arrow-drawing-test ()
  (test-arrow-drawing "Draw Arrow")
  (test-arrow-drawing "Draw Reverse Arrow" :from-head t :to-head nil)
  (test-arrow-drawing "Draw Bi-directional Arrow" :from-head t :to-head t)
  (test-arrow-drawing "Draw Long Arrow" :head-length 50)
  (test-arrow-drawing "Draw Wide Arrow" :head-width 50))

(defun bezier-curve-drawing-test ()
  (test-bezier-curves "Draw Bezier Curve")
  (test-bezier-curves "Draw Filled Bezier Curve" :filled t))

(defun circle-drawing-test ()
  (test-circles)
  (test-circles :filled t)
  (test-circles :start-angle 0.0)
  (test-circles :end-angle pi)
  (test-circles :start-angle 0.0 :end-angle pi))

(defun ellipse-drawing-test ()
  (test-ellipses)
  (test-ellipses :filled t)
  (test-ellipses :start-angle 0.0)
  (test-ellipses :end-angle pi)
  (test-ellipses :start-angle 0.0 :end-angle pi))

(defun line-drawing-test ()
  (test-draw-lines))

(defun oval-drawing-test ()
  (test-ovals)
  (test-ovals :filled t)
  (test-ovals :start-angle 0.0)
  (test-ovals :end-angle pi)
  (test-ovals :start-angle 0.0 :end-angle pi))

(defun pixmap-drawing-test ()
  (test-pixmaps))

(defun points-drawing-test ()
  (test-draw-points))

(defun polygon-drawing-test ()
  (test-polygons)
  (test-polygons :filled t)
  (test-polygons :closed t)
  (test-polygons :closed t :filled t))

(defun rectangle-drawing-test ()
  (test-draw-rectangle)
  (test-draw-rectangle :filled t)
  (test-draw-rectangles)
  (test-draw-rectangles :filled t))

(defun regular-polygon-drawing-test ()
  (test-draw-regular-polygon "Regular Pentagon" 5)
  (test-draw-regular-polygon "Regular Hexagon" 6)
  (test-draw-regular-polygon "Right-handed Regular Hexagon" 6 :handedness :right))

(defun text-drawing-test ()
  (test-text-drawing "Hello")
  (test-text-drawing #\A))

(defun triangle-drawing-test ()
  (test-triangle-drawing "Draw Triangle" :filled nil)
  (test-triangle-drawing "Draw Filled Triangle" :filled t))


;/ Define the graphics test suite

(defun duim-graphics-suite ()
  (simple-graphics-test)
  (arrow-drawing-test)
  (bezier-curve-drawing-test)
  (circle-drawing-test)
  (ellipse-drawing-test)
  (line-drawing-test)
  (oval-drawing-test)
  (pixmap-drawing-test)
  (points-drawing-test)
  (polygon-drawing-test)
  (rectangle-drawing-test)
  (regular-polygon-drawing-test)
  (text-drawing-test)
  (triangle-drawing-test)
  t)

(defun run-graphics-tests ()
  (duim-graphics-suite)
  t)
