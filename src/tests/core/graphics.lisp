;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Graphic classes

(define-test test-<pixmap>
  ;---*** Fill this in...
)

(define-test test-<pixmap-medium>
  ;---*** Fill this in...
)



;/ Graphic modelling

(defmethod record-operation
    ((medium <test-medium>) type &rest args) (declare (dylan-results))
  (add! (graphic-operations medium) (apply list type args)))


(defmethod draw-point
    ((medium <test-medium>) x y) (declare (dylan-results record))
  (record-operation medium :|point| x y)
  nil)

(defmethod draw-points
    ((medium <test-medium>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (record-operation medium :|points| coord-seq)
  nil)

(defmethod draw-line
    ((medium <test-medium>) x1 y1 x2 y2) (declare (dylan-results record))
  (record-operation medium :|line| x1 y1 x2 y2)
  nil)

(defmethod draw-lines
    ((medium <test-medium>) (coord-seq <coordinate-sequence>)) (declare (dylan-results record))
  (record-operation medium :|lines| coord-seq)
  nil)

(defmethod draw-rectangle
    ((medium <test-medium>) left top right bottom
     &key (filled? t)) (declare (dylan-results record))
  (record-operation medium :|rectangle| left top right bottom filled?)
  nil)

(defmethod draw-rectangles
    ((medium <test-medium>) (coord-seq <coordinate-sequence>)
     &key (filled? t)) (declare (dylan-results record))
  (record-operation medium :|rectangles| coord-seq filled?)
  nil)

(defmethod draw-rounded-rectangle
    ((medium <test-medium>) left top right bottom
     &key (filled? t) radius) (declare (dylan-results record))
  (record-operation
    medium :|rectangle| left top right bottom filled? radius)
  nil)

(defmethod draw-polygon
    ((medium <test-medium>) (coord-seq <coordinate-sequence>)
     &key (closed? t) (filled? t)) (declare (dylan-results record))
  (record-operation medium :|polygon| coord-seq closed? filled?)
  nil)

(defmethod draw-ellipse
    ((medium <test-medium>) center-x center-y radius-1-dx
     radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle (filled? t)) (declare (dylan-results record))
  (record-operation medium :|ellipse| center-x center-y
                   radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                   (or start-angle 0.0) (or end-angle $2pi) filled?)
  nil)

(defmethod draw-pixmap
    ((medium <test-medium>) (pixmap <pixmap>) (x <real>) (y <real>)
     &key (function $boole-1)) (declare (dylan-results record))
  (ignore function)
  (record-operation medium :|pixmap| pixmap x y)
  nil)

(defmethod draw-text
    ((medium <test-medium>) (string <string>) x y
     &key start :end _end (align-x :|left|) (align-y :|baseline|) do-tabs?
          towards-x towards-y transform-glyphs?) (declare (dylan-results record))
  (record-operation medium :|text| string x y)
  nil)

(defmethod draw-text
    ((medium <test-medium>) (character <character>) x y
     &key start :end _end (align-x :|left|) (align-y :|baseline|) do-tabs?
          towards-x towards-y transform-glyphs?) (declare (dylan-results record))
  (record-operation medium :|character| character x y)
  nil)


(defmethod start-path ((medium <test-medium>)) (declare (dylan-results record))
  (record-operation medium :|start-path|))

(defmethod end-path ((medium <test-medium>)) (declare (dylan-results record))
  (record-operation medium :|end-path|))

(defmethod abort-path ((medium <test-medium>)) (declare (dylan-results record))
  (record-operation medium :|abort-path|))

(defmethod close-path ((medium <test-medium>)) (declare (dylan-results record))
  (record-operation medium :|close-path|))

(defmethod stroke-path ((medium <test-medium>) &key filled?) (declare (dylan-results record))
  (ignore filled?)
  (record-operation medium :|stroke-path|))

(defmethod fill-path ((medium <test-medium>)) (declare (dylan-results record))
  (record-operation medium :|fill-path|))

(defmethod clip-from-path
    ((medium <test-medium>) &key (function $boole-and)) (declare (dylan-results record))
  (record-operation medium :|clip-from-path|))

(defmethod save-clipping-region ((medium <test-medium>)) (declare (dylan-results record))
  (record-operation medium :|save-clipping-region|))

(defmethod restore-clipping-region ((medium <test-medium>)) (declare (dylan-results record))
  (record-operation medium :|restore-clipping-region|))

(defmethod move-to ((medium <test-medium>) x y) (declare (dylan-results record))
  (record-operation medium :|move-to| x y))

(defmethod line-to ((medium <test-medium>) x y) (declare (dylan-results record))
  (record-operation medium :|line-to| x y))

(defmethod arc-to
    ((medium <test-medium>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle) (declare (dylan-results record))
  (record-operation medium :|arc-to| center-x center-y
                   radius-1-dx radius-1-dy radius-2-dx radius-2-dy))

(defmethod curve-to
    ((medium <test-medium>) x1 y1 x2 y2 x3 y3) (declare (dylan-results record))
  (record-operation medium :|curve-to| x1 y1 x2 y2 x3 y3))


;/ Graphic tests

(defmethod make-graphics-test-sheet ()
  (let ((sheet (make-test-pane <drawing-pane>))))
  (let ((frame (make-test-frame <test-frame> :layout sheet))))
  sheet)

(defmethod check-operation
    (name (medium <test-medium>) type &rest args)
  (let ((operations (graphic-operations medium))))
  (check (concatenate name " caused correct number of operations")
        = (size operations) 1)
  (check name =
        (and (> (size operations) 0) (aref operations 0)) (apply list type args)))

(defmethod check-operations-happened (name medium)
  (check-true name (> (size (graphic-operations medium)) 0)))

(defmethod check-ellipse-operation
    (name (medium <test-medium>) type &rest args)
  (let ((operations (graphic-operations medium))))
  (let ((operation (aref operations 0))))
  (check name =
        (normalize-ellipse-operation operation)
        (normalize-ellipse-operation (apply list type args))))

(defmethod mod (value divisor)
  (multiple-value-bind (integer modulo) (floor/ value divisor))
  (ignore integer)
  modulo)

(defmethod normalize-ellipse-angle (angle)
  (let ((new-angle (mod angle $pi))))
  (floor (* new-angle 10000)))

(defmethod normalize-ellipse-operation (operation)
  (cond ((equal (aref operation 0) :|ellipse|)
    (setf (aref operation 7) (normalize-ellipse-angle (aref operation 7)))
    (setf (aref operation 8) (normalize-ellipse-angle (aref operation 8)))))
  operation)

(defmethod test-draw-rectangle (&key filled?)
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name (dylan-select filled?
          t => "Draw Filled Rectangle"
          nil => "Draw Rectangle"))))
    (draw-rectangle* medium (make-point 100 100) (make-point 200 200)
                    :filled? filled?)
    (check-operation name medium
                    :|rectangle| 100 100 200 200 filled?)
    (clear-graphic-operations medium)
    (draw-rectangle medium 100 100 200 200 :filled? filled?)
    (check-operation (concatenate "Split " name) medium
                    :|rectangle| 100 100 200 200 filled?)
    medium))

(defmethod test-draw-rectangles (&key filled?) (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name (dylan-select filled?
          t => "Draw Filled Rectangles"
          nil => "Draw Rectangles"))))
    (let ((points (vector (make-point 100 150) (make-point 200 250)
               (make-point 300 350) (make-point 400 450)))))
    (draw-rectangles* medium points :filled? filled?)
    (check-operation name medium
                    :|rectangles|
                    (vector 100 150 200 250 300 350 400 450)
                    filled?)
    (clear-graphic-operations medium)
    (let ((coordinates (vector 100 150 200 250 300 350 400 450))))
    (draw-rectangles medium coordinates :filled? filled?)
    (check-operation (concatenate "Split " name) medium
                    :|rectangles|
                    coordinates
                    filled?)))

(defmethod test-polygons (&key filled? closed?) (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name "Polygon")))
    (cond (filled? (setf name (concatenate "Filled " name))))
    (cond (closed? (setf name (concatenate "Closed " name))))
    (draw-polygon* medium
                  (vector (make-point 100 100)
                         (make-point 200 200)
                         (make-point 100 300))
                  :closed? closed?
                  :filled? filled?)
    (check-operation name medium
                    :|polygon| (vector 100 100 200 200 100 300)
                    closed? filled?)
    (clear-graphic-operations medium)
    (draw-polygon medium
                 (vector 100 100
                        200 200
                        100 300)
                 :closed? closed?
                 :filled? filled?)
    (check-operation (concatenate "Split " name) medium
                    :|polygon| (vector 100 100 200 200 100 300)
                    closed? filled?)
    medium))

(defmethod test-ellipses (&key filled? start-angle end-angle) (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name "Ellipse")))
    (cond (filled? (setf name (concatenate "Filled " name))))
    (cond (start-angle (setf name (concatenate name " [start]"))))
    (cond (end-angle (setf name (concatenate name " [end]"))))
    (draw-ellipse* medium
                  (make-point 100 100)
                  100 150 200 250
                  :start-angle start-angle
                  :end-angle end-angle
                  :filled? filled?)
    (check-ellipse-operation name medium
                            :|ellipse| 100 100 100 150 200 250
                            (or start-angle 0.0) (or end-angle $2pi) filled?)
    (clear-graphic-operations medium)
    (draw-ellipse medium
                 100 100
                 100 150 200 250
                 :start-angle start-angle
                 :end-angle end-angle
                 :filled? filled?)
    (check-ellipse-operation (concatenate "Split " name) medium
                            :|ellipse| 100 100 100 150 200 250
                            (or start-angle 0.0) (or end-angle $2pi) filled?)
    medium))

(defmethod test-circles (&key filled? start-angle end-angle) (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name "Circle")))
    (cond (filled? (setf name (concatenate "Filled " name))))
    (cond (start-angle (setf name (concatenate name " [start]"))))
    (cond (end-angle (setf name (concatenate name " [end]"))))
    (draw-circle* medium
                 (make-point 50 100)
                 150
                 :start-angle start-angle
                 :end-angle end-angle
                 :filled? filled?)
    (check-ellipse-operation name medium
                            :|ellipse| 50 100 150 0 0 150
                            (or start-angle 0.0) (or end-angle $2pi) filled?)
    (clear-graphic-operations medium)
    (draw-circle medium
                50 100 150
                :start-angle start-angle
                :end-angle end-angle
                :filled? filled?)
  (check-ellipse-operation (concatenate "Split " name) medium
                          :|ellipse| 50 100 150 0 0 150
                          (or start-angle 0.0) (or end-angle $2pi) filled?)
  medium))

(defmethod test-ovals (&key filled? start-angle end-angle) (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name "Ellipse")))
  (cond (filled? (setf name (concatenate "Filled " name))))
  (cond (start-angle (setf name (concatenate name " [start]"))))
  (cond (end-angle (setf name (concatenate name " [end]"))))
  (draw-oval* medium
             (make-point 200 200)
             100 150
             :start-angle start-angle
             :end-angle end-angle
             :filled? filled?)
    (check-operations-happened name medium)
    (clear-graphic-operations medium)
    (draw-oval medium
              200 200
              100 150
              :start-angle start-angle
              :end-angle end-angle
              :filled? filled?)
    (check-operations-happened (concatenate "Split " name) medium)
    medium))

(defmethod test-text-drawing
    ((string-or-char (type-union <string> <character>))) (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name (cond ((instance? string-or-char <string>)
          "Text")
        (t
          "Character")))))
    (let ((type (cond ((instance? string-or-char <string>)
          :|text|)
        (t
          :|character|)))))
    (draw-text* medium string-or-char (make-point 100 100))
    (check-operation name medium type string-or-char 100 100)
    (clear-graphic-operations medium)
    (draw-text medium string-or-char 100 100)
    (check-operation (concatenate "Split " name) medium type
                    string-or-char 100 100)
    medium))

(defmethod test-pixmaps () (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name "Pixmap")))
    (let ((pixmap (make-pixmap medium 100 100))))
    (draw-pixmap* medium pixmap (make-point 100 100))
    (check-operation name medium :|pixmap| pixmap 100 100)
    (clear-graphic-operations medium)
    (draw-pixmap medium pixmap 100 100)
    (check-operation (concatenate "Split " name) medium
                    :|pixmap| pixmap 100 100)
    medium))

(defmethod test-arrow-drawing (name &rest args) (declare (dylan-results))
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (apply draw-arrow* medium
          (make-point 100 150) (make-point 200 250)
          args)
    (check-operations-happened name medium)
    (clear-graphic-operations medium)
    (apply draw-arrow medium 100 150 200 250 args)
    (check-operations-happened (concatenate "Split " name) medium)
    medium))

(defmethod test-triangle-drawing (name &rest args)
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (apply draw-triangle* medium
          (make-point 100 150) (make-point 200 250) (make-point 300 350)
          args)
    (check-operations-happened name medium)
    (clear-graphic-operations medium)
    (apply draw-triangle medium 100 150 200 250 300 350 args)
    (check-operations-happened (concatenate "Split " name) medium)
    medium))

(defmethod test-bezier-curves (name &rest args)
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (apply draw-bezier-curve* medium
          (vector (make-point 100 150) (make-point 200 250)
                 (make-point 300 350) (make-point 400 450))
          args)
    (check-operations-happened name medium)
    (apply draw-bezier-curve medium
          (vector 100 150 200 250 300 350 400 450)
          args)
    (check-operations-happened (concatenate "Split " name) medium)
    medium))

(defmethod test-draw-regular-polygon (name edges &rest args)
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (apply draw-regular-polygon* medium
          (make-point 100 150) (make-point 200 250)
          edges
          args)
    (check-operations-happened name medium)
    (apply draw-regular-polygon medium
          100 150 200 250 edges
          args)
    (check-operations-happened (concatenate "Split " name) medium)
    medium))

(defmethod test-draw-lines ()
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name "Draw Lines")))
    (draw-lines* medium
                (vector (make-point 100 150) (make-point 200 250)
                       (make-point 300 350) (make-point 400 450)))
    (check-operation name medium :|lines|
                    (vector 100 150 200 250 300 350 400 450))
    (clear-graphic-operations medium)
    (draw-lines medium
               (vector 100 150 200 250 300 350 400 450))
    (check-operation (concatenate "Split " name) medium :|lines|
                    (vector 100 150 200 250 300 350 400 450))
    medium))

(defmethod test-draw-points ()
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (let ((name "Draw Points")))
    (draw-points* medium
                 (vector (make-point 100 150) (make-point 200 250)
                        (make-point 300 350) (make-point 400 450)))
    (check-operation name medium :|points|
                    (vector 100 150 200 250 300 350 400 450))
    (clear-graphic-operations medium)
    (draw-points medium
                (vector 100 150 200 250 300 350 400 450))
    (check-operation (concatenate "Split " name) medium :|points|
                    (vector 100 150 200 250 300 350 400 450))
    medium))

(define-test simple-graphics-test
  (let ((sheet (make-graphics-test-sheet))))
  (with-sheet-medium (equal medium sheet)
    (draw-point* medium (make-point 100 100))
    (check-operation "Draw Point" medium :|point| 100 100)
    (clear-graphic-operations medium)
    (draw-point medium 100 100)
    (check-operation "Split Draw Point" medium :|point| 100 100)
    (clear-graphic-operations medium)
    (draw-line* medium (make-point 100 100) (make-point 200 200))
    (check-operation "Draw Line" medium :|line| 100 100 200 200)
    (clear-graphic-operations medium)
    (draw-line medium 100 100 200 200)
    (check-operation "Split Draw Line" medium :|line| 100 100 200 200)
    (clear-graphic-operations medium)))

(define-test arrow-drawing-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-arrow-drawing "Draw Arrow")
  (test-arrow-drawing "Draw Reverse Arrow"
                     :from-head? t :to-head? nil)
  (test-arrow-drawing "Draw Bi-directional Arrow"
                     :from-head? t :to-head? t)
  (test-arrow-drawing "Draw Long Arrow" :head-length 50)
  (test-arrow-drawing "Draw Wide Arrow" :head-width 50))

(define-test bezier-curve-drawing-test
  (test-bezier-curves "Draw Bezier Curve")
  (test-bezier-curves "Draw Filled Bezier Curve" :filled? t))

(define-test circle-drawing-test
  (test-circles)
  (test-circles :filled? t)
  (test-circles :start-angle 0.0)
  (test-circles :end-angle $pi)
  (test-circles :start-angle 0.0 :end-angle $pi))

(define-test ellipse-drawing-test
  (test-ellipses)
  (test-ellipses :filled? t)
  (test-ellipses :start-angle 0.0)
  (test-ellipses :end-angle $pi)
  (test-ellipses :start-angle 0.0 :end-angle $pi))

(define-test line-drawing-test
  (test-draw-lines))

(define-test oval-drawing-test
  (test-ovals)
  (test-ovals :filled? t)
  (test-ovals :start-angle 0.0)
  (test-ovals :end-angle $pi)
  (test-ovals :start-angle 0.0 :end-angle $pi))

(define-test pixmap-drawing-test
  (test-pixmaps))

(define-test points-drawing-test
  (test-draw-points))

(define-test polygon-drawing-test
  (test-polygons)
  (test-polygons :filled? t)
  (test-polygons :closed? t)
  (test-polygons :closed? t :filled? t))

(define-test rectangle-drawing-test
  (test-draw-rectangle)
  (test-draw-rectangle :filled? t)
  (test-draw-rectangles)
  (test-draw-rectangles :filled? t))

(define-test regular-polygon-drawing-test
  (test-draw-regular-polygon "Regular Pentagon" 5)
  (test-draw-regular-polygon "Regular Hexagon" 6)
  (test-draw-regular-polygon "Right-handed Regular Hexagon" 6
                            :handedness :|right|))

(define-test text-drawing-test
  (test-text-drawing "Hello")
  (test-text-drawing #\A))

(define-test triangle-drawing-test
  (test-triangle-drawing "Draw Triangle" :filled? nil)
  (test-triangle-drawing "Draw Filled Triangle" :filled? t))


;/ Define the graphics test suite

(define-suite duim-graphics-suite
  test simple-graphics-test
  test arrow-drawing-test
  test bezier-curve-drawing-test
  test circle-drawing-test
  test ellipse-drawing-test
  test line-drawing-test
  test oval-drawing-test
  test pixmap-drawing-test
  test points-drawing-test
  test polygon-drawing-test
  test rectangle-drawing-test
  test regular-polygon-drawing-test
  test text-drawing-test
  test triangle-drawing-test)
