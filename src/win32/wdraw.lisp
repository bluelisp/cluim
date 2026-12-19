;;; Module:    win32-duim
;;; Synopsis:  Win32 drawing implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 graphics

(defparameter *rectangle-fudge-factor* 0 (declare (dylan-type *rectangle-fudge-factor* <integer>)))

(defmethod initialize-graphics
    ((_port <win32-port>)) (declare (dylan-results))
  (setf ; For some reason, rectangles on NT are one pixel shorter than on Windows...
  *rectangle-fudge-factor* (cond ((eq (%os-name _port) :|Windows-NT|) 1) (t 0))))

(define-macro with-temporary-gdi-object
  (dylan-brace (with-temporary-gdi-object ? (equal hdc:name ?) object:expression ? body:body))
    => (dylan-brace (progn
           (let ((object ?)) (declare (dylan-type object <hgdiobj>))) object
           (let ((old-object (selectobject ? hdc object))))
           ? body
           (selectobject ? hdc old-object))))

(define-macro with-fill-selected
  (dylan-brace (with-fill-selected ? hdc:name ? filled?:expression ? body:body))
    => (dylan-brace (with-temporary-gdi-object ? (equal hdc (cond ((values ? filled?) $null-hpen) (t $null-hbrush)))
           ? body)))


;/ Figure graphics

(defmethod draw-point
    ((medium <win32-medium>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x y
    (let ((thickness (pen-width (medium-pen medium)))))
    (cond ((< thickness 2)
      (setpixel hdc x y (%brush-color medium)))
    (t
      (let ((thickness/2 (truncate/ thickness 2))))
      (ellipse hdc
              (- x thickness/2) (- y thickness/2)
              (+ x thickness/2) (+ y thickness/2)))))
  nil)

(defmethod draw-points
    ((medium <win32-medium>) (coord-seq <coordinate-sequence>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (let ((thickness (pen-width (medium-pen medium)))))
  (cond ((< thickness 2)
    (do-coordinates
      (lambda (x y)
         (with-device-coordinates transform x y
           (setpixel hdc x y (%brush-color medium))))
       coord-seq))
  (t
    (let ((thickness/2 (truncate/ thickness 2))))
    (do-coordinates
      (lambda (x y)
         (with-device-coordinates transform x y
           (ellipse hdc
                   (- x thickness/2) (- y thickness/2)
                   (+ x thickness/2) (+ y thickness/2))))
       coord-seq)))
  nil)

(defmethod draw-line
    ((medium <win32-medium>) x1 y1 x2 y2) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium :pen (medium-pen medium)))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x1 y1 x2 y2
    (movetoex hdc x1 y1 $null-point)
    (lineto hdc x2 y2))
  nil)

(defmethod draw-lines
    ((medium <win32-medium>) (coord-seq <coordinate-sequence>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium :pen (medium-pen medium)))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (funcall ;---*** Use PolyPolyLine
  do-endpoint-coordinates
    (lambda (x1 y1 x2 y2)
       (with-device-coordinates transform x1 y1 x2 y2
         (movetoex hdc x1 y1 $null-point)
         (lineto hdc x2 y2)))
     coord-seq)
  nil)

(defmethod draw-rectangle
    ((medium <win32-medium>) x1 y1 x2 y2
     &key (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((transform (medium-device-transform medium))))
  (cond ((not (rectilinear-transform? transform))
    (with-stack-vector (equal coords x1) y1 x2 y1 x2 y2 x1 y2
      (draw-polygon medium coords :filled? filled? :closed? t)))
  (t
    (let ((hdc (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type hdc <hdc>)))
    (let ((fudge-factor *rectangle-fudge-factor*)))
    (with-device-coordinates transform x1 y1 x2 y2
      (with-fill-selected hdc filled?
        (rectangle hdc x1 y1 (+ x2 fudge-factor) (+ y2 fudge-factor))))))
  nil)

(defmethod draw-rectangles
    ((medium <win32-medium>) (coord-seq <coordinate-sequence>)
     &key (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((transform (medium-device-transform medium))))
  (cond ((not (rectilinear-transform? transform))
    (draw-transformed-rectangles medium coord-seq :filled? filled?))
  (t
    (let ((hdc (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type hdc <hdc>)))
    (let ((transform (medium-device-transform medium))))
    (let ((fudge-factor *rectangle-fudge-factor*)))
    (with-fill-selected hdc filled?
      (funcall ;---*** Use PolyPolyLine
      do-endpoint-coordinates
        (lambda (x1 y1 x2 y2)
           (with-device-coordinates transform x1 y1 x2 y2
             (rectangle hdc x1 y1 (+ x2 fudge-factor) (+ y2 fudge-factor))))
         coord-seq))))
  nil)

(defmethod draw-transformed-rectangles
    ((medium <win32-medium>) (coord-seq <coordinate-sequence>)
     &rest keys &key (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore filled?)
  (let ((ncoords (size coord-seq))) (declare (dylan-type ncoords <integer>)))
  (assert (zero? (modulo ncoords 4))
         "The coordinate sequence has the wrong number of elements")
  (local (local-method draw-one (x1 y1 x2 y2) (declare (dylan-results))
          (with-stack-vector (equal coords x1) y1 x2 y1 x2 y2 x1 y2
            (apply draw-polygon medium coords :closed? t keys))))
  (dynamic-extent draw-one)
  (without-bounds-checks
    (loop for i :: <integer> = 0 then i + 4 , :until i = ncoords do
      (draw-one (aref coord-seq (+ i 0)) (aref coord-seq (+ i 1))
               (aref coord-seq (+ i 2)) (aref coord-seq (+ i 3)))))
  nil)

(defmethod draw-rounded-rectangle
    ((medium <win32-medium>) x1 y1 x2 y2
     &key (filled? t) radius) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x1 y1 x2 y2
    (unless radius
      (let ((width (- x2 x1))))
      (let ((height (- y2 y1))))
      (setf radius (max (truncate/ (min width height) 3) 2)))
    (with-fill-selected hdc filled?
      (roundrect hdc x1 y1 x2 y2 radius radius)))
  nil)

(defmethod draw-polygon
    ((medium <win32-medium>) (coord-seq <coordinate-sequence>)
     &key (closed? t) (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (let ((ncoords (truncate/ (size coord-seq) 2))) (declare (dylan-type ncoords <integer>)))
  (let ((npoints (cond ((and closed? (not filled?)) (+ ncoords 1)) (t ncoords)))) (declare (dylan-type npoints <integer>)))
  (with-fill-selected hdc filled?
    (with-stack-structure c-points :: <lppoint> :element-count npoints
      (without-bounds-checks
        (let ((i 0)) (declare (dylan-type i <integer>)))
        (loop for j :: <integer> from 0 below ncoords do
          (let ((x (aref coord-seq (+ i 0)))))
          (let ((y (aref coord-seq (+ i 1)))))
          (with-device-coordinates transform x y
            (setf (x-value (funcall ;---*** Should be (in some later version of Webster)...
            ;---*** c-points[j].x-value := x;
            ;---*** c-points[j].y-value := y;
            pointer-value-address c-points :index j)) x)
            (setf (y-value (pointer-value-address c-points :index j)) y)
            (setf i (+ i 2)))
        finally
          (when (and closed? (not filled?))
            (let ((x (aref coord-seq 0))))
            (let ((y (aref coord-seq 1))))
            (with-device-coordinates transform x y
              (setf (x-value (funcall ;---*** Should be (in some later version of Webster)...
              ;---*** c-points[npoints - 1].x-value := x;
              ;---*** c-points[npoints - 1].y-value := y
              pointer-value-address c-points :index (- npoints 1))) x)
              (setf (y-value (pointer-value-address c-points :index (- npoints 1))) y)))))
      (cond (filled?
        (polygon hdc c-points npoints))
      (t
        (polyline hdc c-points npoints)))))
  nil)

(defmethod draw-triangle
    ((medium <win32-medium>) x1 y1 x2 y2 x3 y3
     &key (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (let ((ncoords 3)) (declare (dylan-type ncoords <integer>)))
  (let ((npoints (cond ((not filled?) (+ ncoords 1)) (t ncoords)))) (declare (dylan-type npoints <integer>)))
  (with-device-coordinates transform x1 y1 x2 y2 x3 y3
    (with-fill-selected hdc filled?
      (with-stack-structure c-points :: <lppoint> :element-count npoints
        (setf (x-value (pointer-value-address c-points :index 0)) x1)
        (setf (y-value (pointer-value-address c-points :index 0)) y1)
        (setf (x-value (pointer-value-address c-points :index 1)) x2)
        (setf (y-value (pointer-value-address c-points :index 1)) y2)
        (setf (x-value (pointer-value-address c-points :index 2)) x3)
        (setf (y-value (pointer-value-address c-points :index 2)) y3)
        (when (not filled?)
          (setf (x-value (pointer-value-address c-points :index 3)) x1)
          (setf (y-value (pointer-value-address c-points :index 3)) y1))
        (cond (filled?
          (polygon hdc c-points npoints))
        (t
          (polyline hdc c-points npoints))))))
  nil)

(defmethod draw-ellipse
    ((medium <win32-medium>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform center-x center-y
    (with-device-distances transform radius-1-dx radius-1-dy radius-2-dx radius-2-dy
      (multiple-value-bind (angle-2 x-radius y-radius angle-1) (singular-value-decomposition-2x2 radius-1-dx radius-2-dx radius-1-dy radius-2-dy))
      (with-fill-selected hdc filled?
        (cond ((or (or t                                  ;---*** remove when tilted ellipses work
            (equal x-radius (abs y-radius)))          ; a circle - rotations are irrelevant
            (zero? angle-1))                   (setf ; axis-aligned ellipse
          x-radius (abs x-radius))
          (setf y-radius (abs y-radius))
          (multiple-value-bind (left top right bottom) (elliptical-arc-box center-x center-y
                                 x-radius 0 0 y-radius
                                 :thickness (pen-width (medium-pen medium))))
          (cond ((and start-angle end-angle)
            (let ((start-x (truncate (+ center-x (* x-radius (cos end-angle)))))))
            (let ((start-y (truncate (+ center-y (* y-radius (sin end-angle)))))))
            (let ((end-x (truncate (+ center-x (* x-radius (cos start-angle)))))))
            (let ((end-y (truncate (+ center-y (* y-radius (sin start-angle)))))))
            (let ((dx (- start-x end-x))))
            (let ((dy (- start-y end-y))))
            (cond (filled?
              (pie hdc left top right bottom start-x start-y end-x end-y))
            (t
              (arc hdc left top right bottom start-x start-y end-x end-y))))
          (t
            (ellipse hdc left top right bottom))))
        (t
          nil)                                    ;---*** do tilted ellipses here
        ))))
  nil)


;/ Pixel graphics

(defmethod set-pixel
    ((medium <win32-medium>) (color <rgb-color>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (let ((color (%color->native-color color))))
  (with-device-coordinates transform x y
    (setpixel hdc x y color))
  nil)

(defmethod set-pixels
    ((medium <win32-medium>) (color <rgb-color>) (coord-seq <coordinate-sequence>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (let ((color (%color->native-color color))))
  (do-coordinates
    (lambda (x y)
       (with-device-coordinates transform x y
         (setpixel hdc x y color)))
     coord-seq)
  nil)


;/ Pixmap graphics

; Win32 bitmaps and icons are handled separately
(defmethod draw-image
    ((medium <win32-medium>) (image <stencil>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium))) (declare (dylan-type hdc <hdc>)))
  (let ((width (image-width image))))
  (let ((height (image-height image))))
  (let ((hdc (get-dc medium))))
  (let ((cache (%ink-cache medium))))
  (let ((pixmap (or (gethash cache image)
      (progn
          ; Decode the pattern into a pixmap...
          (multiple-value-bind (array colors) (decode-pattern image))
          (let ((ncolors (size colors))) (declare (dylan-type ncolors <integer>)))
          (let ((pixels (make <simple-vector> :size ncolors))) (declare (dylan-type pixels <simple-object-vector>)))
          (without-bounds-checks
            (loop for n :: <integer> from 0 below ncolors do
              (let ((pixel (convert-ink-to-dc-components medium hdc (aref colors n)))))
              (setf (aref pixels n) pixel))
            (let ((pixmap (with-output-to-pixmap medium :width width :height height
                  (let ((hdc (get-dc medium))))     ; get the DC for the pixmap medium
                  (loop for y :: <integer> from 0 below height do
                    (loop for x :: <integer> from 0 below width do
                      (setpixel hdc x y (aref pixels (aref array y x)))))))))
            (setf (gethash cache image) pixmap)
            pixmap))))))
  (do-copy-area pixmap 0 0 width height
               medium x y))


;/ Path graphics

(defmethod start-path
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (beginpath hdc)
  nil)

(defmethod end-path
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (endpath hdc)
  nil)

(defmethod abort-path
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (abortpath hdc)
  nil)

(defmethod close-path
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (closefigure hdc)
  nil)

(defmethod stroke-path
    ((medium <win32-medium>) &key filled?) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium :pen (medium-pen medium)))) (declare (dylan-type hdc <hdc>)))
  (cond (filled?
    (strokeandfillpath hdc))
  (t
    (strokepath hdc)))
  nil)

(defmethod fill-path
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (update-drawing-state medium))) (declare (dylan-type hdc <hdc>)))
  (fillpath hdc)
  nil)

(defmethod clip-from-path
    ((medium <win32-medium>) &key (function $boole-and)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((mode (dylan-select function
               $boole-and => $rgn-and
               $boole-set => $rgn-copy
               $boole-ior => $rgn-or
               $boole-xor => $rgn-xor
               $boole-andc2 => $rgn-diff))))
  (selectclippath hdc mode)
  nil)

(defmethod save-clipping-region
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  ;---*** Push the clipping region
  nil)

(defmethod restore-clipping-region
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  ;---*** Pop the clipping region
  nil)

(defmethod move-to
    ((medium <win32-medium>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x y
    (movetoex hdc x y $null-point))
  nil)

(defmethod line-to
    ((medium <win32-medium>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x y
    (lineto hdc x y))
  nil)

(defmethod arc-to
    ((medium <win32-medium>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform center-x center-y
    (with-device-distances transform radius-1-dx radius-1-dy radius-2-dx radius-2-dy
      (multiple-value-bind (x-radius y-radius) (dylan-case
            (and (equal radius-1-dx 0) (equal radius-2-dy 0)) =>
              (values (abs radius-2-dx) (abs radius-1-dy))
            (and (equal radius-2-dx 0) (equal radius-1-dy 0)) =>
              (values (abs radius-1-dx) (abs radius-2-dy))
            otherwise =>
              (not-yet-implemented "Tilted ellipses")))
      (multiple-value-bind (left top right bottom) (elliptical-arc-box center-x center-y
                             radius-1-dx radius-1-dy radius-2-dx radius-2-dy))
      (setf ;---*** What angle conventions does Windows use?
      start-angle (or start-angle 0.0))
      (setf end-angle (or end-angle $2pi))
      (when (< end-angle start-angle)
        (setf end-angle (+ end-angle $2pi)))
      (multiple-value-bind (rx1 ry1) (values (cos start-angle) (sin start-angle)))
      (multiple-value-bind (rx2 ry2) (values (cos end-angle) (sin end-angle)))
      (arcto hdc left top right bottom rx1 ry1 rx2 ry2)))
  nil)

(defmethod curve-to
    ((medium <win32-medium>) x1 y1 x2 y2 x3 y3) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x1 y1 x2 y2 x3 y3
    (with-stack-structure c-points :: <lppoint> :element-count 3
      (setf (x-value (funcall ;---*** Should be (in some later version of Webster)...
      ;---*** c-points[i].x-value := x;
      ;---*** c-points[i].y-value := y;
      pointer-value-address c-points :index 0)) x1)
      (setf (y-value (pointer-value-address c-points :index 0)) y1)
      (setf (x-value (pointer-value-address c-points :index 1)) x2)
      (setf (y-value (pointer-value-address c-points :index 1)) y2)
      (setf (x-value (pointer-value-address c-points :index 2)) x3)
      (setf (y-value (pointer-value-address c-points :index 2)) y3)
      (polybezierto hdc c-points 3)))
  nil)


;/ 'clear-box'

#|---*** This doesn't work... let's just use the default method for now,
//---*** which uses draw-rectangle using the background brush.
define sealed method clear-box
    (medium :: <win32-medium>, left,  top, right, bottom) => ()
  let hDC = get-DC(medium);
  let sheet = medium-sheet(medium);
  let transform = sheet-device-transform(sheet);
  with-device-coordinates (transform, left, top, right, bottom)
    //---*** Wrong -- only do this for 3d canvases
    with-temporary-gdi-object (hDC = as(<HBRUSH>, $COLOR-3DFACE))
      with-temporary-gdi-object (hDC = $null-hpen)
        let fudge-factor = *rectangle-fudge-factor*;
        Rectangle(hDC, left, top, right + fudge-factor, bottom + fudge-factor);
      end
    end
  end
end method clear-box;
|#


/// Text drawing

(defmethod draw-text
    ((medium <win32-medium>) (character <character>) x y
     &key :start _start :end _end
          (align-x :|left|) (align-y :|baseline|) (do-tabs? nil)
          towards-x towards-y transform-glyphs?) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignore _start _end)
  (let ((text-style (medium-merged-text-style medium))) (declare (dylan-type text-style <text-style>)))
  (let ((font (text-style-mapping (port medium) text-style))) (declare (dylan-type font <win32-font>)))
  (let ((hdc (update-drawing-state medium :font font))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x y
    (when (and towards-x towards-y)
      (convert-to-device-coordinates! transform towards-x towards-y))
    (let ((old-alignment (settextalign hdc (windows-text-alignment align-x align-y)))))
    ;---*** Should be using <C-unicode-string> when supported by following method
    (with-stack-structure c-string :: <c-string> :size 2 :fill character
      (textout hdc x y c-string 1))
    (settextalign hdc old-alignment))
  nil)

;---*** What do we do about Unicode strings?
(defmethod draw-text
    ((medium <win32-medium>) (string <string>) x y
     &key :start _start :end _end
          (align-x :|left|) (align-y :|baseline|) (do-tabs? nil)
          towards-x towards-y transform-glyphs?) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((text-style (medium-merged-text-style medium))) (declare (dylan-type text-style <text-style>)))
  (let ((font (text-style-mapping (port medium) text-style))) (declare (dylan-type font <win32-font>)))
  (let ((hdc (update-drawing-state medium :font font))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (let ((length (size string))) (declare (dylan-type length <integer>)))
  (let ((_start (or _start 0))) (declare (dylan-type _start <integer>)))
  (let ((_end (or _end length))) (declare (dylan-type _end <integer>)))
  (assert (< (- _end _start) 32000)
         "'draw-text' cannot draw text strings longer than 32000 characters")
  (with-device-coordinates transform x y
    (when (and towards-x towards-y)
      (convert-to-device-coordinates! transform towards-x towards-y))
    ;---*** It would be great if 'with-c-string' took start & end!
    (let ((substring (cond ((and (equal _start 0) (equal _end length)) string)
        (t (copy-sequence string :start _start :end _end))))))
    (with-c-string (equal c-string substring)
      (let ((old-alignment (settextalign hdc (windows-text-alignment align-x align-y)))))
      ;--- Unfortunately Windows can't do y-centering...
      (when (eq align-y :|center|)
        (multiple-value-bind (font width height ascent descent) (windows-font-metrics font (port medium)))
        (ignore font width ascent descent)
        (setf y (- y (floor/ height 2))))
      (cond (do-tabs?
        (let ((tab-origin (cond ((eq do-tabs? t) x) (t do-tabs?)))) (declare (dylan-type tab-origin <integer>)))
        (tabbedtextout hdc x y c-string (- _end _start)
                      0 (null-pointer <lpint>) tab-origin))
      (t
        (textout hdc x y c-string (- _end _start))))
      (settextalign hdc old-alignment)))
  nil)

(defun windows-text-alignment
    (align-x align-y) (declare (dylan-modifiers inline)) (declare (dylan-results (flag <integer>)))
  (logior (dylan-select align-x
           :|left| => $ta-left
           :|right| => $ta-right
           :|center| => $ta-center)
         (dylan-select align-y
           :|top| => $ta-top
           :|bottom| => $ta-bottom
           :|center| => $ta-top      ;--- Windows can't do this so we hack it later
           :|baseline| => $ta-baseline)))
