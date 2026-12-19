;;; Module:       gtk-duim
;;; Synopsis:     GTK drawing implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK graphics

(defconstant $double-2pi (as <double-float> $2pi))
(defconstant $supports-titled-ellipses nil)

(defmethod draw-point
    ((medium <gtk-medium>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (with-gdk-lock
    (let ((gcontext (update-drawing-state medium))) (declare (dylan-type gcontext <cairocontext>)))
    (let ((transform (medium-device-transform medium))))
    (with-device-coordinates transform x y
      (let ((thickness (pen-width (medium-pen medium)))))
      (let ((thickness/2 (truncate/ thickness 2))))
      (cairo-arc gcontext
                (as <double-float> x)
                (as <double-float> y)
                (as <double-float> thickness/2)
                0.0d0 $double-2pi)
      (cairo-fill gcontext))
    (cairo-destroy gcontext))
  nil)

(defmethod draw-points
    ((medium <gtk-medium>) (coord-seq <coordinate-sequence>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (with-gdk-lock
    (let ((gcontext (update-drawing-state medium))) (declare (dylan-type gcontext <cairocontext>)))
    (let ((transform (medium-device-transform medium))))
    (let ((thickness (pen-width (medium-pen medium)))))
    (let ((thickness/2 (truncate/ thickness 2))))
    (do-coordinates
      (lambda (x y)
         (with-device-coordinates transform x y
           (cairo-arc gcontext
                     (as <double-float> x)
                     (as <double-float> y)
                     (as <double-float> thickness/2)
                     0.0d0 $double-2pi)
           (cairo-fill gcontext)))
       coord-seq)
    (cairo-destroy gcontext))
  nil)


;/ Pixel graphics

;---*** Do an efficient version of this
(defmethod set-pixel
    ((medium <gtk-medium>) (color <rgb-color>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (with-drawing-options medium :brush color
    (draw-point medium x y))
  nil)

;---*** Do an efficient version of this
(defmethod set-pixels
    ((medium <gtk-medium>) (color <rgb-color>)
     (coord-seq <coordinate-sequence>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results record))
  (with-drawing-options medium :brush color
    (draw-points medium coord-seq))
  nil)


(defmethod draw-line
    ((medium <gtk-medium>) x1 y1 x2 y2) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (with-gdk-lock
    (let ((gcontext (update-drawing-state medium :pen (medium-pen medium)))) (declare (dylan-type gcontext <cairocontext>)))
    (let ((transform (medium-device-transform medium))))
    (with-device-coordinates transform x1 y1 x2 y2
      (cairo-set-line-width gcontext 1.0d0)
      (cairo-set-line-cap gcontext $cairo-line-cap-square)
      (cairo-move-to gcontext
                    (as <double-float> x1)
                    (as <double-float> y1))
      (cairo-line-to gcontext
                    (as <double-float> x2)
                    (as <double-float> y2))
      (cairo-stroke gcontext))
    (cairo-destroy gcontext))
  nil)

(defmethod draw-lines
    ((medium <gtk-medium>) (coord-seq <coordinate-sequence>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (with-gdk-lock
    (let ((gcontext (update-drawing-state medium :pen (medium-pen medium)))) (declare (dylan-type gcontext <cairocontext>)))
    (let ((transform (medium-device-transform medium))))
    (funcall ;---*** Use gdk-draw-segments
    cairo-set-line-width gcontext 1.0d0)
    (cairo-set-line-cap gcontext $cairo-line-cap-square)
    (do-endpoint-coordinates
      (lambda (x1 y1 x2 y2)
         (with-device-coordinates transform x1 y1 x2 y2
           (cairo-move-to gcontext
                         (as <double-float> x1)
                         (as <double-float> y1))
           (cairo-line-to gcontext
                         (as <double-float> x2)
                         (as <double-float> y2))))
       coord-seq)
    (cairo-stroke gcontext)
    (cairo-destroy gcontext))
  nil)

(defmethod draw-rectangle
    ((medium <gtk-medium>) x1 y1 x2 y2
     &key (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((transform (medium-device-transform medium))))
  (cond ((not (rectilinear-transform? transform))
    (with-stack-vector (equal coords x1) y1 x2 y1 x2 y2 x1 y2
      (draw-polygon medium coords :filled? filled? :closed? t)))
  (t
    (with-gdk-lock
      (let ((gcontext (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type gcontext <cairocontext>)))
      ;---*** Might need to use 'gdk-gc-set-ts-origin' to set tile/stipple origin to x1/y1
      (with-device-coordinates transform x1 y1 x2 y2
        (cairo-set-line-width gcontext 1.0d0)
        (cairo-set-line-cap gcontext $cairo-line-cap-square)
        (cairo-rectangle gcontext
                        (as <double-float> x1)
                        (as <double-float> y1)
                        (as <double-float> (- x2 x1))
                        (as <double-float> (- y2 y1)))
        (cond (filled?
          (cairo-fill gcontext))
        (t
          (cairo-stroke gcontext))))
      (cairo-destroy gcontext))))
  nil)

(defmethod draw-rectangles
    ((medium <gtk-medium>) (coord-seq <coordinate-sequence>)
     &key (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((transform (medium-device-transform medium))))
  (cond ((not (rectilinear-transform? transform))
    (draw-transformed-rectangles medium coord-seq :filled? filled?))
  (t
    (with-gdk-lock
      (let ((gcontext (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type gcontext <cairocontext>)))
      (let ((transform (medium-device-transform medium))))
      (do-endpoint-coordinates
        (lambda (x1 y1 x2 y2)
           (with-device-coordinates transform x1 y1 x2 y2
             (cairo-set-line-width gcontext 1.0d0)
             (cairo-set-line-cap gcontext $cairo-line-cap-square)
             (cairo-rectangle gcontext
                             (as <double-float> x1)
                             (as <double-float> y1)
                             (as <double-float> (- x2 x1))
                             (as <double-float> (- y2 y1)))
             (cond (filled?
               (cairo-fill gcontext))
             (t
               (cairo-stroke gcontext)))))
         coord-seq)
      (cairo-destroy gcontext))))
  nil)

(defmethod draw-transformed-rectangles
    ((medium <gtk-medium>) (coord-seq <coordinate-sequence>)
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
    ((medium <gtk-medium>) x1 y1 x2 y2
     &key (filled? t) radius) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((gcontext (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type gcontext <cairocontext>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x1 y1 x2 y2
    (unless radius
      (let ((width (- x2 x1))))
      (let ((height (- y2 y1))))
      (setf radius (max (truncate/ (min width height) 3) 2)))
    (funcall ;---*** DO THIS FOR REAL
    draw-rectangle medium x1 y1 x2 y2 :filled? filled?))
  nil)

(defmethod draw-polygon
    ((medium <gtk-medium>) (coord-seq <coordinate-sequence>)
     &key (closed? t) (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (with-gdk-lock
    (let ((gcontext (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type gcontext <cairocontext>)))
    (let ((transform (medium-device-transform medium))))
    (let ((scoords (size coord-seq))) (declare (dylan-type scoords <integer>)))
    (let ((ncoords (size coord-seq))) (declare (dylan-type ncoords <integer>)))
    (let ((npoints (+ (floor/ ncoords 2) (cond ((and closed? (not filled?)) 1) (t 0))))) (declare (dylan-type npoints <integer>)))
    (with-stack-structure points :: <gdkpoint> :element-count npoints
      ;--- Can't use without-bounds-checks until it works on FFI 'element-setter' calls
      ; without-bounds-checks
        (loop for i :: <integer> from 0 below ncoords by 2 ,
             j :: <integer> from 0 do
          (let ((x (aref coord-seq (+ i 0)))))
          (let ((y (aref coord-seq (+ i 1)))))
          (with-device-coordinates transform x y
            ;---*** This doesn't work in the FFI!
            ; let point = points[j];
            (let ((point (pointer-value-address points :index j))))
            (setf (gdk-point-x point) x)
            (setf (gdk-point-y point) y))
        finally
          (when (and closed? (not filled?))
            ;---*** This doesn't work in the FFI!
            ; let point = points[0];
            (let ((first-point (pointer-value-address points :index 0))))
            (let ((last-point (pointer-value-address points :index (- npoints 1)))))
            (setf (gdk-point-x last-point) (gdk-point-x first-point))
            (setf (gdk-point-y last-point) (gdk-point-y first-point))))
    ; end;
; ---*** gdk-draw-lines doesn't work on Win32 for some reason so use kludge instead.
; ---*** Kludge draws each line in turn after frigging the gcontext so that
; ---*** the line ends don't go over the start of the next line.
; ---*** Unfortunately, drawing to a copied gcontext seemed to cause crashes
; ---*** (I tried both Dylan stack allocated and gdk-gc-new gcontexts)
; ---*** so the code has to frig a potentially shared gcontext (= not good).
;      gdk-draw-lines(drawable, gcontext, points, npoints)
      (let ((old-cap-style nil)))
      (block
        (setf old-cap-style (cairo-get-line-cap gcontext))
        (cairo-set-line-cap gcontext $cairo-line-cap-butt)

        (let ((previous-p (pointer-value-address points :index 0))))
        (cairo-move-to gcontext
                      (as <double-float> (gdk-point-x previous-p))
                      (as <double-float> (gdk-point-y previous-p)))
        (loop for i from 1 below npoints do
          (let ((p (pointer-value-address points :index i))))
          (let ((x (as <double-float> (gdk-point-x p)))))
          (let ((y (as <double-float> (gdk-point-y p)))))
          (cairo-line-to gcontext x y))
        (cond (filled?
          (cairo-fill gcontext))
        (t
          (cairo-stroke gcontext)))
      (dylan-cleanup
        (cond (old-cap-style
          (cairo-set-line-cap gcontext old-cap-style))))))
    (cairo-destroy gcontext))
  nil)

(defmethod draw-ellipse
    ((medium <gtk-medium>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle (filled? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((gcontext (update-drawing-state medium :pen (and (not filled?) (medium-pen medium))))) (declare (dylan-type gcontext <cairocontext>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform center-x center-y
    (with-device-distances transform radius-1-dx radius-1-dy radius-2-dx radius-2-dy
      (multiple-value-bind (angle-2 x-radius y-radius angle-1) (singular-value-decomposition-2x2 radius-1-dx radius-2-dx radius-1-dy radius-2-dy))
      (cond ((or (or (not $supports-titled-ellipses)
          (equal x-radius (abs y-radius)))                ; a circle - rotations are irrelevant
          (zero? angle-1))                        ; axis-aligned ellipse
        (multiple-value-bind (angle delta-angle) (cond ((and start-angle end-angle)
              (let ((start-angle (modulo start-angle $2pi))))
              (let ((end-angle (modulo end-angle $2pi))))
              (when (< end-angle start-angle)
                (setf end-angle (+ end-angle $2pi)))
              (values (- $2pi start-angle) (- start-angle end-angle)))
            (t
              (values 0.0d0 $double-2pi))))
        (setf x-radius (abs x-radius))
        (setf y-radius (abs y-radius))
        (with-gdk-lock
          (cairo-save gcontext)
          (cairo-translate gcontext
                          (as <double-float> center-x)
                          (as <double-float> center-y))
          (cairo-scale gcontext
                      (as <double-float> x-radius)
                      (as <double-float> y-radius))
          (cairo-arc gcontext 0.0d0 0.0d0 1.0d0
                    (as <double-float> angle)
                    (as <double-float> delta-angle))
          (cairo-restore gcontext)
          (cond (filled?
            (cairo-fill gcontext))
          (t
            (cairo-stroke gcontext)))))
      (t
        (ignoring "draw-ellipse for tilted ellipses")
        nil))
      ; SelectObject(hDC, old-object)
    ))
  nil)

; GTK bitmaps and icons are handled separately
(defmethod draw-image
    ((medium <gtk-medium>) (image <image>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((gcontext (update-drawing-state medium))) (declare (dylan-type gcontext <cairocontext>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x y
    (let ((width (image-width image))))
    (let ((height (image-height image))))
    (ignoring "draw-image")
    ;---*** DRAW THE IMAGE, BUT FOR NOW DRAW A RECTANGLE
    ; let (pixel, fill-style, operation, pattern)
    ;   = convert-ink-to-DC-components(medium, hDC, image);
    ; let old-object :: <HANDLE> = SelectObject(hDC, $null-hpen);
    ; Rectangle(hDC, x, y, x + width, y + height);
    ; SelectObject(hDC, old-object)
  )
  nil)


;/ Path graphics

(defmethod start-path
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod end-path
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod abort-path
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod close-path
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod stroke-path
    ((medium <gtk-medium>) &key filled?) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod fill-path
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod clip-from-path
    ((medium <gtk-medium>) &key (function $boole-and)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod save-clipping-region
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod restore-clipping-region
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod move-to
    ((medium <gtk-medium>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod line-to
    ((medium <gtk-medium>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod arc-to
    ((medium <gtk-medium>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &key start-angle end-angle) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))

(defmethod curve-to
    ((medium <gtk-medium>) x1 y1 x2 y2 x3 y3) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignoring "GTK does not support path-based graphics"))


;/ 'draw-pixmap', etc

(defmethod draw-pixmap
    ((medium <gtk-medium>) (pixmap <pixmap>) x y
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (do-copy-area pixmap 0 0 (image-width pixmap) (image-height pixmap)
               medium x y))

(defmethod clear-box
    ((medium <gtk-medium>) left top right bottom) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-gdk-lock
    (let ((gcontext (get-gcontext medium))) (declare (dylan-type gcontext <cairocontext>)))
    (let ((background-color (medium-background medium))))
    (multiple-value-bind (red green blue opacity) (color-rgb background-color))
    (cairo-set-source-rgba gcontext
                          (as <double-float> red)
                          (as <double-float> green)
                          (as <double-float> blue)
                          (as <double-float> opacity))
    (let ((sheet (medium-sheet medium))))
    (let ((transform (sheet-device-transform sheet))))
    (with-device-coordinates transform left top right bottom
      (cairo-rectangle gcontext
                      (as <double-float> left)
                      (as <double-float> top)
                      (as <double-float> (- right left))
                      (as <double-float> (- bottom top)))
      (cairo-fill gcontext))
    (cairo-destroy gcontext)))


;/ Text drawing

(defmethod draw-text
    ((medium <gtk-medium>) (character <character>) x y
     &rest keys
     &key :start _start :end _end
          (align-x :|left|) (align-y :|baseline|) (do-tabs? nil)
          towards-x towards-y transform-glyphs?) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (ignore _start _end align-x align-y do-tabs?
          towards-x towards-y transform-glyphs?)
  (let ((string (make <string> :size 1 :fill character))))
  (apply draw-text medium string x y keys))

;---*** What do we do about Unicode strings?
(defmethod draw-text
    ((medium <gtk-medium>) (string <string>) x y
     &key :start (_start <integer> 0) :end (_end <integer> (size string))
          (align-x :|left|) (align-y :|baseline|) (do-tabs? nil)
          towards-x towards-y transform-glyphs?) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (with-gdk-lock
    (let ((text-style (medium-merged-text-style medium))) (declare (dylan-type text-style <text-style>)))
    (let ((font (text-style-mapping (port medium) text-style))) (declare (dylan-type font <gtk-font>)))
    (let ((length (size string))) (declare (dylan-type length <integer>)))
    (let ((gcontext (update-drawing-state medium :font font))) (declare (dylan-type gcontext <cairocontext>)))
    (let ((pcontext (pango-cairo-create-context gcontext))))
    (multiple-value-bind (_font _width _height ascent) (gtk-font-metrics font pcontext))
    (let ((layout (pango-cairo-create-layout gcontext))))
    (pango-layout-set-font-description layout (%font-description font))
    (let ((transform (medium-device-transform medium))))
    (with-device-coordinates transform x y
      (when (and towards-x towards-y)
        (convert-to-device-coordinates! transform towards-x towards-y))
      ;---*** What about x and y alignment?
      (cond (do-tabs?
        (let ((tab-width (* (text-size medium " ") 8))))
        (let ((tab-origin (cond ((eq do-tabs? t) x) (t do-tabs?)))))
        (let ((x 0)))
        (let ((s _start)))
        (block break
          (loop while t do
            (let ((e (or (position string #\Tab :start s :end _end) _end))))
            (let ((substring (copy-sequence string :start s :end e))))
            (pango-layout-set-text layout substring (- e s))
            (cairo-move-to gcontext
                          (as <double-float> (+ tab-origin x))
                          (as <double-float> (- y ascent)))
            (pango-cairo-show-layout gcontext layout)
            (cond ((equal e _end)
              (break))
            (t
              (with-stack-structure rectangle :: <pangorectangle>
                (pango-layout-get-pixel-extents layout (null-pointer <pangorectangle>) rectangle)
                (setf x (* (floor/ (+ (+ (+ x (pango-rectangle-x rectangle)) (pango-rectangle-width rectangle))
                              tab-width) tab-width) tab-width))
                (setf s (min (+ e 1) _end))))))))
      (t
        (let ((substring (cond ((and (equal _start 0) (equal _end length))
              string)
            (t
              (copy-sequence string :start _start :end _end))))))
        (pango-layout-set-text layout substring -1)
        (cairo-move-to gcontext
                      (as <double-float> x)
                      (as <double-float> (- y ascent)))
        (pango-cairo-show-layout gcontext layout))))))
