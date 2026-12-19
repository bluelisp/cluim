;;; Module:       gtk-duim
;;; Synopsis:     GTK medium implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK mediums

;---*** What should this be?
(defconstant <native-color> <integer>)

(defclass <gtk-medium> (<basic-medium>) ((dylan-slot
  sealed slot %ink-cache :: <object-table> = make (<table>)) (dylan-slot
  sealed slot %palette = nil) (dylan-slot                ;---*** MAYBE JUST USE THE FRAME'S PALETTE?
  sealed slot %foreground-color :: false-or (<gdkcolor>) = nil) (dylan-slot
  sealed slot %background-color :: false-or (<gdkcolor>) = nil) (dylan-slot
  ; Cached clipping region
  sealed slot %clip-mask = nil)) (declare (dylan-modifiers sealed))                ; #f, #"none", or an X region
)

(define-domain make sealed singleton (<gtk-medium>))
(define-domain initialize sealed <gtk-medium>)

; This is intentionally _not_ sealed
(defmethod make-medium
    ((_port <gtk-port>) (sheet <sheet>))
 (declare (dylan-results (medium <gtk-medium>)))
  (make <gtk-medium> :port _port :sheet sheet))

(defmethod clear-ink-cache ((medium <gtk-medium>))
  ;--- Should we clear the ink cache from the palette?
)

(defmethod destroy-medium
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (clear-ink-cache medium)
  (next-method)
  (setf (medium-drawable medium) nil))

(defmethod do-attach-medium
    ((sheet <sheet>) (medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((_port (port sheet))))
  (let ((mirror (sheet-mirror sheet))))
  (assert mirror
         "Unexpected failure: no mirror when attaching medium for %="
         sheet)
  (duim-debug-message "Attaching medium to %= (medium-sheet %=)"
                sheet (medium-sheet medium))
  (let ((widget (mirror-widget mirror))))
(funcall ; FIXME
;  let drawable = widget.gtk-widget-get-window;
  clear-ink-cache medium)
;  medium-drawable(medium) := drawable;
  ; Set up the palette and fg/bg pixels
  (let ((widget (mirror-widget mirror))))
  (let ((palette (port-default-palette _port))))
  (let ((fg (medium-foreground medium))))
  (let ((bg (medium-background medium))))
  #|---*** Colors not implemented yet!
  medium.%palette := palette;
  medium.%foreground-color
    := case
         fg => allocate-color(fg, palette);
           //---*** Fill this in!
         otherwise => error("Can't get default foreground pixel!");
       end;
  medium.%background-color
    := case
         fg => allocate-color(fg, palette);
           //---*** Fill this in!
         otherwise => error("Can't get default background pixel!");
       end;
  |#
)

(defmethod do-detach-medium
    ((sheet <sheet>) (medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ;---*** So which is it, 'clear-ink-cache' or 'clear-colors'?
  clear-ink-cache medium)
  (setf (funcall ; clear-colors(medium.%palette);
  medium-drawable medium) nil))

(defmethod deallocate-medium
    ((_port <gtk-port>) (medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (setf (%palette medium) nil)
  (setf (medium-drawable medium) nil))

(defmethod medium-foreground-setter
    ((foreground <color>) (medium <gtk-medium>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (foreground <color>)))
  (next-method)        (funcall ; also sets 'medium-drawing-state-cache' to 0
  not-yet-implemented "medium-foreground-setter")
  #|---*** Colors not implemented yet!
  clear-ink-cache(medium);
  let color = allocate-color(foreground, medium.%palette);
  medium.%foreground-color := color;
  queue-repaint(medium-sheet(medium), $everywhere);
  foreground
  |#
)

(defmethod medium-background-setter
    ((background <color>) (medium <gtk-medium>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (background <color>)))
  (next-method)        (funcall ; also sets 'medium-drawing-state-cache' to 0
  not-yet-implemented "medium-foreground-setter")
  #|---*** Colors not implemented yet!
  clear-ink-cache(medium);
  let color = allocate-color(background, medium.%palette);
  medium.%background-color := color;
  queue-repaint(medium-sheet(medium), $everywhere);
  background
  |#
)

(defmethod medium-clipping-region-setter
    ((region <region>) (medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (next-method)
  ; Don't flush the cache if the region isn't really changing.
  ; This situation comes up all the time during repainting, when we set
  ; the clipping region for every output record, but we almost always
  ; just set it to $everywhere.
  (unless (eq region (medium-clipping-region medium))
    (setf (%clip-mask medium) nil))
  region)

(defmethod invalidate-cached-region
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%clip-mask medium) nil)
  (next-method))

(defmethod invalidate-cached-transform
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%clip-mask medium) nil)
  (next-method))

(defmethod invalidate-cached-drawing-state
    ((medium <gtk-medium>) (cached-state <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore cached-state)
  nil)


;/ Display forcing

(defmethod force-display
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (gdk-flush))

(defmethod synchronize-display
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (gdk-flush))


;/ Drawing state updating

(defmethod get-gcontext
    ((medium <gtk-medium>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (gcontext <cairocontext>)))
  (let ((drawable (medium-drawable medium))))
  (unless drawable
    (let ((widget (mirror-widget (sheet-mirror (medium-sheet medium))))))
    (setf drawable (gtk-widget-get-window widget))
    (assert (not (null-pointer? drawable)) "get-gcontext: window must not be null")
    (setf (medium-drawable medium) drawable))
  (gdk-cairo-create drawable))

; Note that the brush defaults to 'medium-brush(medium)',
; but the pen and font default to #f in order to avoid unnecessary work
(defmethod update-drawing-state
    ((medium <gtk-medium>) &key brush pen font) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gcontext <cairocontext>)))
  (let ((gcontext (get-gcontext medium))) (declare (dylan-type gcontext <cairocontext>)))
  (let ((old-cache (medium-drawing-state-cache medium))) (declare (dylan-type old-cache <integer>)))
  (let ((new-cache 0)) (declare (dylan-type new-cache <integer>)))
  (when (not (equal old-cache $medium-fully-cached))
    ; Establish a brush, unless it's already cached
    (when (zero? (logand old-cache $medium-brush-cached))
      (let ((brush (or brush (medium-brush medium)))))
      (establish-brush medium brush gcontext)
      (setf new-cache (logior new-cache $medium-brush-cached)))
    ; Establish a pen, unless it's already cached
    (when (zero? (logand old-cache $medium-pen-cached))
      (let ((pen (or pen (medium-pen medium)))))
      (establish-pen medium pen gcontext)
      (setf new-cache (logior new-cache $medium-pen-cached)))
    ; Establish a font only if requested, unless it's already cached
    (when (and font (zero? (logand old-cache $medium-font-cached)))
      (establish-font medium font gcontext)
      (setf new-cache (logior new-cache $medium-font-cached)))
    (unless (%clip-mask medium)
      (funcall ;---*** Fill this in!
      ignoring "clip-mask in update-drawing-state")
      #|
      let mask = compute-clip-mask(medium);
      if (mask == #"none")
        //---*** Clear the mask!
      else
        let (x, y, width, height) = values(mask[0], mask[1], mask[2], mask[3]);
        //---*** Set the mask!
      end;
      new-cache := logior(new-cache, $medium-region-cached)
      |#
    )
    (setf (medium-drawing-state-cache medium) (logior old-cache new-cache)))
  gcontext)


(defconstant $function-map (make <simple-vector> :size 16) (declare (dylan-type $function-map <simple-object-vector>)))

#|
begin
  $function-map[$boole-clr]   := $GDK-CLEAR;
  $function-map[$boole-set]   := $GDK-SET;
  $function-map[$boole-1]     := $GDK-COPY;
  $function-map[$boole-2]     := $GDK-NOOP;
  $function-map[$boole-c1]    := $GDK-COPY-INVERT;
  $function-map[$boole-c2]    := $GDK-INVERT;
  $function-map[$boole-and]   := $GDK-AND;
  $function-map[$boole-ior]   := $GDK-OR;
  $function-map[$boole-xor]   := $GDK-XOR;
  $function-map[$boole-eqv]   := $GDK-EQUIV;
  $function-map[$boole-nand]  := $GDK-NAND;
  $function-map[$boole-nor]   := $GDK-OR-INVERT;  //---*** What should this be?
  $function-map[$boole-andc1] := $GDK-AND-INVERT;
  $function-map[$boole-andc2] := $GDK-AND-REVERSE;
  $function-map[$boole-orc1]  := $GDK-OR-INVERT;
  $function-map[$boole-orc2]  := $GDK-OR-REVERSE
end;
|#

(defmethod establish-brush
    ((medium <gtk-medium>) (brush <standard-brush>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (ignoring "establish-brush for <standard-brush>"))

(defmethod establish-brush
    ((medium <gtk-medium>) (color <rgb-color>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (red green blue opacity) (color-rgb color))
  (cairo-set-source-rgba gcontext
                        (as <double-float> red)
                        (as <double-float> green)
                        (as <double-float> blue)
                        (as <double-float> opacity))
  #|---*** Colors not implemented yet!
  gdk-gc-set-fill(gcontext, $GDK-SOLID);
  gdk-gc-set-function(gcontext, $function-map[$boole-set]);
  gdk-gc-set-foreground(gcontext, allocate-color(color, medium.%palette))
  |#
)

(defmethod establish-brush
    ((medium <gtk-medium>) (color <contrasting-color>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "establish-brush for <contrasting-color>"))

(defmethod establish-brush
    ((medium <gtk-medium>) (brush <foreground>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((color (medium-foreground medium))))
  (multiple-value-bind (red green blue opacity) (color-rgb color))
  (cairo-set-source-rgba gcontext
                        (as <double-float> red)
                        (as <double-float> green)
                        (as <double-float> blue)
                        (as <double-float> opacity))
  #|---*** Colors not implemented yet!
  gdk-gc-set-fill(gcontext, $GDK-SOLID);
  gdk-gc-set-function(gcontext, $GDK-COPY);
  gdk-gc-set-foreground(gcontext, medium.%foreground-color)
  |#
)

(defmethod establish-brush
    ((medium <gtk-medium>) (brush <background>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((color (medium-background medium))))
  (multiple-value-bind (red green blue opacity) (color-rgb color))
  (cairo-set-source-rgba gcontext
                        (as <double-float> red)
                        (as <double-float> green)
                        (as <double-float> blue)
                        (as <double-float> opacity))
  #|---*** Colors not implemented yet!
  gdk-gc-set-fill(gcontext, $GDK-SOLID);
  gdk-gc-set-function(gcontext, $GDK-COPY);
  gdk-gc-set-foreground(gcontext, medium.%background-color)
  |#
)


(defmethod establish-pen
    ((medium <gtk-medium>) (pen <standard-pen>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((width (progn
        (let ((width (pen-width pen))))
        (when (eq (pen-units pen) :|point|)
          (setf width (* width (display-pixels-per-point (display medium)))))
        (cond ((< width 2) 0) (t (truncate width)))))))
  (let ((dashes (pen-dashes pen))))
  (multiple-value-bind (dashed? dash) (dylan-select dashes by instance?
        (singleton nil) => (values nil nil)
        (singleton t) => (values t (vector 4 4))
        <vector> => (values t dashes)
        <list> => (values t (as <vector> dashes))))
  (let ((cap-shape (dylan-select pen-cap-shape (pen)
        :|butt| => $cairo-line-cap-butt
        :|square| => $cairo-line-cap-square
        :|round| => $cairo-line-cap-round
        :|no-end-point| => $cairo-line-cap-butt))))
  (let ((joint-shape (dylan-select pen-joint-shape (pen)
        :|miter| => $cairo-line-join-miter
        :|none| => $cairo-line-join-miter
        :|bevel| => $cairo-line-join-bevel
        :|round| => $cairo-line-join-round))))
  (cairo-set-line-width gcontext (as <double-float> width))
  (cairo-set-line-cap gcontext cap-shape)
  (cairo-set-line-join gcontext joint-shape)
  (cond (dashed?
    (ignoring "pen dashes option"))
    ; This is probably wrong
    ; cairo-set-dash(gcontext, dash, size(dash), 0.0d0);
  (t)
    ; cairo-set-dash(gcontext, null-pointer(<C-double>), 0, 0.0d0);
  ))


(defmethod establish-font
    ((medium <gtk-medium>) (font <gtk-font>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "establish-font")
  ; gdk-gc-set-font(gcontext, font.%font-id)
)


;/ Ink decoding

(defgeneric decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) brush))
 (=> color :: <native-color> fill-style operation :: <integer>
     image :: (false-or <image>))

(defmethod decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) (brush <foreground>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (decode-ink medium gcontext (medium-foreground medium)))

(defmethod decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) (brush <background>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (decode-ink medium gcontext (medium-background medium)))

(defmethod decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) (color <color>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (values (allocate-color color (%palette medium)) 0 #| $GDK-SOLID unused |#
         $boole-1 nil))

(defmethod decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) (color <contrasting-color>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (let ((color (contrasting-color->color color))))
  (values (allocate-color color (%palette medium)) 0 #| $GDK-SOLID unused |#
         $boole-1 nil))

(defmethod decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) (pattern <stencil>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (not-yet-implemented "decode-ink")
  #|---*** Not yet implemented!
  let cache = medium.%ink-cache;
  let bitmap :: false-or(<image>)
    = gethash(cache, pattern)
      | begin
          let (array, colors) = decode-pattern(pattern);
          let width   :: <integer> = image-width(pattern);
          let height  :: <integer> = image-height(pattern);
          let ncolors :: <integer> = size(colors);
          //---*** Should we create a DIB here or what?
          let pixels   :: <simple-object-vector> = make(<simple-vector>, size: ncolors);
          let pixarray :: <array> = make(<array>, dimensions: list(width, height));
          without-bounds-checks
            for (n :: <integer> from 0 below ncolors)
              let pixel = decode-ink(medium, gcontext, colors[n]);
              pixels[n] := pixel
            end;
            for (y :: <integer> from 0 below height)
              for (x :: <integer> from 0 below width)
                pixarray[y,x] := pixels[array[y,x]]
              end
            end
          end;
          //---*** Fill in the DIB
          let bitmap = list(pixels, pixarray);
          gethash(cache, pattern) := bitmap;
          bitmap
        end;
  values($native-white, $GDK-SOLID, $boole-1, bitmap)
  |#
)

(defmethod decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) (pixmap <pixmap>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (not-yet-implemented "decode-ink for <pixmap>"))

(defmethod decode-ink
    ((medium <gtk-medium>) (gcontext <cairocontext>) (brush <standard-brush>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (multiple-value-bind ((color <native-color>) fill-style (operation <integer>) pattern) (decode-ink
        medium gcontext
         (or (or (brush-tile brush) (brush-stipple brush)) (brush-foreground brush))))
  (funcall ; ignore(operation);
  values color fill-style (brush-mode brush) pattern))


;/ Clipping region decoding

(defmethod compute-clip-mask
    ((medium <gtk-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results mask))
  (let ((sheet (medium-sheet medium))))
  (let ((sregion (sheet-device-region sheet))))
  (let ((mregion (medium-clipping-region medium))))
  (let ((valid? t)))
  (cond ((or (eq sregion $nowhere) (eq mregion $nowhere))
    :|none|)
  (t
    (multiple-value-bind (sleft stop sright sbottom) (box-edges sregion))
    (unless (eq mregion $everywhere)
      (multiple-value-bind (mleft mtop mright mbottom) (box-edges mregion))
      (multiple-value-bind (mleft mtop mright mbottom) (transform-box (sheet-device-transform sheet)
                        mleft mtop mright mbottom))
      (multiple-value-bind (v left top right bottom) (ltrb-intersects-ltrb? sleft stop sright sbottom
                                mleft mtop mright mbottom))
      (setf sleft left)
      (setf stop top)
      (setf sright right)
      (setf sbottom bottom)
      (setf valid? v))
    (cond (valid?
      (vector sleft stop sright sbottom))
    (t
      :|none|)))))
