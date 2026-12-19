;;; Module:    win32-duim
;;; Synopsis:  Win32 medium implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 mediums

; Strictly speaking, this is 'limited(<integer>, min: 0, max: #x03FFFFFF)',
; but that actually makes things a bit slower!
(defconstant <native-color> <integer>)

;---*** HughG asks:
; Is it valid to cache the Windows pen, brush and other DC objects?
; The Win32 SDK example calls GetCurrentObject to compare with the
; object it's about to select.  This may not be just to avoid having
; to put caching into the example: CancelDC can be called from one
; thread to affect another's DC, so maybe the current object is not
; guaranteed to stay the same until you explicitly change it.
; (This doesn't make much sense to me but then I don't understand
; CancelDC either, so I'm just generally suspicious.)
(defclass <win32-medium> (<basic-medium>) ((dylan-slot
  sealed slot %ink-cache :: <object-table> = make (<table>)) (dylan-slot
  ; Cached clipping region
  sealed slot %clip-mask = nil) (dylan-slot  ; #f, #"none", or #[left, top, right, bottom]
  sealed slot %hrect :: false-or (type-union (<lprect> , <hrgn>)) = nil) (dylan-slot
  ; Cached font
  sealed slot %hfont :: false-or (<hfont>) = nil) (dylan-slot
  ; The last decoded <pen>, its cached Windows pen, and the Windows pen to
  ; restore when we're finished
  sealed slot %cached-pen :: false-or (<standard-pen>) = nil) (dylan-slot
  sealed slot %hpen :: false-or (<hpen>) = nil) (dylan-slot
  sealed slot %old-hpen :: false-or (<hpen>) = nil) (dylan-slot
  ; The last decoded <brush>, its cached Windows brush and the Windows brush to
  ; restore when we're finished
  sealed slot %cached-brush :: false-or (type-union (<standard-brush> , <color>)) = nil) (dylan-slot
  sealed slot %hbrush :: false-or (<hbrush>) = nil) (dylan-slot
  sealed slot %old-hbrush :: false-or (<hbrush>) = nil) (dylan-slot
  sealed slot %brush-color :: <native-color> = $native-black) (dylan-slot
  sealed slot %rop2 :: <integer> = $r2-copypen)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-medium>))
(define-domain initialize sealed <win32-medium>)

(defparameter $black-hbrush nil (declare (dylan-type $black-hbrush (false-or <hbrush>))))
(defparameter $white-hbrush nil (declare (dylan-type $white-hbrush (false-or <hbrush>))))
(defparameter $null-hbrush nil (declare (dylan-type $null-hbrush (false-or <hbrush>))))
(defparameter $black-hpen nil (declare (dylan-type $black-hpen (false-or <hpen>))))
(defparameter $white-hpen nil (declare (dylan-type $white-hpen (false-or <hpen>))))
(defparameter $null-hpen nil (declare (dylan-type $null-hpen (false-or <hpen>))))
(defparameter $system-hfont nil (declare (dylan-type $system-hfont (false-or <hfont>))))
(defparameter $gui-hfont nil (declare (dylan-type $gui-hfont (false-or <hfont>))))
(defparameter $fixed-hfont nil (declare (dylan-type $fixed-hfont (false-or <hfont>))))
(defparameter $variable-hfont nil (declare (dylan-type $variable-hfont (false-or <hfont>))))

(defmethod initialize-stock-objects ((_port <win32-port>)) (declare (dylan-results))
  (setf $black-hbrush (pointer-cast <hbrush> (getstockobject $black-brush)))
  (setf $white-hbrush (pointer-cast <hbrush> (getstockobject $white-brush)))
  (setf $null-hbrush (pointer-cast <hbrush> (getstockobject $null-brush)))
  (setf $black-hpen (pointer-cast <hpen> (getstockobject $black-pen)))
  (setf $white-hpen (pointer-cast <hpen> (getstockobject $white-pen)))
  (setf $null-hpen (pointer-cast <hpen> (getstockobject $null-pen)))
  (setf $system-hfont (pointer-cast <hfont> (getstockobject $system-font)))
  (setf $gui-hfont (pointer-cast <hfont> (getstockobject $default-gui-font)))
  (setf $fixed-hfont (pointer-cast <hfont> (getstockobject $ansi-fixed-font)))
  (setf $variable-hfont (pointer-cast <hfont> (getstockobject $ansi-var-font))))

(defmethod clear-ink-cache ((medium <win32-medium>))
  (funcall ;--- This should really deallocate any cached pixmaps, etc.
  remove-all-keys! (%ink-cache medium)))

(defmethod initialize
    ((medium <win32-medium>) &key) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((cache (%ink-cache medium))))
  (setf (gethash cache $native-black) $black)
  (setf (gethash cache $native-white) $white))

; This is intentionally _not_ sealed
(defmethod make-medium
    ((_port <win32-port>) (sheet <sheet>))
 (declare (dylan-results (medium <win32-medium>)))
  (make <win32-medium> :port _port :sheet sheet))

(defmethod destroy-medium
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (clear-ink-cache medium)
  (release-dc medium)
  (next-method)
  (setf (medium-drawable medium) nil))

(defmethod get-dc
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (hdc <hdc>)))
  (get-dc (medium-drawable medium)))

; Note that this should not be called by the drawing routines themselves;
; it will be called automatically when control returns to the event loop.
(defmethod release-dc
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((drawable (medium-drawable medium))))
  (and drawable (release-dc drawable))      (setf (funcall ; be careful during shutdown...
  ; Force 'invalidate-cached-drawing-state'.  Note that 'release-DC' on
  ; mirrors is careful not to do any work for CS_OWNDC windows.  That is
  ; not the case here -- when 'release-DC' gets called on a medium, it
  ; is done in order to release any allocated pens, brushes, etc.
  medium-drawing-state-cache medium) 0))

(defmethod window-handle
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handle <hwnd>)))
  (window-handle (medium-drawable medium)))

(defmethod do-attach-medium
    ((sheet <sheet>) (medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-mirror sheet))))
  (assert mirror
         "Unexpected failure: no mirror when attaching medium for %="
         sheet)
  (clear-ink-cache medium)
  (setf (medium-drawable medium) mirror))

(defmethod do-detach-medium
    ((sheet <sheet>) (medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (clear-ink-cache medium)
  (release-dc medium)
  (setf (medium-drawable medium) nil))

(defmethod deallocate-medium
    ((_port <win32-port>) (medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (release-dc medium)
  (setf (medium-drawable medium) nil))

(defmethod medium-foreground-setter
    ((fg <ink>) (medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (foreground <ink>)))
  (next-method)        (funcall ; also sets 'medium-drawing-state-cache' appropriately
  clear-ink-cache medium)
  ; Force repaint to be done later (#f => don't repaint the background)
  (unless (instance? medium <pixmap-medium>)
    (invalidaterect (window-handle medium) $null-rect nil))
  fg)

(defmethod medium-background-setter
    ((bg <ink>) (medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (background <ink>)))
  (next-method)        (funcall ; also sets 'medium-drawing-state-cache' appropriately
  clear-ink-cache medium)
  ;---*** Need to create an HBRUSH to be used by the WM_ERASEBKGND message.
  ;---*** Also should remember the color to pass to SetBkColor for text.
  ; Force repaint to be done later (#t => repaint the background)
  (unless (instance? medium <pixmap-medium>)
    (invalidaterect (window-handle medium) $null-rect t))
  bg)

(defmethod medium-clipping-region-setter
    ((region <region>) (medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (next-method)
  ; Don't flush the cache if the region isn't really changing.
  ; This situation comes up all the time during repainting, when we set
  ; the clipping region for every output record, but we almost always
  ; just set it to $everywhere.
  (unless (eq region (medium-clipping-region medium))
    (setf (%clip-mask medium) nil))
  region)

(defmethod invalidate-cached-region
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%clip-mask medium) nil)
  (next-method))

(defmethod invalidate-cached-transform
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%clip-mask medium) nil)
  (next-method))

(defmethod invalidate-cached-drawing-state
    ((medium <win32-medium>) (new-state <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore new-state)
  (setf (%hfont medium) nil)
  (when (and (%hbrush medium)
        (zero? (logand new-state $medium-brush-cached)))
    ; Make sure the DC no longer refers to the cached brush before deleting it
    (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
    (selectobject hdc (or (%old-hbrush medium) $null-hbrush))
    (deleteobject (%hbrush medium))
    (setf (%old-hbrush medium) nil)
    (setf (%hbrush medium) nil)
    (setf (%cached-brush medium) nil))
  (when (and (%hpen medium)
        (or (zero? (logand new-state $medium-brush-cached))
           (zero? (logand new-state $medium-pen-cached))))
    ; Make sure the DC no longer refers to the cached pen before deleting it
    (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
    (selectobject hdc (or (%old-hpen medium) $null-hpen))
    (deleteobject (%hpen medium))
    (setf (%old-hpen medium) nil)
    (setf (%hpen medium) nil)
    (setf (%cached-pen medium) nil)))


;/ Display forcing

(defmethod force-display
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ; Although this behavior is not documented anywhere, sometimes the effect
  ; of drawing is not seen on the screen until 'ReleaseDC' is called.
  release-dc medium))

(defmethod synchronize-display
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (release-dc medium))


;/ Drawing state updating

(defconstant $null-region (null-pointer <hrgn>))

; Note that the brush defaults to 'medium-brush(medium)',
; but the pen and font default to #f in order to avoid unnecessary work
;---*** We need some control over opaque/transparent -- 'SetBkMode'
;---*** Shouldn't someone arrange to call 'SetMapMode', too?
(defmethod update-drawing-state
    ((medium <win32-medium>) &key brush pen font) (declare (dylan-modifiers sealed))
 (declare (dylan-results (hdc <hdc>)))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((old-cache (medium-drawing-state-cache medium))) (declare (dylan-type old-cache <integer>)))
  (let ((new-cache 0)) (declare (dylan-type new-cache <integer>)))
  (when (not (equal old-cache $medium-fully-cached))
    ; Establish a brush, unless it's already cached
    (when (zero? (logand old-cache $medium-brush-cached))
      (let ((brush (or brush (medium-brush medium)))))
      (establish-brush medium brush hdc)
      (setf new-cache (logior new-cache $medium-brush-cached)))
    ; Establish a pen, unless it's already cached
    ; Note that we have to establish a new pen if the brush changed,
    ; because the pen encodes the brush color
    (when (or (zero? (logand old-cache $medium-brush-cached))
          (zero? (logand old-cache $medium-pen-cached)))
      (let ((pen (or pen (medium-pen medium)))))
      (establish-pen medium pen hdc)
      (setf new-cache (logior new-cache $medium-pen-cached)))
    ; Establish a font only if requested, unless it's already cached
    ; Note that, even if the font didn't change, we still have to set
    ; the text color if the brush changed
    (when (and font
          (or (zero? (logand old-cache $medium-brush-cached))
             (zero? (logand old-cache $medium-font-cached))))
      (establish-font medium font hdc)
      (setf new-cache (logior new-cache $medium-font-cached)))
    (when (and (not (%clip-mask medium)) (%hrect medium))
      (let ((hrect (%hrect medium))))
      ; If the clip mask is decached, flush the old hRect
      (unless (equal hrect $null-region)
        (destroy hrect))
      (setf (%hrect medium) nil))
    (unless (%hrect medium)
      (let ((mask (compute-clip-mask medium))))
      (cond ((eq mask :|none|)
        (setf (%hrect medium) $null-region))
      (t
        (let ((hrect (make <lprect>))) (declare (dylan-type hrect <lprect>)))
        (without-bounds-checks
          (setf (left-value hrect) (aref mask 0))
          (setf (top-value hrect) (aref mask 1))
          (setf (right-value hrect) (aref mask 2))
          (setf (bottom-value hrect) (aref mask 3)))
        (setf (%hrect medium) hrect)))
      (setf ;---*** SelectClipRgn isn't imported yet :-(
      ; SelectClipRgn(hDC, medium.%hRect)
      new-cache (logior new-cache $medium-region-cached)))
    (setf (medium-drawing-state-cache medium) (logior old-cache new-cache)))
  hdc)

(defconstant $rop2-map (make <simple-vector> :size 16) (declare (dylan-type $rop2-map <simple-object-vector>)))

(progn
  (setf (aref $rop2-map $boole-clr) $r2-black)
  (setf (aref $rop2-map $boole-set) $r2-white)
  (setf (aref $rop2-map $boole-1) $r2-copypen)
  (setf (aref $rop2-map $boole-2) $r2-nop)
  (setf (aref $rop2-map $boole-c1) $r2-notcopypen)
  (setf (aref $rop2-map $boole-c2) $r2-not)
  (setf (aref $rop2-map $boole-and) $r2-maskpen)
  (setf (aref $rop2-map $boole-ior) $r2-mergepen)
  (setf (aref $rop2-map $boole-xor) $r2-xorpen)
  (setf (aref $rop2-map $boole-eqv) $r2-notxorpen)
  (setf (aref $rop2-map $boole-nand) $r2-notmaskpen)
  (setf (aref $rop2-map $boole-nor) $r2-notmergepen)
  (setf (aref $rop2-map $boole-andc1) $r2-masknotpen)
  (setf (aref $rop2-map $boole-andc2) $r2-maskpennot)
  (setf (aref $rop2-map $boole-orc1) $r2-mergenotpen)
  (setf (aref $rop2-map $boole-orc2) $r2-mergepennot))

(defmethod establish-brush
    ((medium <win32-medium>) (brush <standard-brush>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((hbrush (dylan-case
        (eq brush (%cached-brush medium)) =>
          (%hbrush medium)
        otherwise =>
          (multiple-value-bind ((color <native-color>) fill-style (operation <integer>) image) (convert-ink-to-dc-components medium hdc brush))
          (setf (%brush-color ;---*** Hack the image
          ;---***   This should set the tile-x/y to (0,0) if the brush is a stipple, or it
          ;---***   should align it to the left/top of the figure if the brush is a pattern
          ;---*** Make use of fill-style by using 'CreateHatchBrush' or
          ;---***   'CreatePatternBrush' instead of 'CreateSolidBrush'
          medium) color)
          (setf (%rop2 medium) (aref $rop2-map operation))
          (check-result "CreateSolidBrush" (createsolidbrush color))))) (declare (dylan-type hbrush <hbrush>)))
  (do-establish-brush medium brush hbrush hdc))

(defmethod establish-brush
    ((medium <win32-medium>) (brush <rgb-color>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((hbrush (dylan-case
        (eq brush (%cached-brush medium)) =>
          (%hbrush medium)
        (eq brush $black) =>
          (setf (%brush-color medium) $native-black)
          (setf (%rop2 medium) $r2-copypen)
          $black-hbrush
        (eq brush $white) =>
          (setf (%brush-color medium) $native-white)
          (setf (%rop2 medium) $r2-copypen)
          $white-hbrush
        otherwise =>
          (let ((color (color->native-color brush medium))))
          (setf (%brush-color medium) color)
          (setf (%rop2 medium) $r2-copypen)
          (check-result "CreateSolidBrush" (createsolidbrush color))))) (declare (dylan-type hbrush <hbrush>)))
  (do-establish-brush medium brush hbrush hdc))

(defmethod establish-brush
    ((medium <win32-medium>) (brush <contrasting-color>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
   (establish-brush medium (contrasting-color->color brush) hdc))

(defmethod do-establish-brush
    ((medium <win32-medium>) brush (hbrush <hbrush>) (hdc <hdc>)) (declare (dylan-results))
  (when (not (equal (%hbrush medium) hbrush))
    (setf (%cached-brush medium) brush)
    (setf (%hbrush medium) hbrush))
  (let ((old-hbrush (selectobject hdc hbrush))))
  (check-result "SelectObject brush" old-hbrush)
  (cond ((eq (%old-hbrush medium) nil)
    (setf (%old-hbrush ; The old brush was not selected by a call to 'establish-brush',
    ; so we will need to put it back later
    medium) (pointer-cast <hbrush> old-hbrush)))
  (t
    (funcall ; The old brush was selected by a call to 'establish-brush',
    ; so we can delete it now
    deleteobject (%old-hbrush medium))))
  (setrop2 hdc (%rop2 medium))
  (funcall ;---*** Is this always the right thing?
  setbkmode hdc $transparent))

(defmethod establish-brush
    ((medium <win32-medium>) (brush <foreground>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (establish-brush medium (medium-foreground medium) hdc))

(defmethod establish-brush
    ((medium <win32-medium>) (brush <background>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (establish-brush medium (medium-background medium) hdc))


(defmethod establish-pen
    ((medium <win32-medium>) (pen <standard-pen>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((hpen (dylan-case
        (eq pen (%cached-pen medium)) =>
          (%hpen medium)
        otherwise =>
          (let ((width (pen-width pen))))
          (let ((style (dylan-select pen-dashes (pen)
                nil => $ps-solid
                t => $ps-dash
                (pen-dashes $dotted-pen) => $ps-dot
                (pen-dashes $dash-dot-pen) => $ps-dashdot
                (pen-dashes $dash-dot-dot-pen) => $ps-dashdotdot
                otherwise => $ps-dashdot))))
          (funcall ; Note well!  Depends on the brush having been established first!
          check-result "CreatePen" (createpen style width (%brush-color medium)))))) (declare (dylan-type hpen <hpen>)))
  (when (not (equal (%hpen medium) hpen))
    (setf (%cached-pen medium) pen)
    (setf (%hpen medium) hpen))
  (let ((old-hpen (selectobject hdc hpen))))
  (check-result "SelectObject pen" old-hpen)
  (cond ((eq (%old-hpen medium) nil)
    (setf (%old-hpen ; The old pen was not selected by a call to 'establish-pen',
    ; so we will need to put it back later
    medium) (pointer-cast <hpen> old-hpen)))
  (t
    (funcall ; The old pen was selected by a call to 'establish-pen',
    ; so we can delete it now
    deleteobject (%old-hpen medium)))))


(defmethod establish-font
    ((medium <win32-medium>) (font <win32-font>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((hfont (%font-handle font))))
  (unless (equal hfont (%hfont medium))
    (when (equal (settextcolor hdc (%brush-color medium)) $clr-invalid)
      (report-error "SetTextColor"))
    (check-result "SelectObject font" (selectobject hdc hfont))
    (setf (%hfont medium) hfont)))


(defgeneric convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) brush))
 (=> color :: <native-color> fill-style operation :: <integer>
     image :: (false-or <image>))

(defmethod convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) (brush <foreground>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (convert-ink-to-dc-components medium hdc (medium-foreground medium)))

(defmethod convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) (brush <background>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (convert-ink-to-dc-components medium hdc (medium-background medium)))

(defmethod convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) (brush <rgb-color>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (values (color->native-color brush medium) :|solid| $boole-1 nil))

(defmethod convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) (brush <contrasting-color>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (values (color->native-color (contrasting-color->color brush) medium) :|solid| $boole-1 nil))

(defmethod convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) (brush <stencil>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (let ((cache (%ink-cache medium))))
  (let ((bitmap (or (gethash cache brush)
      (progn
          (multiple-value-bind (array colors) (decode-pattern brush))
          (let ((width (image-width brush))) (declare (dylan-type width <integer>)))
          (let ((height (image-height brush))) (declare (dylan-type height <integer>)))
          (let ((ncolors (size colors))) (declare (dylan-type ncolors <integer>)))
          ;---*** Should we create a DIB here or what?
          (let ((pixels (make <simple-vector> :size ncolors))) (declare (dylan-type pixels <simple-object-vector>)))
          (let ((pixarray (make <array> :dimensions (list width height)))) (declare (dylan-type pixarray <array>)))
          (without-bounds-checks
            (loop for n :: <integer> from 0 below ncolors do
              (let ((pixel (convert-ink-to-dc-components medium hdc (aref colors n)))))
              (setf (aref pixels n) pixel))
            (loop for y :: <integer> from 0 below height do
              (loop for x :: <integer> from 0 below width do
                (setf (aref pixarray y x) (aref pixels (aref array y x))))))
          ;---*** Fill in the DIB from 'pixels' and 'pixarray'
          (let ((bitmap (make <win32-bitmap>
                            :width width :height height
                            :handle nil))))
          (setf (gethash cache brush) bitmap)
          bitmap)))) (declare (dylan-type bitmap (false-or <image>))))
  (values $native-white :|solid| $boole-1 bitmap))

(defmethod convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) (brush <pixmap>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (funcall ;---*** Implement it!
  not-yet-implemented "convert-ink-to-dc-components for <pixmap>"))

(defmethod convert-ink-to-dc-components
    ((medium <win32-medium>) (hdc <hdc>) (brush <standard-brush>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <native-color>) fill-style (operation <integer>)
     (image (false-or <image>))))
  (multiple-value-bind ((color <native-color>) fill-style (operation <integer>) pattern) (convert-ink-to-dc-components
        medium hdc
         (or (or (brush-tile brush) (brush-stipple brush)) (brush-foreground brush))))
  (funcall ; ignore(operation);
  values color fill-style (brush-mode brush) pattern))


; Compute and cache the clip rectangle
(defmethod compute-clip-mask
    ((medium <win32-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results mask))
  (or (%clip-mask medium)
  (setf (%clip-mask medium)
       (progn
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
                :|none|))))))))
