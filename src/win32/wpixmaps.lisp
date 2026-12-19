;;; Module:    win32-duim
;;; Synopsis:  Win32 pixmap implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 pixmaps

(defclass <win32-pixmap> (<mirror> <pixmap>) ((dylan-slot
  sealed constant slot image-width :: <integer> ,
    :required-init-keyword :width) (dylan-slot
  sealed constant slot image-height :: <integer> ,
    :required-init-keyword :height) (dylan-slot
  sealed slot %medium :: <win32-medium> ,
    :required-init-keyword :medium) (dylan-slot
  sealed slot %hdc :: <hdc> = $null-hdc) (dylan-slot
  sealed slot %hbitmap :: <hbitmap> = $null-bitmap)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-pixmap>))
(define-domain initialize sealed <win32-pixmap>)

(defmethod do-make-pixmap
    ((_port <win32-port>) (medium <win32-medium>)
     (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (pixmap <win32-pixmap>)))
  (make <win32-pixmap> :medium medium :width width :height height))

(defmethod initialize
    ((pixmap <win32-pixmap>) &key width height medium) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((bitmap-hdc (check-result "CreateCompatibleDC" (createcompatibledc hdc)))) (declare (dylan-type bitmap-hdc <hdc>)))
  (let ((hbitmap (check-result "CreateCompatibleBitmap"
                   (createcompatiblebitmap hdc width height)))) (declare (dylan-type hbitmap <hbitmap>)))
  (selectobject bitmap-hdc hbitmap)
  (setf (%hdc pixmap) bitmap-hdc)
  (setf (%hbitmap pixmap) hbitmap))

(defmethod destroy-pixmap
    ((pixmap <win32-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (equal (%hdc pixmap) $null-hdc)
    (deletedc (%hdc pixmap))
    (setf (%hdc pixmap) $null-hdc))
  (unless (equal (%hbitmap pixmap) $null-bitmap)
    (deleteobject (%hbitmap pixmap))
    (setf (%hbitmap pixmap) $null-bitmap))
  nil)

(defmethod port
    ((pixmap <win32-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (port <win32-port>)))
  (port (%medium pixmap)))

(defmethod pixmap-drawable
    ((pixmap <win32-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results drawable))
  pixmap)

(defmethod get-dc
    ((pixmap <win32-pixmap>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (hdc <hdc>)))
  (%hdc pixmap))

(defmethod draw-image
    ((medium <win32-medium>) (pixmap <win32-pixmap>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (do-copy-area pixmap 0 0 (image-width pixmap) (image-height pixmap)
               medium x y)
  nil)

(defmethod draw-pixmap
    ((medium <win32-medium>) (pixmap <win32-pixmap>) x y
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (do-copy-area pixmap 0 0 (image-width pixmap) (image-height pixmap)
               medium x y :function function)
  nil)


;/ Win32 pixmap mediums

(defclass <win32-pixmap-medium>
    (<win32-medium>
     <basic-pixmap-medium>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-pixmap-medium>))
(define-domain initialize sealed <win32-pixmap-medium>)

(defmethod make-pixmap-medium
    ((_port <win32-port>) (sheet <sheet>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (medium <win32-pixmap-medium>)))
  (with-sheet-medium (equal medium sheet)
    (let ((pixmap (do-make-pixmap _port medium width height))))
    (let ((medium (make <win32-pixmap-medium>
                      :port _port
                      :sheet sheet
                      :pixmap pixmap))))
    (setf (medium-drawable medium) pixmap)
    medium))


;/ Win32 pixmap sheets (and mirrors)

(defmethod map-mirror
    ((_port <win32-port>) (sheet <pixmap-sheet>) (mirror <win32-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

(defmethod unmap-mirror
    ((_port <win32-port>) (sheet <pixmap-sheet>) (mirror <win32-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

(defmethod raise-mirror
    ((_port <win32-port>) (sheet <pixmap-sheet>) (mirror <win32-pixmap>)
     &key (activate? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore activate?)
  nil)

(defmethod lower-mirror
    ((_port <win32-port>) (sheet <pixmap-sheet>) (mirror <win32-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)


;/ BitBlt

(defconstant $function-map (make <simple-vector> :size 16) (declare (dylan-type $function-map <simple-object-vector>)))

(progn
  (setf (aref $function-map $boole-clr) $blackness)
  (setf (aref $function-map $boole-set) $whiteness)
  (setf (aref $function-map $boole-1) $srccopy)
  (setf (aref $function-map $boole-2) #xAA0029)
  (setf (aref $function-map $boole-c1) $notsrccopy)
  (setf (aref $function-map $boole-c2) $dstinvert)
  (setf (aref $function-map $boole-and) $srcand)
  (setf (aref $function-map $boole-ior) $srcpaint)
  (setf (aref $function-map $boole-xor) $srcinvert)
  (setf (aref $function-map $boole-eqv) #x990066)
  (setf (aref $function-map $boole-nand) #x7700E6)
  (setf (aref $function-map $boole-nor) $notsrcerase)
  (setf (aref $function-map $boole-andc1) #x220326)
  (setf (aref $function-map $boole-andc2) $srcerase)
  (setf (aref $function-map $boole-orc1) $mergepaint)
  (setf (aref $function-map $boole-orc2) #xBB0226))

(defmethod do-copy-area
    ((from-medium <win32-medium>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (to-medium <win32-medium>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (cond ((eq from-medium to-medium)
    (let ((sheet (medium-sheet from-medium))))
    (let ((transform (sheet-device-transform sheet))))
    (let ((hdc (get-dc (medium-drawable from-medium)))) (declare (dylan-type hdc <hdc>)))
    (with-device-coordinates transform from-x from-y to-x to-y
      (with-device-distances transform width height
        (bitblt hdc to-x to-y width height
               hdc from-x from-y
               (aref $function-map function)))))
  (t
    (let ((from-sheet (medium-sheet from-medium))))
    (let ((from-transform (sheet-device-transform from-sheet))))
    (let ((to-sheet (medium-sheet to-medium))))
    (let ((to-transform (sheet-device-transform to-sheet))))
    (let ((from-hdc (get-dc (medium-drawable from-medium)))) (declare (dylan-type from-hdc <hdc>)))
    (let ((to-hdc (get-dc (medium-drawable to-medium)))) (declare (dylan-type to-hdc <hdc>)))
    (with-device-coordinates from-transform from-x from-y
      (with-device-coordinates to-transform to-x to-y
        (with-device-distances from-transform width height
          (bitblt to-hdc to-x to-y width height
                 from-hdc from-x from-y
                 (aref $function-map function))))))))

(defmethod do-copy-area
    ((from-medium <win32-medium>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (to-medium <win32-pixmap-medium>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((from-transform (sheet-device-transform (medium-sheet from-medium)))))
  (let ((from-hdc (get-dc (medium-drawable from-medium)))) (declare (dylan-type from-hdc <hdc>)))
  (let ((to-hdc (get-dc (medium-drawable to-medium)))) (declare (dylan-type to-hdc <hdc>)))
  (with-device-coordinates from-transform from-x from-y
    (with-device-distances from-transform width height
      (bitblt to-hdc to-x to-y width height
             from-hdc from-x from-y
             (aref $function-map function)))))

(defmethod do-copy-area
    ((from-medium <win32-medium>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (pixmap <win32-pixmap>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((from-transform (sheet-device-transform (medium-sheet from-medium)))))
  (let ((from-hdc (get-dc (medium-drawable from-medium)))) (declare (dylan-type from-hdc <hdc>)))
  (let ((to-hdc (get-dc pixmap))) (declare (dylan-type to-hdc <hdc>)))
  (with-device-coordinates from-transform from-x from-y
    (with-device-distances from-transform width height
      (bitblt to-hdc to-x to-y width height
             from-hdc from-x from-y
             (aref $function-map function)))))

(defmethod do-copy-area
    ((from-medium <win32-pixmap-medium>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (to-medium <win32-medium>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((to-transform (sheet-device-transform (medium-sheet to-medium)))))
  (let ((from-hdc (get-dc (medium-drawable from-medium)))) (declare (dylan-type from-hdc <hdc>)))
  (let ((to-hdc (get-dc (medium-drawable to-medium)))) (declare (dylan-type to-hdc <hdc>)))
  (with-device-coordinates to-transform to-x to-y
    (bitblt to-hdc to-x to-y width height
           from-hdc from-x from-y
           (aref $function-map function))))

(defmethod do-copy-area
    ((pixmap <win32-pixmap>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (to-medium <win32-medium>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((to-transform (sheet-device-transform (medium-sheet to-medium)))))
  (let ((from-hdc (get-dc pixmap))) (declare (dylan-type from-hdc <hdc>)))
  (let ((to-hdc (get-dc (medium-drawable to-medium)))) (declare (dylan-type to-hdc <hdc>)))
  (with-device-coordinates to-transform to-x to-y
    (bitblt to-hdc to-x to-y width height
           from-hdc from-x from-y
           (aref $function-map function))))

(defmethod do-copy-area
    ((from-medium <win32-pixmap-medium>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (to-medium <win32-pixmap-medium>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((from-hdc (get-dc (medium-drawable from-medium)))) (declare (dylan-type from-hdc <hdc>)))
  (let ((to-hdc (get-dc (medium-drawable to-medium)))) (declare (dylan-type to-hdc <hdc>)))
  (bitblt to-hdc to-x to-y width height
         from-hdc from-x from-y
         (aref $function-map function)))

(defmethod do-copy-area
    ((from-pixmap <win32-pixmap>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (to-pixmap <win32-pixmap>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((from-hdc (get-dc from-pixmap))) (declare (dylan-type from-hdc <hdc>)))
  (let ((to-hdc (get-dc to-pixmap))) (declare (dylan-type to-hdc <hdc>)))
  (bitblt to-hdc to-x to-y width height
         from-hdc from-x from-y
         (aref $function-map function)))


;/ Win32 images

(defclass <win32-image> (<image>) ((dylan-slot
  sealed constant slot image-width :: <integer> ,
    :required-init-keyword :width) (dylan-slot
  sealed constant slot image-height :: <integer> ,
    :required-init-keyword :height) (dylan-slot
  ;--- Type should be 'type-union(<byte-string>, <integer>, <machine-word>)'
  ;--- except that 'make-gadget-control' expects to get a <byte-string>
  sealed constant slot image-resource-id :: <byte-string> ,
    :required-init-keyword :resource-id)) (declare (dylan-modifiers open abstract primary)))

;--- This probably belongs somewhere else, and could be done with <locator>s
(defmethod concrete-resource-context
    ((abstract-context (eql :|application|))
     (resource-type (one-of :|bitmap| :|icon|)))
 (declare (dylan-results (concrete-context <hinstance>)))
  (application-instance-handle))

(defconstant $null-<hinstance> (null-pointer <hinstance>) (declare (dylan-type $null-<hinstance> <hinstance>)))

(defmethod concrete-resource-context
    ((abstract-context (eql :|system|))
     (resource-type (one-of :|bitmap| :|icon|)))
 (declare (dylan-results (concrete-context <hinstance>)))
  $null-<hinstance>)


;/ Win32 images -- bitmaps

(defclass <win32-bitmap> (<win32-image>) ((dylan-slot
  sealed constant slot image-handle :: false-or (<hbitmap>) ,
    :required-init-keyword :handle) (dylan-slot
  sealed slot %hbrush :: false-or (<hbrush>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-bitmap>))
(define-domain initialize sealed <win32-bitmap>)

(defmethod read-image-as
    ((class (subclass <image>)) (resource-id <byte-string>)
     (image-type (eql :|bitmap|))
     &key width height (error? nil) (resource-context :|application|)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (image (false-or <win32-bitmap>))))
  (let ((handle (loadimage (concrete-resource-context resource-context image-type)
                resource-id
                $image-bitmap (or width 0) (or height 0) $lr-defaultcolor))) (declare (dylan-type handle <handle>)))
  (when error?
    (check-result "LoadImage (bitmap)" handle))
  (unless (null-pointer? handle)
    (let ((handle (pointer-cast <hbitmap> handle))))
    (multiple-value-bind (width height) (cond ((and width height)
          (values width height))
        (t
          (multiple-value-bind (default-width default-height) (win32-bitmap-size handle))
          (values (or width default-width) (or height default-height)))))
    (make <win32-bitmap>
         :handle handle
         :width width :height height
         :resource-id resource-id)))

; This handles ordinal bitmaps, OBM_BTNCORNERS, etc.
(defmethod read-image-as
    ((class (subclass <image>)) (resource-id <integer>)
     (image-type (eql :|bitmap|))
     &key width height (error? nil) (resource-context :|application|)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (image (false-or <win32-bitmap>))))
  (assert (and (> resource-id 32700) (< resource-id 32767))
         "The value #o%o is not a valid ordinal bitmap constant" resource-id)
  (let ((resource-id-as-pointer (make <lptstr> :address resource-id))))
  (let ((handle (loadbitmap (concrete-resource-context resource-context image-type)
                 resource-id-as-pointer))) (declare (dylan-type handle <hbitmap>)))
  (when error?
    (check-result "LoadBitmap (bitmap)" handle))
  (unless (null-pointer? handle)
    (multiple-value-bind (width height) (cond ((and width height)
          (values width height))
        (t
          (multiple-value-bind (default-width default-height) (win32-bitmap-size handle))
          (values (or width default-width) (or height default-height)))))
    (make <win32-bitmap>
         :handle handle
         :width width :height height
         ;---*** This was 'resource-id: resource-id'
         ;---*** The conversion to <byte-string> is just plain *wrong*,
         ;---*** because trying to feed that string back to other Win32
         ;---*** resource functions won't get the same object, if it works at all.
         :resource-id (integer-to-string resource-id))))

(defmethod draw-image
    ((medium <win32-medium>) (bitmap <win32-bitmap>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((drawable (medium-drawable medium))))
  (let ((hdc (get-dc drawable))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x y
    (let ((width (image-width bitmap))))
    (let ((height (image-height bitmap))))
    (let ((hbrush (or (%hbrush bitmap)
        (progn
            ;---*** Loses in Win-95 when the image is bigger than 8x8
            (let ((hbrush (createpatternbrush (image-handle bitmap)))))
            (check-result "CreatePatternBrush" hbrush)
            (setf (%hbrush bitmap) hbrush)
            hbrush)))))
    (let ((pen $null-hpen)) (declare (dylan-type pen <hpen>)))
    (let ((old-hbrush (selectobject hdc hbrush))))
    (let ((old-hpen (selectobject hdc pen))))
    (funcall ;--- '+ 1' because Windows doesn't draw the lower-right of rectangles
    rectangle hdc x y (+ (+ x width) 1) (+ (+ y height) 1))
    (selectobject hdc old-hpen)
    (selectobject hdc old-hbrush))
  nil)

(defmethod win32-bitmap-size
    ((hbitmap <hbitmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>) (height <integer>)))
  (with-stack-structure bitmap :: <lpbitmap>
    (let ((result (getobject hbitmap (safe-size-of <bitmap>) bitmap))))
    (unless (equal result 0)
      (ensure-no-error "GetObject"))
    (values (bmwidth-value bitmap) (bmheight-value bitmap))))


;/ Win32 images -- icons

(defclass <win32-icon> (<win32-image>) ((dylan-slot
  sealed constant slot image-handle :: false-or (<hicon>) ,
    :required-init-keyword :handle)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-icon>))
(define-domain initialize sealed <win32-icon>)

(defmethod read-image-as
    ((class (subclass <image>)) (resource-id <byte-string>)
     (image-type (eql :|small-icon|))
     &key width height (error? nil) (resource-context :|application|)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (image (false-or <win32-icon>))))
  (read-image-as class resource-id :|icon|
                :width (getsystemmetrics $sm-cxsmicon)
                :height (getsystemmetrics $sm-cysmicon)
                :error? error?
                :resource-context resource-context))

(defmethod read-image-as
    ((class (subclass <image>)) (resource-id <byte-string>)
     (image-type (eql :|large-icon|))
     &key width height (error? nil) (resource-context :|application|)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (image (false-or <win32-icon>))))
  (read-image-as class resource-id :|icon|
                :width (getsystemmetrics $sm-cxicon)
                :height (getsystemmetrics $sm-cyicon)
                :error? error?
                :resource-context resource-context))

(defmethod read-image-as
    ((class (subclass <image>)) (resource-id <byte-string>)
     (image-type (eql :|icon|))
     &key width height (error? nil) (resource-context :|application|)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (image (false-or <win32-icon>))))
  (let ((handle (loadimage (concrete-resource-context resource-context image-type)
                resource-id
                $image-icon (or width 0) (or height 0) $lr-defaultcolor))) (declare (dylan-type handle <handle>)))
  (when error?
    (check-result "LoadImage (icon)" handle))
  (unless (null-pointer? handle)
    (let ((handle (pointer-cast <hicon> handle))))
    (multiple-value-bind (width height) (cond ((and width height)
          (values width height))
        (t
          (multiple-value-bind (default-width default-height) (win32-icon-size handle))
          (values (or width default-width) (or height default-height)))))
    (make <win32-icon>
         :handle handle
         :width width :height height
         :resource-id resource-id)))

(defmethod draw-image
    ((medium <win32-medium>) (icon <win32-icon>) x y) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((drawable (medium-drawable medium))))
  (let ((hdc (get-dc drawable))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform x y
    (let ((width (image-width icon))))
    (let ((height (image-height icon))))
    (let ((hbrush (mirror-background-brush (medium-sheet medium) drawable))))
    (drawiconex hdc x y (image-handle icon)
               width height 0 hbrush $di-compat))
  nil)

(defmethod win32-icon-size
    ((hicon <hicon>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>) (height <integer>)))
  (with-stack-structure icon-info :: <lpiconinfo>
    (let ((info (geticoninfo hicon icon-info))))
    (let ((bitmap (hbmcolor-value icon-info))))
    (cond ((null-pointer? bitmap)
      (let ((mask (hbmmask-value icon-info))))
      (win32-bitmap-size mask))
    (t
      (win32-bitmap-size bitmap)))))
