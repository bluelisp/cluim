(in-package #:cluim.barium)

(cffi:defcfun ("cairo_save" cairo-save) :void (cr :pointer))
(cffi:defcfun ("cairo_restore" cairo-restore) :void (cr :pointer))
(cffi:defcfun ("cairo_clip" cairo-clip) :void (cr :pointer))

(defmacro with-cairo-state ((cr) &body body)
  `(progn
     (cairo-save ,cr)
     (unwind-protect (progn ,@body) (cairo-restore ,cr))))

(cffi:defcfun ("cairo_get_matrix" cairo-get-matrix) :void (cr :pointer) (matrix :pointer))
(cffi:defcfun ("cairo_set_matrix" cairo-set-matrix) :void (cr :pointer) (matrix :pointer))
(cffi:defcfun ("cairo_transform" cairo-transform) :void (cr :pointer) (matrix :pointer))
(cffi:defcfun ("cairo_copy_path" cairo-copy-path) :pointer (cr :pointer))
(cffi:defcfun ("cairo_append_path" cairo-append-path) :void (cr :pointer) (path :pointer))
(cffi:defcfun ("cairo_path_destroy" cairo-path-destroy) :void (path :pointer))
(cffi:defcfun ("cairo_get_target" cairo-target) :pointer (cr :pointer))
(cffi:defcfun ("cairo_get_group_target" cairo-group-target) :pointer (cr :pointer))
(cffi:defcfun ("cairo_push_group" cairo-push-group) :void (cr :pointer))
(cffi:defcfun ("cairo_pop_group" cairo-pop-group) :pointer (cr :pointer))
(cffi:defcfun ("cairo_pattern_destroy" cairo-pattern-destroy) :void (pattern :pointer))
(cffi:defcfun ("cairo_surface_get_device_offset" cairo-surface-device-offset) :void
  (surface :pointer) (x :pointer) (y :pointer))
(cffi:defcfun ("cairo_set_operator" cairo-set-operator) :void (cr :pointer) (operator :int))
(cffi:defcfun ("cairo_reset_clip" cairo-reset-clip) :void (cr :pointer))
(cffi:defcfun ("cairo_in_clip" cairo-in-clip) :boolean (cr :pointer) (x :double) (y :double))
(cffi:defcfun ("cairo_in_fill" cairo-in-fill) :boolean (cr :pointer) (x :double) (y :double))
(cffi:defcfun ("cairo_has_current_point" cairo-has-current-point) :boolean (cr :pointer))
(cffi:defcfun ("cairo_path_extents" cairo-path-extents) :void
  (cr :pointer) (left :pointer) (top :pointer) (right :pointer) (bottom :pointer))
(cffi:defcfun ("cairo_clip_extents" cairo-clip-extents) :void
  (cr :pointer) (left :pointer) (top :pointer) (right :pointer) (bottom :pointer))
(cffi:defcfun ("cairo_surface_create_similar" cairo-surface-create-similar) :pointer
  (target :pointer) (content :int) (width :int) (height :int))
(cffi:defcfun ("cairo_pop_group_to_source" cairo-pop-group-to-source) :void (cr :pointer))

(defmacro preserving-cairo-path ((cr) &body body)
  (let ((path (gensym "PATH")))
    `(let ((,path (cairo-copy-path ,cr)))
       (unwind-protect (progn ,@body)
         (barium.cairo:new-path ,cr)
         (cairo-append-path ,cr ,path)
         (cairo-path-destroy ,path)))))

(defun call-with-cairo-transform (cr transform continuation)
  (multiple-value-bind (xx xy yx yy tx ty) (transform-components transform)
    ;; Cairo rejects a singular CTM, permanently poisoning the context.
    (unless (= (* xx yy) (* xy yx))
      (cffi:with-foreign-objects ((old :double 6) (matrix :double 6))
        (cairo-get-matrix cr old)
        (loop for element in (list xx yx xy yy tx ty) for i from 0 do
          (setf (cffi:mem-aref matrix :double i) (float element 1d0)))
        (cairo-transform cr matrix)
        (unwind-protect (funcall continuation) (cairo-set-matrix cr old))))))

(defun cairo-add-polygon (cr coordinates)
  (barium.cairo:move-to cr (aref coordinates 0) (aref coordinates 1))
  (loop for i from 2 below (length coordinates) by 2 do
    (barium.cairo:line-to cr (aref coordinates i) (aref coordinates (1+ i))))
  (barium.cairo:close-path cr))

(defun cairo-clip-region (cr region)
  (unless (eq region +everywhere+)
    (barium.cairo:new-path cr)
    (cond ((or (eq region +nowhere+) (region-empty-p region)) nil)
          ((or (typep region 'rectangle) (typep region 'cluim::bounding-box))
           (multiple-value-bind (l top r b) (box-edges region)
             (barium.cairo:rectangle cr l top (- r l) (- b top))))
          ((typep region 'cluim:polygon) (cairo-add-polygon cr (polygon-coordinates region)))
          (t
           ;; General Boolean regions cannot be represented by one Cairo contour.
           ;; Use spans of device pixels selected by their centers, not a bounding
           ;; box that would fill holes or gaps in the clipping region.
           (cairo-add-region-spans cr region)))
    (cairo-clip cr)))

(defun cairo-add-region-spans (cr region)
  (unless (region-empty-p region)
    (cffi:with-foreign-object (matrix :double 6)
      (cairo-get-matrix cr matrix)
      (destructuring-bind (xx yx xy yy tx ty)
          (loop for i below 6 collect (cffi:mem-aref matrix :double i))
        (let* ((tr (make-transform xx xy yx yy tx ty)) (inverse (invert-transform tr)))
          (cffi:foreign-funcall "cairo_identity_matrix" :pointer cr :void)
          (unwind-protect
               (cffi:with-foreign-objects ((l :double) (top :double) (r :double) (b :double))
                 (cffi:foreign-funcall "cairo_clip_extents" :pointer cr
                                       :pointer l :pointer top :pointer r :pointer b :void)
                 (let ((left (floor (cffi:mem-ref l :double)))
                       (right (ceiling (cffi:mem-ref r :double))))
                   (loop for y from (floor (cffi:mem-ref top :double)) below (ceiling (cffi:mem-ref b :double)) do
                     (loop with start = nil for x from left to right
                           for inside = (and (< x right)
                                             (multiple-value-bind (sx sy)
                                                 (transform-position inverse (+ x 1/2) (+ y 1/2))
                                               (region-contains-position-p region sx sy)))
                           do (cond ((and inside (null start)) (setf start x))
                                    ((and (not inside) start)
                                     (barium.cairo:rectangle cr start y (- x start) 1)
                                     (setf start nil)))))))
            (cairo-set-matrix cr matrix)))))))

(defun apply-cairo-medium-clip (m cr)
  (let ((sheet (medium-sheet m)))
    (if sheet
        (progn
          (cairo-clip-region cr (if (cairo-local-coordinates-p m)
                                    (sheet-region sheet)
                                    (sheet-device-region sheet)))
          (call-with-cairo-transform cr (if (cairo-local-coordinates-p m)
                                            (medium-transform m)
                                            (sheet-device-transform sheet))
            (lambda () (cairo-clip-region cr (medium-clipping-region m)))))
        (cairo-clip-region cr (medium-clipping-region m)))))

(defun cairo-boolean-code (mode)
  ;; CL's BOOLE constants are implementation-defined; DUIM's are not.
  (aref (vector boole-clr boole-set boole-1 boole-2 boole-c1 boole-c2
                boole-and boole-ior boole-xor boole-eqv boole-nand boole-nor
                boole-andc1 boole-andc2 boole-orc1 boole-orc2) mode))

(defun cairo-device-offset (surface)
  (cffi:with-foreign-objects ((x :double) (y :double))
    (cairo-surface-device-offset surface x y)
    (values (round (cffi:mem-ref x :double)) (round (cffi:mem-ref y :double)))))

(defun cairo-boolean-pixel (code source destination coverage opaque)
  (let* ((sa (ldb (byte 8 24) source))
         (da (if opaque 255 (ldb (byte 8 24) destination)))
         (ca (ldb (byte 8 24) coverage))
         (remaining (- 255 ca)))
    (flet ((channel (shift)
             (let* ((s (if (zerop sa) 0 (round (* (ldb (byte 8 shift) source) 255) sa)))
                    (d (if (zerop da) 0 (round (* (ldb (byte 8 shift) destination) 255) da)))
                    (result (logand 255 (boole code s d))))
               (round (+ (* ca result) (* remaining d)) 255))))
      (logior (ash da 24) (ash (channel 16) 16) (ash (channel 8) 8) (channel 0)))))

(defun cairo-combine-boolean (mode source coverage dest)
  (let* ((code (cairo-boolean-code mode))
         (width (barium.cairo:image-surface-get-width coverage))
         (height (barium.cairo:image-surface-get-height coverage))
         (dw (barium.cairo:image-surface-get-width dest))
         (dh (barium.cairo:image-surface-get-height dest))
         (opaque (= 1 (image-cairo-format dest))))
    (multiple-value-bind (sx sy) (cairo-device-offset coverage)
      (multiple-value-bind (dx dy) (cairo-device-offset dest)
        (image-cairo-flush source)
        (image-cairo-flush coverage)
        (image-cairo-flush dest)
        (let ((sd (image-cairo-data source)) (ss (image-cairo-stride source))
              (cd (image-cairo-data coverage)) (cs (image-cairo-stride coverage))
              (dd (image-cairo-data dest)) (ds (image-cairo-stride dest))
              (ox (- dx sx)) (oy (- dy sy)))
          (loop for y from (max 0 (- oy)) below (min height (- dh oy)) do
            (loop for x from (max 0 (- ox)) below (min width (- dw ox))
                  for mask = (cffi:mem-ref cd :uint32 (+ (* y cs) (* x 4)))
                  unless (zerop (ldb (byte 8 24) mask)) do
                    (let ((offset (+ (* (+ y oy) ds) (* (+ x ox) 4))))
                      (setf (cffi:mem-ref dd :uint32 offset)
                            (cairo-boolean-pixel code (cffi:mem-ref sd :uint32 (+ (* y ss) (* x 4)))
                                                 (cffi:mem-ref dd :uint32 offset) mask opaque))))))
        (image-cairo-mark-dirty dest)))))

(defun call-with-cairo-group (cr continuation function)
  (cairo-push-group cr)
  (let ((source (cairo-group-target cr)) (pattern nil) (done nil))
    (unwind-protect
         (progn
           (funcall continuation)
           (setf pattern (cairo-pop-group cr) done t)
           (funcall function source))
      (unless done
        (let ((pattern (cairo-pop-group cr)))
          (cairo-pattern-destroy pattern)))
      (when pattern (cairo-pattern-destroy pattern)))))

(defun call-with-cairo-operation (cr mode continuation)
  (cond ((= mode +boole-1+) (funcall continuation))
        ((= mode +boole-2+) (barium.cairo:new-path cr))
        (t
         (let ((dest (cairo-group-target cr)))
           (unless (and (zerop (cffi:foreign-funcall "cairo_surface_get_type" :pointer dest :int))
                        (member (image-cairo-format dest) '(0 1)))
             (error "Boolean drawing needs an ARGB32 or RGB24 Cairo image surface."))
           ;; Render ink and coverage once. Cairo's Porter-Duff XOR is not
           ;; bitwise XOR, so combine the covered RGB pixels explicitly.
           (call-with-cairo-group
            cr continuation
            (lambda (source)
              (call-with-cairo-group
               cr
               (lambda ()
                 (barium.cairo:set-source-rgba cr 1 1 1 1)
                 (funcall continuation))
               (lambda (coverage) (cairo-combine-boolean mode source coverage dest)))))))))

(defmacro with-cairo-drawing ((m cr ink &key (x 0) (y 0) path) &body body)
  `(call-with-cairo-drawing ,m ,cr ,ink ,x ,y ,path (lambda () ,@body)))

(defun call-with-cairo-drawing (m cr ink x y existing-path continuation)
  (flet ((paint ()
           (with-cairo-state (cr)
             (apply-cairo-medium-clip m cr)
             (call-with-cairo-transform cr (medium-device-transform m)
               (lambda ()
                 (select-cairo-ink m ink x y)
                 (call-with-cairo-operation cr (if (typep ink 'brush) (brush-mode ink) +boole-1+)
                   continuation))))))
    (if existing-path
        (let ((path (cairo-copy-path cr)))
          (unwind-protect
               (progn
                 ;; Clipping consumes the current path; restore it in its
                 ;; original CTM after establishing all clip contours.
                 (with-cairo-state (cr)
                   (apply-cairo-medium-clip m cr)
                   (barium.cairo:new-path cr)
                   (cairo-append-path cr path)
                   (call-with-cairo-transform cr (medium-device-transform m)
                     (lambda ()
                       (select-cairo-ink m ink x y)
                       (call-with-cairo-operation cr (if (typep ink 'brush) (brush-mode ink) +boole-1+)
                         continuation)))))
            (barium.cairo:new-path cr)
            (cairo-path-destroy path)))
        (preserving-cairo-path (cr) (paint)))))

;; Preserve the ink until we know whether Cairo needs a color or a surface.
(defmethod drawing-color ((m barium-medium) ink) ink)

(defmethod (setf medium-transform) (transform (m barium-medium))
  (if (cairo-local-coordinates-p m)
      (setf (medium-device-transform m) transform
            (cluim::%medium-transform (cluim::medium-state m)) transform)
      (call-next-method))
  transform)

(defun cairo-ink-rgba (m ink)
  (cond ((eq ink +foreground+) (cairo-ink-rgba m (or (medium-foreground m) +default-foreground+)))
        ((eq ink +background+) (cairo-ink-rgba m (or (medium-background m) +default-background+)))
        ((typep ink '(unsigned-byte 24))
         (values (/ (ldb (byte 8 16) ink) 255) (/ (ldb (byte 8 8) ink) 255)
                 (/ (ldb (byte 8 0) ink) 255) 1))
        (t (color-rgb ink))))

(defun cairo-argb32 (m ink)
  ;; Native-endian Cairo ARGB32 stores premultiplied components.
  (multiple-value-bind (r g b a) (cairo-ink-rgba m ink)
    (let ((alpha (* 255 a)))
      (logior (ash (round alpha) 24) (ash (round (* alpha r)) 16)
              (ash (round (* alpha g)) 8) (round (* alpha b))))))

(cffi:defcfun ("cairo_get_source" cairo-source) :pointer (cr :pointer))
(cffi:defcfun ("cairo_pattern_set_extend" cairo-pattern-extend) :void
  (pattern :pointer) (extend :int))
(cffi:defcfun ("cairo_pattern_set_filter" cairo-pattern-filter) :void
  (pattern :pointer) (filter :int))
(cffi:defcfun ("cairo_pattern_set_matrix" cairo-pattern-matrix) :void
  (pattern :pointer) (matrix :pointer))

(defun set-cairo-pattern-transform (pattern transform x y)
  ;; Cairo maps user coordinates back to the tile; its matrix is column-major.
  (multiple-value-bind (xx xy yx yy tx ty)
      (transform-components (invert-transform transform))
    (cffi:with-foreign-object (matrix :double 6)
      (loop for element in (list xx yx xy yy (- tx (* xx x) (* xy y)) (- ty (* yx x) (* yy y)))
            for i from 0 do (setf (cffi:mem-aref matrix :double i) (float element 1d0)))
      (cairo-pattern-matrix pattern matrix))))

(defun set-cairo-tile (cr array pixels transform x y)
  (let* ((height (array-dimension array 0)) (width (array-dimension array 1))
         (surface (barium.cairo:image-surface-create :argb32 width height)))
    (unwind-protect
         (progn
           (unless (zerop (cffi:foreign-funcall "cairo_surface_status" :pointer surface :int))
             (error "Cannot create a ~Dx~D Cairo tile." width height))
           (cffi:foreign-funcall "cairo_surface_flush" :pointer surface :void)
           (let ((data (cffi:foreign-funcall "cairo_image_surface_get_data" :pointer surface :pointer))
                 (stride (cffi:foreign-funcall "cairo_image_surface_get_stride" :pointer surface :int)))
             (dotimes (row height)
               (dotimes (col width)
                 (setf (cffi:mem-ref data :uint32 (+ (* row stride) (* col 4)))
                       (aref pixels (aref array row col))))))
           (cffi:foreign-funcall "cairo_surface_mark_dirty" :pointer surface :void)
           ;; The source holds its own reference until the drawing state is restored.
           (barium.cairo:set-source-surface cr surface x y)
           (let ((pattern (cairo-source cr)))
             (cairo-pattern-extend pattern 1) ; CAIRO_EXTEND_REPEAT
             (cairo-pattern-filter pattern 3) ; CAIRO_FILTER_NEAREST
             (when transform (set-cairo-pattern-transform pattern transform x y))))
      (barium.cairo:surface-destroy surface))))

(defun select-cairo-ink (m ink &optional (x 0) (y 0))
  (let ((cr (cairo-context m)))
    (typecase ink
      (image
       (multiple-value-bind (array colors transform) (decode-pattern ink)
         (set-cairo-tile cr array (map 'vector (lambda (c) (cairo-argb32 m c)) colors)
                         transform x y)))
      (brush
       (barium.cairo:set-fill-rule cr (ecase (brush-fill-rule ink)
                                       ((nil :winding :non-zero) :fill-rule-winding)
                                       (:even-odd :fill-rule-even-odd)))
       (let ((tile (brush-tile ink)) (stipple (brush-stipple ink))
             (x (or (brush-ts-x ink) 0)) (y (or (brush-ts-y ink) 0)))
         (ecase (or (brush-fill-style ink) (cond (tile :tiled) (stipple :opaque-stippled) (t :solid)))
           (:solid (select-cairo-ink m (brush-foreground ink)))
           (:tiled (select-cairo-ink m tile x y))
           ((:stippled :opaque-stippled)
            (set-cairo-tile cr stipple
                            (vector (if (eq (brush-fill-style ink) :stippled) 0
                                        (cairo-argb32 m (brush-background ink)))
                                    (cairo-argb32 m (brush-foreground ink)))
                            nil x y)))))
      (t (multiple-value-bind (r g b a) (cairo-ink-rgba m ink)
           (barium.cairo:set-source-rgba cr r g b a))))))

(defun select-cairo-pen (cr pen &optional (width (pen-width pen)) (dashes (pen-dashes pen)))
  ;; Barium canvas coordinates are pixels. Use 96 logical dpi for point pens.
  (check-type width (real 0 *))
  (barium.cairo:set-line-width cr (cond ((zerop width) 1)
                                        ((eq (pen-units pen) :point) (* width 96/72))
                                        (t width)))
  (barium.cairo:set-line-cap cr (ecase (pen-cap-shape pen)
                                  ((:butt :no-end-point) :line-cap-butt)
                                  (:round :line-cap-round) (:square :line-cap-square)))
  (barium.cairo:set-line-join cr (ecase (pen-joint-shape pen)
                                   ((:miter :none) :line-join-miter)
                                   (:round :line-join-round) (:bevel :line-join-bevel)))
  (let ((pattern (if (eq dashes t) '(4 4) (coerce dashes 'list))))
    ;; Invalid dashes would permanently put the context in an error state.
    (dolist (n pattern) (check-type n (real (0) *)))
    (barium.cairo:set-dash cr pattern)))

(defmethod draw-line ((m barium-medium) x1 y1 x2 y2 &key color line-width dashes)
  (let ((cr (cairo-context m)))
    (with-cairo-drawing (m cr color)
      (select-cairo-pen cr (drawing-option m :pen) line-width dashes)
      (barium.cairo:new-path cr)
      (barium.cairo:move-to cr x1 y1)
      (barium.cairo:line-to cr x2 y2)
      (barium.cairo:stroke-path cr))))

(defmethod draw-rectangle ((m barium-medium) left top right bottom &key color (filled t))
  (let ((cr (cairo-context m)))
    (with-cairo-drawing (m cr color :x left :y top)
      (unless filled (select-cairo-pen cr (drawing-option m :pen)))
      (barium.cairo:new-path cr)
      (barium.cairo:rectangle cr left top (- right left) (- bottom top))
      (if filled (barium.cairo:fill-path cr) (barium.cairo:stroke-path cr)))))

;; Stroke the entire path at once so joins and dash phase survive each vertex.
(defmethod draw-polygon ((m barium-medium) coordinates
                         &key (closed t) (filled t) (color (medium-brush m))
                           (pen (medium-pen m)) (line-width (pen-width pen))
                           (dashes (pen-dashes pen)) &allow-other-keys)
  (let* ((cr (cairo-context m)) (coords (coerce coordinates 'vector)) (n (length coords)))
    (unless (and (evenp n) (>= n 4)) (error "Expected at least two X,Y pairs."))
    (with-cairo-drawing (m cr color)
      (unless filled (select-cairo-pen cr pen line-width dashes))
      (barium.cairo:new-path cr)
      (barium.cairo:move-to cr (aref coords 0) (aref coords 1))
      (loop for i from 2 below n by 2 do
        (barium.cairo:line-to cr (aref coords i) (aref coords (1+ i))))
      (when closed (barium.cairo:close-path cr))
      (if filled (barium.cairo:fill-path cr) (barium.cairo:stroke-path cr)))))

(defun cairo-font-size (size)
  (etypecase size
    ((real (0) *) size)
    (symbol (ecase size
              (:tiny 8) (:very-small 10) ((:small :smaller) 12)
              ((nil :normal) 14) ((:large :larger) 16) (:very-large 20) (:huge 24)))))

(defun select-cairo-font (cr style)
  (when (typep style 'device-font)
    (return-from select-cairo-font
      (barium:select-font cr (cluim.dcs-internals:device-font-font style))))
  (multiple-value-bind (family name weight slant size)
      (text-style-components (or style (make-text-style)))
    (barium.cairo:select-font-face
     cr (or name (case family
                   ((:fix :fixed :monospace :mono) "monospace")
                   ((:serif :roman) "serif")
                   ((:sans :sans-serif :swiss) "sans-serif")
                   (otherwise (if (stringp family) family "Liberation Sans"))))
     (case slant ((:italic :oblique) slant) (otherwise :normal))
     (case weight ((:demibold :bold :extra-bold :black) :bold) (otherwise :normal)))
    (barium.cairo:set-font-size cr (cairo-font-size size))))

(defun cairo-advance (cr text)
  (barium.cairo:text-extents-x-advance (barium.cairo:text-extents-slow cr text)))

(defmethod text-size ((m barium-medium) text &key text-style (start 0) end do-newlines do-tabs)
  (let* ((cr (cairo-context m))
         (string (string text))
         (end (or end (length string)))
         (start (or start 0)))
    (unless (<= 0 start end (length string)) (error "Invalid text range ~S to ~S" start end))
    (with-cairo-state (cr)
      (select-cairo-font cr (merge-text-styles text-style (medium-merged-text-style m)))
      (let* ((font (barium.cairo:font-extents cr))
             (baseline (barium.cairo:font-extents-ascent font))
             (height (max (barium.cairo:font-extents-height font)
                          (+ baseline (barium.cairo:font-extents-descent font))))
             (tab (when do-tabs (* 8 (cairo-advance cr " "))))
             (x 0) (y 0) (width 0))
        (flet ((advance (i)
                 (when (< start i)
                   (incf x (cairo-advance cr (subseq string start i)))
                   (setf width (max width x)))
                 (setf start (1+ i))))
          (when (or do-tabs do-newlines)
            (loop for i from start below end for c = (char string i) do
              (cond ((and do-newlines (or (char= c #\Newline) (char= c #\Return)))
                     (advance i)
                     (incf y height)
                     (setf x 0))
                    ((and tab (plusp tab) (char= c #\Tab))
                     (advance i)
                     (setf x (* tab (1+ (floor x tab))) width (max width x))))))
          (advance end))
        (values width (+ y height) x y baseline)))))

(defmethod draw-text ((m barium-medium) (text string) x y &key color)
  (let ((cr (cairo-context m)) (style (medium-merged-text-style m)))
    (with-cairo-drawing (m cr color)
      (select-cairo-font cr style)
      (barium.cairo:new-path cr)
      (barium.cairo:move-to cr x y)
      (barium.cairo:show-text cr text)
      (barium.cairo:new-path cr)
      (when (and style (not (typep style 'device-font))
                 (or (text-style-underline-p style) (text-style-strikeout-p style)))
        (let* ((font (barium.cairo:font-extents cr))
               (width (cairo-advance cr text))
               (ascent (barium.cairo:font-extents-ascent font))
               (thickness (max 1 (round ascent 14))))
          (when (text-style-underline-p style)
            (barium.cairo:rectangle cr x (+ y (floor (barium.cairo:font-extents-descent font) 3))
                                    width thickness))
          (when (text-style-strikeout-p style)
            (barium.cairo:rectangle cr x (- y (round ascent 3)) width thickness))
          (barium.cairo:fill-path cr))))))

(defmethod draw-text ((m barium-medium) (text character) x y &key color)
  (draw-text m (string text) x y :color color))

(defmethod draw-clipped-text ((m barium-medium) text x y clip
                              &key (color (drawing-option m :brush)))
  (multiple-value-bind (left top right bottom) (rectangle-edges clip)
    (when (and (< left right) (< top bottom))
      (let ((cr (cairo-context m)))
        (preserving-cairo-path (cr)
          (with-cairo-state (cr)
            (barium.cairo:new-path cr)
            (barium.cairo:rectangle cr left top (- right left) (- bottom top))
            (cairo-clip cr)
            (draw-text m text x y :color color)))))))

(defun call-with-path-coordinates (m continuation)
  (call-with-cairo-transform (cairo-context m) (medium-device-transform m) continuation))

(defun call-with-preserved-path (cr continuation)
  (let ((path (cairo-copy-path cr)))
    (unwind-protect (funcall continuation)
      (barium.cairo:new-path cr)
      (cairo-append-path cr path)
      (cairo-path-destroy path))))

(defun cairo-span-clip (cr function)
  (cffi:with-foreign-objects ((cl :double) (ct :double) (cright :double) (cb :double)
                              (pl :double) (pt :double) (pright :double) (pb :double))
    (cairo-clip-extents cr cl ct cright cb)
    (cairo-path-extents cr pl pt pright pb)
    (let ((left (floor (min (cffi:mem-ref cl :double) (cffi:mem-ref pl :double))))
          (top (floor (min (cffi:mem-ref ct :double) (cffi:mem-ref pt :double))))
          (right (ceiling (max (cffi:mem-ref cright :double) (cffi:mem-ref pright :double))))
          (bottom (ceiling (max (cffi:mem-ref cb :double) (cffi:mem-ref pb :double))))
          (code (cairo-boolean-code function))
          (spans nil))
      (loop for y from top below bottom do
        (loop with start = nil
              for x from left to right
              for inside = (and (< x right)
                                (not (zerop (boole code
                                                   (if (cairo-in-clip cr (float (+ x 1/2) 1d0)
                                                                      (float (+ y 1/2) 1d0)) 1 0)
                                                   (if (cairo-in-fill cr (float (+ x 1/2) 1d0)
                                                                      (float (+ y 1/2) 1d0)) 1 0)))))
              do (cond ((and inside (null start)) (setf start x))
                       ((and (not inside) start)
                        (push (list start y (- x start)) spans)
                        (setf start nil)))))
      (cairo-reset-clip cr)
      (barium.cairo:new-path cr)
      (dolist (span (nreverse spans))
        (destructuring-bind (x y width) span
          (barium.cairo:rectangle cr x y width 1)))
      (cairo-clip cr))))

(defmethod start-path ((m barium-medium))
  (barium.cairo:new-path (cairo-context m))
  nil)

(defmethod end-path ((m barium-medium))
  nil)

(defmethod abort-path ((m barium-medium))
  (barium.cairo:new-path (cairo-context m))
  nil)

(defmethod close-path ((m barium-medium))
  (barium.cairo:close-path (cairo-context m))
  nil)

(defmethod move-to ((m barium-medium) x y)
  (call-with-path-coordinates m (lambda () (barium.cairo:move-to (cairo-context m) x y)))
  nil)

(defmethod line-to ((m barium-medium) x y)
  (call-with-path-coordinates m (lambda () (barium.cairo:line-to (cairo-context m) x y)))
  nil)

(defmethod curve-to ((m barium-medium) x1 y1 x2 y2 x3 y3)
  (call-with-path-coordinates
   m (lambda () (barium.cairo:curve-to (cairo-context m) x1 y1 x2 y2 x3 y3)))
  nil)

(defmethod arc-to ((m barium-medium) cx cy ax ay bx by &key start-angle end-angle)
  (let* ((start (or start-angle 0))
         (span (cluim::figure-arc-sweep start (or end-angle (* 2 pi))))
         (first t))
    (call-with-path-coordinates
     m (lambda ()
         (cluim::map-figure-arc
          (lambda (x y)
            (if (and first (not (cairo-has-current-point (cairo-context m))))
                (barium.cairo:move-to (cairo-context m) x y)
                (barium.cairo:line-to (cairo-context m) x y))
            (setf first nil))
          cx cy ax ay bx by start span))))
  nil)

(defmethod stroke-path ((m barium-medium) &key filled)
  (let ((cr (cairo-context m)))
    (with-cairo-drawing (m cr (cluim::drawing-ink m) :path t)
      (select-cairo-pen cr (medium-pen m))
      (if filled
          (progn (barium.cairo:fill-preserve cr) (barium.cairo:stroke-path cr))
          (barium.cairo:stroke-path cr))))
  nil)

(defmethod fill-path ((m barium-medium))
  (let ((cr (cairo-context m)))
    (with-cairo-drawing (m cr (cluim::drawing-ink m) :path t)
      (barium.cairo:fill-path cr)))
  nil)

(defmethod clip-from-path ((m barium-medium) &key (function +boole-and+))
  (let ((cr (cairo-context m)))
    (when (typep (medium-brush m) 'brush)
      (barium.cairo:set-fill-rule
       cr (ecase (brush-fill-rule (medium-brush m))
            ((nil :winding :non-zero) :fill-rule-winding)
            (:even-odd :fill-rule-even-odd))))
    (call-with-preserved-path
     cr (lambda ()
          (cond ((= function +boole-and+) (cairo-clip cr))
                ((= function +boole-set+) (cairo-reset-clip cr) (cairo-clip cr))
                (t (cairo-span-clip cr function))))))
  nil)

(defmethod save-clipping-region ((m barium-medium))
  (cairo-save (cairo-context m))
  (push t (cairo-clip-stack m))
  nil)

(defmethod restore-clipping-region ((m barium-medium))
  (unless (cairo-clip-stack m)
    (error "No saved Cairo clipping region."))
  (pop (cairo-clip-stack m))
  (cairo-restore (cairo-context m))
  nil)

(defclass barium-pixmap (pixmap)
  ((surface :initarg :surface :accessor barium-pixmap-surface)
   (port :initarg :port :reader port)
   (width :initarg :width :reader image-width)
   (height :initarg :height :reader image-height)))

(defclass barium-pixmap-medium (barium-medium basic-pixmap-medium) ())

(defmethod image-depth ((pixmap barium-pixmap)) 32)

(defmethod box-edges ((pixmap barium-pixmap))
  (values 0 0 (image-width pixmap) (image-height pixmap)))

(defun checked-pixmap-surface (pixmap)
  (let ((surface (barium-pixmap-surface pixmap)))
    (when (or (null surface) (cffi:null-pointer-p surface))
      (error "The Barium pixmap has been destroyed."))
    (check-image-surface surface "use a Barium pixmap")))

(defmethod decode-pattern ((pixmap barium-pixmap))
  (decode-pattern (cairo-surface-to-pattern (checked-pixmap-surface pixmap))))

(defmethod write-image ((pixmap barium-pixmap) locator)
  (write-cairo-png (checked-pixmap-surface pixmap) locator))

(defmethod convert-image ((pixmap barium-pixmap) image-type)
  (if (cluim::pattern-image-type-p image-type)
      (cairo-surface-to-pattern (checked-pixmap-surface pixmap))
      (call-next-method)))

(defmethod image-convertible-p ((pixmap barium-pixmap) image-type)
  (or (cluim::pattern-image-type-p image-type) (call-next-method)))

(defun make-barium-pixmap (port width height)
  (unless (and (typep width '(integer 1)) (typep height '(integer 1)))
    (error "Pixmap dimensions must be positive integers, not ~Sx~S." width height))
  (let ((surface (barium.cairo:image-surface-create :argb32 width height))
        (pixmap nil))
    (unwind-protect
         (progn
           (check-image-surface surface "create a Barium pixmap")
           (setf pixmap (make-instance 'barium-pixmap :port port :width width :height height
                                       :drawable surface :surface surface))
           (trivial-garbage:finalize
            pixmap (lambda () (barium.cairo:surface-destroy surface)))
           pixmap)
      (unless pixmap (barium.cairo:surface-destroy surface)))))

(defmethod do-make-pixmap ((port barium-port) medium width height)
  (declare (ignore medium))
  (make-barium-pixmap port width height))

(defmethod destroy-pixmap ((pixmap barium-pixmap))
  (let ((surface (barium-pixmap-surface pixmap)))
    (when (and surface (not (cffi:null-pointer-p surface)))
      (trivial-garbage:cancel-finalization pixmap)
      (setf (barium-pixmap-surface pixmap) nil
            (pixmap-drawable pixmap) nil)
      (barium.cairo:surface-destroy surface)))
  (values))

(defmethod make-pixmap-medium ((port barium-port) sheet &key width height)
  (let* ((pixmap (do-make-pixmap port (and sheet (sheet-medium sheet)) width height))
         (context (barium.cairo:context-create (checked-pixmap-surface pixmap)))
         (medium nil))
    (unwind-protect
         (progn
           (setf medium (make-instance 'barium-pixmap-medium
                                       :port port :sheet sheet :pixmap pixmap :context context
                                       :drawable (checked-pixmap-surface pixmap)))
           (setf (medium-pixmap medium) pixmap)
           (trivial-garbage:finalize
            medium (lambda () (barium.cairo:context-destroy context)))
           medium)
      (unless medium
        (barium.cairo:context-destroy context)
        (destroy-pixmap pixmap)))))

(defmethod destroy-medium ((medium barium-pixmap-medium))
  (let ((context (cairo-context medium)))
    (when (and context (not (cffi:null-pointer-p context)))
      (trivial-garbage:cancel-finalization medium)
      (setf (cairo-context medium) nil)
      (barium.cairo:context-destroy context)))
  (values))

(defmethod do-with-pixmap-drawable ((m barium-medium) (pixmap barium-pixmap) continuation)
  (let ((old-context (cairo-context m))
        (old-drawable (medium-drawable m))
        (old-clips (cairo-clip-stack m))
        (surface (checked-pixmap-surface pixmap))
        (context nil))
    (setf context (barium.cairo:context-create surface))
    (unwind-protect
         (progn
           (setf (cairo-context m) context
                 (medium-drawable m) surface
                 (cairo-clip-stack m) nil
                 (medium-drawing-state-cache m) 0)
           (funcall continuation))
      (barium.cairo:context-destroy context)
      (setf (cairo-context m) old-context
            (medium-drawable m) old-drawable
            (cairo-clip-stack m) old-clips
            (medium-drawing-state-cache m) 0))))

(defun copy-endpoint-surface (endpoint)
  (etypecase endpoint
    (barium-pixmap (checked-pixmap-surface endpoint))
    (barium-medium (or (medium-drawable endpoint) (cairo-target (cairo-context endpoint))))))

(defun cairo-surface-pixel-size (surface)
  (case (cffi:foreign-funcall "cairo_surface_get_type" :pointer surface :int)
    (0 (values (barium.cairo:image-surface-get-width surface)
               (barium.cairo:image-surface-get-height surface)))
    (1 (values (cffi:foreign-funcall "cairo_xlib_surface_get_width" :pointer surface :int)
               (cffi:foreign-funcall "cairo_xlib_surface_get_height" :pointer surface :int)))
    (otherwise (error "Cannot copy this Cairo surface type."))))

(defun call-with-copy-source (source destination continuation)
  (if (not (cffi:pointer-eq source destination))
      (funcall continuation source)
      (multiple-value-bind (width height) (cairo-surface-pixel-size source)
        (let ((copy (cairo-surface-create-similar source #x3000 width height)))
          (unwind-protect
               (progn
                 (check-image-surface copy "snapshot an overlapping area copy")
                 (barium.cairo:with-context (cr copy)
                   (barium.cairo:set-source-surface cr source 0 0)
                   (cairo-set-operator cr 1)
                   (barium.cairo:paint cr))
                 (funcall continuation copy))
            (barium.cairo:surface-destroy copy))))))

(defun call-with-copy-destination (destination continuation)
  (etypecase destination
    (barium-pixmap
     (barium.cairo:with-context (cr (checked-pixmap-surface destination))
       (funcall continuation cr)))
    (barium-medium
     (funcall continuation (cairo-context destination)))))

(defun copy-barium-area (source from-x from-y width height destination to-x to-y function)
  (unless (and (typep width '(integer 0)) (typep height '(integer 0)))
    (error "Copy dimensions must be nonnegative integers, not ~Sx~S." width height))
  (let ((source-surface (copy-endpoint-surface source))
        (destination-surface (copy-endpoint-surface destination)))
    (call-with-copy-source
     source-surface destination-surface
     (lambda (source-surface)
       (call-with-copy-destination
        destination
        (lambda (cr)
          (with-cairo-state (cr)
            (when (typep destination 'barium-medium)
              (apply-cairo-medium-clip destination cr))
            (call-with-cairo-operation
             cr function
             (lambda ()
               (barium.cairo:set-source-surface cr source-surface (- to-x from-x) (- to-y from-y))
               (barium.cairo:new-path cr)
               (barium.cairo:rectangle cr to-x to-y width height)
               (barium.cairo:fill-path cr)))))))))
  (values))

(defmethod do-copy-area ((source barium-medium) from-x from-y width height
                         (destination barium-medium) to-x to-y &key (function +boole-1+))
  (copy-barium-area source from-x from-y width height destination to-x to-y function))
(defmethod do-copy-area ((source barium-medium) from-x from-y width height
                         (destination barium-pixmap) to-x to-y &key (function +boole-1+))
  (copy-barium-area source from-x from-y width height destination to-x to-y function))
(defmethod do-copy-area ((source barium-pixmap) from-x from-y width height
                         (destination barium-medium) to-x to-y &key (function +boole-1+))
  (copy-barium-area source from-x from-y width height destination to-x to-y function))
(defmethod do-copy-area ((source barium-pixmap) from-x from-y width height
                         (destination barium-pixmap) to-x to-y &key (function +boole-1+))
  (copy-barium-area source from-x from-y width height destination to-x to-y function))
