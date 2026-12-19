;;;; Barium-backed CLUIM images.
;;;;
;;;; Barium 0.4.3 owns the Cairo surface of each BARium:IMAGE and destroys it
;;;; from a finalizer.  Its public API reads and writes PNG files, but does not
;;;; expose surface status, format, stride, or pixel data.  The small CFFI
;;;; calls below supplement those bindings; all surfaces with dynamic extent
;;;; here are released with UNWIND-PROTECT.

(in-package #:cluim.barium)

(export 'barium-image)

(defclass barium-image (image barium:image)
  ()
  (:documentation "A CLUIM image that is also a real Barium PNG image."))

(defun image-locator-namestring (locator)
  (handler-case (namestring locator)
    (error ()
      (error "An image locator must be a pathname designator, not ~S." locator))))

(defun image-cairo-status (surface)
  (cffi:foreign-funcall "cairo_surface_status" :pointer surface :int))

(defun image-cairo-status-string (status)
  (let ((code (if (eq status :success) 0 status)))
    (if (integerp code)
        (cffi:foreign-funcall "cairo_status_to_string" :int code :string)
        (format nil "~A" status))))

(defun check-image-surface (surface operation)
  (when (cffi:null-pointer-p surface)
    (error "Cairo returned a null surface while attempting to ~A." operation))
  (let ((status (image-cairo-status surface)))
    (unless (zerop status)
      (error "Cannot ~A: ~A (Cairo status ~D)."
             operation (image-cairo-status-string status) status)))
  surface)

(defun check-image-surface-dimensions (surface)
  (let ((width (barium.cairo:image-surface-get-width surface))
        (height (barium.cairo:image-surface-get-height surface)))
    (unless (and (plusp width) (plusp height))
      (error "Cairo returned an empty or invalid image surface (~Dx~D)." width height))
    (values width height)))

(defun image-cairo-format (surface)
  (cffi:foreign-funcall "cairo_image_surface_get_format" :pointer surface :int))

(defun image-cairo-data (surface)
  (cffi:foreign-funcall "cairo_image_surface_get_data" :pointer surface :pointer))

(defun image-cairo-stride (surface)
  (cffi:foreign-funcall "cairo_image_surface_get_stride" :pointer surface :int))

(defun image-cairo-flush (surface)
  (cffi:foreign-funcall "cairo_surface_flush" :pointer surface :void))

(defun image-cairo-mark-dirty (surface)
  (cffi:foreign-funcall "cairo_surface_mark_dirty" :pointer surface :void))

(defun retire-barium-image-surface (image)
  ;; CANCEL-FINALIZATION prevents the old surface from being destroyed twice.
  (when (slot-boundp image 'barium::cairo-surface)
    (let ((old (slot-value image 'barium::cairo-surface)))
      (trivial-garbage:cancel-finalization image)
      (unless (cffi:null-pointer-p old)
        (barium.cairo:surface-destroy old))
      (slot-makunbound image 'barium::cairo-surface))))

(defmethod barium::update-surface ((image barium-image))
  ;; Replace Barium's unchecked PNG constructor with the same ownership
  ;; protocol plus status checking and leak-free source replacement.
  (let* ((source (barium:get-source image))
         (surface nil)
         (installed nil))
    (unless source
      (error "A Barium image requires a PNG :SOURCE."))
    (let ((filename (image-locator-namestring source)))
      (setf surface (barium.cairo:image-surface-create-from-png filename))
      (unwind-protect
           (progn
             (check-image-surface surface (format nil "read PNG image ~S" filename))
             (check-image-surface-dimensions surface)
             (retire-barium-image-surface image)
             (setf (slot-value image 'barium::cairo-surface) surface)
             ;; Capture only the pointer, never IMAGE, in the finalizer.
             (trivial-garbage:finalize
              image (lambda () (barium.cairo:surface-destroy surface)))
             (setf installed t)
             image)
        (unless (or installed (null surface) (cffi:null-pointer-p surface))
          (barium.cairo:surface-destroy surface))))))

(defmethod (setf barium::image-source) :around (source (image barium-image))
  ;; A failed replacement must not leave SOURCE naming a different file from
  ;; the still-live old surface.
  (let ((old-source (barium:get-source image)))
    (handler-case (call-next-method)
      (error (condition)
        (setf (slot-value image 'barium::source) old-source)
        (error condition)))))

(defun checked-barium-surface (image)
  (unless (slot-boundp image 'barium::cairo-surface)
    (error "The Barium image no longer owns a Cairo surface."))
  (check-image-surface (barium:get-surface image) "use a Barium image"))

(defmethod image-width ((image barium-image))
  (barium.cairo:image-surface-get-width (checked-barium-surface image)))

(defmethod image-height ((image barium-image))
  (barium.cairo:image-surface-get-height (checked-barium-surface image)))

(defmethod image-depth ((image barium-image))
  (let ((format (image-cairo-format (checked-barium-surface image))))
    (case format
      (0 32)                              ; CAIRO_FORMAT_ARGB32
      (1 24)                              ; CAIRO_FORMAT_RGB24
      (2 8)                               ; CAIRO_FORMAT_A8
      (3 1)                               ; CAIRO_FORMAT_A1
      (4 16)                              ; CAIRO_FORMAT_RGB16_565
      (5 30)                              ; CAIRO_FORMAT_RGB30
      (otherwise (error "Unsupported Cairo image format ~D." format)))))

(defmethod box-edges ((image barium-image))
  (values 0 0 (image-width image) (image-height image)))

(defun normalized-image-channel (value name)
  (unless (and (realp value) (<= 0 value 1))
    (error "Image ~A component must be in the range [0,1], not ~S." name value))
  value)

(defun image-ink-rgba (ink)
  (cond ((eq ink +foreground+)
         (image-ink-rgba +default-foreground+))
        ((eq ink +background+)
         (image-ink-rgba +default-background+))
        ((typep ink '(unsigned-byte 24))
         (values (/ (ldb (byte 8 16) ink) 255)
                 (/ (ldb (byte 8 8) ink) 255)
                 (/ (ldb (byte 8 0) ink) 255)
                 1))
        (t
         (multiple-value-bind (red green blue alpha) (color-rgb ink)
           (values (normalized-image-channel red "red")
                   (normalized-image-channel green "green")
                   (normalized-image-channel blue "blue")
                   (normalized-image-channel alpha "opacity"))))))

(defun image-ink-argb32 (ink)
  ;; Cairo ARGB32 is native-endian and premultiplied, even though PNG files
  ;; use straight alpha.  ROUND matches the existing Barium drawing adapter.
  (multiple-value-bind (red green blue alpha) (image-ink-rgba ink)
    (let ((a (round (* 255 alpha))))
      (flet ((premultiply (component)
               (min a (round (* 255 component alpha)))))
        (logior (ash a 24)
                (ash (premultiply red) 16)
                (ash (premultiply green) 8)
                (premultiply blue))))))

(defun call-with-new-image-surface (width height function)
  (unless (and (integerp width) (integerp height) (plusp width) (plusp height))
    (error "Cairo image dimensions must be positive integers, not ~Dx~D." width height))
  (let ((surface (barium.cairo:image-surface-create :argb32 width height)))
    (unwind-protect
         (progn
           (check-image-surface surface "create an ARGB32 image")
           (funcall function surface))
      (unless (cffi:null-pointer-p surface)
        (barium.cairo:surface-destroy surface)))))

(defmethod cluim::measure-gadget-text ((port barium-port) (gadget gadget) text
                                      &key do-newlines do-tabs)
  (call-with-new-image-surface
   1 1
   (lambda (surface)
     (barium.cairo:with-context (context surface)
       (text-size (make-instance 'barium-medium :context context :port port :sheet gadget
                                 :default-text-style (get-default-text-style port gadget))
                  text :do-newlines do-newlines :do-tabs do-tabs)))))

(defun image-to-cairo-surface-data (image function)
  (multiple-value-bind (array colors transform) (decode-pattern image)
    (declare (ignore transform))         ; Drawing transforms are not PNG pixels.
    (cluim::validate-image-indices array (length colors))
    (call-with-new-image-surface
     (array-dimension array 1) (array-dimension array 0)
     (lambda (surface)
       (let ((pixels (make-array (length colors))))
         (dotimes (index (length colors))
           (setf (aref pixels index) (image-ink-argb32 (aref colors index))))
         (image-cairo-flush surface)
         (let ((data (image-cairo-data surface))
               (stride (image-cairo-stride surface)))
           (when (cffi:null-pointer-p data)
             (error "Cairo returned no pixel storage for an image surface."))
           (unless (>= stride (* 4 (array-dimension array 1)))
             (error "Invalid Cairo image stride ~D for width ~D."
                    stride (array-dimension array 1)))
           (dotimes (y (array-dimension array 0))
             (dotimes (x (array-dimension array 1))
               (setf (cffi:mem-ref data :uint32 (+ (* y stride) (* x 4)))
                     (aref pixels (aref array y x))))))
         (image-cairo-mark-dirty surface)
         (funcall function surface))))))

(defun call-with-png-surface (locator function)
  (let* ((filename (image-locator-namestring locator))
         (surface (barium.cairo:image-surface-create-from-png filename)))
    (unwind-protect
         (progn
           (check-image-surface surface (format nil "read PNG image ~S" filename))
           (check-image-surface-dimensions surface)
           (funcall function surface))
      (unless (cffi:null-pointer-p surface)
        (barium.cairo:surface-destroy surface)))))

(defun cairo-pixel-color-key (pixel format)
  ;; Return straight (not premultiplied) ARGB.  RGB24 has opaque pixels and
  ;; its unused high byte is deliberately ignored.
  (let* ((opaque (= format 1))
         (alpha (if opaque 255 (ldb (byte 8 24) pixel)))
         (red (ldb (byte 8 16) pixel))
         (green (ldb (byte 8 8) pixel))
         (blue (ldb (byte 8 0) pixel)))
    (flet ((unpremultiply (component)
             (if (or opaque (zerop alpha))
                 (if (zerop alpha) 0 component)
                 (min 255 (round (* 255 component) alpha)))))
      (logior (ash alpha 24)
              (ash (unpremultiply red) 16)
              (ash (unpremultiply green) 8)
              (unpremultiply blue)))))

(defun color-key-argb32 (key)
  (make-rgb-color (/ (ldb (byte 8 16) key) 255)
                  (/ (ldb (byte 8 8) key) 255)
                  (/ (ldb (byte 8 0) key) 255)
                  :opacity (/ (ldb (byte 8 24) key) 255)))

(defun cairo-surface-to-pattern (surface)
  (check-image-surface surface "decode an image")
  (multiple-value-bind (width height) (check-image-surface-dimensions surface)
    (let ((format (image-cairo-format surface)))
      (unless (member format '(0 1))       ; ARGB32 and RGB24 are Cairo's PNG formats.
        (error "PNG pixel conversion supports Cairo ARGB32 and RGB24, not format ~D." format))
      (image-cairo-flush surface)
      (let ((data (image-cairo-data surface))
            (stride (image-cairo-stride surface))
            (array (make-array (list height width)))
            (indices (make-hash-table :test #'eql))
            (colors '())
            (color-count 0))
        (when (cffi:null-pointer-p data)
          (error "Cairo returned no pixel storage for the decoded image."))
        (unless (>= stride (* 4 width))
          (error "Invalid Cairo image stride ~D for width ~D." stride width))
        (dotimes (y height)
          (dotimes (x width)
            (let ((key (cairo-pixel-color-key
                        (cffi:mem-ref data :uint32 (+ (* y stride) (* x 4))) format)))
              (multiple-value-bind (index present) (gethash key indices)
                (unless present
                  (setf index color-count)
                  (setf (gethash key indices) index)
                  (push (color-key-argb32 key) colors)
                  (incf color-count))
                (setf (aref array y x) index)))))
        (make-pattern array (coerce (nreverse colors) 'simple-vector))))))

(defun write-cairo-png (surface locator)
  (check-image-surface surface "write a PNG image")
  (check-image-surface-dimensions surface)
  (let* ((filename (image-locator-namestring locator))
         (status (barium.cairo:surface-write-to-png surface filename)))
    (unless (or (eq status :success) (eql status 0))
      (error "Cannot write PNG image ~S: ~A (Cairo status ~S)."
             filename (image-cairo-status-string status) status)))
  locator)

(defun png-image-type-p (locator image-type)
  (cond ((eq image-type :png) t)
        ((stringp image-type) (string-equal image-type "png"))
        ((null image-type)
         (let ((type (ignore-errors (pathname-type (pathname locator)))))
           (and (stringp type) (string-equal type "png"))))
        (t nil)))

(defun check-png-reader-options (keys)
  (when keys
    (error "The Barium PNG reader does not support the options ~S." keys)))

(defun read-png-as-pattern (locator)
  (call-with-png-surface locator #'cairo-surface-to-pattern))

(defun read-png-as-barium-image (locator)
  (make-instance 'barium-image :source locator))

(defmethod read-image-as ((class (eql (find-class 'pattern))) locator image-type
                          &rest keys &key &allow-other-keys)
  (unless (png-image-type-p locator image-type)
    (error "The Barium pattern reader supports PNG only, not image type ~S for ~S."
           image-type locator))
  (check-png-reader-options keys)
  (read-png-as-pattern locator))

(flet ((unsupported (locator image-type)
         (error "The Barium native reader supports PNG only, not image type ~S for ~S."
                image-type locator)))
  (declare (ignorable #'unsupported))
  (defmethod read-image-as ((class (eql (find-class 'barium-image))) locator image-type
                            &rest keys &key &allow-other-keys)
    (unless (png-image-type-p locator image-type)
      (unsupported locator image-type))
    (check-png-reader-options keys)
    (read-png-as-barium-image locator))

  (defmethod read-image-as ((class (eql (find-class 'barium:image))) locator image-type
                            &rest keys &key &allow-other-keys)
    (unless (png-image-type-p locator image-type)
      (unsupported locator image-type))
    (check-png-reader-options keys)
    (read-png-as-barium-image locator)))

(defmethod write-image ((image barium-image) locator)
  (write-cairo-png (checked-barium-surface image) locator))

(defmethod write-image ((image stencil) locator)
  ;; This also covers PATTERN.  Cairo always writes PNG, irrespective of a
  ;; filename extension supplied by the caller.
  (image-to-cairo-surface-data image (lambda (surface) (write-cairo-png surface locator))))

(defun barium-image-type-p (image-type)
  (or (member image-type '(:barium :barium-image :native :png))
      (eq image-type 'barium-image)
      (eq image-type (find-class 'barium-image))
      (eq image-type 'barium:image)
      (eq image-type (find-class 'barium:image))))

(defun barium-image-from-stencil (image)
  ;; Barium's image initializer calls UPDATE-SURFACE with a PNG source.
  ;; Materialize a short-lived PNG; the resulting object owns its decoded
  ;; surface independently of that file.
  (image-to-cairo-surface-data
   image
   (lambda (surface)
     (uiop:with-temporary-file (:pathname pathname :stream stream :type "png")
       (close stream)
       (write-cairo-png surface pathname)
       (let ((result (make-instance 'barium-image :source pathname)))
         (setf (slot-value result 'barium::source) nil)
         result)))))

(defmethod convert-image ((image stencil) image-type)
  (if (barium-image-type-p image-type)
      (barium-image-from-stencil image)
      (call-next-method)))

(defmethod image-convertible-p ((image stencil) image-type)
  (if (barium-image-type-p image-type)
      t
      (call-next-method)))

(defmethod convert-image ((image barium-image) image-type)
  (cond ((barium-image-type-p image-type) image)
        ((cluim::pattern-image-type-p image-type)
         (cairo-surface-to-pattern (checked-barium-surface image)))
        (t (call-next-method))))

(defmethod image-convertible-p ((image barium-image) image-type)
  (if (or (barium-image-type-p image-type) (cluim::pattern-image-type-p image-type))
      t
      (call-next-method)))

(defmethod decode-pattern ((image barium-image))
  (decode-pattern (cairo-surface-to-pattern (checked-barium-surface image))))

(defmethod transform-image ((transform transform) (image barium-image))
  (if (identity-transform-p transform)
      image
      ;; Native surfaces do not carry DUIM tile transforms.  Preserve the
      ;; transform by returning the equivalent transformed portable pattern.
      (transform-image transform (convert-image image :pattern))))
