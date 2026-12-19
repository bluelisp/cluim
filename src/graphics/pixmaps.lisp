;;; Module:       duim-graphics-internals
;;; Synopsis:     DUIM graphics
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Pixmaps

(define-protocol-class pixmap <image>)

(define-protocol <<pixmap-protocol>> <<image-protocol>>
  function (draw-pixmap
    drawable :: <drawable> pixmap :: <pixmap> x y &key function) (=> record)
  function (copy-area
    drawable :: (type-union <drawable> <pixmap>) from-x from-y width height to-x to-y
     &key (equal function $boole-1)) (=>)
  function (do-copy-area
    from-drawable :: (type-union <abstract-medium> <pixmap>) from-x from-y width height
     to-drawable :: (type-union <abstract-medium> <pixmap>) to-x to-y
     &key (equal function $boole-1)) (=>)
  function (make-pixmap
    medium :: <abstract-medium> width height) (=> pixmap :: <pixmap>)
  function (do-make-pixmap
    port :: <abstract-port> medium :: <abstract-medium> width height)
 (=> pixmap :: <pixmap>)
  function (destroy-pixmap
     pixmap :: <pixmap>) (=>)
  ; Output to pixmaps...
  getter (pixmap-drawable
    pixmap :: <pixmap>) (=> drawable)
  setter (pixmap-drawable-setter
    drawable pixmap :: <pixmap>) (=> drawable)
  function (do-with-output-to-pixmap
    drawable :: <drawable> continuation :: <function> &key width height clear?)
 (=> pixmap :: <pixmap>)
  function (do-with-double-buffering
    drawable :: <drawable> continuation :: <function> &key x y width height pixmap)
 (=> &rest values))


(defmethod make-pixmap
    ((medium <medium>) width height) (declare (dylan-results (pixmap <pixmap>)))
  (do-make-pixmap (port medium) medium width height))

(defmethod destroy-pixmap ((pixmap <pixmap>)) (declare (dylan-results))
  nil)


;/ Pixmap mediums

(defclass <pixmap-medium> (<medium>) () (declare (dylan-modifiers open abstract)))

(defclass <basic-pixmap-medium> (<basic-medium> <pixmap-medium>) ((dylan-slot
  sealed constant slot pixmap-medium-pixmap ,
    :required-init-keyword :pixmap)) (declare (dylan-modifiers open abstract)))

(defgeneric make-pixmap-medium
    ((port <abstract-port>) (sheet <abstract-sheet>) &key width height) (declare (dylan-modifiers open)))
 (=> medium :: <pixmap-medium>)

(defmethod make
    ((class (eql <pixmap-medium>)) &key port sheet width height) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (medium <pixmap-medium>)))
  (make-pixmap-medium port sheet :width width :height height))


;/ COPY-AREA

(defmethod copy-area
    ((sheet <basic-sheet>) from-x from-y width height to-x to-y
     &key (function $boole-1)) (declare (dylan-results))
  (with-sheet-medium (equal medium sheet)
    (do-copy-area medium from-x from-y width height
                 medium to-x to-y :function function)))

(defmethod copy-area
    ((sheet <permanent-medium-mixin>) from-x from-y width height to-x to-y
     &key (function $boole-1)) (declare (dylan-results))
  (let ((medium (sheet-medium sheet))))
  (do-copy-area medium from-x from-y width height
               medium to-x to-y :function function))

(defmethod copy-area
    ((medium <basic-medium>)
     from-x from-y width height to-x to-y
     &key (function $boole-1)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results))
  (do-copy-area medium from-x from-y width height
               medium to-x to-y :function function))


(defmethod copy-from-pixmap
    ((pixmap <pixmap>) pixmap-x pixmap-y width height
     (medium <medium>) medium-x medium-y
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (do-copy-area pixmap pixmap-x pixmap-y width height
               medium medium-x medium-y :function function))

(defmethod copy-to-pixmap
    ((medium <medium>) medium-x medium-y width height
     (pixmap (false-or <pixmap>)) pixmap-x pixmap-y
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results (pixmap <pixmap>)))
  (unless pixmap
    (setf pixmap (make-pixmap medium width height)))
  (do-copy-area medium medium-x medium-y width height
               pixmap pixmap-x pixmap-y :function function)
  pixmap)


;/ Pixmap sheets

(defclass <pixmap-sheet>
    (<permanent-medium-mixin>
     <mirrored-sheet-mixin>
     <basic-sheet>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<pixmap-sheet>))
(define-domain initialize sealed <pixmap-sheet>)

(defmethod initialize
    ((sheet <pixmap-sheet>) &key :port _port medium width height)
  (funcall ; The medium must be a pixmap medium...
  check-type medium <basic-pixmap-medium>)
  (next-method)
  (setf (sheet-transform sheet) $identity-transform)
  (setf (sheet-region sheet) (make-bounding-box 0 0 width height))
  (setf (%port sheet) _port)
  (setf (sheet-direct-mirror sheet) (medium-drawable medium))
  (setf (sheet-medium sheet) medium))

(defmethod update-mirror-region
    ((_port <port>) (sheet <pixmap-sheet>) mirror) (declare (dylan-results))
  nil)

(defmethod update-mirror-transform
    ((_port <port>) (sheet <pixmap-sheet>) mirror) (declare (dylan-results))
  nil)


;/ Interface to pixmaps

; Options can be WIDTH: and HEIGHT:
; Note that this returns the pixmap, not the values of the body
(define-macro with-output-to-pixmap
  (dylan-brace (with-output-to-pixmap ? (equal medium:name ?) sheet:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-output-to-pixmap-body (lambda (? medium) ? body))))
           (do-with-output-to-pixmap ? sheet with-output-to-pixmap-body ? options)))
  (dylan-brace (with-output-to-pixmap ? medium:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-output-to-pixmap-body (lambda (? medium) ? body))))
           (do-with-output-to-pixmap ? medium with-output-to-pixmap-body ? options))))

(defmethod do-with-output-to-pixmap
    ((medium <medium>) (continuation <function>) &key width height (clear? t))
 (declare (dylan-results (pixmap <pixmap>)))
  (let ((sheet (medium-sheet medium))))
  (let ((_port (port sheet))))
  (let ((pixmap-medium (make-pixmap-medium _port sheet
                         :width width :height height))))
  (let ((pixmap-sheet (make <pixmap-sheet>
           :port _port :medium pixmap-medium
           :width width :height height))))
  (setf (medium-foreground pixmap-medium) (medium-foreground medium))
  (setf (medium-background pixmap-medium) (medium-background medium))
  (setf (medium-default-text-style pixmap-medium) (medium-default-text-style medium))
  (setf (medium-text-style pixmap-medium) (medium-text-style medium))
  (setf (sheet-mapped? pixmap-sheet) t)
  (when clear?
    (clear-box pixmap-medium 0 0 width height))
  (continuation pixmap-medium)
  (pixmap-medium-pixmap pixmap-medium))

(defmethod do-with-output-to-pixmap
    ((sheet <sheet>) (continuation <function>) &key width height (clear? t))
 (declare (dylan-results (pixmap <pixmap>)))
  (with-sheet-medium (equal medium sheet)
    (do-with-output-to-pixmap medium continuation
                             :width width :height height :clear? clear?)))


;/ Double buffering

(define-macro with-double-buffering
  (dylan-brace (with-double-buffering ? (equal medium:name ?) sheet:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-double-buffering-body (lambda (? medium) ? body))))
           (do-with-double-buffering ? sheet with-double-buffering-body ? options)))
  (dylan-brace (with-double-buffering ? medium:name &rest ? options:expression ? : body))
    => (dylan-brace (progn
           (let ((with-double-buffering-body (lambda (? medium) ? body))))
           (do-with-double-buffering ? medium with-double-buffering-body ? options))))

(defmethod do-with-double-buffering
    ((medium <medium>) (continuation <function>)
     &key (x 0) (y 0) width height pixmap) (declare (dylan-results &rest values))
  (let ((sheet (medium-sheet medium))))
  (unless (and width height)
    (multiple-value-bind (_w _h) (box-size (sheet-device-region sheet)))
    (setf width _w)
    (setf height _h))
  (let ((the-pixmap (or (or pixmap (medium-pixmap medium)) (make-pixmap medium width height)))))
  (block
    (dynamic-bind (equal (medium-drawable medium) (pixmap-drawable the-pixmap))
      (setf (funcall ; Clear the drawing state cache, since we may well need to establish
      ; drawing state on the new drawable
      medium-drawing-state-cache medium) 0)
      (clear-box medium 0 0 width height)
      (continuation medium))
  (dylan-cleanup
    (setf (medium-drawing-state-cache medium) 0)
    (copy-from-pixmap the-pixmap 0 0 width height medium x y)
    ; If we allocated a pixmap, get rid of it now
    (unless (or pixmap (medium-pixmap medium))
      (destroy-pixmap the-pixmap)))))

(defmethod do-with-double-buffering
    ((sheet <sheet>) (continuation <function>)
     &key (x 0) (y 0) width height pixmap) (declare (dylan-results &rest values))
  (with-sheet-medium (equal medium sheet)
    (do-with-double-buffering medium continuation
                             :x x :y y :width width :height height :pixmap pixmap)))


;/ DRAW-PIXMAP

(defmethod draw-pixmap
    ((sheet <sheet>) (pixmap <pixmap>) x y
     &rest keys &key (function $boole-1)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore function)
  (with-sheet-medium (equal medium sheet)
    (apply draw-pixmap medium pixmap x y keys)))

(defmethod draw-pixmap
    ((sheet <permanent-medium-mixin>) (pixmap <pixmap>) x y
     &rest keys &key (function $boole-1)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore function)
  (apply draw-pixmap (sheet-medium sheet) pixmap x y keys))

(defun draw-pixmap*
    ((medium <drawable>) (pixmap <pixmap>) point
     &rest keys &key (function $boole-1)) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore function)
  (apply draw-pixmap medium pixmap
        (point-x point) (point-y point) keys))


; Make 'draw-image' do the right thing on pixmaps
(defmethod draw-image
    ((medium <drawable>) (pixmap <pixmap>) x y) (declare (dylan-results record))
  (draw-pixmap medium pixmap x y))
