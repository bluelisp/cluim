;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Display

(in-package #:cluim)

(export '(abstract-display display basic-display standard-display make-display
          display-units display-orientation display-depth display-width display-height
          display-mm-width display-mm-height display-pixel-width display-pixel-height
          display-pixels-per-point display-lock with-display-locked
          port-display-class initialize-display display-matches-characteristics-p
          do-displays find-display sheet-attached-p attach-sheet detach-sheet
          note-sheet-attached do-note-sheet-attached note-sheet-detached do-note-sheet-detached))

(deftype display-units () '(member :device :pixels :mm))

  ; Making displays
(defgeneric port-display-class (port))
(defgeneric display-matches-characteristics-p (display &key &allow-other-keys))
(defgeneric initialize-display (port display))
  ; Display characteristics
(defgeneric display-width (display &key units))
(defgeneric display-height (display &key units))
;; The other characteristics are CLOS accessors on BASIC-DISPLAY below.
  ; Attach top-level sheets to the display
(defgeneric sheet-attached-p (sheet))
(defgeneric attach-sheet (display sheet &rest pane-options &key frame-manager sheet-class
                          &allow-other-keys))
(defgeneric detach-sheet (display sheet))
(defgeneric note-sheet-detached (sheet))


(defclass basic-display
    (mirrored-sheet-mixin multiple-child-mixin basic-sheet display)
  ;--- If we fix sheets to have a %display slot, we'll need this slot here
  ; slot %port :: false-or(<port>) = #f, ...
  ((lock :reader display-lock :initform (%make-sheet-lock "DUIM display"))
   (orientation :accessor display-orientation :initform :default :initarg :orientation)
   (depth :accessor display-depth :initform 8)
   (units :accessor display-units :initform :device :initarg :units :type display-units)
   (pixel-width :accessor display-pixel-width :initform 1024)
   (pixel-height :accessor display-pixel-height :initform 768)
   ;; Dylan's #f = 1024 and #f = 768 are comparisons, not physical sizes.
   (mm-width :accessor display-mm-width :initform nil)
   (mm-height :accessor display-mm-height :initform nil)
   (pixels-per-point :accessor display-pixels-per-point :initform 1)))

(defclass standard-display (basic-display) ())

(defun make-display (&rest initargs)
  (apply #'make-instance 'standard-display initargs))

(defmethod initialize-instance :after ((display display) &key port)
  (check-type port port)
  (let ((initialized nil))
    (vector-push-extend display (port-displays port))
    (unwind-protect
         (progn (initialize-display port display) (setf initialized t))
      (unless initialized
        (setf (port-displays port) (delete display (port-displays port)))))))

(defmethod display ((display basic-display)) display)


; Some ports might not have a mirror for the display, so provide a
; reasonable base device transform for the display
(defmethod sheet-device-transform ((display basic-display)) +identity-transform+)

(defmethod display-width ((display basic-display) &key (units :device))
  (ecase units
    (:device (box-width (sheet-region display)))
    (:pixels (display-pixel-width display))
    (:mm (display-mm-width display))))

(defmethod display-height ((display basic-display) &key (units :device))
  (ecase units
    (:device (box-height (sheet-region display)))
    (:pixels (display-pixel-height display))
    (:mm (display-mm-height display))))


;--- Maybe this should override 'sheet-state' instead?
(defmethod sheet-mapped-p ((display basic-display)) t)

(defmethod (setf sheet-mapped-p) (mapped-p (display basic-display) &key do-repaint clear)
  (declare (ignore do-repaint clear))
  (unless mapped-p (error "Attempting to unmap the display ~S!" display))
  mapped-p)


(defmethod sheet-layed-out-p ((display basic-display)) t)

(defmethod (setf sheet-layed-out-p) (laid-out-p (display basic-display)) laid-out-p)


;/ Making displays

(defmacro with-display-locked ((object) &body body)
  `(%with-sheet-lock ((display-lock (display ,object))) ,@body))

(defun do-displays (function port)
  (map nil function (port-displays port))
  (values))

(defun find-display (&key server-path port (orientation :default) (units :device))
  (let ((port (or port (default-port :server-path server-path))))
    (with-port-locked (port)
      (or (find-if (lambda (display)
                     (display-matches-characteristics-p display :orientation orientation :units units))
                   (port-displays port))
          (make-instance (port-display-class port)
                         :port port :orientation orientation :units units)))))

(defmethod display-matches-characteristics-p ((display display) &key orientation units)
  (declare (ignore orientation units))
  t)


; Displays are always mirrored, so we don't need to propagate the
; region and transformation invalidations down the sheet hierarchy
(defmethod invalidate-cached-regions ((display display))
  (invalidate-cached-region display))

(defmethod invalidate-cached-transforms ((display display))
  (invalidate-cached-transform display))


(defmethod update-mirror-region ((port port) (sheet basic-display) mirror)
  (declare (ignore mirror))
  ; We don't currently ever ever change the region of a display...
  nil)

(defmethod update-mirror-transform ((port port) (sheet basic-display) mirror)
  (declare (ignore mirror))
  ; We don't currently ever ever change the transformation of a display...
  nil)


(defmethod port-display-class ((port port)) 'standard-display)


;/ Attaching sheets to displays

; Attach a sheet to a display, interposing a top-level sheet
(defmethod attach-sheet
    ((display display) (sheet sheet) &rest pane-options
     &key frame-manager (sheet-class 'top-level-sheet) &allow-other-keys)
  (assert frame-manager () "You need to supply a frame manager for the time being")
  (let ((options (copy-list pane-options)))
    (remf options :sheet-class)
    (let ((top-sheet (with-frame-manager (frame-manager)
                       (multiple-value-bind (width height) (box-size sheet)
                         (apply #'make-pane sheet-class
                                :region (make-bounding-box 0 0 width height)
                                :parent display options)))))
      ; Attaching the top-level pane given by the layout to the top-level
      ; sheet has the effect of attaching the whole tree to the display,
      ; which in turn mirrors the whole tree.
      (add-child top-sheet sheet)
      top-sheet)))

; Note that the sheet as been attached to the display
(defmethod note-sheet-attached ((sheet sheet))
  (do-note-sheet-attached sheet))

(defmethod do-note-sheet-attached ((sheet sheet)) nil)


; Detach a sheet from its display
(defmethod detach-sheet ((display display) (sheet sheet))
  (let ((top-sheet (top-level-sheet sheet)))
    (when top-sheet
      (assert (eq (sheet-parent top-sheet) display) ()
              "The parent of the top-level sheet should be the display")
      (remove-child display top-sheet))
    top-sheet))

; Note that the sheet as been detached from the display
(defmethod note-sheet-detached ((sheet sheet))
  (do-note-sheet-detached sheet))

(defmethod do-note-sheet-detached ((sheet sheet)) nil)


; Is the sheet attached to the display?
(defmethod sheet-attached-p ((sheet sheet))
  ; We can tell if it's attached by seeing if its port is set
  ; A slower way to do this is 'display?(parent) | sheet-attached?(parent)'
  (not (null (port sheet))))
