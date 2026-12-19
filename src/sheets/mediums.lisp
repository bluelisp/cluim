;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Output Sheets and Mediums

(in-package #:cluim)

(export '(basic-medium make-medium allocate-medium deallocate-medium attach-medium
          do-attach-medium detach-medium do-detach-medium destroy-medium
          sheet-medium sheet-has-medium-p do-with-sheet-medium find-sheet-with-medium
          sheet-with-medium-mixin permanent-medium-mixin shared-medium-mixin
          shared-medium-sheet medium-foreground medium-background medium-text-style
          medium-default-text-style medium-merged-text-style medium-brush medium-pen
          medium-transform medium-device-transform medium-clipping-region
          medium-sheet medium-drawable medium-pixmap medium-+y-upward-p
          medium-drawing-state-cache invalidate-cached-drawing-state
          +medium-brush-cached+ +medium-pen-cached+ +medium-font-cached+
          +medium-region-cached+ +medium-fully-cached+ beep do-with-drawing-options
          do-with-text-style do-with-transform force-display synchronize-display
          clear-box clear-box*))

(progn
  ; Allocation, attachment, etc.
  (defgeneric make-medium (port sheet))
  (defgeneric allocate-medium (port sheet))
  (defgeneric deallocate-medium (port medium))
  (defgeneric attach-medium (sheet medium))
  (defgeneric do-attach-medium (sheet medium))
  (defgeneric detach-medium (sheet medium))
  (defgeneric do-detach-medium (sheet medium))
  (defgeneric destroy-medium (medium))
  ; Drawing surfaces
  (defgeneric sheet-medium (sheet))
  (defgeneric (setf sheet-medium) (medium sheet))
  (defgeneric sheet-has-medium-p (sheet))
  (defgeneric do-with-sheet-medium (sheet continuation)))

(progn
  ; Accessors
  (defgeneric medium-foreground (medium))
  (defgeneric (setf medium-foreground) (value medium))
  (defgeneric medium-background (medium))
  (defgeneric (setf medium-background) (value medium))
  (defgeneric medium-text-style (medium))
  (defgeneric (setf medium-text-style) (value medium))
  (defgeneric medium-default-text-style (medium))
  (defgeneric (setf medium-default-text-style) (value medium))
  (defgeneric medium-merged-text-style (medium))
  (defgeneric (setf medium-merged-text-style) (value medium))
  (defgeneric medium-brush (medium))
  (defgeneric (setf medium-brush) (value medium))
  (defgeneric medium-pen (medium))
  (defgeneric (setf medium-pen) (value medium))
  (defgeneric medium-transform (medium))
  (defgeneric (setf medium-transform) (value medium))
  (defgeneric medium-device-transform (medium))
  (defgeneric (setf medium-device-transform) (value medium))
  (defgeneric medium-clipping-region (medium))
  (defgeneric (setf medium-clipping-region) (value medium))
  ; Drawing surfaces
  (defgeneric medium-sheet (medium))
  (defgeneric (setf medium-sheet) (value medium))
  (defgeneric medium-drawable (medium))
  (defgeneric (setf medium-drawable) (value medium))
  (defgeneric medium-pixmap (medium))
  (defgeneric (setf medium-pixmap) (value medium))
  (defgeneric medium-+y-upward-p (medium))
  (defgeneric (setf medium-+y-upward-p) (value medium))
  (defgeneric medium-drawing-state-cache (medium))
  (defgeneric (setf medium-drawing-state-cache) (value medium))
  ; Ring the bell...
  (defgeneric beep (drawable))
  ; Drawing options
  (defgeneric do-with-drawing-options (drawable continuation &rest options &key &allow-other-keys))
  (defgeneric do-with-text-style (drawable continuation text-style))
  (defgeneric do-with-transform (drawable continuation transform))
  ; Like 'force-output' and 'synchronize-output' from Streams...
  ; These can be called on sheets, mediums, or ports
  (defgeneric force-display (drawable))
  (defgeneric synchronize-display (drawable)))


;/ Output sheets

; This must come before <basic-sheet> in the CPL
(defclass sheet-with-medium-mixin (abstract-sheet) ())

(defmethod sheet-medium ((sheet sheet)) (slot-value sheet 'medium))
(defmethod (setf sheet-medium) (medium (sheet sheet))
  (setf (slot-value sheet 'medium) medium))

(define-thread-slot sheet-medium :type (or null abstract-medium) :class abstract-sheet)

; This could be called 'sheet-can-have-medium?'...
(defmethod sheet-has-medium-p
    ((sheet sheet))
  nil)

(defmethod sheet-has-medium-p
    ((sheet sheet-with-medium-mixin))
  t)

(defmethod do-destroy-sheet ((sheet sheet-with-medium-mixin))
  (let ((medium (sheet-medium sheet)))
    (when medium
      (destroy-medium medium)))
  (call-next-method)                ; off to <basic-sheet> or <mirrored-sheet-mixin>
)

(defmethod invalidate-cached-region ((sheet sheet-with-medium-mixin))
  (call-next-method)        ; off to <basic-sheet>...
  (let ((medium (sheet-medium sheet)))
    (when medium
      (invalidate-cached-region medium))))

(defmethod invalidate-cached-transform ((sheet sheet-with-medium-mixin))
  (call-next-method)        ; off to <basic-sheet>...
  (let ((medium (sheet-medium sheet)))
    (when medium
      (invalidate-cached-transform medium))))


; This must come before <mirrored-sheet-mixin> in any CPL so that
; the mirror gets created before any medium gets attached.
; This is because the medium's drawable is usually the mirror itself.
(defclass permanent-medium-mixin (sheet-with-medium-mixin) ())

; NB: _not_ 'DO-note-sheet-attached' because we want to make sure
; we happen "around" any 'do-note' methods, but the attaching of the
; medium needs to happen after mirrors are created.
(defmethod note-sheet-attached :around ((sheet permanent-medium-mixin))
  ; First call 'next-method' to make sure that the mirror has been
  ; realized at this point, if it's a mirrored sheet.  This is pretty
  ; horrible but it makes sure that things happen in the right order.
  (call-next-method)
  (setf (sheet-medium sheet) (make-medium (port sheet) sheet))
  (when (sheet-attached-p sheet)
    (attach-medium sheet (sheet-medium sheet))))

; Yes, this really is 'DO-note-sheet-detached'
(defmethod do-note-sheet-detached :before ((sheet permanent-medium-mixin))
  (when (sheet-medium sheet)
    (detach-medium sheet (sheet-medium sheet))
    (setf (sheet-medium sheet) nil)))


; One medium is shared among several closely related sheets (such as
; home-grown scroll bars).  The foreground/background/text-style must
; be the same for all the sheets.  Ditto the transformation.  The sheets
; must even share the same drawable.
(defclass shared-medium-mixin (sheet-with-medium-mixin)
  ((shared-medium-sheet :initform nil :initarg :shared-medium-sheet
                        :accessor shared-medium-sheet)))

; Note that we do not set up the value of 'sheet-medium' here --
; that will get done in 'do-with-sheet-medium'.
(defmethod do-note-sheet-attached :after ((sheet shared-medium-mixin))
  (unless (shared-medium-sheet sheet)
    (setf (shared-medium-sheet sheet) (find-sheet-with-medium (sheet-parent sheet)))))

; If 'sheet' has a medium, return it; otherwise, walk up the ancestors
; of the sheet and return the first ancestor with a medium
(defun find-sheet-with-medium (sheet)
  (loop for parent = sheet then (or (sheet-device-parent parent :error-p nil)
                                    (sheet-parent parent))
        while parent
        when (or (sheet-medium parent) (sheet-has-medium-p parent)) return parent
        finally (error "The sheet ~S has no parent with a medium" sheet)))


;/ Basic mediums

(defconstant +medium-brush-cached+ #o01)
(defconstant +medium-pen-cached+ #o02)
(defconstant +medium-font-cached+ #o04)
(defconstant +medium-region-cached+ #o10)
(defconstant +medium-fully-cached+ #o17)        ; the sum of the above

(defclass basic-medium (medium) ())

;; Existing backends also subclass MEDIUM directly. Keep the same state on
;; both kinds of medium, without requiring backend constructors to change.
(defstruct (medium-state (:conc-name %medium-))
  port
  ; Default foreground, background, and text style to #f so that
  ; port-specific resources can fill them in appropriately.  Before the
  ; medium is attached, fg/bg/text style can be seen to be #f, but real
  ; values are filled in when the medium is attached.  There is no
  ; interface that sets these values back to #f.
  foreground background text-style default-text-style
  (merged-text-style +default-text-style+)
  ; Drawing state
  (brush +foreground+)
  (pen +solid-pen+)
  (clipping-region +everywhere+)
  (transform +identity-transform+)
  (device-transform +identity-transform+)
  +y-upward-p sheet drawable
  ; A pixmap for use in "double buffering"
  pixmap
  ; A word of bits telling what bit of drawing state is cached,
  ; where 0 means the state is entirely decached
  (drawing-state-cache 0))

(defun medium-state (medium)
  (or (slot-value medium 'medium-state)
      (setf (slot-value medium 'medium-state) (make-medium-state))))

(defmethod port ((medium medium)) (%medium-port (medium-state medium)))
(defmethod (setf %port) (port (medium medium))
  (setf (%medium-port (medium-state medium)) port))

(defmethod medium-foreground ((m medium)) (%medium-foreground (medium-state m)))
(defmethod medium-background ((m medium)) (%medium-background (medium-state m)))
(defmethod medium-text-style ((m medium)) (%medium-text-style (medium-state m)))
(defmethod medium-default-text-style ((m medium)) (%medium-default-text-style (medium-state m)))
(defmethod medium-merged-text-style ((m medium)) (%medium-merged-text-style (medium-state m)))
(defmethod medium-brush ((m medium)) (%medium-brush (medium-state m)))
(defmethod medium-pen ((m medium)) (%medium-pen (medium-state m)))
(defmethod medium-transform ((m medium)) (%medium-transform (medium-state m)))
(defmethod medium-device-transform ((m medium)) (%medium-device-transform (medium-state m)))
(defmethod (setf medium-device-transform) (value (m medium))
  (setf (%medium-device-transform (medium-state m)) value))
(defmethod medium-clipping-region ((m medium)) (%medium-clipping-region (medium-state m)))
(defmethod medium-+y-upward-p ((m medium)) (%medium-+y-upward-p (medium-state m)))
(defmethod (setf medium-+y-upward-p) (value (m medium))
  (setf (%medium-+y-upward-p (medium-state m)) value))
(defmethod medium-sheet ((m medium)) (%medium-sheet (medium-state m)))
(defmethod (setf medium-sheet) (value (m medium))
  (setf (%medium-sheet (medium-state m)) value))
(defmethod medium-drawable ((m medium)) (%medium-drawable (medium-state m)))
(defmethod (setf medium-drawable) (value (m medium))
  (setf (%medium-drawable (medium-state m)) value))
(defmethod medium-pixmap ((m medium)) (%medium-pixmap (medium-state m)))
(defmethod (setf medium-pixmap) (value (m medium))
  (setf (%medium-pixmap (medium-state m)) value))
(defmethod medium-drawing-state-cache ((m medium)) (%medium-drawing-state-cache (medium-state m)))

(define-thread-slot medium-sheet :type (or null abstract-sheet) :class abstract-medium)
(define-thread-slot medium-drawable :class abstract-medium)
(define-thread-slot medium-brush :type (or brush ink (unsigned-byte 24)) :class abstract-medium)
(define-thread-slot medium-pen :type pen :class abstract-medium)
(define-thread-slot medium-text-style :type (or null text-style) :class abstract-medium)
(define-thread-slot medium-merged-text-style :type text-style :class abstract-medium)
(define-thread-slot medium-transform :type transform :class abstract-medium)
(define-thread-slot medium-device-transform :type transform :class abstract-medium)
(define-thread-slot medium-clipping-region :type region :class abstract-medium)
(define-thread-slot medium-+y-upward-p :type boolean :class abstract-medium)

(defmethod initialize-instance :after
    ((medium medium) &key port sheet drawable foreground background text-style
                          default-text-style (region +everywhere+)
                          (transform +identity-transform+))
  (when (or port sheet drawable foreground background text-style default-text-style
            (not (eq region +everywhere+)) (not (eq transform +identity-transform+)))
    (setf (slot-value medium 'medium-state)
          (make-medium-state :port port :sheet sheet :drawable drawable
                             :foreground foreground :background background
                             :text-style text-style :default-text-style default-text-style
                             :merged-text-style (or (merge-text-styles text-style default-text-style)
                                                    +default-text-style+)
                             :clipping-region region :transform transform :device-transform transform))))

(defmethod make-medium ((port port) (sheet sheet))
  (make-instance 'basic-medium :port port :sheet sheet))

(defmethod (setf medium-drawing-state-cache) (state (medium medium))
  (let ((old-state (medium-drawing-state-cache medium)))
    (unless (= state old-state)
      (unless (zerop old-state)
        (invalidate-cached-drawing-state medium state))
      (setf (%medium-drawing-state-cache (medium-state medium)) state)))
  state)

(defmethod invalidate-cached-drawing-state ((medium medium) new-state)
  (declare (ignore new-state))
  nil)

(defun decache-medium (medium bits)
  (setf (medium-drawing-state-cache medium)
        (logandc2 (medium-drawing-state-cache medium) bits)))

(defmethod (setf medium-foreground) (fg (medium medium))
  (decache-medium medium +medium-brush-cached+)
  (setf (%medium-foreground (medium-state medium)) fg))

(defmethod (setf medium-background) (bg (medium medium))
  (decache-medium medium +medium-brush-cached+)
  (setf (%medium-background (medium-state medium)) bg))

(defmethod (setf medium-text-style) (style (medium medium))
  (unless (eq style (medium-text-style medium))
    (setf (medium-merged-text-style medium)
          (or (merge-text-styles style (medium-default-text-style medium)) +default-text-style+)
          (%medium-text-style (medium-state medium)) style))
  style)

(defmethod (setf medium-default-text-style) (style (medium medium))
  (unless (eq style (medium-default-text-style medium))
    (setf (medium-merged-text-style medium)
          (or (merge-text-styles (medium-text-style medium) style) +default-text-style+)
          (%medium-default-text-style (medium-state medium)) style))
  style)

(defmethod (setf medium-merged-text-style) (style (medium medium))
  (decache-medium medium +medium-font-cached+)
  ; We don't check, but this better be a fully merged style!
  (setf (%medium-merged-text-style (medium-state medium)) style))


(defmethod (setf medium-brush) (brush (medium medium))
  (unless (eq brush (medium-brush medium))
    (decache-medium medium +medium-brush-cached+)
    (setf (%medium-brush (medium-state medium)) brush))
  brush)

(defmethod (setf medium-pen) (pen (medium medium))
  (unless (eq pen (medium-pen medium))
    (decache-medium medium +medium-pen-cached+)
    (setf (%medium-pen (medium-state medium)) pen))
  pen)

(defmethod (setf medium-transform) (transform (medium medium))
  ; The medium's device transform applies the user-level transform first,
  ; followed by the sheet's device transform
  (setf (medium-device-transform medium)
        (if (medium-sheet medium)
            (compose-transforms (sheet-device-transform (medium-sheet medium)) transform)
            transform)
        (%medium-transform (medium-state medium)) transform))

(defmethod (setf medium-clipping-region) (region (medium medium))
  (decache-medium medium +medium-region-cached+)
  (setf (%medium-clipping-region (medium-state medium)) region))


(defmethod display ((medium medium))
  (let ((sheet (medium-sheet medium)))
    (and sheet (display sheet))))


(defmethod invalidate-cached-region ((medium medium))
  (decache-medium medium +medium-region-cached+))

(defmethod invalidate-cached-transform ((medium medium))
  (setf (medium-transform medium) (medium-transform medium)))


;/ Ports vs. mediums

(defmethod allocate-medium ((port port) (sheet sheet))
  (or (pop (%medium-cache port)) (make-medium port sheet)))

(defmethod deallocate-medium ((port port) (medium medium))
  (setf (medium-sheet medium) nil)
  (push medium (%medium-cache port))
  (values))

(defmethod destroy-medium ((medium medium))
  (values))


;/ Attaching mediums to sheets

; The idea here is to go searching up the sheet hierarchy for a sheet
; with a usable medium.  Once found, we set up its critical state and
; then hope for the best...
(defmethod do-with-sheet-medium ((sheet sheet) continuation)
  (when (sheet-medium sheet)
    (return-from do-with-sheet-medium (funcall continuation (sheet-medium sheet))))
  (let ((parent (find-sheet-with-medium sheet)))
    (with-sheet-medium (medium parent)
      (let ((old-sheet (medium-sheet medium))
            (old-region (medium-clipping-region medium))
            (old-transform (medium-device-transform medium)))
        (unwind-protect
            (progn
              (setf (medium-sheet medium) sheet)
              ; Be sure the clipping region and other medium state is decached
              (setf (medium-clipping-region medium) +everywhere+
                    (medium-device-transform medium) (sheet-device-transform sheet))
              (invalidate-cached-region medium)
              (funcall continuation medium))
          (setf (medium-sheet medium) old-sheet
                (medium-clipping-region medium) old-region
                (medium-device-transform medium) old-transform))))))

(defmethod do-with-sheet-medium ((sheet sheet-with-medium-mixin) continuation)
  (if (sheet-medium sheet)
      (funcall continuation (sheet-medium sheet))
      ; Some gadgets won't have a medium while they are being created.
      ; Go get one now so that foreground/background can be decoded, etc.
      (with-temporary-medium (medium sheet)
        ; Note that we don't call 'detach-medium' because we don't want to
        ; release any of the medium's resource (GCs, etc).  This is because
        ; the medium is intended for reuse, so we'd just have to go out and
        ; get the resources again anyway.
        (unwind-protect
            (progn (setf (sheet-medium sheet) medium)
                   (attach-medium sheet medium)
                   (funcall continuation medium))
          (setf (sheet-medium sheet) nil)))))

(defmethod do-with-sheet-medium ((sheet shared-medium-mixin) continuation)
  (let ((medium (sheet-medium sheet)) (owner (shared-medium-sheet sheet)))
    ; Note that we do not go through 'attach-medium' or anything
    ; like that, since the sheets are assumed to be closely enough
    ; related that 'attach-medium' shouldn't do anything useful.
    ; This means, for example, that we might not decache the
    ; cached drawing state in the back end.
    (flet ((share (m)
             (let ((old-sheet (medium-sheet m)) (region (medium-clipping-region m))
                   (transform (medium-device-transform m)))
               (unwind-protect
                   (progn
                     ; Be sure the clipping region (and other medium state) is decached
                     (setf (sheet-medium sheet) m (medium-sheet m) sheet
                           (medium-clipping-region m) +everywhere+
                           (medium-device-transform m) (sheet-device-transform sheet))
                     (funcall continuation m))
                 (setf (sheet-medium sheet) medium (medium-sheet m) old-sheet
                       (medium-clipping-region m) region
                       (medium-device-transform m) transform)))))
      (cond ((and medium (eq sheet (medium-sheet medium))) (funcall continuation medium))
            (medium (share medium))
            ((and owner (not (eq owner sheet))) (do-with-sheet-medium owner #'share))
            (t (call-next-method))))))


(defmethod attach-medium ((sheet sheet) (medium medium))
  (setf (medium-sheet medium) sheet
        (medium-drawing-state-cache medium) 0)
  (do-attach-medium sheet medium))

(defmethod do-attach-medium ((sheet sheet) (medium medium))
  (values))

(defmethod detach-medium ((sheet sheet) (medium medium))
  (unwind-protect (do-detach-medium sheet medium)
    (setf (medium-sheet medium) nil)))

(defmethod do-detach-medium ((sheet sheet) (medium medium))
  (values))


;/ Medium-related sheet properties

(defmethod attach-medium :around ((sheet sheet) (medium medium))
  (setf (medium-device-transform medium)
        (compose-transforms (sheet-device-transform sheet) (medium-transform medium)))
  (call-next-method)
  ; If we don't have values for fg/bg/text-style, ask the port
  ; to fill them in now.  If the user explicitly specified a
  ; value, use it.
  (let ((port (port sheet)))
    (setf (medium-foreground medium) (get-default-foreground port sheet)
          (medium-background medium) (get-default-background port sheet)
          (medium-text-style medium)
          (get-default-text-style port sheet :text-style (medium-text-style medium))
          (medium-default-text-style medium)
          (get-default-text-style port sheet :text-style (medium-default-text-style medium))))
  (values))


;/ Drawing options

(defun medium-drawing-options (medium)
  (list :brush (medium-brush medium) :pen (medium-pen medium)
        :text-style (medium-text-style medium)))

(defmethod do-with-drawing-options
    ((medium medium) continuation &key brush pen text-style clipping-region transform)
  (let ((saved-brush (medium-brush medium))
        (saved-pen (medium-pen medium))
        (saved-region (medium-clipping-region medium))
        (saved-transform (medium-transform medium))
        (saved-device-transform (medium-device-transform medium)))
    (unwind-protect
        (flet ((resolve (brush)
                 (if (eq brush +foreground+) (medium-foreground medium) brush)))
          ; It's a bit ugly to have to dereference the brush here, but the
          ; potential performance gain in retaining a cached drawing state
          ; is pretty compelling...
          (when (and brush (not (eq (resolve brush) (resolve saved-brush))))
            (setf (medium-brush medium) brush))
          (when pen (setf (medium-pen medium) pen))
          (when transform
            (setf (medium-transform medium) (compose-transforms saved-transform transform)))
          (when (and clipping-region (not (eq clipping-region saved-region)))
            (setf (medium-clipping-region medium)
                  (region-intersection saved-region
                                       (transform-region (medium-transform medium) clipping-region))))
          (if text-style
              (do-with-text-style medium continuation text-style)
              (funcall continuation)))
      (unless (eq saved-transform (medium-transform medium))
        (setf (medium-transform medium) saved-transform))
      (setf (medium-device-transform medium) saved-device-transform)
      (unless (eq saved-region (medium-clipping-region medium))
        (setf (medium-clipping-region medium) saved-region))
      (setf (medium-pen medium) saved-pen
            (medium-brush medium) saved-brush))))


;/ Medium text styles

(defmethod do-with-text-style ((medium medium) continuation style)
  (if (or (null style) (eq style +null-text-style+))
      (funcall continuation)
      (let ((saved (medium-text-style medium)))
        (unwind-protect
            (progn (setf (medium-text-style medium)        ; flushes cache
                         (merge-text-styles style saved))
                   (funcall continuation))
          (setf (medium-text-style medium) saved)))))


;/ Medium transformations

(defmethod do-with-transform ((medium medium) continuation transform)
  (let ((saved-transform (medium-transform medium))
        (saved-device-transform (medium-device-transform medium)))
    (unwind-protect
        (progn
          ; That is, apply the new transform first...
          (setf (medium-transform medium) (compose-transforms saved-transform transform))
          (funcall continuation))
      (setf (medium-transform medium) saved-transform
            (medium-device-transform medium) saved-device-transform))))


; Some default methods

(defmethod beep ((medium medium))
  (beep (port medium)))

(defmethod beep ((_port port))
  nil)


(defmethod force-display ((medium medium))
  (force-display (port medium)))

(defmethod force-display ((_port port))
  nil)


(defmethod synchronize-display ((medium medium))
  (synchronize-display (port medium)))

(defmethod synchronize-display ((_port port))
  nil)


;/ Trampolines from sheets to mediums

(defmethod do-with-drawing-options
    ((sheet sheet) continuation &rest options &key &allow-other-keys)

  (declare (dynamic-extent options))
  (with-sheet-medium (medium sheet)
    (apply #'do-with-drawing-options medium continuation options)))

(defmethod do-with-transform
    ((sheet sheet) continuation (transform transform))
  (with-sheet-medium (medium sheet)
    (do-with-transform medium continuation transform)))

(defmethod do-with-text-style
    ((sheet sheet) continuation (style text-style))
  (with-sheet-medium (medium sheet)
    (do-with-text-style medium continuation style)))


(defmethod beep ((sheet sheet))
  (beep (port sheet)))

(defmethod force-display ((sheet sheet))
  (force-display (port sheet)))

(defmethod force-display ((sheet sheet-with-medium-mixin))
  (with-sheet-medium (medium sheet)
    (force-display medium)))

(defmethod synchronize-display ((sheet sheet))
  (synchronize-display (port sheet)))

(defmethod synchronize-display ((sheet sheet-with-medium-mixin))
  (with-sheet-medium (medium sheet)
    (synchronize-display medium)))


;/ CLEAR-BOX

(defmethod clear-box
    ((sheet sheet) left top right bottom)
  (with-sheet-medium (medium sheet)
    (clear-box medium left top right bottom)))

(defmethod clear-box
    ((sheet permanent-medium-mixin) left top right bottom)
  (clear-box (sheet-medium sheet) left top right bottom))

(defmethod clear-box*
    ((sheet sheet) (region region))
  (when (everywhere-p region)
    (setf region (sheet-region sheet)))
  (multiple-value-bind (left top right bottom) (box-edges region)
    (clear-box sheet left top right bottom)))

(defmethod clear-box*
    ((medium basic-medium) (region region))
  (when (everywhere-p region)
    (setf region (sheet-region (medium-sheet medium))))
  (multiple-value-bind (left top right bottom) (box-edges region)
    (clear-box medium left top right bottom)))
