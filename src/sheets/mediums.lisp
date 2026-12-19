;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Output Sheets and Mediums

(define-protocol <<output-sheet-protocol>> <<sheet-protocol>>
  ; Allocation, attachment, etc.
  function (make-medium
    port :: <abstract-port> sheet :: <abstract-sheet>)
 (=> medium :: <abstract-medium>)
  function (allocate-medium
    port :: <abstract-port> sheet :: <abstract-sheet>)
 (=> medium :: <abstract-medium>)
  function (deallocate-medium
    port :: <abstract-port> medium :: <abstract-medium>) (=>)
  function (attach-medium
    sheet :: <abstract-sheet> medium :: <abstract-medium>) (=>)
  function (do-attach-medium
    sheet :: <abstract-sheet> medium :: <abstract-medium>) (=>)
  function (detach-medium
    sheet :: <abstract-sheet> medium :: <abstract-medium>) (=>)
  function (do-detach-medium
    sheet :: <abstract-sheet> medium :: <abstract-medium>) (=>)
  function (destroy-medium medium :: <abstract-medium>) (=>)
  ; Drawing surfaces
  getter (sheet-medium
    sheet :: <abstract-sheet>) (=> medium :: (false-or <abstract-medium>))
  setter (sheet-medium-setter
    medium :: (false-or <abstract-medium>) sheet :: <abstract-sheet>)
 (=> medium :: (false-or <abstract-medium>))
  function (do-with-sheet-medium
    sheet :: <abstract-sheet> continuation :: <function>) (=> &rest values))

(define-protocol <<medium-protocol>>
  ; Accessors
  getter (medium-foreground
    medium :: <medium>) (=> foreground :: (false-or <ink>))
  setter (medium-foreground-setter
    foreground :: <ink> medium :: <medium>)
 (=> foreground :: <ink>)
  getter (medium-background
    medium :: <medium>) (=> background :: (false-or <ink>))
  setter (medium-background-setter
    background :: <ink> medium :: <medium>)
 (=> background :: <ink>)
  getter (medium-text-style
    medium :: <medium>) (=> text-style :: (false-or <text-style>))
  setter (medium-text-style-setter
    text-style :: <text-style> medium :: <medium>)
 (=> text-style :: <text-style>)
  getter (medium-default-text-style
    medium :: <medium>) (=> text-style :: (false-or <text-style>))
  setter (medium-default-text-style-setter
    text-style :: <text-style> medium :: <medium>)
 (=> text-style :: <text-style>)
  getter (medium-merged-text-style
    medium :: <medium>) (=> text-style :: <text-style>)
  getter (medium-brush
    medium :: <medium>) (=> brush :: (type-union <brush> <ink>))
  setter (medium-brush-setter
    brush :: (type-union <brush> <ink>) medium :: <medium>)
 (=> brush :: (type-union <brush> <ink>))
  getter (medium-pen
    medium :: <medium>) (=> pen :: <pen>)
  setter (medium-pen-setter
    pen :: <pen> medium :: <medium>) (=> pen :: <pen>)
  getter (medium-transform
    medium :: <medium>) (=> transform :: <transform>)
  setter (medium-transform-setter
    transform :: <transform> medium :: <medium>)
 (=> transform :: <transform>)
  getter (medium-device-transform
    medium :: <abstract-medium>) (=> transform :: <transform>)
  getter (medium-clipping-region
    medium :: <medium>) (=> region :: <region>)
  setter (medium-clipping-region-setter
    region :: <region> medium :: <medium>)
 (=> region :: <region>)
  ; Drawing surfaces
  getter (medium-sheet
    medium :: <abstract-medium>) (=> sheet :: (false-or <abstract-sheet>))
  setter (medium-sheet-setter
    sheet :: (false-or <abstract-sheet>) medium :: <abstract-medium>)
 (=> sheet :: (false-or <abstract-sheet>))
  getter (medium-drawable
    medium :: <abstract-medium>) (=> drawable)
  setter (medium-drawable-setter
    drawable medium :: <abstract-medium>) (=> drawable)
  getter (medium-pixmap
    medium :: <abstract-medium>) (=> pixmap)
  setter (medium-pixmap-setter
    pixmap medium :: <abstract-medium>) (=> pixmap)
  ; Ring the bell...
  function (beep drawable :: (type-union <drawable> <frame> <port>)) (=>)
  ; Drawing options
  function (do-with-drawing-options
    drawable :: <drawable> function :: <function> &rest options &key &allow-other-keys)
 (=> &rest values)
  function (do-with-text-style
    drawable :: <drawable> function :: <function> text-style)
 (=> &rest values)
  function (do-with-transform
    drawable :: <drawable> function :: <function> transform)
 (=> &rest values)
  ; Like 'force-output' and 'synchronize-output' from Streams...
  ; These can be called on sheets, mediums, or ports
  function (force-display drawable :: (type-union <drawable> <frame> <port>)) (=>)
  function (synchronize-display drawable :: (type-union <drawable> <frame> <port>)) (=>))


;/ Output sheets

; This must come before <basic-sheet> in the CPL
(defclass <sheet-with-medium-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot sheet-medium :: false-or (<medium>) = nil)) (declare (dylan-modifiers open abstract)))

(define-thread-slot sheet-medium :: false-or (<abstract-medium>) of <abstract-sheet>)

; This could be called 'sheet-can-have-medium?'...
(defmethod sheet-has-medium?
    ((sheet <sheet>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod sheet-has-medium?
    ((sheet <sheet-with-medium-mixin>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod do-destroy-sheet ((sheet <sheet-with-medium-mixin>)) (declare (dylan-results))
  (let ((medium (sheet-medium sheet))))
  (when medium
    (destroy-medium medium))
  (next-method)                ; off to <basic-sheet> or <mirrored-sheet-mixin>
)

(defmethod invalidate-cached-region ((sheet <sheet-with-medium-mixin>)) (declare (dylan-results))
  (next-method)        ; off to <basic-sheet>...
  (let ((medium (sheet-medium sheet))))
  (when medium
    (invalidate-cached-region medium)))

(defmethod invalidate-cached-transform ((sheet <sheet-with-medium-mixin>)) (declare (dylan-results))
  (next-method)        ; off to <basic-sheet>...
  (let ((medium (sheet-medium sheet))))
  (when medium
    (invalidate-cached-transform medium)))


; This must come before <mirrored-sheet-mixin> in any CPL so that
; the mirror gets created before any medium gets attached.
; This is because the medium's drawable is usually the mirror itself.
(defclass <permanent-medium-mixin> (<sheet-with-medium-mixin>) () (declare (dylan-modifiers open abstract)))

; NB: _not_ 'DO-note-sheet-attached' because we want to make sure
; we happen "around" any 'do-note' methods, but the attaching of the
; medium needs to happen after mirrors are created.
(defmethod note-sheet-attached ((sheet <permanent-medium-mixin>)) (declare (dylan-results))
  (funcall ; First call 'next-method' to make sure that the mirror has been
  ; realized at this point, if it's a mirrored sheet.  This is pretty
  ; horrible but it makes sure that things happen in the right order.
  next-method)
  (setf (sheet-medium sheet) (make-medium (port sheet) sheet))
  (when (sheet-attached? sheet)
    (attach-medium sheet (sheet-medium sheet))))

; Yes, this really is 'DO-note-sheet-detached'
(defmethod do-note-sheet-detached ((sheet <permanent-medium-mixin>)) (declare (dylan-results))
  (when (sheet-medium sheet)
    (detach-medium sheet (sheet-medium sheet))
    (setf (sheet-medium sheet) nil)))


; One medium is shared among several closely related sheets (such as
; home-grown scroll bars).  The foreground/background/text-style must
; be the same for all the sheets.  Ditto the transformation.  The sheets
; must even share the same drawable.
(defclass <shared-medium-mixin> (<sheet-with-medium-mixin>) ((dylan-slot
  sealed slot shared-medium-sheet = nil ,
    :init-keyword :shared-medium-sheet)) (declare (dylan-modifiers open abstract)))

; Note that we do not set up the value of 'sheet-medium' here --
; that will get done in 'do-with-sheet-medium'.
(defmethod do-note-sheet-attached ((sheet <shared-medium-mixin>)) (declare (dylan-results))
  (next-method)
  (unless (shared-medium-sheet sheet)
    (setf (shared-medium-sheet sheet) (find-sheet-with-medium sheet))))

; If 'sheet' has a medium, return it; otherwise, walk up the ancestors
; of the sheet and return the first ancestor with a medium
(defun find-sheet-with-medium
    ((sheet <sheet>)) (declare (dylan-results (sheet <sheet>)))
  (let ((parent (progn
                 (loop for parent = sheet then sheet-device-parent (parent) ,
                      :until ~ parent | sheet-has-medium? (parent) do
                 finally parent)))))
  (assert parent
         "The sheet %= has no parent with a medium" sheet)
  parent)


;/ Basic mediums

(defconstant $medium-brush-cached #o01 (declare (dylan-type $medium-brush-cached <integer>)))
(defconstant $medium-pen-cached #o02 (declare (dylan-type $medium-pen-cached <integer>)))
(defconstant $medium-font-cached #o04 (declare (dylan-type $medium-font-cached <integer>)))
(defconstant $medium-region-cached #o10 (declare (dylan-type $medium-region-cached <integer>)))
(defconstant $medium-fully-cached #o17 (declare (dylan-type $medium-fully-cached <integer>)))        ; the sum of the above

(defclass <basic-medium> (<medium>) ((dylan-slot
  sealed slot port :: false-or (<port>) = nil ,
    :init-keyword :port ,
    :setter %port-setter) (dylan-slot
  ; Default foreground, background, and text style to #f so that
  ; port-specific resources can fill them in appropriately.  Before the
  ; medium is attached, fg/bg/text style can be seen to be #f, but real
  ; values are filled in when the medium is attached.  There is no
  ; interface that sets these values back to #f.
  sealed slot medium-foreground :: false-or (<ink>) = nil ,
    :init-keyword :foreground ,
    :setter %foreground-setter) (dylan-slot
  sealed slot medium-background :: false-or (<ink>) = nil ,
    :init-keyword :background ,
    :setter %background-setter) (dylan-slot
  sealed slot medium-text-style :: false-or (<text-style>) = nil ,
    :setter %text-style-setter) (dylan-slot
  sealed slot medium-default-text-style :: false-or (<text-style>) = nil ,
    :setter %default-text-style-setter) (dylan-slot
  sealed slot medium-merged-text-style :: <text-style> = $default-text-style ,
    :setter %merged-text-style-setter) (dylan-slot
  ; Drawing state
  sealed slot medium-brush :: type-union (<standard-brush> , <ink>) = $foreground ,
    :setter %brush-setter) (dylan-slot
  sealed slot medium-pen :: <standard-pen> = $solid-pen ,
    :setter %pen-setter) (dylan-slot
  sealed slot medium-clipping-region :: <region> = $everywhere ,
    :init-keyword :region ,
    :setter %clipping-region-setter) (dylan-slot
  sealed slot medium-transform :: <transform> = $identity-transform ,
    :init-keyword :transform ,
    :setter %transform-setter) (dylan-slot
  sealed slot medium-device-transform :: <transform> = $identity-transform) (dylan-slot
  sealed slot medium-+y-upward? :: <boolean> = nil) (dylan-slot
  sealed slot medium-sheet :: false-or (<sheet>) = nil ,
    :init-keyword :sheet) (dylan-slot
  sealed slot medium-drawable = nil ,
    :init-keyword :drawable) (dylan-slot
  ; A pixmap for use in "double buffering"
  sealed slot medium-pixmap = nil) (dylan-slot
  ; A word of bits telling what bit of drawing state is cached,
  ; where 0 means the state is entirely decached
  sealed slot medium-drawing-state-cache :: <integer> = 0 ,
    :setter %medium-drawing-state-cache-setter)) (declare (dylan-modifiers open abstract primary)))

(define-thread-slot medium-sheet :: false-or (<abstract-sheet>) of <abstract-medium>)
(define-thread-slot medium-drawable of <abstract-medium>)
(define-thread-slot medium-brush :: type-union (<brush> , <ink>) of <abstract-medium>)
(define-thread-slot medium-pen :: <pen> of <abstract-medium>)
(define-thread-slot medium-text-style :: false-or (<text-style>) of <abstract-medium>)
(define-thread-slot medium-merged-text-style :: <text-style> of <abstract-medium>)
(define-thread-slot medium-transform :: <transform> of <abstract-medium>)
(define-thread-slot medium-device-transform :: <transform> of <abstract-medium>)
(define-thread-slot medium-clipping-region :: <region> of <abstract-medium>)
(define-thread-slot medium-+y-upward? :: <boolean> of <abstract-medium>)

(defmethod make
    ((class (eql <medium>)) &key port sheet) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (medium <medium>)))
  (make-medium port sheet))

(defmethod medium-drawing-state-cache-setter
    ((state <integer>) (medium <basic-medium>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (state <integer>)))
  (let ((old-state (medium-drawing-state-cache medium))) (declare (dylan-type old-state <integer>)))
  (unless (equal state old-state)
    (when (not (equal old-state 0))
      (invalidate-cached-drawing-state medium state))
    (setf (%medium-drawing-state-cache medium) state))
  state)

(defmethod invalidate-cached-drawing-state
    ((medium <medium>) (new-state <integer>)) (declare (dylan-results))
  (ignore new-state)
  nil)


(defmethod medium-foreground-setter
    ((fg <ink>) (medium <basic-medium>)) (declare (dylan-results (foreground <ink>)))
  (setf (medium-drawing-state-cache medium)
    (logand (medium-drawing-state-cache medium) (lognot $medium-brush-cached)))
  (setf (%foreground medium) fg))

(defmethod medium-background-setter
    ((bg <ink>) (medium <basic-medium>)) (declare (dylan-results (background <ink>)))
  (setf (medium-drawing-state-cache medium)
    (logand (medium-drawing-state-cache medium) (lognot $medium-brush-cached)))
  (setf (%background medium) bg))

(defmethod medium-text-style-setter
    ((text-style <text-style>) (medium <basic-medium>)) (declare (dylan-results (text-style <text-style>)))
  (unless (eq text-style (medium-text-style medium))
    (setf (medium-merged-text-style medium)
      (merge-text-styles text-style (medium-default-text-style medium)))
    (setf (%text-style medium) text-style))
  text-style)

(defmethod medium-default-text-style-setter
    ((text-style <text-style>) (medium <basic-medium>)) (declare (dylan-results (text-style <text-style>)))
  (unless (eq text-style (medium-default-text-style medium))
    (when (medium-text-style medium)
      (setf (medium-merged-text-style medium)
        (merge-text-styles (medium-text-style medium) text-style)))
    (setf (%default-text-style medium) text-style))
  text-style)

(defmethod medium-merged-text-style-setter
    ((text-style <text-style>) (medium <basic-medium>)) (declare (dylan-results (text-style <text-style>)))
  (setf (medium-drawing-state-cache medium)
    (logand (medium-drawing-state-cache medium) (lognot $medium-font-cached)))
  (setf (%merged-text-style ; We don't check, but this better be a fully merged style!
  medium) text-style))


(defmethod medium-brush-setter
    ((brush (type-union <standard-brush> <ink>)) (medium <basic-medium>))
 (declare (dylan-results (brush (type-union <standard-brush> <ink>))))
  (unless (eq brush (medium-brush medium))
    (setf (medium-drawing-state-cache medium)
      (logand (medium-drawing-state-cache medium) (lognot $medium-brush-cached)))
    (setf (%brush medium) brush))
  brush)

(defmethod medium-pen-setter
    ((pen <standard-pen>) (medium <basic-medium>))
 (declare (dylan-results (pen <standard-pen>)))
  (unless (eq pen (medium-pen medium))
    (setf (medium-drawing-state-cache medium)
      (logand (medium-drawing-state-cache medium) (lognot $medium-pen-cached)))
    (setf (%pen medium) pen))
  pen)

(defmethod medium-transform-setter
    ((transform <transform>) (medium <basic-medium>)) (declare (dylan-results (transform <transform>)))
  (setf (funcall ; The medium's device transform applies the user-level transform first,
  ; followed by the sheet's device transform
  medium-device-transform medium)
    (compose-transforms (sheet-device-transform (medium-sheet medium)) transform))
  (setf (%transform medium) transform))

(defmethod medium-clipping-region-setter
    ((region <region>) (medium <basic-medium>)) (declare (dylan-results (region <region>)))
  (setf (medium-drawing-state-cache medium)
    (logand (medium-drawing-state-cache medium) (lognot $medium-region-cached)))
  (setf (%clipping-region medium) region))


(defmethod display ((medium <basic-medium>)) (declare (dylan-results (display (false-or <display>))))
  (let ((sheet (medium-sheet medium))))
  (and sheet (display sheet)))


(defmethod invalidate-cached-region ((medium <medium>)) (declare (dylan-results))
  nil)

(defmethod invalidate-cached-transform ((medium <medium>)) (declare (dylan-results))
  (setf (medium-device-transform medium)
    (compose-transforms (sheet-device-transform (medium-sheet medium))
                          (medium-transform medium))))


;/ Ports vs. mediums

(defmethod allocate-medium
    ((_port <basic-port>) (sheet <sheet>)) (declare (dylan-results (medium <medium>)))
  (cond ((empty? (%medium-cache _port))
    (make-medium _port sheet))
  (t
    (pop (%medium-cache _port)))))

(defmethod deallocate-medium
    ((_port <basic-port>) (medium <medium>)) (declare (dylan-results))
  (setf (medium-sheet medium) nil)
  (push (%medium-cache _port) medium))

(defmethod destroy-medium ((medium <medium>)) (declare (dylan-results))
  nil)


;/ Attaching mediums to sheets

; The idea here is to go searching up the sheet hierarchy for a sheet
; with a usable medium.  Once found, we set up its critical state and
; then hope for the best...
(defmethod do-with-sheet-medium
    ((sheet <sheet>) (continuation <function>)) (declare (dylan-results &rest values))
  (dynamic-extent continuation)
  (let ((parent (find-sheet-with-medium sheet))))
  (with-sheet-medium (equal medium parent)
    (let ((old-sheet (medium-sheet medium))))
    (let ((old-region (medium-clipping-region medium))))
    (let ((old-transform (medium-device-transform medium))))
    (block
      (setf (medium-sheet medium) sheet)
      (setf (funcall ; Be sure the clipping region and other medium state is decached
      medium-clipping-region medium) $everywhere)
      (setf (medium-device-transform medium) (sheet-device-transform sheet))
      (invalidate-cached-region medium)
      (continuation medium)
    (dylan-cleanup
      (setf (medium-sheet medium) old-sheet)
      (setf (medium-clipping-region medium) old-region)
      (setf (medium-device-transform medium) old-transform)))))

(defmethod do-with-sheet-medium
    ((sheet <sheet-with-medium-mixin>) (continuation <function>)) (declare (dylan-results &rest values))
  (dynamic-extent continuation)
  (let ((medium (sheet-medium sheet))))
  (cond (medium
    (continuation medium))
  (t
    ; Some gadgets won't have a medium while they are being created.
    ; Go get one now so that foreground/background can be decoded, etc.
    (with-temporary-medium (equal medium sheet)
      ; Note that we don't call 'detach-medium' because we don't want to
      ; release any of the medium's resource (GCs, etc).  This is because
      ; the medium is intended for reuse, so we'd just have to go out and
      ; get the resources again anyway.
      (dynamic-bind (equal (sheet-medium sheet) medium)
        (attach-medium sheet medium)
        (continuation medium))))))

(defmethod do-with-sheet-medium
    ((sheet <shared-medium-mixin>) (continuation <function>)) (declare (dylan-results &rest values))
  (dynamic-extent continuation)
  (let ((medium (sheet-medium sheet))))
  (cond (medium
    ; Note that we do not go through 'attach-medium' or anything
    ; like that, since the sheets are assumed to be closely enough
    ; related that 'attach-medium' shouldn't do anything useful.
    ; This means, for example, that we might not decache the
    ; cached drawing state in the back end.
    (dynamic-bind (equal (sheet-medium sheet) medium)
                  (equal (medium-sheet medium) sheet)
      (setf (funcall ; Be sure the clipping region (and other medium state) is decached
      medium-clipping-region medium) $everywhere)
      (setf (medium-device-transform medium) (sheet-device-transform sheet))
      (continuation medium)))
  (t
    (next-method))))


(defmethod attach-medium ((sheet <sheet>) (medium <medium>)) (declare (dylan-results))
  (setf (medium-sheet medium) sheet)
  (setf (medium-drawing-state-cache medium) 0)
  (do-attach-medium sheet medium))

(defmethod do-attach-medium ((sheet <sheet>) (medium <medium>)) (declare (dylan-results))
  nil)

(defmethod detach-medium ((sheet <sheet>) (medium <medium>)) (declare (dylan-results))
  (do-detach-medium sheet medium))

(defmethod do-detach-medium ((sheet <sheet>) (medium <medium>)) (declare (dylan-results))
  nil)


;/ Medium-related sheet properties

(defmethod attach-medium
    ((sheet <sheet>) (medium <basic-medium>)) (declare (dylan-results))
  (setf (medium-device-transform medium) (sheet-device-transform sheet))
  (next-method)
  ; If we don't have values for fg/bg/text-style, ask the port
  ; to fill them in now.  If the user explicitly specified a
  ; value, use it.
  (let ((_port (port sheet))))
  (setf (%foreground medium) (get-default-foreground _port sheet))
  (setf (%background medium) (get-default-background _port sheet))
  (setf (%text-style medium)
    (get-default-text-style _port sheet :text-style (medium-text-style medium)))
  (setf (%default-text-style medium)
    (get-default-text-style _port sheet :text-style (medium-default-text-style medium)))
  (setf (medium-merged-text-style medium)
    (merge-text-styles (medium-text-style medium) (medium-default-text-style medium))))


;/ Drawing options

(defmethod do-with-drawing-options
    ((medium <basic-medium>) (continuation <function>)
     &key brush pen text-style clipping-region transform) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (let ((saved-brush (medium-brush medium))))
  (let ((saved-pen (medium-pen medium))))
  (let ((saved-region (medium-clipping-region medium))))
  (let ((saved-transform (medium-transform medium))))
  (let ((saved-device-transform (medium-device-transform medium))))
  (let ((changed 0)) (declare (dylan-type changed <integer>)))
  (block
    ; It's a bit ugly to have to dereference the brush here, but the
    ; potential performance gain in retaining a cached drawing state
    ; is pretty compelling...
    (let ((new-brush (cond ((eq brush $foreground) (medium-foreground medium)) (t brush)))))
    (let ((old-brush (cond ((eq saved-brush $foreground) (medium-foreground medium)) (t saved-brush)))))
    (when (and brush (not (eq new-brush old-brush)))
      (setf changed (logior changed $medium-brush-cached))
      (setf (%brush medium) brush))
    (when (and pen (not (eq pen saved-pen)))
      (setf changed (logior changed $medium-pen-cached))
      (setf (%pen medium) pen))
    (when transform
      (setf (medium-transform medium) (compose-transforms saved-transform transform)))
    (when (and clipping-region (not (eq clipping-region saved-region)))
      (setf changed (logior changed $medium-region-cached))
      (setf (%clipping-region medium)
        (region-intersection
             saved-region
              (transform-region (medium-transform medium) clipping-region))))
    (when (not (equal changed 0))
      (setf (medium-drawing-state-cache medium)
        (logand (medium-drawing-state-cache medium) (lognot changed))))
    (cond (text-style
      (do-with-text-style medium continuation text-style))
    (t
      (continuation)))
  (dylan-cleanup
    (setf (%transform medium) saved-transform)
    (setf (medium-device-transform medium) saved-device-transform)
    (setf (%clipping-region medium) saved-region)
    (setf (%pen medium) saved-pen)
    (setf (%brush medium) saved-brush)
    (when (not (equal changed 0))
      (setf (medium-drawing-state-cache medium)
        (logand (medium-drawing-state-cache medium) (lognot changed)))))))


;/ Medium text styles

(defmethod do-with-text-style
    ((medium <basic-medium>) (continuation <function>) (style <text-style>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (cond ((or (not style) (eq style $null-text-style))
    (continuation))
  (t
    (dynamic-bind (equal (medium-text-style medium)        ; flushes cache
                    (merge-text-styles style (medium-text-style medium)))
      (continuation)))))


;/ Medium transformations

(defmethod do-with-transform
    ((medium <basic-medium>) (continuation <function>) (transform <transform>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (let ((saved-transform (medium-transform medium))))
  (let ((saved-device-transform (medium-device-transform medium))))
  (block
    (setf (funcall ; That is, apply the new transform first...
    medium-transform medium) (compose-transforms saved-transform transform))
    (continuation)
  (dylan-cleanup
    (setf (%transform medium) saved-transform)
    (setf (medium-device-transform medium) saved-device-transform))))


; Some default methods

(defmethod beep ((medium <medium>)) (declare (dylan-results))
  (beep (port medium)))

(defmethod beep ((_port <port>)) (declare (dylan-results))
  nil)


(defmethod force-display ((medium <medium>)) (declare (dylan-results))
  (force-display (port medium)))

(defmethod force-display ((_port <port>)) (declare (dylan-results))
  nil)


(defmethod synchronize-display ((medium <medium>)) (declare (dylan-results))
  (synchronize-display (port medium)))

(defmethod synchronize-display ((_port <port>)) (declare (dylan-results))
  nil)


;/ Trampolines from sheets to mediums

(defmethod do-with-drawing-options
    ((sheet <sheet>) (continuation <function>) &rest options &key)
 (declare (dylan-results &rest values))
  (dynamic-extent options)
  (with-sheet-medium (equal medium sheet)
    (apply do-with-drawing-options medium continuation options)))

(defmethod do-with-transform
    ((sheet <sheet>) (continuation <function>) (transform <transform>))
 (declare (dylan-results &rest values))
  (with-sheet-medium (equal medium sheet)
    (do-with-transform medium continuation transform)))

(defmethod do-with-text-style
    ((sheet <sheet>) (continuation <function>) (style <text-style>))
 (declare (dylan-results &rest values))
  (with-sheet-medium (equal medium sheet)
    (do-with-text-style medium continuation style)))


(defmethod beep ((sheet <sheet>)) (declare (dylan-results))
  (beep (port sheet)))

(defmethod force-display ((sheet <sheet>)) (declare (dylan-results))
  (force-display (port sheet)))

(defmethod force-display ((sheet <sheet-with-medium-mixin>)) (declare (dylan-results))
  (with-sheet-medium (equal medium sheet)
    (force-display medium)))

(defmethod synchronize-display ((sheet <sheet>)) (declare (dylan-results))
  (synchronize-display (port sheet)))

(defmethod synchronize-display ((sheet <sheet-with-medium-mixin>)) (declare (dylan-results))
  (with-sheet-medium (equal medium sheet)
    (synchronize-display medium)))


;/ CLEAR-BOX

(defmethod clear-box
    ((sheet <sheet>) left top right bottom) (declare (dylan-results))
  (with-sheet-medium (equal medium sheet)
    (clear-box medium left top right bottom)))

(defmethod clear-box
    ((sheet <permanent-medium-mixin>) left top right bottom) (declare (dylan-results))
  (clear-box (sheet-medium sheet) left top right bottom))

(defmethod clear-box*
    ((sheet <sheet>) (region <region>)) (declare (dylan-results))
  (when (everywhere? region)
    (setf region (sheet-region sheet)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (clear-box sheet left top right bottom))

(defmethod clear-box*
    ((medium <basic-medium>) (region <region>)) (declare (dylan-results))
  (when (everywhere? region)
    (setf region (sheet-region (medium-sheet medium))))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (clear-box medium left top right bottom))
