;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Mirrored sheets and mirrors

(define-protocol <<mirrored-sheet-protocol>>
  ; Mirroring a sheet
  getter (sheet-mirror
    sheet :: <abstract-sheet>) (=> mirror)
  getter (mirror-sheet
    mirror) (=> sheet :: <abstract-sheet>)
  setter (mirror-sheet-setter
    sheet :: <abstract-sheet> mirror) (=> sheet :: <abstract-sheet>)
  ; Sheet native and device coordinates
  ; The "ground" coordinate space for a sheet, almost always $identity-transform
  getter (sheet-native-transform
    sheet :: <abstract-sheet>) (=> transform :: <transform>)
  setter (sheet-native-transform-setter
    transform :: <transform> sheet :: <abstract-sheet>) (=> transform :: <transform>)
  ; The clipping region for a sheet in its "ground" coordinate space
  ; usually a box of (0,0, width,height).  There's no setter for this
  ; since that gets done by setting the mirror itself.
  getter (sheet-native-region
    sheet :: <abstract-sheet>) (=> region :: <region>)
  ; Returns the edges of the <bounding-box> for the sheet's native region
  ; in its "ground" coordinate space
  getter (sheet-native-edges
    sheet :: <abstract-sheet>)
 (=> left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>)
  ; Transform from sheet's coordinate space to the coordinate space of its
  ; first mirrored ancestor.  For a directly mirrored sheet, this will
  ; almost always be $identity-transform.
  getter (sheet-device-transform
    sheet :: <abstract-sheet>) (=> transform :: <transform>)
  ; The sheet's clipping region expressed in the coordinate space of its
  ; first mirrored ancestor.
  getter (sheet-device-region
    sheet :: <abstract-sheet>) (=> region :: <region>)
  getter (sheet-device-edges
    sheet :: <abstract-sheet>)
 (=> left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>)
  ; Mirror-based repainting
  ; In the X model, a repaint event comes in for every mirrored sheet.
  ; In the Windows model, a repaint event comes in for every mirrored sheet.
  ; In the Mac model, a repaint event comes in only for the top level sheet.
  ; This function should return #t for any sheet that gets automagically
  ; repainted by the native Window system, and should return #f for every
  ; sheet for which 'repaint-sheet' should arrange to call 'handle-repaint'
  function (port-handles-repaint?
    port :: <abstract-port> sheet :: <abstract-sheet>) (=> true? :: <boolean>))

(define-protocol <<mirror-protocol>>
  ; Creating and destroying mirrors
  function (make-mirror
    port :: <abstract-port> sheet :: <abstract-sheet>) (=> mirror :: <mirror>)
  function (do-make-mirror
    port :: <abstract-port> sheet :: <abstract-sheet>) (=> mirror :: <mirror>)
  function (destroy-mirror
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>) (=>)
  function (map-mirror
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>) (=>)
  function (unmap-mirror
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>) (=>)
  function (raise-mirror
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>
     &key activate?) (=>)
  function (lower-mirror
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>) (=>)
  function (mirror-visible?
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>)
 (=> true? :: <boolean>)
  function (mirror-origin
    port :: <abstract-port> sheet :: <abstract-sheet>) (=> origin)
  ; Mirror geometry
  ; Returns the region's mirror in the mirror coordinate space
  function (mirror-region
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>)
 (=> region :: <region>)
  ; Returns the coordinates of sheet's mirror's bounding box in the coordinates
  ; of the parent of the mirror, that is (left,top, right,bottom)
  function (mirror-edges
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>)
 (=> left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>)
  ; Set the edges of the sheet mirror in the coordinate space of the parent mirror.
  ;--- Should we add 'set-mirror-region' for consistency (and OpenDoc support)?
  function (set-mirror-edges
    port :: <abstract-port> sheet :: <abstract-sheet> mirror :: <mirror>
     left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>) (=>)
  ; Sheet <-> mirror synchronization
  function (note-mirror-geometry-changed
    port :: <abstract-port> sheet :: <abstract-sheet> region :: <region>) (=>)
  function (update-mirror-region
    port :: <abstract-port> sheet :: <abstract-sheet> mirror) (=>)
  function (update-mirror-transform
    port :: <abstract-port> sheet :: <abstract-sheet> mirror) (=>))


;/ Mirrored sheets

; A sealed protocol...
(defgeneric sheet-resource-id
    ((sheet <abstract-sheet>))) (=> resource-id)

(defclass <sheet-with-resource-mixin> (<abstract-sheet>) ((dylan-slot
  sealed constant slot sheet-resource-id = nil ,
    :init-keyword :resource-id)) (declare (dylan-modifiers open abstract)))

(defmethod sheet-resource-id ((sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results resource-id))
  nil)


; Another sealed protocol...
(defgeneric sheet-direct-mirror
    ((sheet <abstract-sheet>))) (=> mirror)
(defgeneric sheet-direct-mirror-setter
    (mirror (sheet <abstract-sheet>))) (=> mirror)

; This must come after <permanent-medium-mixin> in any CPL.  See the
; comments on <permanent-medium-mixin>'s class definition for why.
(defclass <mirrored-sheet-mixin> (<sheet-with-resource-mixin>) ((dylan-slot
  sealed slot sheet-direct-mirror = nil)) (declare (dylan-modifiers open abstract)))

(defmethod sheet-direct-mirror ((sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results mirror))
  nil)


(defmethod do-destroy-sheet ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results))
  (let ((_port (port sheet))))
  (let ((mirror (sheet-direct-mirror sheet))))
  (when (and _port mirror)
    (destroy-mirror _port sheet mirror))
  (next-method)                ; off to <basic-sheet>
)

; This property allows certain mirrored sheets to decline to have
; mirrors parented into them
(defmethod sheet-mirror-accepts-children?
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results (accepts-children? <boolean>)))
  (equal (logand (sheet-flags sheet) %mirror_accepts_children) %mirror_accepts_children))

(defmethod sheet-mirror-accepts-children?-setter
    ((accepts-children? <boolean>) (sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (accepts-children? <boolean>)))
  (setf (sheet-flags sheet)
    (logior (logand (sheet-flags sheet) (lognot %mirror_accepts_children))
              (cond (accepts-children? %mirror_accepts_children) (t 0))))
  accepts-children?)


;/ Native transformation, only meaningful on mirrored sheets

(defmethod sheet-native-transform
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results (transform <transform>)))
  $identity-transform)

(defmethod sheet-native-transform-setter
    ((transform <transform>) (sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (transform <transform>)))
  (funcall ; The default implementation only supports the identity transform,
  ; but back-ends can override this
  assert (identity-transform? transform)
         "The native transform %= is not the identity transform" transform)
  transform)


;/ Device transformation

(defmethod sheet-device-transform
    ((sheet <sheet>)) (declare (dylan-results (transform <transform>)))
  (sheet-device-parent-transform sheet))

(defmethod sheet-device-transform
    ((sheet <basic-sheet>)) (declare (dylan-results (transform <transform>)))
  (or (sheet-cached-device-transform sheet)
  (setf (sheet-cached-device-transform sheet) (next-method))))

(defmethod sheet-device-transform
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results (transform <transform>)))
  ; If this sheet is directly mirrored, use the mirror's native transform
  (cond ((sheet-direct-mirror sheet)
    (sheet-native-transform sheet))
  (t
    (next-method))))

(defmethod sheet-device-parent-transform
    ((sheet <sheet>)) (declare (dylan-results (transform <transform>)))
  (local (local-method parent-transform
            ((sheet <sheet>)) (declare (dylan-results (transform <transform>)))
          (let ((parent (sheet-parent sheet))))
          ; For mirrored sheets that don't accept children, we just
          ; go up the tree to find the first mirror that will
          (cond ((and (sheet-direct-mirror parent)
              (not (sheet-mirror-accepts-children? parent)))
            (compose-transforms (sheet-transform parent) (parent-transform parent)))
          (t
            (sheet-device-transform parent)))))
  (compose-transforms (sheet-transform sheet) (parent-transform sheet)))


;/ Native region, only meaningful on mirrored sheets

; This conses, but you don't much ask for the native region
; of a mirrored sheet...
(defmethod sheet-native-region
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results (region <region>)))
  (transform-region (sheet-native-transform sheet) (sheet-region sheet)))


;/ Device region

(defmethod sheet-device-region
    ((sheet <sheet>)) (declare (dylan-results (region <region>)))
  (let ((parent (sheet-device-parent sheet))))
  (region-intersection
    (transform-region (sheet-device-transform sheet) (sheet-region sheet))
     (sheet-device-region parent)))

;--- This assumes that sheet siblings do not overlap
;--- This also assumes that sheet regions are implemented by <bounding-box>
(defmethod sheet-device-region
    ((sheet <basic-sheet>)) (declare (dylan-results (region <region>)))
  (let ((region (sheet-cached-device-region sheet))))
  ; We decache the device region by setting this slot to #f...
  (dylan-case
    (or (eq region $nowhere)                ; it can happen
    (and region (not (box-invalidated? region)))) =>
      region
    region =>
      ; Be very careful not to cons.  It's worth all this hair
      ; because common operations such as scrolling invalidate
      ; this cache all the time.
      (multiple-value-bind (left top right bottom) (box-edges sheet))
      (multiple-value-bind (pleft ptop pright pbottom) (progn
            (let ((parent (sheet-device-parent sheet))))
            (let ((region (sheet-device-region parent))))
            (cond ((eq region $nowhere)
              (values 0 0 0 0))
            (t
              (box-edges region)))))
      (multiple-value-bind (valid? left top right bottom) (progn
            (multiple-value-bind (sleft stop sright sbottom) (transform-box (sheet-device-transform sheet)
                              left top right bottom))
            (ltrb-intersects-ltrb? sleft stop sright sbottom
                                  pleft ptop pright pbottom)))
      (cond (valid?
        (setf (sheet-cached-device-region sheet)        ; might cons a new region...
          (set-box-edges region left top right bottom)))
      (t
        (setf (sheet-cached-device-region sheet) $nowhere)))
    otherwise =>
      (setf (sheet-cached-device-region sheet) (next-method))))

(defmethod sheet-device-region
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results (region <region>)))
  (sheet-native-region sheet))


;/ Native edges

; Returns the edges of the <bounding-box> for the sheet's native region
(defmethod sheet-native-edges
    ((sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (transform-box (sheet-native-transform sheet) left top right bottom))


;/ Mirror region stuff

;--- Note: this doesn't behave like other 'sheet-XXX-edges' functions;
;--- it returns the edges as seen from the device parent, not as seen
;--- from the sheet itself
(defmethod sheet-device-edges
    ((sheet <sheet>))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (transform-box (sheet-device-transform sheet) left top right bottom))

(defmethod sheet-device-edges
    ((sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (transform-box (sheet-device-parent-transform sheet) left top right bottom))


; Returns the region for the sheet mirror.
; Default method makes a box from the result of (new) 'mirror-edges'
(defmethod mirror-region
    ((_port <basic-port>) (sheet <sheet>) (mirror <mirror>))
 (declare (dylan-results (region <region>)))
  (multiple-value-bind (left top right bottom) (mirror-edges _port sheet mirror))
  (make-bounding-box left top right bottom))


(defmethod mirror-origin
    ((_port <basic-port>) (sheet <sheet>)) (declare (dylan-results origin))
  :|north-west|)


;/ Finding and making mirrors

(defmethod sheet-mirror
    ((sheet <sheet>)) (declare (dylan-results (mirror (false-or <mirror>))))
  (or (sheet-direct-mirror sheet)
  (progn
      (let ((parent (sheet-device-parent sheet :error? nil))))
      (and parent (sheet-direct-mirror parent)))))

; Returns the ancestor whose mirror will be the parent for this sheet's mirror
; This is for things like Windows group boxes, where the children's mirrors are
; siblings of the group box's mirror (!)
(defun sheet-device-parent
    ((sheet <sheet>) &key (error? t))
 (declare (dylan-results (sheet (false-or <mirrored-sheet-mixin>))))
  (let ((parent (sheet-parent sheet))))
  (dylan-case
    (not parent) =>
      (and error? (error "The sheet %= has no mirrored ancestors" sheet))
    (sheet-mirror-accepts-children? parent) =>
      parent
    otherwise =>
      (sheet-device-parent parent :error? error?)))


(defmethod make-mirror
    ((_port <port>) (sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (mirror <mirror>)))
  (let ((mirror (or (sheet-direct-mirror sheet)
      (setf (sheet-direct-mirror sheet) (do-make-mirror _port sheet))))))
  ; You might think we should update the mirror regions and transforms
  ; here, but that will get taken care of by layout and space allocation
  mirror)


;/ Mirror notifications

(defmethod note-sheet-mapped ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results))
  (next-method)                ; almost certainly the method on <sheet>
  (let ((mirror (sheet-direct-mirror sheet))))
  (assert mirror
         "The sheet %= must be mirrored to map it" sheet)
  (map-mirror (port sheet) sheet mirror))

(defmethod note-sheet-unmapped ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results))
  (next-method)                ; almost certainly the method on <sheet>
  (let ((mirror (sheet-direct-mirror sheet))))
  (assert mirror
         "The sheet %= must be mirrored to unmap it" sheet)
  (unmap-mirror (port sheet) sheet mirror))


(defmethod do-note-sheet-attached ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results))
  (next-method)
  (make-mirror (port sheet) sheet))

(defmethod do-note-sheet-detached ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results))
  (next-method)
  (let ((_port (port sheet))))
  (let ((mirror (sheet-direct-mirror sheet))))
  (when (and _port mirror)
    (destroy-mirror _port sheet mirror)))


; Mirrored sheets will take care of this themselves
(defmethod repaint-within-parent
    ((sheet <mirrored-sheet-mixin>) &key (clear? t)) (declare (dylan-results))
  (ignore clear?)
  nil)


;/ Mirror geometry notifications

(defmethod note-region-changed
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror sheet))))
  (let ((_port (port sheet))))
  (when (and mirror _port)                (funcall ; can happen before attachment!
    update-mirror-region _port sheet mirror)))

(defmethod note-transform-changed
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror sheet))))
  (let ((_port (port sheet))))
  (when (and mirror _port)                (funcall ; can happen before attachment!
    update-mirror-transform _port sheet mirror)))


;--- Maybe this should get done by 'note-transform-changed',
;--- but we are trying to keep that function cheap...
(defmethod update-all-mirror-positions ((sheet <sheet>)) (declare (dylan-results))
  (do-sheet-tree (lambda (sheet)
                  (when (sheet-direct-mirror sheet)
                    (note-transform-changed sheet)))
                sheet))


; This gets called by 'note-region-changed' on mirrored sheets.
; At this point, the sheet's edges are the desired ones, and we
; have to update the mirror itself
; This default implementation ensures the native (sheet->mirror)
; transform is the identity transform
(defmethod update-mirror-region
    ((_port <port>) (sheet <mirrored-sheet-mixin>) mirror) (declare (dylan-results))
  ; Get the desired new coordinates in parent space
  (multiple-value-bind (new-left new-top new-right new-bottom) (sheet-device-edges sheet))
  ; Get the current mirror's corrdinates
  (multiple-value-bind (current-left current-top current-right current-bottom) (mirror-edges (port sheet) sheet mirror))
  (when (or (or (or (not (equal new-left current-left))
        (not (equal new-top current-top)))
        (not (equal new-right current-right)))
        (not (equal new-bottom current-bottom)))
    (set-mirror-edges (port sheet) sheet mirror
                     new-left new-top new-right new-bottom)
    (setf (sheet-native-transform sheet) $identity-transform)))

; This gets called by 'note-transform-changed' on mirrored sheets.
; At this point, the sheet's position is the desired one, and we
; have to update the mirror itself
; This default implementation ensures the native (sheet->mirror)
; transform is the identity transform
(defmethod update-mirror-transform
    ((_port <port>) (sheet <mirrored-sheet-mixin>) mirror) (declare (dylan-results))
  ; Get the desired new coordinates in parent space
  (multiple-value-bind (new-left new-top new-right new-bottom) (sheet-device-edges sheet))
  ; Get the current mirror's coordinates
  (multiple-value-bind (current-left current-top current-right current-bottom) (mirror-edges (port sheet) sheet mirror))
  (ignore current-right current-bottom)
  (when (or (not (equal new-left current-left))
        (not (equal new-top current-top)))
    (let ((width (- new-right new-left))))
    (let ((height (- new-bottom new-top))))
    (set-mirror-edges (port sheet) sheet mirror
                     new-left new-top (+ new-left width) (+ new-top height))
    (setf (sheet-native-transform sheet) $identity-transform)))

; Called from the back-ends, usually via window configuration events
(defmethod note-mirror-geometry-changed
    ((_port <port>) (sheet <mirrored-sheet-mixin>) (region <region>)) (declare (dylan-results))
  (let ((mirror (sheet-mirror sheet))))
  (when mirror
    (multiple-value-bind ((new-left <integer>) (new-top <integer>)
         (new-right <integer>) (new-bottom <integer>)) (progn
          (multiple-value-bind (left top right bottom) (box-edges region))
          (untransform-box (sheet-native-transform sheet) left top right bottom)))
    (let ((new-width (- new-right new-left))) (declare (dylan-type new-width <integer>)))
    (let ((new-height (- new-bottom new-top))) (declare (dylan-type new-height <integer>)))
    (transform-distances! (sheet-transform sheet) new-width new-height)
    (funcall ; This might well cause 'allocate-space' to run, notably when
    ; called on a top-level sheet
    set-sheet-edges sheet
                    new-left new-top
                    (+ new-left new-width) (+ new-top new-height))))


;/ Mirror-based repainting

; Unmirrored sheets need to have DUIM call 'handle-repaint' on them
(defmethod port-handles-repaint?
    ((port <port>) (sheet <sheet>)) (declare (dylan-results (true? <boolean>)))
  nil)

; For mirrored sheets, back-ends must implement their own methods!
(defmethod port-handles-repaint?
    ((port <port>) (sheet <mirrored-sheet-mixin>)) (declare (dylan-results (true? <boolean>)))
  (error "The back-end must supply a method for 'port-handles-repaint?'"))
