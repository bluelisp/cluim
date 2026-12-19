;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Mirrored sheets and mirrors

(in-package #:cluim)

(export '(sheet-with-resource-mixin mirrored-sheet-mixin basic-mirror sheet-resource-id
          sheet-mirror sheet-direct-mirror mirror-sheet sheet-mirror-accepts-children-p
          sheet-native-transform sheet-native-region sheet-native-edges
          sheet-device-transform sheet-device-parent-transform sheet-device-parent
          sheet-device-region sheet-device-edges port-handles-repaint-p
          make-mirror do-make-mirror destroy-mirror map-mirror unmap-mirror
          raise-mirror lower-mirror mirror-visible-p mirror-origin mirror-region
          mirror-edges set-mirror-edges note-mirror-geometry-changed
          update-mirror-region update-mirror-transform update-all-mirror-positions))

;; Mirrored sheet protocol
  ; Mirroring a sheet
  (defgeneric sheet-mirror (sheet))
  (defgeneric mirror-sheet (mirror))
  (defgeneric (setf mirror-sheet) (sheet mirror))
  ; Sheet native and device coordinates
  ; The "ground" coordinate space for a sheet, almost always $identity-transform
  (defgeneric sheet-native-transform (sheet))
  (defgeneric (setf sheet-native-transform) (transform sheet))
  ; The clipping region for a sheet in its "ground" coordinate space
  ; usually a box of (0,0, width,height).  There's no setter for this
  ; since that gets done by setting the mirror itself.
  (defgeneric sheet-native-region (sheet))
  ; Returns the edges of the <bounding-box> for the sheet's native region
  ; in its "ground" coordinate space
  (defgeneric sheet-native-edges (sheet))
  ; Transform from sheet's coordinate space to the coordinate space of its
  ; first mirrored ancestor.  For a directly mirrored sheet, this will
  ; almost always be $identity-transform.
  (defgeneric sheet-device-transform (sheet))
  ; The sheet's clipping region expressed in the coordinate space of its
  ; first mirrored ancestor.
  (defgeneric sheet-device-region (sheet))
  (defgeneric sheet-device-edges (sheet))
  ; Mirror-based repainting
  ; In the X model, a repaint event comes in for every mirrored sheet.
  ; In the Windows model, a repaint event comes in for every mirrored sheet.
  ; In the Mac model, a repaint event comes in only for the top level sheet.
  ; This function should return #t for any sheet that gets automagically
  ; repainted by the native Window system, and should return #f for every
  ; sheet for which 'repaint-sheet' should arrange to call 'handle-repaint'
  (defgeneric port-handles-repaint-p (port sheet))

;; Mirror protocol
  ; Creating and destroying mirrors
  (defgeneric make-mirror (port sheet))
  (defgeneric do-make-mirror (port sheet))
  (defgeneric destroy-mirror (port sheet mirror))
  (defgeneric map-mirror (port sheet mirror))
  (defgeneric unmap-mirror (port sheet mirror))
  (defgeneric raise-mirror (port sheet mirror &key activate))
  (defgeneric lower-mirror (port sheet mirror))
  (defgeneric mirror-visible-p (port sheet mirror))
  (defgeneric mirror-origin (port sheet))
  ; Mirror geometry
  ; Returns the region's mirror in the mirror coordinate space
  (defgeneric mirror-region (port sheet mirror))
  ; Returns the coordinates of sheet's mirror's bounding box in the coordinates
  ; of the parent of the mirror, that is (left,top, right,bottom)
  (defgeneric mirror-edges (port sheet mirror))
  ; Set the edges of the sheet mirror in the coordinate space of the parent mirror.
  ;--- Should we add 'set-mirror-region' for consistency (and OpenDoc support)?
  (defgeneric set-mirror-edges (port sheet mirror left top right bottom))
  ; Sheet <-> mirror synchronization
  (defgeneric note-mirror-geometry-changed (port sheet region))
  (defgeneric update-mirror-region (port sheet mirror))
  (defgeneric update-mirror-transform (port sheet mirror))


;/ Mirrored sheets

; A sealed protocol...
(defgeneric sheet-resource-id (sheet))

(defclass sheet-with-resource-mixin (abstract-sheet)
  ((resource-id :initarg :resource-id :initform nil :reader sheet-resource-id)))

(defmethod sheet-resource-id ((sheet sheet))
  nil)


; Another sealed protocol...
(defgeneric sheet-direct-mirror (sheet))
(defgeneric (setf sheet-direct-mirror) (mirror sheet))

(defclass basic-mirror (mirror)
  ((sheet :initarg :sheet :initform nil :accessor mirror-sheet)))

; This must come after <permanent-medium-mixin> in any CPL.  See the
; comments on <permanent-medium-mixin>'s class definition for why.
;; Ordinary portable widgets can also acquire a mirror at realization.
;; The shared direct-mirror slot therefore lives on SHEET.
(defclass mirrored-sheet-mixin (sheet-with-resource-mixin) ())

(defmethod sheet-direct-mirror ((sheet sheet))
  (slot-value sheet 'direct-mirror))

(defmethod (setf sheet-direct-mirror) (mirror (sheet sheet))
  (check-type mirror (or null mirror))
  (let ((old (sheet-direct-mirror sheet)))
    (unless (eq old mirror)
      (when (and mirror (mirror-sheet mirror) (not (eq sheet (mirror-sheet mirror))))
        (error "Mirror ~S already belongs to ~S" mirror (mirror-sheet mirror)))
      (when old (setf (mirror-sheet old) nil))
      (setf (slot-value sheet 'direct-mirror) nil)
      (invalidate-cached-transforms sheet)
      (when mirror (setf (mirror-sheet mirror) sheet))
      (setf (slot-value sheet 'direct-mirror) mirror)))
  mirror)


(defmethod do-destroy-sheet :before ((sheet sheet))
  (let ((port (port sheet))
        (mirror (sheet-direct-mirror sheet)))
    (when (and port mirror)
      (destroy-mirror port sheet mirror)))) ; off to <basic-sheet>

; This property allows certain mirrored sheets to decline to have
; mirrors parented into them
(defmethod sheet-mirror-accepts-children-p :around ((sheet sheet))
  (if (or (sheet-direct-mirror sheet) (typep sheet 'mirrored-sheet-mixin))
      (logtest (sheet-flags sheet) %mirror_accepts_children)
      (call-next-method)))

(defmethod (setf sheet-mirror-accepts-children-p) (accepts-p (sheet sheet))
  (setf (sheet-flags sheet)
        (logior (logandc2 (sheet-flags sheet) %mirror_accepts_children)
                (if accepts-p %mirror_accepts_children 0)))
  (map nil #'invalidate-cached-transforms (sheet-children sheet))
  accepts-p)


;/ Native transformation, only meaningful on mirrored sheets

(defmethod sheet-native-transform ((sheet sheet))
  +identity-transform+)

(defmethod (setf sheet-native-transform) ((transform transform) (sheet sheet))
  ; The default implementation only supports the identity transform,
  ; but back-ends can override this
  (assert (identity-transform-p transform) ()
          "The native transform ~S is not the identity transform" transform)
  transform)


;/ Device transformation

(defmethod sheet-cached-device-transform ((sheet sheet))
  (slot-value sheet 'cached-device-transform))

(defmethod (setf sheet-cached-device-transform) (value (sheet sheet))
  (setf (slot-value sheet 'cached-device-transform) value))

(defmethod sheet-cached-device-region ((sheet sheet))
  (slot-value sheet 'cached-device-region))

(defmethod (setf sheet-cached-device-region) (value (sheet sheet))
  (setf (slot-value sheet 'cached-device-region) value))

(defmethod sheet-device-transform ((sheet sheet))
  ; If this sheet is directly mirrored, use the mirror's native transform
  (if (sheet-direct-mirror sheet)
      (sheet-native-transform sheet)
      (or (sheet-cached-device-transform sheet)
          (setf (sheet-cached-device-transform sheet)
                (sheet-device-parent-transform sheet)))))

(defmethod sheet-device-parent-transform ((sheet sheet))
  (labels ((parent-transform (sheet)
             (let ((parent (sheet-parent sheet)))
               ; For mirrored sheets that don't accept children, we just
               ; go up the tree to find the first mirror that will
               (cond ((null parent) +identity-transform+)
                     ((and (sheet-direct-mirror parent)
                           (not (sheet-mirror-accepts-children-p parent)))
                      (compose-transforms (parent-transform parent) (sheet-transform parent)))
                     (t (sheet-device-transform parent))))))
    ;; CL COMPOSE-TRANSFORMS takes the outer transform first.
    (compose-transforms (parent-transform sheet) (sheet-transform sheet))))


;/ Native region, only meaningful on mirrored sheets

; This conses, but you don't much ask for the native region
; of a mirrored sheet...
(defmethod sheet-native-region ((sheet sheet))
  (transform-region (sheet-native-transform sheet) (sheet-region sheet)))


;/ Device region

(defmethod sheet-device-region ((sheet sheet))
  (let ((parent (sheet-device-parent sheet :error-p nil))
        (region (transform-region (sheet-device-transform sheet) (sheet-region sheet))))
    (if parent (region-intersection region (sheet-device-region parent)) region)))
;--- This assumes that sheet siblings do not overlap
;--- This also assumes that sheet regions are implemented by <bounding-box>
(defmethod sheet-device-region :around ((sheet sheet))
  (let ((region (sheet-cached-device-region sheet)))
    ; We decache the device region by setting this slot to #f...
    (cond ((sheet-direct-mirror sheet) (sheet-native-region sheet))
          ((or (eq region +nowhere+)                ; it can happen
               (and region (not (box-invalidated-p region))))
           region)
          ((and region (sheet-device-parent sheet :error-p nil))
           ; Be very careful not to cons.  It's worth all this hair
           ; because common operations such as scrolling invalidate
           ; this cache all the time.
           (let ((clip (sheet-device-region (sheet-device-parent sheet))))
             (multiple-value-bind (valid-p left top right bottom)
                 (unless (eq clip +nowhere+)
                   (multiple-value-call #'ltrb-intersects-ltrb-p
                     (sheet-device-edges sheet) (box-edges clip)))
               (setf (sheet-cached-device-region sheet)
                     (if valid-p                ; might cons a new region...
                         (set-box-edges region left top right bottom)
                         +nowhere+)))))
          (t (setf (sheet-cached-device-region sheet) (call-next-method))))))


;/ Native edges

; Returns the edges of the <bounding-box> for the sheet's native region
(defmethod sheet-native-edges ((sheet sheet))
  (multiple-value-call #'transform-box (sheet-native-transform sheet) (box-edges sheet)))


;/ Mirror region stuff

;--- Note: this doesn't behave like other 'sheet-XXX-edges' functions;
;--- it returns the edges as seen from the device parent, not as seen
;--- from the sheet itself
(defmethod sheet-device-edges ((sheet sheet))
  (multiple-value-call #'transform-box
    (if (sheet-direct-mirror sheet)
        (sheet-device-parent-transform sheet)
        (sheet-device-transform sheet))
    (box-edges sheet)))


; Returns the region for the sheet mirror.
; Default method makes a box from the result of (new) 'mirror-edges'
(defmethod mirror-region ((port port) (sheet sheet) (mirror mirror))
  (multiple-value-call #'make-bounding-box (mirror-edges port sheet mirror)))


(defmethod mirror-origin ((port port) (sheet sheet))
  :north-west)


;/ Finding and making mirrors

(defmethod sheet-mirror ((sheet sheet))
  (or (sheet-direct-mirror sheet)
      (let ((parent (sheet-device-parent sheet :error-p nil)))
        (and parent (sheet-direct-mirror parent)))))
; Returns the ancestor whose mirror will be the parent for this sheet's mirror
; This is for things like Windows group boxes, where the children's mirrors are
; siblings of the group box's mirror (!)
(defun sheet-device-parent (sheet &key (error-p t))
  (loop for parent = (sheet-parent sheet) then (sheet-parent parent)
        while parent
        when (and (sheet-direct-mirror parent) (sheet-mirror-accepts-children-p parent))
          return parent
        finally (when error-p (error "The sheet ~S has no mirrored ancestors" sheet))))


(defmethod make-mirror ((port port) (sheet sheet))
  (or (sheet-direct-mirror sheet)
      (let ((mirror (do-make-mirror port sheet)))
        (check-type mirror mirror)
        (setf (sheet-direct-mirror sheet) mirror)
        ; You might think we should update the mirror regions and transforms
        ; here, but that will get taken care of by layout and space allocation
        mirror)))

(defmethod destroy-mirror :after ((port port) (sheet sheet) (mirror mirror))
  (when (eq (sheet-direct-mirror sheet) mirror)
    (setf (sheet-direct-mirror sheet) nil)))


;/ Mirror notifications

(defmethod note-sheet-mapped :after ((sheet sheet))
  ; almost certainly the method on <sheet>
  (let ((mirror (sheet-direct-mirror sheet)))
    (when (and (display sheet) (typep sheet 'mirrored-sheet-mixin))
      (assert mirror () "The sheet ~S must be mirrored to map it" sheet))
    (when mirror (map-mirror (port sheet) sheet mirror))))

(defmethod note-sheet-unmapped :after ((sheet sheet))
  ; almost certainly the method on <sheet>
  (let ((mirror (sheet-direct-mirror sheet)))
    (when (and (display sheet) (typep sheet 'mirrored-sheet-mixin))
      (assert mirror () "The sheet ~S must be mirrored to unmap it" sheet))
    (when mirror (unmap-mirror (port sheet) sheet mirror))))


(defmethod do-note-sheet-attached :after ((sheet mirrored-sheet-mixin))
  (make-mirror (port sheet) sheet))

(defmethod do-note-sheet-detached :before ((sheet sheet))
  (let ((port (port sheet))
        (mirror (sheet-direct-mirror sheet)))
    (when (and port mirror)
      (destroy-mirror port sheet mirror))))


; Mirrored sheets will take care of this themselves
(defmethod repaint-within-parent ((sheet mirrored-sheet-mixin) &key (clear t))
  (declare (ignore clear))
  nil)


;/ Mirror geometry notifications

(defmethod note-region-changed :after ((sheet sheet))
  (let ((mirror (sheet-direct-mirror sheet)))
    (when (and mirror (port sheet))                ; can happen before attachment!
      (update-mirror-region (port sheet) sheet mirror))))

(defmethod note-transform-changed :after ((sheet sheet))
  (let ((mirror (sheet-direct-mirror sheet)))
    (when (and mirror (port sheet))                ; can happen before attachment!
      (update-mirror-transform (port sheet) sheet mirror))))


;--- Maybe this should get done by 'note-transform-changed',
;--- but we are trying to keep that function cheap...
(defmethod update-all-mirror-positions ((sheet sheet))
  (do-sheet-tree (lambda (sheet)
                  (when (sheet-direct-mirror sheet)
                    (note-transform-changed sheet)))
                sheet))


; This gets called by 'note-region-changed' on mirrored sheets.
; At this point, the sheet's edges are the desired ones, and we
; have to update the mirror itself
; This default implementation ensures the native (sheet->mirror)
; transform is the identity transform
(defmethod update-mirror-region ((port port) (sheet sheet) mirror)
  ; Get the desired new coordinates in parent space
  (multiple-value-bind (left top right bottom) (sheet-device-edges sheet)
    ; Get the current mirror's corrdinates
    (multiple-value-bind (old-left old-top old-right old-bottom) (mirror-edges port sheet mirror)
      (unless (and (= left old-left) (= top old-top) (= right old-right) (= bottom old-bottom))
        (set-mirror-edges port sheet mirror left top right bottom)
        (setf (sheet-native-transform sheet) +identity-transform+)))))

; This gets called by 'note-transform-changed' on mirrored sheets.
; At this point, the sheet's position is the desired one, and we
; have to update the mirror itself
; This default implementation ensures the native (sheet->mirror)
; transform is the identity transform
(defmethod update-mirror-transform ((port port) (sheet sheet) mirror)
  ; Get the desired new coordinates in parent space
  (multiple-value-bind (left top right bottom) (sheet-device-edges sheet)
    ; Get the current mirror's coordinates
    (multiple-value-bind (old-left old-top) (mirror-edges port sheet mirror)
      (unless (and (= left old-left) (= top old-top))
        (set-mirror-edges port sheet mirror left top right bottom)
        (setf (sheet-native-transform sheet) +identity-transform+)))))

; Called from the back-ends, usually via window configuration events
(defmethod note-mirror-geometry-changed ((port port) (sheet sheet) (region region))
  (when (sheet-mirror sheet)
    (multiple-value-bind (left top right bottom)
        (multiple-value-call #'untransform-box (sheet-native-transform sheet) (box-edges region))
      (multiple-value-bind (width height)
          (transform-distance (sheet-transform sheet) (- right left) (- bottom top))
        ; This might well cause 'allocate-space' to run, notably when
        ; called on a top-level sheet
        (set-sheet-edges sheet left top (+ left width) (+ top height))))))


;/ Mirror-based repainting

; Unmirrored sheets need to have DUIM call 'handle-repaint' on them
(defmethod port-handles-repaint-p ((port port) (sheet sheet))
  nil)

; For mirrored sheets, back-ends must implement their own methods!
(defmethod port-handles-repaint-p ((port port) (sheet mirrored-sheet-mixin))
  (error "The back-end must supply a method for 'port-handles-repaint?'"))
