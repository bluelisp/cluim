;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Output recording sheet mixin

; Note that this needs to precede any stream classes (<input-stream-mixin>,
; <output-stream-mixin>) in any class precedence list
(defclass <output-recording-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot sheet-drawing? :: <boolean> = t ,
    :init-keyword :draw?) (dylan-slot
  sealed slot sheet-recording? :: <boolean> = t ,
    :init-keyword :record?) (dylan-slot
  ; The top level output record
  sealed slot sheet-output-history :: <output-record> = make (<tree-output-history>) ,
    :init-keyword :output-history ,
    :setter %output-history-setter) (dylan-slot
  ; The currently open output record and its absolute position
  sealed slot sheet-output-record :: false-or (<output-record>) = nil) (dylan-slot
  sealed slot sheet-output-record-position = make-point (0 , 0)) (dylan-slot
  sealed slot %medium-state :: false-or (<medium-state>) = nil) (dylan-slot
  sealed slot stream-text-output-record :: false-or (<output-record>) = nil) (dylan-slot
  sealed slot sheet-highlighted-record :: false-or (<output-record>) = nil) (dylan-slot
  sealed slot sheet-redisplay-record :: false-or (<output-record>) = nil) (dylan-slot
  sealed slot sheet-redisplaying? = nil)) (declare (dylan-modifiers open abstract)))

(define-thread-slot sheet-recording? :: <boolean>)
(define-thread-slot sheet-drawing? :: <boolean>)
(define-thread-slot %output-history :: <output-record>)
(define-thread-slot sheet-output-record :: false-or (<output-record>))
(define-thread-slot stream-text-output-record :: false-or (<output-record>))
(define-thread-slot %medium-state :: false-or (<medium-state>))


(defmethod initialize ((sheet <output-recording-mixin>) &key)
  (next-method)
  (multiple-value-bind (x y) (point-position (sheet-output-record-position sheet)))
  (let ((history (sheet-output-history sheet))))
  (set-sheet-position history x y)
  (when (output-history? history)
    (setf (output-history-sheet history) sheet)))

;--- Yetch, we need this for the 'dynamic-bind' in 'do-with-output-to-output-record'
(defmethod %output-history
    ((sheet <output-recording-mixin>)) (declare (dylan-results (record <output-record>)))
  (sheet-output-history sheet))

(defmethod sheet-output-history-setter
    ((record <output-record>) (sheet <output-recording-mixin>)) (declare (dylan-results (record <output-record>)))
  (setf (%output-history sheet) record))

(defmethod sheet-medium-state
    ((sheet <output-recording-mixin>)) (declare (dylan-results (state <medium-state>)))
  (or (%medium-state sheet)
  (progn
      (let ((medium (sheet-medium sheet))))
      (setf (%medium-state sheet)
        (make <medium-state>
                :brush (medium-brush medium)
                :pen (medium-pen medium)
                :text-style (medium-merged-text-style medium)
                :clipping-region (medium-clipping-region medium))))))

(defmethod sheet-medium-state-setter
    ((state <medium-state>) (sheet <output-recording-mixin>)) (declare (dylan-results (state <medium-state>)))
  (setf (%medium-state sheet) state))


; Repainting an output recording sheet replays its history after doing
; any other repainting tasks
(defmethod repaint-sheet
    ((sheet <output-recording-mixin>) (region <region>) &key medium force?) (declare (dylan-results))
  (next-method)
  (repaint-sheet (sheet-output-history sheet) region
                :medium medium :force? force?))

; Text recording supplies this method
(defmethod stream-close-text-output-record ((sheet <output-recording-mixin>)) (declare (dylan-results))
  nil)


; Reset the medium state cache and continue
(defmethod do-with-drawing-options
    ((sheet <output-recording-mixin>) (continuation <function>) &rest options &key)
 (declare (dylan-results &rest values))
  (ignore continuation options)
  (dynamic-bind (equal (%medium-state sheet) nil)
    (next-method)))

; Reset the medium state cache and continue
(defmethod do-with-text-style
    ((sheet <output-recording-mixin>) (continuation <function>) (style <text-style>))
 (declare (dylan-results &rest values))
  (ignore continuation)
  (dynamic-bind (equal (%medium-state sheet) nil)
    (next-method)))


(defmethod do-with-end-of-line-action
    ((sheet <sheet>) (continuation <function>) action)
 (declare (dylan-results &rest values))
  (ignore action)
  (continuation))

(defmethod do-with-end-of-page-action
    ((sheet <sheet>) (continuation <function>) action)
 (declare (dylan-results &rest values))
  (ignore action)
  (continuation))


;/ Output record constructors

(defparameter *output-record-constructors* (make <table>) (declare (dylan-type *output-record-constructors* <object-table>)))

; Define a constructor function that calls 'make' directly, on the assumption
; that the compiler can optimize a static call to 'make' better than it can
; optimize a call to 'apply make' on a non-constant object.
(define-macro output-record-constructor-definer
  (dylan-brace define output-record-constructor ? (class:name ? arglist:*) ? initargs:* end)
    => (dylan-brace define constant ? class ## (equal "-constructor"
           (lambda (? arglist)
               (make ? class ? initargs)))
         (setf (gethash *output-record-constructors* ? class) ?) class ## "-constructor"))

; It's only really useful to define output record constructors on composite
; output records -- records that get created with 'do-with-new-output-record'.
; That's because leaf output records get created directly with 'make'.
(defmethod make-output-record (record-class &rest initargs &key)
  (dynamic-extent initargs)
  (let ((constructor (gethash *output-record-constructors* record-class))))
  (cond (constructor
    (apply constructor initargs))
  (t
    (apply make record-class initargs))))


;/ Output record creation

(defmethod do-with-output-recording-options
    ((sheet <output-recording-mixin>) (continuation <function>)
     &key (record? (sheet-recording? sheet)) (draw? (sheet-drawing? sheet)))
 (declare (dylan-results &rest values))
  (dynamic-bind (equal (sheet-recording? sheet) record?)
                (equal (sheet-drawing? sheet) draw?)
    (continuation)))

; Creates a new output record for the sheet, calls the continuation, and
; adds the new record to an appropriate parent
(defmethod do-with-new-output-record
    ((sheet <output-recording-mixin>) (continuation <function>) &rest initargs
     &key (record-class <sequence-record>) constructor parent &allow-other-keys)
 (declare (dylan-results (record <output-record>)))
  (dynamic-extent initargs)
  (with-keywords-removed (equal initargs initargs) (vector :record-class :constructor :parent)
    (apply do-with-new-output-record-1
          sheet continuation record-class constructor parent initargs)))

; Split this out so internal functions don't re-cons the initargs
(defmethod do-with-new-output-record-1
    ((sheet <output-recording-mixin>) (continuation <function>)
     record-class constructor parent &rest initargs &key &allow-other-keys)
 (declare (dylan-results (record <output-record>)))
  (dynamic-extent initargs)
  (let ((current-record (sheet-output-record sheet))))
  (let ((redisplaying? (sheet-redisplaying? sheet))))
  (let ((new-record (and (and redisplaying?
      current-record)
      (apply find-child-output-record current-record record-class initargs)))))
  (let ((parent (or (or parent current-record) (sheet-output-history sheet)))))
  ;---*** Is this really the right value for RECORD-X/Y?
  (multiple-value-bind (record-x record-y) (transform-position (sheet-device-transform parent) 0 0))
  (cond (new-record
    (funcall ; Start the region and transform at "zero", and fix them up later
    copy-display-state new-record nil))
  (t
    (let ((region (make-bounding-box 0 0 0 0))))
    (let ((transform (make-translation-transform 0 0))))
    (setf ; Output records that care about the caret position will
    ; record the caret position inside of 'initialize'
    new-record (cond (constructor
                    (apply constructor
                          :sheet sheet
                          :region region
                          :transform transform
                          initargs))
                  (t
                    (apply make-output-record
                          record-class
                          :sheet sheet
                          :region region
                          :transform transform
                          initargs))))))
  (do-with-output-record sheet new-record continuation record-x record-y)
  (when redisplaying?
    (recompute-contents-ok new-record))
  ; We add the child to its parent after doing everything else, so that
  ; calls to 'recompute-contents-ok' inside the dynamic extent of the
  ; continuation won't take forever.
  (when parent
    (add-child parent new-record))
  new-record)

(defmethod do-with-new-output-record
    ((sheet <sheet>) (continuation <function>) &rest initargs &key)
 (declare (dylan-results (record (singleton nil))))
  (ignore initargs)
  (continuation nil)                ; no output record for you!
  nil)

;---*** I hope the generic function isn't overly restrictive...
(defmethod outer-stream ((sheet <sheet>))
  sheet)

; Given a sheet and an output record, calls the continuation with the
; appropriate output recording state set up.
(defmethod do-with-output-record
    ((sheet <output-recording-mixin>) (record <output-record-element-mixin>)
     (continuation <function>) record-x record-y) (declare (dylan-results))
  (funcall ; Close the text record before and after
  stream-close-text-output-record (outer-stream sheet))
  (let ((current-position (sheet-output-record-position sheet))))
  (dynamic-bind (equal (point-x current-position) record-x)
                (equal (point-y current-position) record-y)
                (equal (sheet-output-record sheet) record)
    (continuation record)
    (funcall ; Close the any text record here.  Records that care about
    ; the caret position should also record the end caret position.
    stream-close-text-output-record (outer-stream sheet))))

;--- Pretty yucky that we have to do this here
(define-thread-slot point-x :: <real> of <standard-point>)
(define-thread-slot point-y :: <real> of <standard-point>)

; Creates a new output record for the sheet, calls the continuation, but does
; not add the record to the sheet
(defmethod do-with-output-to-output-record
    ((sheet <output-recording-mixin>) (continuation <function>) &rest initargs &key)
 (declare (dylan-results (record <output-record>)))
  (dynamic-extent initargs)
  (with-output-recording-options sheet :draw? nil :record? t
    (dynamic-bind (equal (%output-history sheet) (make <sequence-output-history>))
                  (equal (sheet-output-record sheet) nil)
                  (equal (stream-text-output-record sheet) nil)
      (apply do-with-new-output-record sheet continuation initargs))))

(defmethod do-with-output-to-output-record
    ((sheet <sheet>) (continuation <function>) &rest initargs &key)
 (declare (dylan-results (record (singleton nil))))
  (ignore initargs)
  (continuation nil)                ; no output record for you!
  nil)


(defmethod add-output-record ((sheet <output-recording-mixin>) record)
  (let ((output-record (or (sheet-output-record sheet) (sheet-output-history sheet)))))
  (add-child output-record record))

(defmethod clear-output-history ((sheet <output-recording-mixin>))
  (when (sheet-output-history sheet)
    (setf (sheet-children (sheet-output-history sheet)) (vector)))
  (setf (stream-text-output-record sheet) nil)
  (setf (sheet-highlighted-record sheet) nil))


;/ Top level output histories

(defclass <output-history-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot output-history-sheet :: false-or (<sheet>) = nil ,
    :init-keyword :sheet)) (declare (dylan-modifiers open abstract)))

(defmethod output-history? ((record <output-history-mixin>)) t)
(defmethod output-history? (record) nil)

; If someone sets the output history, be sure the sheet and the new
; output history stay in sync.  Leave it to a higher level to clear
; the sheet's viewport, reset the drawing/recording state, etc.
(defmethod sheet-output-history-setter
    ((record <output-history-mixin>) (sheet <output-recording-mixin>))
 (declare (dylan-results (record <output-record>)))
  (next-method)
  (setf (output-history-sheet record) sheet)
  record)


(defmethod note-region-changed
    ((record <output-history-mixin>)) (declare (dylan-results))
  (next-method)
  (multiple-value-bind (rleft rtop rright rbottom) (box-edges record))
  ; Top-level output records must not have their upper left corner
  ; any "later" than (0,0), or else scroll bars and scrolling will
  ; not do the right thing.
  ; Note the implicit assumption that histories are top-level records,
  ; which strikes me as pretty reasonable...
  (let ((left (min rleft 0))))
  (let ((top (min rtop 0))))
  (let ((right rright)))
  (let ((bottom rbottom)))
  (let ((changed? (or (not (equal rleft left)) (not (equal rtop top))))))
  (when changed?
    (setf (sheet-region record)
      (set-box-edges (sheet-region record) left top right bottom)))
  (let ((sheet (output-history-sheet record))))
  (let ((viewport (and sheet (sheet-viewport sheet)))))
  (when viewport
    (multiple-value-bind (sleft stop sright sbottom) (box-edges sheet))
    ; Update the sheet's region, and then the scroll bars
    (when (or (or (or (< left sleft)
          (< top stop))
          (> right sright))
          (> bottom sbottom))
      (min! left sleft)
      (min! top stop)
      (max! right sright)
      (max! bottom sbottom)
      (setf (sheet-region sheet)                (funcall ; might cons a new region...
        set-box-edges (sheet-region sheet) left top right bottom))
      (note-region-changed sheet))
    (update-scroll-bars viewport)))


;/ Graphics

(defun sheet-caret-position ((sheet <sheet>)) (declare (dylan-results x y))
  (let ((caret (sheet-caret sheet))))
  (cond (caret
    (caret-position caret))
  (t
    (values 0 0))))

(defun set-sheet-caret-position ((sheet <sheet>) x y) (declare (dylan-results))
  (let ((caret (sheet-caret sheet))))
  (when caret
    (set-caret-position caret x y)))

; Establish a local +Y-downward coordinate system at the current caret position,
; and execute the body
(defmethod do-with-local-coordinates
    ((sheet <output-recording-mixin>) (continuation <function>) &key x y)
 (declare (dylan-results &rest values))
  (let ((medium (sheet-medium sheet))))
  (multiple-value-bind (cx cy) (cond ((and x y) (values x y)) (t (sheet-caret-position sheet))))
  (multiple-value-bind (tx ty) (transform-position (medium-transform medium) 0 0))
  (let ((transform (make-translation-transform (- cx tx) (- cy ty)))))
  (with-transform sheet transform
    (continuation)))

; Establish a local +Y-upward coordinate system at the current caret position,
; and execute the body
(defmethod do-with-first-quadrant-coordinates
    ((sheet <output-recording-mixin>) (continuation <function>) &key x y)
 (declare (dylan-results &rest values))
  (let ((medium (sheet-medium sheet))))
  (multiple-value-bind (cx cy) (cond ((and x y) (values x y)) (t (sheet-caret-position sheet))))
  (multiple-value-bind (tx ty) (transform-position (medium-transform medium) 0 0))
  (let ((transform (cond ((medium-+y-upward? medium)
                    $identity-transform)
                  (t
                    (make-transform 1 0 0 -1 (- cx tx) (- cy ty)))))))
  (with-transform sheet transform
    (dynamic-bind (equal (medium-+y-upward? medium) t)
      (continuation))))

(defmethod do-with-room-for-graphics
    ((sheet <output-recording-mixin>) (continuation <function>)
     &key x y height (first-quadrant? t) (move-caret? t)
          (record-class <sequence-record>))
 (declare (dylan-results (record <output-record>)))
  (let ((record (cond (first-quadrant?
        (with-output-recording-options sheet :draw? nil :record? t
          (with-first-quadrant-coordinates sheet :x x :y y
            (with-new-output-record (equal record sheet) :record-class record-class
              (ignore record)
              (continuation)))))
      (t
        (with-output-recording-options sheet :draw? nil :record? t
          (with-local-coordinates sheet :x x :y y
            (with-new-output-record (equal record sheet) :record-class record-class
              (ignore record)
              (continuation)))))))))
  (multiple-value-bind (x y) (sheet-position record))
  (when height
    (inc! y (- height (box-height record))))
  (set-sheet-position record x y)        (funcall ;---*** just mung the transform?
  recompute-region record)                ;---*** do we really need to do this?
  (when (sheet-drawing? sheet)
    (repaint-sheet record $everywhere))
  (when move-caret?
    (move-caret-beyond-output-record sheet record))
  record)

(defmethod do-with-room-for-graphics
    ((sheet <sheet>) (continuation <function>) &rest keys &key)
 (declare (dylan-results (record (singleton nil))))
  (ignore keys)
  (continuation)
  nil)

(defmethod move-caret-beyond-output-record
    ((sheet <sheet>) (record <output-record>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges record))
  (ignore left top)
  (multiple-value-bind (x y) (transform-position (sheet-device-transform record) right bottom))
  (with-end-of-page-action sheet :|allow|
    (set-sheet-caret-position sheet x (- y (sheet-line-height sheet)))))


;/ Erasing

(defmethod erase-output-record
    ((record <output-record>) (sheet <output-recording-mixin>)) (declare (dylan-results))
  (let ((parent (sheet-parent record))))
  (let ((medium (sheet-medium sheet))))
  (multiple-value-bind (left top right bottom) (box-edges record))
  (let ((transform (sheet-device-transform record))))
  (transform-coordinates! transform left top right bottom)
  (with-drawing-options medium :brush $background
    (cond ((or (equal left right) (equal top bottom))
      (funcall ; Handle specially, since a thin line is wider than a
      ; rectangle of zero width or height
      draw-line medium left top right bottom))
    (t
      (draw-rectangle medium left top right bottom :filled? t))))
  (when parent
    (remove-child parent record))
  (funcall ; Use the output record itself as the repaint region, and repaint
  ; the stuff that might have been obscured by the erased output.
  ; Note that 'repaint-sheet' sets up a clipping region using the
  ; bbox of the original record, so we don't end up erroneously
  ; redrawing anything outside the erasure region (which could
  ; clobber useful output).
  ;---*** This assumes 'repaint-sheet' sets up a clipping region.
  ;---*** Does it really?
  repaint-sheet record record))

; Like the above, except it erases a while set of output records in one
; go, then replays the "damaged" reason just once.  This is much faster
; than calling 'erase-output-record' multiple times on single records.
(defmethod erase-output-record
    ((records <sequence>) (sheet <output-recording-mixin>))
  (let ((bl $largest-coordinate)))
  (let ((bt $largest-coordinate)))
  (let ((br $smallest-coordinate)))
  (let ((bb $smallest-coordinate)))
  (let ((medium (sheet-medium sheet))))
  (dynamic-bind (equal (medium-transform medium) $identity-transform)
                (equal (medium-brush medium) $background)
    (loop for record in records do
      (let ((parent (sheet-parent record))))
      (multiple-value-bind (left top right bottom) (box-edges record))
      (let ((transform (sheet-device-transform record))))
      (transform-coordinates! transform left top right bottom)
      (min! bl left)
      (min! bt top)
      (max! br right)
      (max! bb bottom)
      (cond ((or (equal left right) (equal top bottom))
        (draw-line medium left top right bottom))
      (t
        (draw-rectangle medium left top right bottom :filled? t)))
      (when parent
        (remove-child parent record))))
  (repaint-sheet sheet (make-bounding-box bl bt br bb)))


;/ Fit for a king...

(defclass <recording-pane>
    (<output-recording-mixin> <drawing-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod clear-output-history ((pane <recording-pane>)) (declare (dylan-results))
  (next-method)
  (clear-box* pane (sheet-viewport-region pane)))

(defclass <concrete-recording-pane> (<recording-pane>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <recording-pane>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-recording-pane>)))
  (apply make <concrete-recording-pane> initargs))

(define-domain make sealed singleton (<concrete-recording-pane>))
(define-domain initialize sealed <concrete-recording-pane>)
