;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(output-recording-mixin output-history-mixin make-output-record
          define-output-record-constructor sheet-output-record-position
          stream-text-output-record sheet-caret-position set-sheet-caret-position
          move-caret-beyond-output-record))

;/ Output recording sheet mixin

; Note that this needs to precede any stream classes (<input-stream-mixin>,
; <output-stream-mixin>) in any class precedence list
(defclass output-recording-mixin (abstract-sheet)
  ((drawing-p :initform t :initarg :draw :initarg :draw? :accessor sheet-drawing-p)
   (recording-p :initform t :initarg :record :initarg :record? :accessor sheet-recording-p)
   ; The top level output record
   (output-history :initform (make-instance 'tree-output-history)
                   :initarg :output-history :reader sheet-output-history)
   ; The currently open output record and its absolute position
   (current-output-record :initform nil :accessor sheet-output-record)
   (output-record-position :initform (cons 0 0))
   (record-medium-state-cache :initform nil)
   (text-output-record :initform nil :accessor stream-text-output-record)
   (highlighted-record :initform nil :accessor sheet-highlighted-record)
   (redisplay-record :initform nil :accessor sheet-redisplay-record)
   (redisplaying-p :initform nil :accessor sheet-redisplaying-p)))

(defmethod initialize-instance :after ((sheet output-recording-mixin) &key)
  (let ((history (sheet-output-history sheet)))
    (when (output-history-p history)
      (setf (output-history-sheet history) sheet))))

;--- Yetch, we need this for the 'dynamic-bind' in 'do-with-output-to-output-record'
(defmethod sheet-output-record-position ((sheet output-recording-mixin))
  (let ((position (slot-value sheet 'output-record-position)))
    (make-point (car position) (cdr position))))

(defmethod sheet-medium-state ((sheet output-recording-mixin))
  (or (slot-value sheet 'record-medium-state-cache)
      (let ((medium (sheet-medium sheet)))
        (setf (slot-value sheet 'record-medium-state-cache)
              (if medium
                  (make-instance 'record-state
                                 :brush (medium-brush medium)
                                 :pen (medium-pen medium)
                                 :text-style (medium-merged-text-style medium)
                                 :clipping-region (medium-clipping-region medium))
                  (make-instance 'record-state))))))

(defmethod (setf sheet-medium-state) ((state record-state) (sheet output-recording-mixin))
  (setf (slot-value sheet 'record-medium-state-cache) state))

(defun call-with-recording-sheet-medium (sheet medium continuation)
  (let ((old-medium (sheet-medium sheet))
        (old-state (slot-value sheet 'record-medium-state-cache)))
    (unwind-protect
         (progn
           (setf (sheet-medium sheet) medium
                 (slot-value sheet 'record-medium-state-cache) nil)
           (funcall continuation))
      (setf (sheet-medium sheet) old-medium
            (slot-value sheet 'record-medium-state-cache) old-state))))

(defmethod paint-sheet :around ((sheet output-recording-mixin) (medium medium) region)
  (declare (ignore region))
  (call-with-recording-sheet-medium sheet medium (lambda () (call-next-method))))

; Repainting an output recording sheet replays its history after doing
; any other repainting tasks
(defmethod repaint-sheet ((sheet output-recording-mixin) (region region))
  (call-next-method)
  (let ((medium (sheet-medium sheet)))
    (when medium (replay-output-record (sheet-output-history sheet) medium :clip region)))
  sheet)

(defmethod repaint-sheet-region ((sheet output-recording-mixin) (region region)
                                 &key medium force-p)
  (declare (ignore force-p))
  (call-next-method)
  (replay-output-record (sheet-output-history sheet) (or medium (sheet-medium sheet)) :clip region)
  sheet)

; Text recording supplies this method
(defgeneric stream-close-text-output-record (sheet))
(defmethod stream-close-text-output-record ((sheet sheet))
  nil)

; Reset the medium state cache and continue
(defmethod do-with-drawing-options :around
    ((sheet output-recording-mixin) (continuation function) &rest options &key &allow-other-keys)
  (declare (ignore options))
  (let ((old (slot-value sheet 'record-medium-state-cache)))
    (unwind-protect
         (progn (setf (slot-value sheet 'record-medium-state-cache) nil) (call-next-method))
      (setf (slot-value sheet 'record-medium-state-cache) old))))

; Reset the medium state cache and continue
(defmethod do-with-text-style :around
    ((sheet output-recording-mixin) (continuation function) (style text-style))
  (let ((old (slot-value sheet 'record-medium-state-cache)))
    (unwind-protect
         (progn (setf (slot-value sheet 'record-medium-state-cache) nil) (call-next-method))
      (setf (slot-value sheet 'record-medium-state-cache) old))))

(defgeneric do-with-end-of-line-action (sheet continuation action))
(defmethod do-with-end-of-line-action ((sheet sheet) (continuation function) action)
  (declare (ignore action))
  (funcall continuation))
(defgeneric do-with-end-of-page-action (sheet continuation action))
(defmethod do-with-end-of-page-action ((sheet sheet) (continuation function) action)
  (declare (ignore action))
  (funcall continuation))

;/ Output record constructors

(defparameter *output-record-constructors* (make-hash-table :test #'eq))

; Define a constructor function that calls 'make' directly, on the assumption
; that the compiler can optimize a static call to 'make' better than it can
; optimize a call to 'apply make' on a non-constant object.
;; In CL the registry uses MAKE-INSTANCE and supplies an extension point for
;; redisplay and specialized record classes.
(defmacro define-output-record-constructor (class (lambda-list) &body initargs)
  (let ((name (intern (concatenate 'string (symbol-name class) "-CONSTRUCTOR") #.*package*)))
    `(progn
       (defun ,name ,lambda-list (make-instance ',class ,@initargs))
       (setf (gethash ',class *output-record-constructors*) #',name)
       ',name)))

; It's only really useful to define output record constructors on composite
; output records -- records that get created with 'do-with-new-output-record'.
; That's because leaf output records get created directly with 'make'.
(defgeneric make-output-record (record-class &rest initargs))
(defmethod make-output-record (record-class &rest initargs)
  (let ((constructor (gethash record-class *output-record-constructors*)))
    (if constructor
        (apply constructor initargs)
        (apply #'make-instance record-class initargs))))

(defun remove-record-initargs (initargs)
  (loop for (key value) on initargs by #'cddr
        unless (member key '(:record-class :constructor :parent :sheet))
          append (list key value)))

;/ Output record creation

(defgeneric do-with-output-recording-options (sheet continuation &rest options &key &allow-other-keys))
(defmethod do-with-output-recording-options
    ((sheet output-recording-mixin) (continuation function)
     &rest options &key (record nil record-p) (draw nil draw-p)
       (record? nil old-record-p) (draw? nil old-draw-p) &allow-other-keys)
  (declare (ignore options))
  (let ((old-record (sheet-recording-p sheet))
        (old-draw (sheet-drawing-p sheet)))
    (unwind-protect
         (progn
           (when (or record-p old-record-p)
             (setf (sheet-recording-p sheet) (if record-p record record?)))
           (when (or draw-p old-draw-p)
             (setf (sheet-drawing-p sheet) (if draw-p draw draw?)))
           (funcall continuation))
      (setf (sheet-recording-p sheet) old-record
            (sheet-drawing-p sheet) old-draw))))

; Creates a new output record for the sheet, calls the continuation, and
; adds the new record to an appropriate parent
;; Publish the record only after successful completion.
(defgeneric do-with-new-output-record (sheet continuation &rest initargs &key &allow-other-keys))
(defmethod do-with-new-output-record
    ((sheet output-recording-mixin) (continuation function) &rest initargs
     &key (record-class 'sequence-record) constructor parent &allow-other-keys)
  (let ((filtered (remove-record-initargs initargs)))
    (apply #'do-with-new-output-record-1
           sheet continuation record-class constructor parent filtered)))

; Split this out so internal functions don't re-cons the initargs
(defgeneric do-with-new-output-record-1
    (sheet continuation record-class constructor parent &rest initargs))
(defmethod do-with-new-output-record-1
    ((sheet output-recording-mixin) (continuation function)
     record-class constructor parent &rest initargs)
  (let* ((parent (or parent (sheet-output-record sheet) (sheet-output-history sheet)))
         ;---*** Is this really the right value for RECORD-X/Y?
         ; Start the region and transform at "zero", and fix them up later
         ; Output records that care about the caret position will
         ; record the caret position inside of 'initialize'
         (new-record (if constructor
                         (apply constructor initargs)
                         (apply #'make-output-record record-class initargs))))
    (do-with-output-record sheet new-record continuation)
    (when (sheet-redisplaying-p sheet) (recompute-contents-ok new-record))
    ; We add the child to its parent after doing everything else, so that
    ; calls to 'recompute-contents-ok' inside the dynamic extent of the
    ; continuation won't take forever.
    (when parent (add-child parent new-record))
    new-record))

(defmethod do-with-new-output-record ((sheet sheet) (continuation function)
                                      &rest initargs &key &allow-other-keys)
  (declare (ignore initargs))
  (funcall continuation nil)           ; no output record for you!
  nil)

;---*** I hope the generic function isn't overly restrictive...
(defgeneric outer-stream (sheet))
(defmethod outer-stream ((sheet sheet)) sheet)

; Given a sheet and an output record, calls the continuation with the
; appropriate output recording state set up.
(defgeneric do-with-output-record (sheet record continuation))
(defmethod do-with-output-record
    ((sheet output-recording-mixin) (record output-record-element-mixin) (continuation function))
  ; Close the text record before and after
  (stream-close-text-output-record (outer-stream sheet))
  (let ((old-record (sheet-output-record sheet))
        (old-position (slot-value sheet 'output-record-position)))
    (unwind-protect
         (progn
           (multiple-value-bind (x y) (sheet-position record)
             (setf (slot-value sheet 'output-record-position) (cons x y)
                   (sheet-output-record sheet) record))
           (funcall continuation record)
           ; Close the any text record here.  Records that care about
           ; the caret position should also record the end caret position.
           (stream-close-text-output-record (outer-stream sheet)))
      (setf (sheet-output-record sheet) old-record
            (slot-value sheet 'output-record-position) old-position)))
  (values))

;; The following was the rationale for the original thread-local point:
;--- Pretty yucky that we have to do this here
;; The CL accessor constructs a fresh point from the sheet's restored position.

; Creates a new output record for the sheet, calls the continuation, but does
; not add the record to the sheet
(defgeneric do-with-output-to-output-record (sheet continuation &rest initargs &key &allow-other-keys))
(defmethod do-with-output-to-output-record
    ((sheet output-recording-mixin) (continuation function) &rest initargs &key &allow-other-keys)
  (do-with-output-recording-options
   sheet
   (lambda ()
     (let ((old-history (sheet-output-history sheet))
           (old-record (sheet-output-record sheet))
           (old-text (stream-text-output-record sheet))
           (new-history (make-instance 'sequence-output-history)))
       (unwind-protect
            (progn
              (setf (slot-value sheet 'output-history) new-history
                    (sheet-output-record sheet) nil
                    (stream-text-output-record sheet) nil)
              (apply #'do-with-new-output-record sheet continuation initargs))
         (setf (slot-value sheet 'output-history) old-history
               (sheet-output-record sheet) old-record
               (stream-text-output-record sheet) old-text))))
   :draw nil :record t))

(defmethod do-with-output-to-output-record ((sheet sheet) (continuation function)
                                            &rest initargs &key &allow-other-keys)
  (declare (ignore initargs))
  (funcall continuation nil)           ; no output record for you!
  nil)

(defmethod add-output-record ((sheet output-recording-mixin) record)
  (let ((parent (or (sheet-output-record sheet) (sheet-output-history sheet))))
    (add-child parent record))
  record)

(defmethod highlight-output-record :around
    ((record output-record-element-mixin) (sheet output-recording-mixin) state)
  (do-with-output-recording-options
   sheet
   (lambda ()
     (prog1 (call-next-method)
       (setf (sheet-highlighted-record sheet)
             (case state ((:unhighlight nil) nil) (otherwise record)))))
   :record nil))

(defmethod clear-output-history ((sheet output-recording-mixin))
  (when (sheet-output-history sheet)
    (clear-output-history (sheet-output-history sheet)))
  (setf (stream-text-output-record sheet) nil
        (sheet-highlighted-record sheet) nil)
  (values))

;/ Top level output histories

(defclass output-history-mixin (abstract-sheet)
  ((history-sheet :initform nil :initarg :sheet :accessor output-history-sheet)))

(defmethod output-history-p ((record output-history-mixin)) t)
(defmethod output-history-p (record)
  (declare (ignore record))
  nil)

; If someone sets the output history, be sure the sheet and the new
; output history stay in sync.  Leave it to a higher level to clear
; the sheet's viewport, reset the drawing/recording state, etc.
(defmethod (setf sheet-output-history) ((record output-record) (sheet output-recording-mixin))
  (let ((old-history (sheet-output-history sheet)))
    (when (and (output-history-p old-history)
               (eq sheet (output-history-sheet old-history)))
      (setf (output-history-sheet old-history) nil)))
  (setf (slot-value sheet 'output-history) record)
  (when (output-history-p record) (setf (output-history-sheet record) sheet))
  record)

(defmethod note-region-changed ((record output-history-mixin))
  (call-next-method)
  ; Top-level output records must not have their upper left corner
  ; any "later" than (0,0), or else scroll bars and scrolling will
  ; not do the right thing.
  ; Note the implicit assumption that histories are top-level records,
  ; which strikes me as pretty reasonable...
  ;; The original also expanded the attached sheet's viewport here:
  ; Update the sheet's region, and then the scroll bars
  ; might cons a new region...
  (multiple-value-bind (left top right bottom) (box-edges record)
    (let ((new-left (min left 0)) (new-top (min top 0)))
      (when (or (/= left new-left) (/= top new-top))
        (setf (slot-value record 'region)
              (make-bounding-box new-left new-top right bottom)))))
  (values))

;/ Graphics

(defun sheet-caret-position (sheet)
  (let ((caret (sheet-caret sheet)))
    (if caret (caret-position caret) (values 0 0))))

(defun set-sheet-caret-position (sheet x y)
  (let ((caret (sheet-caret sheet)))
    (when caret (set-caret-position caret x y)))
  (values))

; Establish a local +Y-downward coordinate system at the current caret position,
; and execute the body
(defgeneric do-with-local-coordinates (sheet continuation &key x y))
(defmethod do-with-local-coordinates
    ((sheet output-recording-mixin) (continuation function) &key x y)
  (let ((medium (sheet-medium sheet)))
    (multiple-value-bind (cx cy) (if (and x y) (values x y) (sheet-caret-position sheet))
      (multiple-value-bind (tx ty) (transform-position (medium-transform medium) 0 0)
        (with-transform (medium (make-translation-transform (- cx tx) (- cy ty)))
          (funcall continuation))))))

; Establish a local +Y-upward coordinate system at the current caret position,
; and execute the body
(defgeneric do-with-first-quadrant-coordinates (sheet continuation &key x y))
(defmethod do-with-first-quadrant-coordinates
    ((sheet output-recording-mixin) (continuation function) &key x y)
  (let ((medium (sheet-medium sheet)))
    (multiple-value-bind (cx cy) (if (and x y) (values x y) (sheet-caret-position sheet))
      (multiple-value-bind (tx ty) (transform-position (medium-transform medium) 0 0)
        (with-transform (medium (if (medium-+y-upward-p medium)
                                    +identity-transform+
                                    (make-transform 1 0 0 -1 (- cx tx) (- cy ty))))
          (let ((old (medium-+y-upward-p medium)))
            (unwind-protect
                 (progn (setf (medium-+y-upward-p medium) t) (funcall continuation))
              (setf (medium-+y-upward-p medium) old))))))))

(defgeneric do-with-room-for-graphics (sheet continuation &key x y height first-quadrant
                                                        move-caret record-class))
(defmethod do-with-room-for-graphics
    ((sheet output-recording-mixin) (continuation function)
     &key x y height (first-quadrant t) (move-caret t) (record-class 'sequence-record))
  (let ((record
          (do-with-output-recording-options
           sheet
           (lambda ()
             (if first-quadrant
                 (do-with-first-quadrant-coordinates
                  sheet
                  (lambda ()
                    (do-with-new-output-record
                     sheet (lambda (record) (declare (ignore record)) (funcall continuation))
                     :record-class record-class)) :x x :y y)
                 (do-with-local-coordinates
                  sheet
                  (lambda ()
                    (do-with-new-output-record
                     sheet (lambda (record) (declare (ignore record)) (funcall continuation))
                     :record-class record-class)) :x x :y y)))
           :draw nil :record t)))
    (multiple-value-bind (rx ry) (sheet-position record)
      (when height (incf ry (- height (box-height record))))
      ;---*** just mung the transform?
      (set-sheet-position record rx ry))
    ;---*** do we really need to do this?
    (recompute-region record)
    (when (and (sheet-drawing-p sheet) (sheet-medium sheet))
      (replay-output-record record (sheet-medium sheet)))
    (when move-caret (move-caret-beyond-output-record sheet record))
    record))

(defmethod do-with-room-for-graphics ((sheet sheet) (continuation function)
                                      &rest keys &key &allow-other-keys)
  (declare (ignore keys))
  (funcall continuation)
  nil)

(defgeneric move-caret-beyond-output-record (sheet record))
(defmethod move-caret-beyond-output-record ((sheet sheet) (record output-record))
  (when (typep (sheet-caret sheet) 'caret)
    (multiple-value-bind (left top right bottom) (box-edges record)
      (declare (ignore left top))
      (multiple-value-bind (x y)
          (transform-position (sheet-device-transform record) right bottom)
        (do-with-end-of-line-action
         sheet (lambda () (set-sheet-caret-position sheet x (- y (sheet-line-height sheet))))
         :allow))))
  (values))

;/ Erasing

(defun erased-output-region (record)
  (multiple-value-bind (left top right bottom)
      (multiple-value-call #'transform-box (sheet-device-transform record) (box-edges record))
    ; Handle specially, since a thin line is wider than a
    ; rectangle of zero width or height
    (make-bounding-box left top (max right (1+ left)) (max bottom (1+ top)))))

; Use the output record itself as the repaint region, and repaint
; the stuff that might have been obscured by the erased output.
; Note that 'repaint-sheet' sets up a clipping region using the
; bbox of the original record, so we don't end up erroneously
; redrawing anything outside the erasure region (which could
; clobber useful output).
;---*** This assumes 'repaint-sheet' sets up a clipping region.
;---*** Does it really?
(defmethod erase-output-record ((record output-record) (sheet output-recording-mixin))
  (erase-output-record (list record) sheet))

; Like the above, except it erases a while set of output records in one
; go, then replays the "damaged" reason just once.  This is much faster
; than calling 'erase-output-record' multiple times on single records.
(defmethod erase-output-record ((records sequence) (sheet output-recording-mixin))
  (let* ((history (sheet-output-history sheet))
         (removed (remove-if-not (lambda (record)
                                   (and (sheet-parent record) (sheet-ancestor-p record history)))
                                 records))
         (damage (when (plusp (length removed))
                   (bounding-box (reduce #'region-union removed :key #'erased-output-region))))
         (medium (sheet-medium sheet)))
    (map nil (lambda (record)
               (when (sheet-parent record) (remove-child (sheet-parent record) record)))
         removed)
    (let ((highlight (sheet-highlighted-record sheet)))
      (when (and highlight (not (sheet-ancestor-p highlight history)))
        (setf (sheet-highlighted-record sheet) nil)))
    (when (and damage medium)
      ;; Clear and replay the recorded portion in sheet coordinates.
      (multiple-value-call #'clear-box medium (box-edges damage))
      (replay-output-record history medium :clip damage)))
  (values))

;/ Fit for a king...

(defclass recording-pane (output-recording-mixin drawing-pane)
  ((recorded-gadgets :initform nil :accessor recorded-gadgets)))

(defmethod clear-output-history :after ((pane recording-pane))
  (when (sheet-medium pane)
    (clear-box* pane (sheet-region pane))))
