;;;; Portable drawing and sequence output history, after core.
;;;; Based on DUIM DCS, sheets and recording. Original code copyright
;;;; (c) 1995-2004 Functional Objects, Inc. All rights reserved.
;;;; See License.txt for terms. Distributed WITHOUT WARRANTY OF ANY KIND.

(in-package #:cluim)

(export '(recording-medium make-recording-medium medium-output-history
          clear-output-history with-output-to-output-record
          call-with-record-group))

;;; The recording medium stores immutable snapshots of primitive arguments,
;;; while the records themselves implement the ordinary parent, geometry,
;;; replay and selection protocols.  No closures over mutable input are kept.
(defclass recording-medium (medium)
  ((history :initform (make-instance 'sequence-output-history)
            :initarg :history :reader medium-output-history)
   (metrics :initform nil :initarg :metrics :reader recording-metrics)
   (drawing-p :initform t :initarg :draw :initarg :draw? :accessor sheet-drawing-p)
   (recording-p :initform t :initarg :record :initarg :record? :accessor sheet-recording-p)
   (current-output-record :initform nil :accessor sheet-output-record)
   (record-medium-state-cache :initform nil)
   (text-output-record :initform nil :accessor stream-text-output-record)
   (highlighted-record :initform nil :accessor sheet-highlighted-record)
   (redisplay-record :initform nil :accessor sheet-redisplay-record)
   (redisplaying-p :initform nil :accessor sheet-redisplaying-p)))

(defmethod initialize-instance :after ((medium recording-medium) &key)
  (let ((history (medium-output-history medium)))
    (when (output-history-p history)
      (setf (output-history-sheet history) medium))))

(defun make-recording-medium (&key (history (make-instance 'sequence-output-history)) metrics
                                (draw t) (record t))
  (make-instance 'recording-medium :history history :metrics metrics :draw draw :record record))

(defmethod sheet-medium ((medium recording-medium)) medium)
(defmethod sheet-output-history ((medium recording-medium))
  (medium-output-history medium))
(defmethod (setf sheet-output-history) ((record output-record) (medium recording-medium))
  (setf (slot-value medium 'history) record)
  (when (output-history-p record) (setf (output-history-sheet record) medium))
  record)

(defmethod sheet-medium-state ((medium recording-medium))
  (or (slot-value medium 'record-medium-state-cache)
      (setf (slot-value medium 'record-medium-state-cache)
            (make-instance 'record-state
                           :brush (medium-brush medium)
                           :pen (medium-pen medium)
                           :text-style (medium-merged-text-style medium)
                           :clipping-region (medium-clipping-region medium)))))

(defmethod (setf sheet-medium-state) ((state record-state) (medium recording-medium))
  (setf (slot-value medium 'record-medium-state-cache) state))

(defmethod do-with-drawing-options :around
    ((medium recording-medium) continuation &rest options &key &allow-other-keys)
  (declare (ignore continuation options))
  (let ((old (slot-value medium 'record-medium-state-cache)))
    (unwind-protect
         (progn (setf (slot-value medium 'record-medium-state-cache) nil) (call-next-method))
      (setf (slot-value medium 'record-medium-state-cache) old))))

(defmethod do-with-text-style :around ((medium recording-medium) continuation style)
  (declare (ignore continuation style))
  (let ((old (slot-value medium 'record-medium-state-cache)))
    (unwind-protect
         (progn (setf (slot-value medium 'record-medium-state-cache) nil) (call-next-method))
      (setf (slot-value medium 'record-medium-state-cache) old))))

(defmethod text-size ((m recording-medium) text &rest options
                      &key (text-style (medium-text-style m)) start end do-newlines do-tabs)
  (declare (ignore start end do-newlines do-tabs))
  (unless (recording-metrics m)
    (error "Supply a :metrics medium for text measurement."))
  (apply #'text-size (recording-metrics m) text :text-style text-style options))

(defmethod do-with-output-recording-options
    ((medium recording-medium) (continuation function)
     &rest options &key (record nil record-p) (draw nil draw-p)
       (record? nil old-record-p) (draw? nil old-draw-p) &allow-other-keys)
  (declare (ignore options))
  (let ((old-record (sheet-recording-p medium))
        (old-draw (sheet-drawing-p medium)))
    (unwind-protect
         (progn
           (when (or record-p old-record-p)
             (setf (sheet-recording-p medium) (if record-p record record?)))
           (when (or draw-p old-draw-p)
             (setf (sheet-drawing-p medium) (if draw-p draw draw?)))
           (funcall continuation))
      (setf (sheet-recording-p medium) old-record
            (sheet-drawing-p medium) old-draw))))

(defmethod add-output-record ((medium recording-medium) record)
  (add-child (or (sheet-output-record medium) (medium-output-history medium)) record)
  record)

(defmethod highlight-output-record :around
    ((record output-record-element-mixin) (medium recording-medium) state)
  (do-with-output-recording-options
   medium
   (lambda ()
     (prog1 (call-next-method)
       (setf (sheet-highlighted-record medium)
             (case state ((:unhighlight nil) nil) (otherwise record)))))
   :record nil))

;;; Record a group in isolation.  Keep the parent's drawing options and publish
;;; it only on successful completion, so an aborted printer leaves no stale hits.
;;; This general primitive belongs to recording; presentations delegate to it.
(defun call-with-record-group (medium record function)
  (let ((target (make-recording-medium :history record :metrics medium)))
    (apply #'do-with-drawing-options target (lambda () (funcall function target))
           (medium-drawing-options medium))
    (when (sheet-recording-p medium)
      (add-output-record medium record))
    record))

(defmethod do-with-new-output-record
    ((medium recording-medium) (continuation function) &rest initargs
     &key (record-class 'sequence-record) constructor parent &allow-other-keys)
  (let ((filtered (remove-record-initargs initargs)))
    (apply #'do-with-new-output-record-1
           medium continuation record-class constructor parent filtered)))

(defmethod do-with-new-output-record-1
    ((medium recording-medium) (continuation function)
     record-class constructor parent &rest initargs)
  (let* ((parent (or parent (sheet-output-record medium) (medium-output-history medium)))
         (record (if constructor
                     (apply constructor initargs)
                     (apply #'make-output-record record-class initargs))))
    (do-with-output-record medium record continuation)
    (when (sheet-redisplaying-p medium) (recompute-contents-ok record))
    (when (and parent (sheet-recording-p medium)) (add-child parent record))
    record))

(defmethod outer-stream ((medium recording-medium)) medium)
(defmethod stream-close-text-output-record ((medium recording-medium)) nil)

(defmethod do-with-output-record
    ((medium recording-medium) (record output-record-element-mixin) (continuation function))
  (let ((old (sheet-output-record medium))
        (old-text (stream-text-output-record medium)))
    (unwind-protect
         (progn
           (stream-close-text-output-record medium)
           (setf (sheet-output-record medium) record
                 (stream-text-output-record medium) nil)
           (funcall continuation record)
           (stream-close-text-output-record medium))
      (setf (sheet-output-record medium) old
            (stream-text-output-record medium) old-text)))
  (values))

(defmethod do-with-output-to-output-record
    ((medium recording-medium) (continuation function) &rest initargs &key &allow-other-keys)
  (let ((old-history (medium-output-history medium))
        (old-record (sheet-output-record medium))
        (new-history (make-instance 'sequence-output-history :sheet medium)))
    (unwind-protect
         (do-with-output-recording-options
          medium
          (lambda ()
            (setf (slot-value medium 'history) new-history
                  (sheet-output-record medium) nil
                  (stream-text-output-record medium) nil)
            (apply #'do-with-new-output-record medium continuation initargs))
          :draw nil :record t)
      (setf (slot-value medium 'history) old-history
            (sheet-output-record medium) old-record))))

(defmethod clear-output-history ((medium recording-medium))
  (clear-output-history (medium-output-history medium))
  (setf (stream-text-output-record medium) nil
        (sheet-highlighted-record medium) nil)
  medium)

(defmethod erase-output-record ((record output-record) (medium recording-medium))
  (let ((parent (sheet-parent record)))
    (when parent (remove-child parent record)))
  (when (eq (sheet-highlighted-record medium) record)
    (setf (sheet-highlighted-record medium) nil))
  (values))

(defmethod sheet-caret ((medium recording-medium)) nil)

(defmethod do-with-local-coordinates
    ((medium recording-medium) (continuation function) &key x y)
  (multiple-value-bind (tx ty) (transform-position (medium-transform medium) 0 0)
    (with-transform (medium (make-translation-transform (- (or x 0) tx) (- (or y 0) ty)))
      (funcall continuation))))

(defmethod do-with-first-quadrant-coordinates
    ((medium recording-medium) (continuation function) &key x y)
  (multiple-value-bind (tx ty) (transform-position (medium-transform medium) 0 0)
    (with-transform
        (medium (if (medium-+y-upward-p medium)
                    +identity-transform+
                    (make-transform 1 0 0 -1 (- (or x 0) tx) (- (or y 0) ty))))
      (let ((old (medium-+y-upward-p medium)))
        (unwind-protect
             (progn (setf (medium-+y-upward-p medium) t) (funcall continuation))
          (setf (medium-+y-upward-p medium) old))))))

(defmethod do-with-room-for-graphics
    ((medium recording-medium) (continuation function)
     &key x y height (first-quadrant t) (move-caret t) (record-class 'sequence-record))
  (declare (ignore move-caret))
  (let ((record
          (do-with-output-recording-options
           medium
           (lambda ()
             (if first-quadrant
                 (do-with-first-quadrant-coordinates
                  medium
                  (lambda ()
                    (do-with-new-output-record
                     medium (lambda (record) (declare (ignore record)) (funcall continuation))
                     :record-class record-class)) :x x :y y)
                 (do-with-local-coordinates
                  medium
                  (lambda ()
                    (do-with-new-output-record
                     medium (lambda (record) (declare (ignore record)) (funcall continuation))
                     :record-class record-class)) :x x :y y)))
           :draw nil :record t)))
    (multiple-value-bind (rx ry) (sheet-position record)
      (when height (incf ry (- height (box-height record))))
      (set-sheet-position record rx ry))
    (recompute-region record)
    record))
