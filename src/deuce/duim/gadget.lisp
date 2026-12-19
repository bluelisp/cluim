;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.editor)

;/ Deuce panes as DUIM text gadgets

(defclass deuce-gadget (editor-pane text-gadget value-gadget-mixin)
  ((notified-buffer :initform nil :accessor notified-editor-buffer)
   (notified-tick :initform nil :accessor notified-editor-tick)
   (committed-text :initform "" :accessor committed-editor-text)))

(defmethod initialize-instance :after ((gadget deuce-gadget)
                                       &key (text nil text-p) (value nil value-p)
                                            (read-only-p nil read-only-supplied-p))
  (when read-only-supplied-p (setf (gadget-read-only-p gadget) read-only-p))
  (cond (value-p (setf (gadget-value gadget) value))
        (text-p (setf (gadget-text gadget) text))
        (t (setf (notified-editor-buffer gadget) (editor-buffer gadget)
                 (notified-editor-tick gadget) (buffer-modification-tick (editor-buffer gadget))
                 (committed-editor-text gadget) (gadget-text gadget)))))

(defmethod gadget-read-only-p ((window deuce-gadget))
  (buffer-read-only-p (editor-buffer window)))

(defmethod (setf gadget-read-only-p) (read-only-p (window deuce-gadget))
  (setf (buffer-read-only-p (editor-buffer window)) read-only-p))

(defmethod gadget-value ((window deuce-gadget))
  (let ((text (gadget-text window)))
    (if (cluim::text-parser window)
        (funcall (cluim::text-parser window) text)
        (gadget-text-parser (gadget-value-type window) text))))

(defmethod (setf gadget-value) (value (window deuce-gadget))
  (gadget-value-setter value window))

(defmethod gadget-text ((window deuce-gadget))
  (buffer-text (editor-buffer window)))

(defmethod (setf gadget-text) ((text string) (window deuce-gadget))
  (let* ((buffer (editor-buffer window)) (read-only (buffer-read-only-p buffer)))
    (unwind-protect
         (progn
           (setf (buffer-read-only-p buffer) nil)
           (replace-interval! buffer text))
      (setf (buffer-read-only-p buffer) read-only))
    (clear-editor-selection window)
    (move-bp! (editor-point window) (buffer-line buffer 0) 0)
    (setf (notified-editor-buffer window) buffer
          (notified-editor-tick window) (buffer-modification-tick buffer)
          (committed-editor-text window) (copy-seq text))
    (refresh-editor window))
  text)

(defmethod gadget-text-buffer ((window deuce-gadget)) (gadget-text window))
(defmethod (setf gadget-text-buffer) (text (window deuce-gadget))
  (setf (gadget-text window) text))

(defmethod note-editor-state :after (frame (window deuce-gadget))
  (declare (ignore frame))
  (let* ((buffer (editor-buffer window)) (tick (buffer-modification-tick buffer)))
    (unless (and (eq buffer (notified-editor-buffer window))
                 (eql tick (notified-editor-tick window)))
      (setf (notified-editor-buffer window) buffer
            (notified-editor-tick window) tick)
      (note-gadget-text-changed window)
      (notify-gadget-value-changed window))))

(defmethod text-selection ((window deuce-gadget))
  (let ((selection (editor-selection window)))
    (when selection
      (make-instance 'text-range :start (bp->char-index (interval-start-bp selection))
                               :end (bp->char-index (interval-end-bp selection))))))

(defmethod (setf text-selection) (range (window deuce-gadget))
  (let ((buffer (editor-buffer window)))
    (etypecase range
      (null (clear-editor-selection window))
      ((eql t) (set-editor-selection window (interval-start-bp buffer) (interval-end-bp buffer)))
      (simple-text-range
       (let* ((size (text-field-size window))
              (start (max 0 (min size (text-range-start range))))
              (end (max start (min size (text-range-end range)))))
         (set-editor-selection window (char-index->bp buffer start) (char-index->bp buffer end)))))
    (refresh-editor window))
  range)

(defmethod selected-text ((window deuce-gadget))
  (let ((selection (editor-selection window)))
    (when selection (interval-text selection))))

(defmethod (setf selected-text) ((text string) (window deuce-gadget))
  (replace-editor-selection window text)
  (refresh-editor window)
  text)

(defmethod text-field-modified-p ((window deuce-gadget))
  (let ((committed (committed-editor-text window)))
    (or (null committed) (not (string= committed (gadget-text window))))))

(defmethod (setf text-field-modified-p) (modified-p (window deuce-gadget))
  (setf (committed-editor-text window) (unless modified-p (gadget-text window)))
  modified-p)

(defmethod text-field-size ((window deuce-gadget))
  (bp->char-index (interval-end-bp (editor-buffer window))))

(defmethod text-field-text ((window deuce-gadget) (range simple-text-range))
  (let* ((size (text-field-size window))
         (start (max 0 (min size (text-range-start range))))
         (end (max start (min size (text-range-end range))))
         (buffer (editor-buffer window)))
    (interval-text (make-interval (char-index->bp buffer start) (char-index->bp buffer end)))))

(defmethod text-caret-position ((window deuce-gadget))
  (bp->char-index (editor-point window)))

(defmethod (setf text-caret-position) (index (window deuce-gadget))
  (let ((point (char-index->bp (editor-buffer window)
                               (max 0 (min (text-field-size window) (or index 0))))))
    (clear-editor-selection window)
    (move-bp! (editor-point window) (bp-line point) (bp-index point))
    (refresh-editor window))
  index)

(defmethod handle-event :around ((window deuce-gadget) (event key-press-event))
  (when (gadget-enabled-p window) (call-next-method)))

(defmethod handle-event :around ((window deuce-gadget) (event pointer-event))
  (when (gadget-enabled-p window) (call-next-method)))
