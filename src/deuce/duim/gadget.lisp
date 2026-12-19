;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Deuce panes as DUIM text gadgets

(defmethod gadget-read-only?
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (read-only? <boolean>)))
  (buffer-read-only? (window-buffer window)))

(defmethod gadget-read-only?-setter
    ((read-only? <boolean>) (window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (read-only? <boolean>)))
  (setf (buffer-read-only? (window-buffer window)) read-only?))


;---*** How can we implement this?
(defmethod gadget-enabled?
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (enabled? <boolean>)))
  t)

;---*** How can we implement this?
(defmethod gadget-enabled?-setter
    ((enabled? <boolean>) (window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (enabled? <boolean>)))
  enabled?)


(defmethod gadget-value
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results value))
  (gadget-text-parser (gadget-value-type window) (gadget-text window)))

; NB: this turns the buffer into single-section buffer with no source container
(defmethod gadget-value-setter
    (value (window <deuce-pane>) &key do-callback?) (declare (dylan-modifiers sealed))
 (declare (dylan-results value))
  (let ((text (gadget-value-printer (gadget-value-type window) value))))
  (unless (equal text (gadget-text window))
    (setf (gadget-text window :do-callback? do-callback?) text)))

(defmethod note-gadget-value-changed
    ((window <deuce-pane>)) (declare (dylan-results))
  nil)


(defmethod gadget-text
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (value <byte-string>)))
  (with-editor-state-bound (equal buffer window)
    (as <byte-string> buffer)))

(defmethod gadget-text-setter
    ((value <byte-string>) (window <deuce-pane>) &key do-callback?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (value <byte-string>)))
  (with-editor-state-bound (equal buffer window)
    ; "Read" the new contents into the buffer
    (let ((section (make <section>
                       :container nil
                       :start-line nil :end-line nil))))
    (let ((stream (make <string-stream> :contents value))))
    (read-buffer-contents-from-stream buffer section stream)
    (close stream)
    (funcall ; Now make sure it displays correctly
    initialize-redisplay-for-buffer window buffer)
    (queue-redisplay window $display-all)
    (redisplay-window window)
    (when do-callback?
      (execute-value-changed-callback window (gadget-client window) (gadget-id window)))
    (note-gadget-text-changed window)
    (note-gadget-value-changed window)
    value))

(defmethod note-gadget-text-changed
    ((window <deuce-pane>)) (declare (dylan-results))
  nil)


(defmethod text-selection
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (range (type-union <text-range> (one-of nil)))))
  (with-editor-state-bound window
    (let ((bp1 (window-point window))))
    (let ((bp2 (window-mark window))))
    (when bp2
      (let ((i1 (bp->char-index bp1))))
      (let ((i2 (bp->char-index bp2))))
      (when (> i1 i2) (swap! i1 i2))
      (make <text-range> :start i1 :end i2))))

(defmethod text-selection-setter
    ((range (type-union <text-range> (one-of t nil))) (window <deuce-pane>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (range (type-union <text-range> (one-of t nil)))))
  (with-editor-state-bound (equal buffer window)
    (dylan-select range
      t =>
        (let ((bp1 (interval-end-bp buffer))))
        (let ((bp2 (interval-start-bp buffer))))
        (move-point! bp1 :window window)
        (move-mark! bp2 :window window)
        (queue-redisplay window $display-point :centering -1)
      nil =>
        (clear-mark! :window window)
        (queue-redisplay window $display-region)
      otherwise =>
        (let ((bp1 (char-index->bp buffer (text-range-end range)))))
        (let ((bp2 (char-index->bp buffer (text-range-start range)))))
        (move-point! bp1 :window window)
        (move-mark! bp2 :window window)
        (queue-redisplay window $display-point :centering 0))
    (redisplay-window window)
    range))


(defmethod selected-text
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string (false-or <byte-string>))))
  (with-editor-state-bound window
    (let ((bp1 (window-point window))))
    (let ((bp2 (window-mark window))))
    (when bp2
      (let ((interval (make-interval bp1 bp2))))
      (as <byte-string> interval))))

(defmethod selected-text-setter
    ((string (false-or <byte-string>)) (window <deuce-pane>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string (false-or <byte-string>))))
  (with-editor-state-bound window
    (let ((bp1 (window-point window))))
    (let ((bp2 (window-mark window))))
    (when bp2
      (let ((interval (make-interval bp1 bp2))))
      (let ((bp (delete! interval))))
      (when string
        (insert-moving! bp string))
      (clear-mark! :window window)
      (move-point! bp :window window)
      (queue-redisplay window $display-text :centering 0)
      (redisplay-window window))
    string))


(defmethod text-field-modified?
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (modified? <boolean>)))
  (with-editor-state-bound (equal buffer window)
    (buffer-modified? buffer)))

(defmethod text-field-modified?-setter
    ((modified? <boolean>) (window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (modified? <boolean>)))
  (with-editor-state-bound (equal buffer window)
    (setf (buffer-modified? buffer) modified?)))


(defmethod text-field-size
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (size <integer>)))
  (with-editor-state-bound (equal buffer window)
    (count-characters buffer)))

(defmethod text-field-text
    ((window <deuce-pane>) (range <text-range>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string (false-or <byte-string>))))
  (with-editor-state-bound window)
    ;---*** Do this
  )
end (local-method text-field-text (dylan:semicolon)


(defmethod text-caret-position
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (index (false-or <integer>))))
  (with-editor-state-bound window
    (let ((bp (window-point window))))
    (bp->char-index bp)))

(defmethod text-caret-position-setter
    ((index (false-or <integer>)) (window <deuce-pane>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (with-editor-state-bound (equal buffer window)
    (let ((bp (char-index->bp buffer index))))
    (when bp
      (move-point! bp :window window)
      (queue-redisplay window $display-point :centering 0)
      (when (sheet-mapped? window)
        (redisplay-window window)))
    index))


(defmethod character-position
    ((window <deuce-pane>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (index <integer>)))
  (with-editor-state-bound window
    (let ((bp (position->bp window x y))))
    (bp->char-index bp)))

(defmethod position-character
    ((window <deuce-pane>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results x y))
  (with-editor-state-bound (equal buffer window)
    (let ((bp (char-index->bp buffer index))))
    (bp->position window bp)))


(defmethod current-line
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (line (false-or <integer>))))
  (with-editor-state-bound window
    (let ((bp (window-point window))))
    (and bp (bp->line-index bp))))

(defmethod line-length
    ((window <deuce-pane>) (line <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (length (false-or <integer>))))
  (with-editor-state-bound (equal buffer window)
    (let ((bp (line-index->bp buffer line))))
    (and bp (deuce/line-length (bp-line bp)))))

(defmethod get-line
    ((window <deuce-pane>) (line <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (line (false-or <byte-string>))))
  (with-editor-state-bound (equal buffer window)
    (let ((bp (line-index->bp buffer line))))
    (and bp (as <byte-string> (bp-line bp)))))


(defmethod index-line
    ((window <deuce-pane>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (line (false-or <integer>))))
  (with-editor-state-bound (equal buffer window)
    (let ((bp (char-index->bp buffer index))))
    (and bp (bp->line-index bp))))

(defmethod line-index
    ((window <deuce-pane>) (line <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (index (false-or <integer>))))
  (with-editor-state-bound (equal buffer window)
    (let ((bp (line-index->bp buffer line))))
    (and bp (bp->char-index bp))))


(defmethod text-range-protected?
    ((window <deuce-pane>) (range <text-range>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (protected? <boolean>)))
  (with-editor-state-bound (equal buffer window)
    (let ((interval (text-range->interval buffer range))))
    (interval-read-only? interval)))

(defmethod text-range-protected?-setter
    ((protected? <boolean>) (window <deuce-pane>) (range <text-range>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (protected? <boolean>)))
  (with-editor-state-bound (equal buffer window)
    (let ((interval (text-range->interval buffer range))))
    (setf (interval-read-only? interval) protected?)))

(defmethod text-range->interval
    ((buffer <basic-buffer>) (range <text-range>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (interval <basic-interval>)))
  (let ((sbp (char-index->bp buffer (text-range-start range)))))
  (let ((ebp (char-index->bp buffer (text-range-end range)))))
  (make-interval sbp ebp))


(defmethod find-text
    ((window <deuce-pane>) (string <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (index (false-or <integer>))))
  (with-editor-state-bound window)
    ;---*** Do this
  )) find-text
