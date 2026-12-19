;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.editor)

;/ DUIM sheets for a Deuce window

(defclass editor-pane (drawing-pane)
  ((buffer :initarg :buffer :initform (make-empty-buffer) :reader editor-buffer)
   (point :reader editor-point)
   (command-set :initform (find-command-set :standard) :reader editor-command-set)
   (prefix :initform nil :accessor editor-command-prefix)
   (argument :initform nil :accessor pending-editor-argument)
   (key-reader :initform nil :accessor editor-key-reader)
   (registers :initform (make-hash-table :test #'equal) :reader pane-registers)
   (keyboard-macro :initform (make-keyboard-macro) :reader editor-keyboard-macro)
   (incremental-search :initform nil :accessor editor-incremental-search)
   (wrap-search :initform t :accessor editor-wrap-search-p)
   (search-anchor :initform nil :accessor editor-search-anchor)
   (search-mark-active :initform nil :accessor editor-search-mark-active-p)
   (search-quote :initform nil :accessor editor-search-quote-p)
   (last-search :initform "" :accessor editor-last-search)
   (mark-active :initform nil :accessor editor-mark-active-p)
   (mark-stack :initform nil :accessor editor-mark-stack)
   (anchor :initform nil :accessor selection-anchor)
   (dragging :initform nil :accessor selecting-with-pointer-p)
   (reveal-point :initform t :accessor reveal-point-p)
   (visible-rows :initform 1 :accessor visible-rows)
   (vertical-scroll-bar :initform nil :accessor editor-vertical-scroll-bar)
   (horizontal-scroll-bar :initform nil :accessor editor-horizontal-scroll-bar)
   (definition-dividers :initform nil :accessor editor-definition-dividers-p)
   (scroll-keeps-point :initform nil :accessor editor-scroll-keeps-point-p)
   (column-count :initform 0 :accessor editor-column-count)
   (column-count-tick :initform nil :accessor editor-column-count-tick)
   (displayed-buffer-state :initform nil :accessor displayed-buffer-state)
   (clipboard-text :initform nil :accessor local-clipboard-text)
   (use-clipboard :initform t :accessor editor-use-clipboard-p)
   (copy-line :initform nil :accessor editor-copy-line-p)
   (kill-history :initform (make-kill-history) :reader editor-kill-history)
   (last-yank :initform nil :accessor editor-last-yank)
   (last-command :initform nil :accessor editor-last-command)
   (feedback :initform nil :accessor pending-editor-feedback)
   (paste-request :initform nil :accessor current-paste-request)
   (goal :initform nil :accessor goal-column)
   (top :initform 0 :accessor first-row)
   (left :initform 0 :accessor first-column)
   (cell :initform nil :accessor cell-width)
   (height-per-line :initform nil :accessor row-height)
   (margin :initarg :margin :initform 6 :reader editor-margin)
   (font :initform (make-text-style :family :monospace :size 15) :accessor editor-font))
  (:default-initargs :width 720 :height 440))

(defmethod initialize-instance :after ((pane editor-pane) &key)
  (let ((buffer (editor-buffer pane)))
    (check-type buffer buffer)
    (setf (slot-value pane 'point) (copy-bp (interval-start-bp buffer) :moving t))))

(defmethod (setf editor-command-set) (name (pane editor-pane))
  (setf (editor-command-prefix pane) nil
        (pending-editor-argument pane) nil
        (editor-key-reader pane) nil
        (slot-value pane 'command-set) (find-command-set name)))

(defgeneric editor-feedback (pane message))

(defun next-column (column char)
  (if (char= char #\Tab) (* 4 (1+ (floor column 4))) (1+ column)))

(defun expand-tabs (text)
  (with-output-to-string (out)
    (loop with column = 0 for char across text
          for next = (next-column column char)
          do (if (graphic-char-p char)
                 (write-char char out)
                 (loop repeat (- next column) do (write-char #\Space out)))
             (setf column next))))

(defun visual-column (point)
  (loop with text = (line-contents (bp-line point)) with column = 0
        for i below (bp-index point) do (setf column (next-column column (char text i)))
        finally (return column)))

(defun nearest-index (line column)
  (loop with x = 0 for char across (line-contents line) for index from 0
        for next = (next-column x char)
        when (< column (/ (+ x next) 2)) return index
        do (setf x next) finally (return (line-length line))))

(defun reveal (position origin capacity)
  (max 0 (min position (max origin (- (1+ position) capacity)))))

(defgeneric note-editor-state (frame pane))
(defmethod note-editor-state (frame (pane editor-pane))
  (declare (ignore frame))
  (values))

(defun editor-buffer-state (pane)
  (let ((buffer (editor-buffer pane)))
    (list buffer (buffer-modification-tick buffer) (buffer-modified-p buffer)
          (buffer-read-only-p buffer) (buffer-major-mode buffer) (buffer-name buffer)
          (mapcar (lambda (node) (section-modification-tick (node-section node)))
                  (buffer-nodes buffer)))))

(defun refresh-editor-view (pane reveal)
  (setf (reveal-point-p pane) reveal)
  (setf (displayed-buffer-state pane) (editor-buffer-state pane))
  (note-editor-state (sheet-frame pane) pane)
  (let ((feedback (shiftf (pending-editor-feedback pane) nil)))
    (when feedback (editor-feedback pane feedback)))
  (repaint pane))

(defun refresh-editor (pane &key (reveal t))
  (prog1 (refresh-editor-view pane reveal)
    (let* ((frame (sheet-frame pane)) (port (and frame (frame-port frame))))
      (when port
        (do-frames (lambda (frame)
                     (let ((layout (frame-layout frame)))
                       (when layout
                         (do-sheet-tree
                          (lambda (sheet)
                            (when (and (typep sheet 'editor-pane) (not (eq sheet pane))
                                       (not (equal (displayed-buffer-state sheet) (editor-buffer-state sheet))))
                              (refresh-editor-view sheet nil)))
                          layout))))
                   :port port)))))

;/ Scrolling

(defun editor-scroll-position (pane)
  "Return the leftmost column and topmost row in the viewport."
  (values (first-column pane) (first-row pane)))

(defun set-editor-scroll-position (pane column row)
  (let* ((buffer (editor-buffer pane))
         (capacity (visible-rows pane))
         (last-row (1- (count-lines buffer)))
         (top (max 0 (min row (- (1+ last-row) capacity)))))
    (setf (first-column pane) (max 0 column)
          (first-row pane) top)
    (when (editor-scroll-keeps-point-p pane)
      (let* ((point (editor-point pane))
             (old (line-number (bp-line point)))
             (new (max top (min old last-row (+ top (1- capacity))))))
        (unless (= old new)
          (let ((line (buffer-line buffer new)))
            (move-bp! point line (nearest-index line (visual-column point))))))))
  (refresh-editor pane :reveal nil))

(defun make-scrolling-editor-layout (pane)
  "Create a layout with scroll bars that move the editor viewport."
  (flet ((scroll (bar)
           (let ((position (round (gadget-value bar))))
             (if (eq (gadget-orientation bar) :horizontal)
                 (set-editor-scroll-position pane position (first-row pane))
                 (set-editor-scroll-position pane (first-column pane) position)))))
    (let ((horizontal (make-instance 'scroll-bar :orientation :horizontal :height 16
                                      :value-changing-callback #'scroll :value-changed-callback #'scroll))
          (vertical (make-instance 'scroll-bar :orientation :vertical :width 16
                                    :value-changing-callback #'scroll :value-changed-callback #'scroll)))
      (setf (editor-horizontal-scroll-bar pane) horizontal (editor-vertical-scroll-bar pane) vertical)
      (make-instance 'column-layout
                     :children (list (make-instance 'row-layout :children (list pane vertical))
                                     horizontal)))))

(defun editor-content-columns (pane)
  (let* ((buffer (editor-buffer pane)) (tick (buffer-modification-tick buffer)))
    (unless (eql tick (editor-column-count-tick pane))
      (setf (editor-column-count pane)
            (loop for index below (count-lines buffer)
                  maximize (1+ (visual-column (line-end (buffer-line buffer index)))))
            (editor-column-count-tick pane) tick))
    (editor-column-count pane)))

(defun update-editor-scroll-bar (bar total start capacity)
  (when bar
    (let ((end (1- total)) (size (min capacity total)))
      (unless (and (= end (second (gadget-value-range bar))) (= start (gadget-value bar))
                   (= size (gadget-slug-size bar)))
        (update-scroll-bar bar 0 end start (+ start size -1))))))

(defun make-editor-interval-stream (pane &key (interval (editor-buffer pane)) (direction :output))
  "Open a live interval stream that repaints PANE after writing to its buffer."
  (let ((buffer (interval-buffer interval)))
    (make-interval-stream interval :direction direction
                          :on-write (lambda ()
                                      (when (eq buffer (editor-buffer pane))
                                        (refresh-editor pane))))))

(defun clear-editor-selection (pane)
  (setf (editor-mark-active-p pane) nil)
  (when (selection-anchor pane)
    (kill-bp! (selection-anchor pane))
    (setf (selection-anchor pane) nil)))

(defun clear-editor-mark-stack (pane)
  (mapc #'kill-bp! (editor-mark-stack pane))
  (setf (editor-mark-stack pane) nil))

(defun extend-editor-selection (pane)
  (unless (selection-anchor pane)
    (setf (selection-anchor pane) (copy-bp (editor-point pane) :moving t))))

(defun editor-selection (pane)
  (let ((anchor (selection-anchor pane)) (point (editor-point pane)))
    (when (and anchor (not (bp= anchor point)))
      (make-interval anchor point))))

(defun set-editor-selection (pane start end)
  (clear-editor-selection pane)
  (setf (selection-anchor pane) (copy-bp start :moving t))
  (move-bp! (editor-point pane) (bp-line end) (bp-index end)))

(defun select-editor-buffer (pane buffer &optional point)
  (check-type buffer buffer)
  (when (and point (not (eq buffer (bp-buffer point))))
    (error "The point belongs to a different buffer."))
  (finish-editor-isearch pane)
  (setf (editor-command-prefix pane) nil
        (pending-editor-argument pane) nil
        (editor-key-reader pane) nil
        (editor-last-command pane) nil
        (editor-last-yank pane) nil)
  (clear-editor-selection pane)
  (clear-editor-mark-stack pane)
  (when (selecting-with-pointer-p pane)
    (setf (selecting-with-pointer-p pane) nil)
    (release-pointer pane))
  (kill-bp! (editor-point pane))
  (setf (slot-value pane 'buffer) buffer
        (slot-value pane 'point) (copy-bp (or point (interval-start-bp buffer)) :moving t)
        (first-row pane) 0 (first-column pane) 0 (goal-column pane) nil
        (editor-column-count-tick pane) nil
        (current-paste-request pane) nil)
  (refresh-editor pane)
  buffer)
