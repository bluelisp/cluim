;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.editor)

;/ DUIM back-end for Deuce graphics

;/ Colors

(defvar *color-table* (make-hash-table))

(defun make-duim-color (medium color)
  (declare (ignore medium))
  (when (integerp color) (check-type color (unsigned-byte 24)))
  (case color
    ((nil :default-foreground) +black+)
    (:default-background +white+)
    (otherwise
     (if (integerp color)
         (or (gethash color *color-table*)
             (setf (gethash color *color-table*)
                   (make-rgb-color (/ (ldb (byte 8 16) color) 255.0)
                                   (/ (ldb (byte 8 8) color) 255.0)
                                   (/ (ldb (byte 8 0) color) 255.0))))
         color))))

;;; CL media scope drawing options dynamically, not through global setters.
(defun establish-color (medium color)
  (make-duim-color medium color))


;/ Fonts

(defvar *font-table* (make-hash-table))

(declaim (ftype function make-font-from-duim-text-style))
(defun make-duim-text-style (medium font)
  (let ((default (and medium (medium-text-style medium))))
    (cond (default (merge-text-styles font default))
          (font (or (gethash font *font-table*)
                    (setf (gethash font *font-table*) (make-font-from-duim-text-style font))))
          (t (make-text-style)))))

(defun make-font-from-duim-text-style (text-style)
  (multiple-value-bind (family name weight slant point-size) (text-style-components text-style)
    (make-text-style :family family :name name :weight weight :slant slant :size point-size)))

(defun establish-font (window medium font)
  (make-duim-text-style medium (or font (editor-font window))))

(defun deuce/font-metrics (window medium &optional font)
  (multiple-value-bind (width height cursor-x cursor-y ascent)
      (text-size medium "M" :text-style (establish-font window medium font))
    (declare (ignore cursor-x cursor-y))
    (values width height ascent (- height ascent))))

(defun set-default-font-size (window font-size)
  (setf (editor-font window) (merge-text-styles (make-text-style :size font-size) (editor-font window)))
  (repaint window))


;/ Graphics

(defun deuce/draw-string (window medium string x y
                           &key (start 0) (end (length string))
                             (color :default-foreground) (font (editor-font window)) (do-tabs t)
                             (align-x :left) (align-y :top))
  (let* ((slice (subseq string start end))
         (text (if do-tabs (expand-tabs slice) slice)))
    (with-drawing-options (medium :text-style (establish-font window medium font))
      (unless (and (eq align-x :left) (eq align-y :baseline))
        (multiple-value-bind (width height dx dy baseline) (text-size medium text)
          (declare (ignore dx dy))
          (decf x (ecase align-x (:left 0) (:center (/ width 2)) (:right width)))
          (incf y (ecase align-y (:baseline 0) (:top baseline)
                               (:center (- baseline (/ height 2))) (:bottom (- baseline height))))))
      (draw-text medium text x y :color (establish-color medium color)))))

(defun deuce/string-size (window medium string &key (start 0) (end (length string))
                            (font (editor-font window)) (do-tabs t))
  (let* ((style (make-duim-text-style medium font))
         (slice (subseq string start end)))
    (multiple-value-bind (width height cursor-x cursor-y baseline)
        (text-size medium (if do-tabs (expand-tabs slice) slice) :text-style style)
      (declare (ignore cursor-x cursor-y))
      (values width height baseline))))


(defun deuce/draw-line (medium x1 y1 x2 y2 &key (color :default-foreground) (thickness 1))
  (draw-line medium x1 y1 x2 y2 :color (establish-color medium color) :line-width thickness))

(defun deuce/draw-rectangle (medium left top right bottom
                             &key (color :default-foreground) (thickness 1) (filled t))
  (let ((ink (establish-color medium color)))
    (if (or filled (= thickness 1))
        (draw-rectangle medium left top right bottom :color ink :filled filled)
        (draw-polygon medium (vector left top right top right bottom left bottom)
                      :closed t :color ink :line-width thickness))))

(defun deuce/draw-image (medium image x y)
  (draw-image medium image x y))

(defun deuce/clear-area (medium left top right bottom)
  (deuce/draw-rectangle medium left top right bottom :color :default-background))

(defun deuce/copy-area (medium from-x from-y width height to-x to-y)
  (copy-area medium from-x from-y width height to-x to-y))

(defun paint-editor-selection (medium selection row y start columns cell height text-width margin)
  (let* ((a (interval-start-bp selection)) (b (interval-end-bp selection))
         (first (line-number (bp-line a))) (last (line-number (bp-line b))))
    (when (<= first row last)
      (let ((left (max start (if (= row first) (visual-column a) 0)))
            (right (min (+ start columns)
                        (if (= row last) (visual-column b) (1+ text-width)))))
        (when (< left right)
          (deuce/draw-rectangle medium (+ margin (* cell (- left start))) y
                                (+ margin (* cell (- right start))) (+ y height)
                                :color #xb9d7ff))))))

(defmethod paint-sheet ((pane editor-pane) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (left top width height) (sheet-bounds pane)
    (declare (ignore left top))
    (with-drawing-options (medium :text-style (editor-font pane))
      (multiple-value-bind (cell h baseline) (deuce/font-metrics pane medium)
        (let* ((margin (editor-margin pane))
               (step (+ 2 (ceiling h)))
               (rows (max 1 (floor (- height (* 2 margin)) step)))
               (columns (max 1 (floor (- width (* 2 margin)) cell)))
               (point (editor-point pane)) (buffer (editor-buffer pane))
               (row (line-number (bp-line point))) (column (visual-column point))
               (selection (editor-selection pane))
               (line-count (count-lines buffer))
               (column-count (when (editor-horizontal-scroll-bar pane) (editor-content-columns pane)))
               (first (min (max 0 (- line-count rows))
                           (if (reveal-point-p pane) (reveal row (first-row pane) rows) (first-row pane))))
               (start (if (reveal-point-p pane) (reveal column (first-column pane) columns) (first-column pane))))
          (when column-count (setf start (min start (max 0 (- column-count columns)))))
          (setf (cell-width pane) cell (row-height pane) step (visible-rows pane) rows
                (first-row pane) first (first-column pane) start)
          (update-editor-scroll-bar (editor-vertical-scroll-bar pane) line-count first rows)
          (when column-count
            (update-editor-scroll-bar (editor-horizontal-scroll-bar pane) column-count start columns))
          (deuce/clear-area medium 0 0 width height)
          (loop for i from first below (min (+ first rows) (count-lines buffer))
                for y from margin by step
                for line = (buffer-line buffer i)
                for text = (expand-tabs (line-contents line))
                do (when (and (editor-definition-dividers-p pane) (plusp i))
                     (let ((node (line-node line)))
                       (when (and (typep node 'dylan-definition-node)
                                  (bp= (interval-start-bp node) (line-start line)))
                         (deuce/draw-line medium margin (- y 2) (- width margin) (- y 2) :color #x969696))))
                do (when selection
                     (paint-editor-selection medium selection i y start columns cell h (length text) margin))
                do (cond ((and (typep buffer 'mail-buffer) (mail-divider-line-p line))
                          (let ((middle (+ y (floor h 2))))
                            (deuce/draw-line medium margin middle (- width margin) middle :color #x969696)))
                         ((< start (length text))
                          (deuce/draw-string pane medium text margin (+ y baseline)
                                             :start start :end (min (length text) (+ start columns))
                                             :align-y :baseline :do-tabs nil :color #x202028))))
          (when (and (<= first row (+ first rows -1))
                     (<= start column (+ start columns -1))
                     (sheet-frame pane) (eq pane (frame-input-focus (sheet-frame pane))))
            (let ((x (+ margin (* cell (- column start))))
                  (y (+ margin (* step (- row first)))))
              (deuce/draw-line medium x y x (+ y h) :color #x2456ba :thickness 2))))))))
