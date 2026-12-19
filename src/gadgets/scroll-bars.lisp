;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Scroll bars
(in-package #:cluim)

(export '(scroll-bar gadget-slug-size update-scroll-bar attach-scroll-bar detach-scroll-bar
          scroll-attached-sheets note-scroll-bar-changed scroll-up-line scroll-down-line
          scroll-up-page scroll-down-page scroll-to-position scroll-by-pixels
          gadget-line-scroll-amount gadget-page-scroll-amount))

;;; Scroll bars implement the inclusive range convention used by scrollers.

(defclass scroll-bar (slug-gadget-mixin range-gadget)
  ((scrolling-sheets :initform nil :reader scrolling-sheets)
   (thumb-pointer :initform nil :accessor scroll-bar-thumb-pointer))
  (:default-initargs :orientation :vertical :value-range '(0 100) :increment 1))

(defmethod initialize-instance :around ((bar scroll-bar) &rest options &key (orientation :vertical))
  (let ((options (copy-list options)))
    ;; Shared sheet defaults would otherwise hide which dimensions were omitted.
    (apply #'call-next-method bar
           (append options (if (eq orientation :horizontal)
                               (list :width 120 :height 18)
                               (list :width 18 :height 120))))))

(defmethod range-max-start ((bar scroll-bar))
  (clamp-gadget-range (+ (- (range-max bar) (gadget-slug-size bar)) (gadget-value-increment bar))
         (range-min bar) (range-max bar)))

(defmethod initialize-instance :after ((bar scroll-bar) &key)
  (check-type (gadget-slug-size bar) (real 0)))

(defmethod execute-value-changing-callback :before ((bar scroll-bar) client id)
  (declare (ignore client id))
  (scroll-attached-sheets bar))
(defmethod execute-value-changed-callback :before ((bar scroll-bar) client id)
  (declare (ignore client id))
  (scroll-attached-sheets bar))

(defmethod (setf gadget-slug-size) (size (bar scroll-bar))
  (check-type size (real 0))
  (setf (slot-value bar 'slug-size) size
        (slot-value bar 'value) (normalize-range-value bar (gadget-value bar)))
  (repaint bar)
  size)

;; Synchronize inclusive content and window endpoints without callbacks.
(defmethod update-scroll-bar ((bar scroll-bar) contents-start contents-end visible-start visible-end)
  (setf (slot-value bar 'range) (checked-value-range (list contents-start contents-end))
        (slot-value bar 'slug-size) (max 0 (+ (- visible-end visible-start) (gadget-value-increment bar)))
        (slot-value bar 'value) (normalize-range-value bar visible-start))
  (note-scroll-bar-changed bar)
  bar)

(defmethod range-thumb-size ((bar scroll-bar) length)
  (let ((total (+ (- (range-max bar) (range-min bar)) (gadget-value-increment bar))))
    (min length (max 10 (round (* length (gadget-slug-size bar)) total)))))

(defun pointer-over-scroll-bar-thumb-p (bar start size travel)
  (let ((position (scroll-bar-thumb-pointer bar)))
    (when (and position (plusp travel))
      (multiple-value-bind (width height) (sheet-size bar)
        (let* ((vertical (eq (gadget-orientation bar) :vertical))
               (axis (if vertical (cdr position) (car position)))
               (cross-axis (if vertical (car position) (cdr position)))
               (cross-size (if vertical width height)))
          (and (<= 2 cross-axis) (< cross-axis (- cross-size 2))
               (<= (+ 2 start) axis) (< axis (+ 2 start size))))))))

(defmethod range-thumb-color ((bar scroll-bar) start size travel)
  (gadget-theme-color
   (gadget-theme bar)
   (cond ((not (gadget-effectively-enabled-p bar)) :scroll-bar-disabled-thumb)
         ((and (plusp travel)
               (or (range-dragging-p bar)
                   (pointer-over-scroll-bar-thumb-p bar start size travel)))
          :scroll-bar-active-thumb)
         (t :scroll-bar-thumb))))

(defun update-scroll-bar-thumb-pointer (bar position)
  (multiple-value-bind (start size travel) (range-geometry bar)
    (let ((color (range-thumb-color bar start size travel)))
      (setf (scroll-bar-thumb-pointer bar) position)
      (unless (eql color (range-thumb-color bar start size travel))
        (repaint bar)))))

(defmethod handle-event :after ((bar scroll-bar) (event pointer-motion-event))
  (update-scroll-bar-thumb-pointer
   bar (unless (typep event 'pointer-exit-event)
         (cons (event-x event) (event-y event)))))

(defmethod handle-event :after ((bar scroll-bar) (event button-press-event))
  (when (gadget-left-click-p event)
    (setf (scroll-bar-thumb-pointer bar) (cons (event-x event) (event-y event)))
    (repaint bar)))

(defmethod handle-event :after ((bar scroll-bar) (event button-release-event))
  (when (gadget-left-click-p event)
    (setf (scroll-bar-thumb-pointer bar) (cons (event-x event) (event-y event)))
    (repaint bar)))

(defmethod cancel-gadget-interaction ((bar scroll-bar))
  (when (or (range-dragging-p bar) (scroll-bar-thumb-pointer bar))
    (release-pointer bar)
    (setf (slot-value bar 'drag-start) nil
          (scroll-bar-thumb-pointer bar) nil)
    (unless (sheet-destroyed-p bar) (repaint bar))
    t))

(defmethod range-page-amount ((bar scroll-bar))
  (max (gadget-value-increment bar) (gadget-slug-size bar)))

(defgeneric attach-scroll-bar (sheet scroll-bar))
(defgeneric detach-scroll-bar (sheet scroll-bar))
(defgeneric note-scroll-bar-changed (scroll-bar))

(defmethod attach-scroll-bar ((sheet scrolling-sheet-mixin) (bar scroll-bar))
  (with-slots (scrolling-sheets) bar
    (unless (member sheet scrolling-sheets) (push sheet scrolling-sheets)))
  sheet)

(defmethod detach-scroll-bar ((sheet scrolling-sheet-mixin) (bar scroll-bar))
  (with-slots (scrolling-sheets) bar
    (setf scrolling-sheets (remove sheet scrolling-sheets)))
  sheet)

(defmethod (setf sheet-horizontal-scroll-bar) (bar (sheet scrolling-sheet-mixin))
  (let ((old (slot-value sheet 'horizontal-bar)))
    (unless (eq old bar)
      (when (typep old 'scroll-bar) (detach-scroll-bar sheet old))
      (setf (slot-value sheet 'horizontal-bar) bar)
      (when (typep bar 'scroll-bar) (attach-scroll-bar sheet bar))))
  bar)

(defmethod (setf sheet-vertical-scroll-bar) (bar (sheet scrolling-sheet-mixin))
  (let ((old (slot-value sheet 'vertical-bar)))
    (unless (eq old bar)
      (when (typep old 'scroll-bar) (detach-scroll-bar sheet old))
      (setf (slot-value sheet 'vertical-bar) bar)
      (when (typep bar 'scroll-bar) (attach-scroll-bar sheet bar))))
  bar)

(defmethod note-scroll-bar-changed ((bar scroll-bar))
  (repaint bar))

(defun scroll-attached-sheets (bar)
  (let ((start (gadget-value bar))
        (end (+ (gadget-value bar) (gadget-slug-size bar))))
    (dolist (sheet (scrolling-sheets bar))
      (multiple-value-bind (left top right bottom) (sheet-visible-range sheet)
        (if (eq (gadget-orientation bar) :vertical)
            (set-sheet-visible-range sheet left start right end)
            (set-sheet-visible-range sheet start top end bottom))))))

(defmethod line-scroll-amount ((bar scroll-bar) orientation)
  (if (scrolling-sheets bar)
      (loop for sheet in (scrolling-sheets bar)
            minimize (or (line-scroll-amount sheet orientation) 1))
      (max 1 (floor (* (gadget-value-increment bar) 3)))))

(defmethod page-scroll-amount ((bar scroll-bar) orientation)
  (if (scrolling-sheets bar)
      (loop for sheet in (scrolling-sheets bar)
            minimize (or (page-scroll-amount sheet orientation) 1))
      (max 1 (floor (gadget-slug-size bar)))))

(defmethod gadget-line-scroll-amount ((bar scroll-bar))
  (line-scroll-amount bar (gadget-orientation bar)))
(defmethod gadget-page-scroll-amount ((bar scroll-bar))
  (page-scroll-amount bar (gadget-orientation bar)))

(defun scroll-by-pixels (bar pixels)
  (change-range-value bar (+ (gadget-value bar) pixels)))

(defun scroll-up-line (bar)
  (scroll-by-pixels bar (- (gadget-line-scroll-amount bar))))
(defun scroll-down-line (bar)
  (scroll-by-pixels bar (gadget-line-scroll-amount bar)))
(defun scroll-up-page (bar)
  (scroll-by-pixels bar (- (gadget-page-scroll-amount bar))))
(defun scroll-down-page (bar)
  (scroll-by-pixels bar (gadget-page-scroll-amount bar)))

(defgeneric scroll-to-position (bar position))
(defmethod scroll-to-position ((bar scroll-bar) (position real))
  (change-range-value bar position))
(defmethod scroll-to-position ((bar scroll-bar) (position (eql :top)))
  (change-range-value bar (range-min bar)))
(defmethod scroll-to-position ((bar scroll-bar) (position (eql :bottom)))
  (change-range-value bar (range-max-start bar)))


(defmethod range-track-click ((bar scroll-bar) axis start size travel)
  (declare (ignore size travel))
  (change-range-value bar (+ (gadget-value bar) (* (if (< axis start) -1 1) (range-page-amount bar)))))
