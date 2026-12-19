;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Tab controls
(in-package #:cluim)

(export '(tab-control tab-control-page tab-control-pages tab-control-current-page
          tab-control-labels tab-control-named-child tab-control-tabs-position
          tab-control-default-value-key note-pages-changed page-initial-focus))

;;; Tabs own their pages; only the selected page participates in display/input.

(defclass tab-control-page (single-child-wrapping-pane)
  ((label :initarg :label :initform "" :accessor gadget-label)
   (value :initarg :value :reader gadget-value)
   (initial-focus :initarg :input-focus :initarg :initial-focus :initform nil :reader page-initial-focus))
  (:default-initargs :accepts-focus-p nil))

(defmethod gadget-value :around ((page tab-control-page))
  (if (slot-boundp page 'value) (call-next-method) (gadget-label page)))

(defmethod page-initial-focus ((sheet sheet)) nil)

(defgeneric tab-control-default-value-key (page))
(defmethod tab-control-default-value-key ((page sheet)) nil)
(defmethod tab-control-default-value-key ((page labelled-gadget-mixin))
  (or (gadget-id page) (gadget-label page)))

(defclass tab-control (portable-gadget multiple-child-mixin)
  ((current-page :initform nil :reader tab-control-current-page)
   (tabs-position :initarg :tabs-position :initform :top :reader tab-control-tabs-position)
   (label-key :initarg :label-key :initform #'gadget-label :reader tab-label-key)
   (value-key :initarg :value-key :initform #'tab-control-default-value-key :reader tab-value-key))
  (:default-initargs :width 280 :height 150))

(defun tab-control-pages (control) (sheet-children control))

(defun find-tab-control-page (control value)
  (find value (tab-control-pages control) :key (tab-value-key control) :test #'equal))

(defun tab-control-labels (control)
  (map 'vector (lambda (page)
                 (or (funcall (tab-label-key control) page) "{no-label}"))
       (tab-control-pages control)))

(defun tab-control-named-child (control name)
  (find name (tab-control-pages control) :key (tab-label-key control) :test #'equal))

(defmethod initialize-instance :after ((control tab-control) &key (pages nil pages-p) current-page (value nil value-p))
  (unless (member (tab-control-tabs-position control) '(:top :bottom))
    (error 'type-error :datum (tab-control-tabs-position control) :expected-type '(member :top :bottom)))
  (when pages-p (setf (tab-control-pages control) pages))
  (cond (current-page (setf (tab-control-current-page control) current-page))
        (value-p (setf (gadget-value control) value))
        (t (setf (tab-control-current-page control) (first (tab-control-pages control))))))

(defmethod layout-visible-children ((control tab-control))
  (let ((page (tab-control-current-page control)))
    (when page (list page))))

(defun clear-tab-page-input (control page)
  (let ((frame (sheet-frame control)))
    (when (and frame page)
      (let ((focus (frame-input-focus frame)) (capture (pointer-capture frame)))
        (when (and capture (or (eq capture page) (sheet-ancestor-p capture page)))
          (release-pointer capture))
        (when (and focus (or (eq focus page) (sheet-ancestor-p focus page)))
          (setf (frame-input-focus frame) nil))))))

(defgeneric note-pages-changed (control))
(defmethod note-pages-changed ((control tab-control)) (repaint control))

(defun activate-tab-page (control page previous)
  (unless (eq page previous)
    (clear-tab-page-input control previous)
    (let ((frame (sheet-frame control)))
      (when frame
        (let ((focus (and page (page-initial-focus page))))
          (when (and focus (eq frame (sheet-frame focus)))
            (setf (frame-input-focus frame) focus))))))
  (multiple-value-call #'do-allocate-space control (sheet-size control))
  (repaint control))

(defun (setf tab-control-pages) (pages control)
  (let* ((pages (coerce pages 'list))
         (previous (tab-control-current-page control))
         (selected (if (member previous pages) previous (first pages))))
    (map nil (lambda (page) (check-type page sheet)) pages)
    ;; Clear focus before removal detaches a page and its children.
    (unless (eq previous selected) (clear-tab-page-input control previous))
    (setf (sheet-children control) pages
          (slot-value control 'current-page) selected)
    (note-pages-changed control)
    (activate-tab-page control selected previous)
    pages))

(defun (setf tab-control-current-page) (page control)
  (let ((selected (if (stringp page) (or (tab-control-named-child control page)
                                         (error "No tab page named ~S" page)) page))
        (previous (tab-control-current-page control)))
    (unless (or (null selected) (member selected (tab-control-pages control)))
      (error "~S is not a page of ~S" selected control))
    (unless (eq selected previous)
      (setf (slot-value control 'current-page) selected)
      (activate-tab-page control selected previous))
    page))

(defmethod gadget-value ((control tab-control))
  (let ((page (tab-control-current-page control)))
    (when page (funcall (tab-value-key control) page))))

(defmethod do-gadget-value-setter ((control tab-control) value)
  (setf (tab-control-current-page control) (find-tab-control-page control value)))

(defconstant +tab-strip-height+ 28)

(defmethod do-allocate-space ((control tab-control) width height)
  (multiple-value-bind (x y) (sheet-bounds control)
    (let* ((strip (min height +tab-strip-height+))
           (page-y (if (eq :top (tab-control-tabs-position control)) (+ y strip) y)))
      (dolist (page (tab-control-pages control))
        (allocate-space page x page-y width (- height strip))))))

(defun tab-strip-bounds (control height)
  (let ((strip (min height +tab-strip-height+)))
    (if (eq :top (tab-control-tabs-position control)) (values 0 strip)
        (values (- height strip) height))))

(defun user-select-tab (control page)
  (unless (eq page (tab-control-current-page control))
    (setf (tab-control-current-page control) page)
    (notify-gadget-value-changed control)))

(defmethod handle-event ((control tab-control) (event button-press-event))
  (when (and (gadget-enabled-p control) (eq (event-sheet event) control)
             (gadget-left-click-p event) (gadget-hit-p control event))
    (multiple-value-bind (width height) (sheet-size control)
      (multiple-value-bind (top bottom) (tab-strip-bounds control height)
        (let* ((pages (tab-control-pages control)) (count (length pages)))
          (when (and (plusp count) (<= top (event-y event)) (< (event-y event) bottom))
            (focus-gadget control)
            (user-select-tab control (nth (floor (* count (event-x event)) width) pages))
            t))))))

(defmethod handle-event ((control tab-control) (event key-press-event))
  (when (and (gadget-enabled-p control) (gadget-focused-p control) (zerop (event-modifier-state event)))
    (let* ((pages (tab-control-pages control)) (count (length pages))
           (current (position (tab-control-current-page control) pages))
           (key (event-key-name event)))
      (when (and (plusp count) (member key '(:left :right :home :end)))
        (user-select-tab control (nth (case key (:home 0) (:end (1- count))
                                              (:left (mod (1- (or current 0)) count))
                                              (:right (mod (1+ (or current -1)) count))) pages))
        t))))

(defmethod paint-sheet ((control tab-control) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (w h) (paint-gadget-face control medium)
    (multiple-value-bind (top bottom) (tab-strip-bounds control h)
      (let ((pages (tab-control-pages control)))
        (loop with count = (length pages) for page in pages for index from 0
              for left = (ceiling (* w index) count)
              for right = (ceiling (* w (1+ index)) count)
              when (and (> (- right left) 2) (> (- bottom top) 2)) do
                (draw-rectangle medium (1+ left) (1+ top) (1- right) (1- bottom) :filled t
                                :color (if (eq page (tab-control-current-page control)) #xc5dafa #xe5eaf0))
                (with-drawing-options (medium :clipping-region (make-bounding-box left top right bottom))
                  (draw-text medium (princ-to-string (funcall (tab-label-key control) page))
                             (+ left 6) (+ top 18) :color (gadget-ink control))))))))
