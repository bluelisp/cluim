;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(row-layout horizontally column-layout vertically
          layout-equalize-widths-p layout-equalize-heights-p))

;/ Box Panes

; In Motif, this would be a row-column widget...
(defclass box-layout-pane (layout-border-mixin layout-pane)
  ((max-major-size :initform 0 :accessor %max-major-size)
   (max-minor-size :initform 0 :accessor %max-minor-size)))

; Bits 12..13 of 'sheet-flags' are reserved for box layouts
(defconstant %equalize_widths #o10000)
(defconstant %equalize_heights #o20000)

(defmethod initialize-instance :after
    ((box box-layout-pane)
     &key equalize-widths equalize-heights equalize-widths? equalize-heights?
          (equalize-widths-p (or equalize-widths equalize-widths?))
          (equalize-heights-p (or equalize-heights equalize-heights?)))
  (let ((bits (logior (if equalize-widths-p %equalize_widths 0)
                      (if equalize-heights-p %equalize_heights 0))))
    (setf (sheet-flags box) (logior (sheet-flags box) bits))))

; Don't change the order of the sheets, because that will break the layout
; Note that 'raise-sheet' will arrange to raise mirrors, which is OK
(defmethod do-raise-sheet
    ((parent box-layout-pane) (sheet sheet) &key (activate t))
  (declare (ignore activate))
  nil)

(defgeneric layout-equalize-widths-p (box))
(defmethod layout-equalize-widths-p ((box box-layout-pane))
  (logtest (sheet-flags box) %equalize_widths))

(defgeneric layout-equalize-heights-p (box))
(defmethod layout-equalize-heights-p ((box box-layout-pane))
  (logtest (sheet-flags box) %equalize_heights))

(defgeneric box-pane-major-spacing (box))

(defun box-pane-compose-space
    (box-pane requested-major fn-major fn-major- fn-major+
     requested-minor fn-minor fn-minor- fn-minor+
     space-composer space-req-creator
     &key equalize-major-size-p equalize-minor-size-p)
  (declare (ignore equalize-minor-size-p))
  (let* ((children (sheet-children box-pane))
         (n-children (count-if (lambda (child)
                                 (and child (not (sheet-withdrawn-p child))))
                               children))
         (major 0) (major+ 0) (major- 0)
         (minor 0) (minor+ 0) (minor- 0)
         (minor-min 0) (minor-max 0)
         (max-major-size 0) (max-minor-size 0))
    (flet ((update-major-space (child space-req)
             (let ((m (funcall fn-major child space-req))
                   (m+ (funcall fn-major+ child space-req))
                   (m- (funcall fn-major- child space-req)))
               (setf max-major-size (max max-major-size m))
               (incf major m)
               (incf major+ m+)
               (incf major- m-)))
           (update-minor-space (child space-req)
             (let ((m (funcall fn-minor child space-req))
                   (m+ (funcall fn-minor+ child space-req))
                   (m- (funcall fn-minor- child space-req)))
               (setf max-minor-size (max max-minor-size m)
                     minor-max (max minor-max m+)
                     minor-min (max minor-min m-)
                     minor (min (max minor m minor-min) minor-max)))))
      (dolist (child children)
        (when child
          (let ((child child))
            (declare (type sheet child))    ; force tighter type...
            (unless (sheet-withdrawn-p child)
              (let ((space-req (funcall space-composer child)))
                (update-major-space child space-req)
                (update-minor-space child space-req)))))))
    (let ((border*2 (* (layout-border box-pane) 2)))
      (flet ((cleanup-major-space ()
               ;; Empty and fully withdrawn boxes must not acquire negative spacing.
               (let ((size-for-spacing
                       (+ (* (max 0 (1- n-children))
                             (box-pane-major-spacing box-pane))
                          border*2)))
                 (cond (equalize-major-size-p
                        (setf major (+ (* n-children max-major-size) size-for-spacing))
                        (when (< major- +fill+) (setf major- major))
                        (when (< major+ +fill+) (setf major+ major)))
                       (t
                        (incf major size-for-spacing)
                        (incf major- size-for-spacing)
                        (incf major+ size-for-spacing)))
                 ; If there's a requested size, use it, but ensure that it
                 ; falls between the min and max sizes
                 (when requested-major
                   (setf major (constrain-size requested-major major- major+)))))
             (cleanup-minor-space ()
               (setf minor- (+ minor-min border*2)
                     minor+ (+ minor-max border*2)
                     minor (+ minor border*2))
               (when requested-minor
                 (setf minor (constrain-size requested-minor minor- minor+)))))
        (cleanup-major-space)
        (cleanup-minor-space))
      (setf (%max-major-size box-pane) max-major-size
            (%max-minor-size box-pane) max-minor-size)
      (funcall space-req-creator major major- major+ minor minor- minor+))))

(defun box-pane-allocate-space
    (box-pane major-sizes box-major-size box-minor-size
     compose alignment-function set-child-edges
     &key major-size-override minor-size-override
          (major-origin 0) (minor-origin 0)
          (major-spacing (box-pane-major-spacing box-pane)))
  (declare (ignore box-major-size))
  (let ((border (layout-border box-pane))
        (major-position (+ major-origin (layout-border box-pane))))
    (loop for sheet in (sheet-children box-pane)
          for suggested-major-size across major-sizes
          for index from 0
          when sheet do
      (let ((sheet sheet))
        (declare (type sheet sheet))        ; force tighter type...
        (unless (sheet-withdrawn-p sheet)
          (multiple-value-bind (major-size minor-size)
              (funcall compose sheet :minor box-minor-size :major suggested-major-size)
            (let ((major-size (or major-size-override major-size))
                  (minor-size (or minor-size-override minor-size)))
              ;; Align using the final size when equalization overrides it.
              (let ((minor-position
                      (+ minor-origin border
                         (funcall alignment-function box-pane sheet 0
                                  (- box-minor-size minor-size) :key index))))
                (funcall set-child-edges sheet
                         major-position minor-position
                         (+ major-position major-size) (+ minor-position minor-size))
                (incf major-position (+ major-size major-spacing)))))))))
  (values))


;/ Row panes, formerly known as hboxes

(defclass row-layout (horizontal-layout-mixin box-layout-pane) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod box-pane-major-spacing ((box row-layout))
  (layout-x-spacing box))

(defmethod do-compose-space ((box-pane row-layout) &key width height)
  (flet ((space-composer (child)
           (pane-space-requirement child :height height))
         (space-req-creator (width min-width max-width height min-height max-height)
           (make-space-requirement
            :width width :min-width min-width :max-width max-width
            :height height :min-height min-height :max-height max-height)))
    (if (null (sheet-children box-pane))
        ;; Preserve the useful CL behavior that an explicitly bordered empty
        ;; box has no preferred extent beyond its border.
        (let ((border*2 (* 2 (layout-border box-pane))))
          (default-space-requirement
           box-pane :width (or width (and (plusp border*2) border*2))
           :height (or height (and (plusp border*2) border*2))))
        (box-pane-compose-space
         box-pane width
         #'space-requirement-width #'space-requirement-min-width #'space-requirement-max-width
         height
         #'space-requirement-height #'space-requirement-min-height #'space-requirement-max-height
         #'space-composer #'space-req-creator
         :equalize-major-size-p (layout-equalize-widths-p box-pane)
         :equalize-minor-size-p (layout-equalize-heights-p box-pane)))))

(defmethod do-allocate-space ((box-pane row-layout) width height)
  (let ((space-requirement (pane-space-requirement box-pane :width width :height height))
        (children (sheet-children box-pane)))
    (multiple-value-bind (left top inner-width inner-height) (inner-bounds box-pane)
      (let* ((n-children (count-if (lambda (child)
                                     (and child (not (sheet-withdrawn-p child))))
                                   children))
             (gaps (max 0 (1- n-children)))
             ;; Do not let spacing consume more than the available inner extent.
             (major-spacing (min (box-pane-major-spacing box-pane)
                                 (floor inner-width (max gaps 1))))
             (total-spacing (* gaps major-spacing))
             (sizes
               (compose-space-for-items
                box-pane (- inner-width total-spacing) space-requirement children
                #'space-requirement-width #'space-requirement-min-width #'space-requirement-max-width
                (lambda (child) (pane-space-requirement child :height height))
                :ratios (layout-x-ratios box-pane))))
        (box-pane-allocate-space
         box-pane sizes inner-width inner-height
         (lambda (child &key major minor)
           (let ((space-req (pane-space-requirement child :width major :height minor)))
             (multiple-value-bind (w w- w+ h h- h+)
                 (space-requirement-components child space-req)
               (values (constrain-size (or major w) w- w+)
                       (constrain-size (or minor h) h- h+)))))
         #'layout-align-sheet-y
         (lambda (sheet left top right bottom)
           ;; CL's public allocation protocol uses absolute coordinates.
           (allocate-space sheet left top (- right left) (- bottom top)))
         :major-size-override (and (layout-equalize-widths-p box-pane)
                                   (%max-major-size box-pane))
         :minor-size-override (and (layout-equalize-heights-p box-pane)
                                   (%max-minor-size box-pane))
         :major-origin (- left (layout-border box-pane))
         :minor-origin (- top (layout-border box-pane))
         :major-spacing major-spacing)))))


; Options can be any of the pane sizing options, plus SPACING: and X-RATIOS:, etc
(defmacro horizontally ((&rest options) &body contents)
  ;--- It would be nice to have syntax for ratios...
  `(make-instance 'row-layout :children (vector ,@contents) ,@options))


;/ Default implementation

(defclass row-layout-pane (row-layout) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'row-layout)) &key &allow-other-keys)
  (values 'row-layout-pane nil))


;/ Column panes, formerly known as vboxes

(defclass column-layout (vertical-layout-mixin box-layout-pane) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod box-pane-major-spacing ((box column-layout))
  (layout-y-spacing box))

(defmethod do-compose-space ((box-pane column-layout) &key width height)
  (flet ((space-composer (child)
           (pane-space-requirement child :width width))
         (space-req-creator (height min-height max-height width min-width max-width)
           (make-space-requirement
            :width width :min-width min-width :max-width max-width
            :height height :min-height min-height :max-height max-height)))
    (if (null (sheet-children box-pane))
        ;; Preserve the useful CL behavior that an explicitly bordered empty
        ;; box has no preferred extent beyond its border.
        (let ((border*2 (* 2 (layout-border box-pane))))
          (default-space-requirement
           box-pane :width (or width (and (plusp border*2) border*2))
           :height (or height (and (plusp border*2) border*2))))
        (box-pane-compose-space
         box-pane height
         #'space-requirement-height #'space-requirement-min-height #'space-requirement-max-height
         width
         #'space-requirement-width #'space-requirement-min-width #'space-requirement-max-width
         #'space-composer #'space-req-creator
         :equalize-major-size-p (layout-equalize-heights-p box-pane)
         :equalize-minor-size-p (layout-equalize-widths-p box-pane)))))

(defmethod do-allocate-space ((box-pane column-layout) width height)
  (let ((space-requirement (pane-space-requirement box-pane :width width :height height))
        (children (sheet-children box-pane)))
    (multiple-value-bind (left top inner-width inner-height) (inner-bounds box-pane)
      (let* ((n-children (count-if (lambda (child)
                                     (and child (not (sheet-withdrawn-p child))))
                                   children))
             (gaps (max 0 (1- n-children)))
             ;; Do not let spacing consume more than the available inner extent.
             (major-spacing (min (box-pane-major-spacing box-pane)
                                 (floor inner-height (max gaps 1))))
             (total-spacing (* gaps major-spacing))
             (sizes
               (compose-space-for-items
                box-pane (- inner-height total-spacing) space-requirement children
                #'space-requirement-height #'space-requirement-min-height #'space-requirement-max-height
                (lambda (sheet) (pane-space-requirement sheet :width width))
                :ratios (layout-y-ratios box-pane))))
        (box-pane-allocate-space
         box-pane sizes inner-height inner-width
         (lambda (child &key major minor)
           (let ((space-req (pane-space-requirement child :width minor :height major)))
             (multiple-value-bind (w w- w+ h h- h+)
                 (space-requirement-components child space-req)
               (values (constrain-size (or major h) h- h+)
                       (constrain-size (or minor w) w- w+)))))
         #'layout-align-sheet-x
         (lambda (sheet top left bottom right)
           ;; CL's public allocation protocol uses absolute coordinates.
           (allocate-space sheet left top (- right left) (- bottom top)))
         :major-size-override (and (layout-equalize-heights-p box-pane)
                                   (%max-major-size box-pane))
         :minor-size-override (and (layout-equalize-widths-p box-pane)
                                   (%max-minor-size box-pane))
         :major-origin (- top (layout-border box-pane))
         :minor-origin (- left (layout-border box-pane))
         :major-spacing major-spacing)))))


; Options can be any of the pane sizing options, plus SPACING:
(defmacro vertically ((&rest options) &body contents)
  ;--- It would be nice to have syntax for ratios...
  `(make-instance 'column-layout :children (vector ,@contents) ,@options))


;/ Default implementation

(defclass column-layout-pane (column-layout) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'column-layout)) &key &allow-other-keys)
  (values 'column-layout-pane nil))
