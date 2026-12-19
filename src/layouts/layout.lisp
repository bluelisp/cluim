;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(layout-pane stack-layout stack-layout-mapped-page layout-visible-children
          horizontally-elastic-p vertically-elastic-p relayout-children
          pane-space-requirement make-space-requirement reset-space-requirement
          invalidate-space-requirements))

;/ Layout Protocol

; The superclass of all panes that do layout on their children,
; for example, <row-layout>, <column-layout>, and <table-layout>.
; Panes that merely implement 'do-compose-space' (such as all the
; gadgets) aren't subclasses of <layout>.
(defclass layout (sheet) ())
(defun layout-p (object) (typep object 'layout))

(deftype vertical-position () '(member :top :bottom))
(deftype horizontal-position () '(member :left :right))
(deftype y-alignment () '(member :top :bottom :center :centre :baseline))
(deftype x-alignment () '(member :left :right :center :centre))

;; The sheet protocol retains two preferred values and absolute allocation.
;; PANE-SPACE-REQUIREMENT is Dylan's object-returning compose-space.
(defgeneric pane-space-requirement (pane &key width height))
(defgeneric do-compose-space (pane &key width height))
(defgeneric do-allocate-space (pane width height))
(defgeneric default-space-requirement
    (sheet &key width min-width max-width height min-height max-height &allow-other-keys))
(defgeneric invalidate-space-requirements (sheet))
(defgeneric horizontally-elastic-p (sheet))
(defgeneric vertically-elastic-p (sheet))
(defmethod horizontally-elastic-p ((sheet sheet)) nil)
(defmethod vertically-elastic-p ((sheet sheet)) nil)


;/ Default methods for layout protocol

(defmethod pane-space-requirement ((pane sheet) &key width height)
  (let ((space-req (do-compose-space pane :width width :height height)))
    ;--- Maybe remove this if the efficiency loss is too huge...
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components pane space-req)
      (assert (and (integerp w) (integerp w-) (integerp w+)
                   (integerp h) (integerp h-) (integerp h+)) ()
              "Space requirement components are all integers"))
    space-req))

;; Existing clients can specialize the two-value protocol instead of
;; DO-COMPOSE-SPACE. Only the fallback below calls that primary method.
(defvar *composing-preferences-for* nil)
(defmethod compose-space :around ((pane sheet))
  (if (eq pane *composing-preferences-for*)
      (call-next-method)
      (multiple-value-bind (w w- w+ h) (space-requirement-components pane (pane-space-requirement pane))
        (declare (ignore w- w+))
        (values w h))))

(defmethod allocate-space :after ((pane sheet) x y width height)
  (declare (ignore x y))
  (do-allocate-space pane width height))

;--- This seems dubious...
(defmethod do-allocate-space ((pane sheet) width height)
  (declare (ignore width height))
  nil)


;/ Layout Mixin

(defclass layout-mixin (layout) ())

(defclass leaf-layout-mixin (layout-mixin) ())

(defclass composite-layout-mixin (layout-mixin) ())

; When the region of a sheet gets changed during layout, we want to
; re-layout its children to conform to the new geometry
(defmethod relayout-children ((pane composite-layout-mixin))
  (multiple-value-call #'allocate-space pane (sheet-bounds pane)))

(defmethod sheet-laid-out-to-size-p ((pane composite-layout-mixin) width height)
  (declare (ignore width height))
  (and (sheet-layed-out-p pane) (call-next-method)))


;/ Space Requirement Mixin

; This class manages a space requirement object for panes that don't
; have a 'compose-space' method.  It's most useful with <layout-mixin>.
(defclass space-requirement-mixin (sheet) ())

;; The sheet owns the base slot so raw CL sheets can participate as well.
(defmethod initialize-instance :after
    ((pane space-requirement-mixin) &rest initargs &key space-requirement &allow-other-keys)
  (setf (slot-value pane 'space-requirement)
        (or space-requirement (apply #'default-space-requirement pane initargs))))

(defun check-minimum-size (pane width height space-req)
  (when space-req
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components pane space-req)
      (declare (ignore w w+ h h+))
      (when (or (and w- (< width w-)) (and h- (< height h-)))
        (warn "Resizing sheet ~S to be too small -- ~DX~D, not ~DX~D"
              pane width height w- h-)))))

(defmethod validate-sheet-size :after ((pane space-requirement-mixin) width height)
  (unless (slot-value pane 'cached-space-requirement)
    (check-minimum-size pane width height (slot-value pane 'space-requirement))))

(defmethod do-compose-space ((pane space-requirement-mixin) &rest keys &key width height)
  (declare (ignore width height))
  (or (slot-value pane 'space-requirement)
      (apply #'default-space-requirement pane keys)))

(defmethod default-space-requirement
    ((sheet sheet) &key width min-width max-width height min-height max-height &allow-other-keys)
  (make-space-requirement
   :width (or width +default-sheet-size+) :height (or height +default-sheet-size+)
   :min-width (or min-width 0) :min-height (or min-height 0)
   :max-width (or max-width +fill+) :max-height (or max-height +fill+)))

; Resets and decaches the space requirement for a single pane
(defmethod reset-space-requirement ((pane sheet) &key (space-requirement nil supplied-p))
  (when supplied-p (setf (slot-value pane 'space-requirement) space-requirement))
  (setf (sheet-layed-out-p pane) nil))

(defmethod reset-space-requirement ((pane space-requirement-mixin) &key space-requirement)
  (setf (slot-value pane 'space-requirement) space-requirement)
  (call-next-method))

(defmethod (setf pane-space-requirement) (requirement (pane sheet) &key width height)
  (declare (ignore width height))
  (reset-space-requirement pane :space-requirement requirement)
  requirement)


;/ Cached Space Requirements

; If both <cached-space-requirement-mixin> and <space-requirement-mixin>
; appear in the same CPL, then <cached-space-requirement-mixin> must
; precede <space-requirement-mixin>
(defclass cached-space-requirement-mixin (sheet) ())
  ; Contains a triple of [space-req, width, height]

(defmethod validate-sheet-size :after ((pane cached-space-requirement-mixin) width height)
  (let ((cache (slot-value pane 'cached-space-requirement)))
    (when cache (check-minimum-size pane width height (aref cache 0)))))

; Yes, this really is a wrapper on 'compose-space', not on 'DO-compose-space'.
; It's here so we can try using the cache before doing 'do-compose-space'
(defmethod pane-space-requirement :around
    ((pane cached-space-requirement-mixin) &key width height)
  (with-slots (cached-space-requirement) pane
    (let ((cache cached-space-requirement))
      (if (and cache (eql width (aref cache 1)) (eql height (aref cache 2)))
          (aref cache 0)
          (let ((space-req (call-next-method)))
            (setf cached-space-requirement (vector space-req width height))
            space-req)))))

(defmethod (setf sheet-layed-out-p) :after ((laid-out-p (eql nil)) (pane sheet))
  ;; Invalidate cached ancestors when a nested layout changes its children.
  (loop for node = pane then (sheet-parent node) while node
        do (setf (slot-value node 'cached-space-requirement) nil)))

(defmethod (setf sheet-children) :after (children (pane multiple-child-mixin))
  (declare (ignore children))
  ;; Reordering existing children does not trigger child-added/removed hooks.
  (setf (sheet-layed-out-p pane) nil))

(defmethod (setf sheet-withdrawn-p) :around (withdrawn-p (pane sheet) &key do-repaint clear)
  (declare (ignore do-repaint clear))
  (when (and (sheet-parent pane) (not (eql withdrawn-p (sheet-withdrawn-p pane))))
    (setf (sheet-layed-out-p (sheet-parent pane)) nil))
  (call-next-method))

; Reset an entire sheet hierarchy to an un-layed-out state
(defmethod invalidate-space-requirements ((sheet sheet))
  (do-sheet-tree (lambda (node) (setf (sheet-layed-out-p node) nil)) sheet)
  ;; Preserve eager redisplay for attached portable frames.
  (when (sheet-frame sheet) (relayout-frame (sheet-frame sheet)))
  sheet)

;/ Client Overridability

; Bits 15..16  of 'sheet-flags' are reserved for fixed space requirements
(defconstant %fixed_width #o100000)
(defconstant %fixed_height #o200000)

; The idea here is that a user can specify an "overriding" space req for
; a pane.  Any non-#f component in the space req is used to override the
; space requirement that would normally be used for the pane.
; Note that this needs to precede some class, such as <layout-mixin>, that
; implements a method for 'compose-space'
(defclass client-overridability-mixin (sheet)
  ((override-space-requirement :initform nil)))

(defmethod initialize-instance :after
    ((pane sheet) &key (resizable t) (resizable-p resizable)
                  (fixed-width (not resizable-p)) (fixed-height (not resizable-p))
                  (fixed-width-p fixed-width) (fixed-height-p fixed-height))
  (setf (sheet-flags pane) (logior (sheet-flags pane)
                                  (if fixed-width-p %fixed_width 0)
                                  (if fixed-height-p %fixed_height 0))))

(defmethod initialize-instance :after
    ((pane client-overridability-mixin)
     &key space-requirement width min-width max-width height min-height max-height)
  (when (or space-requirement width min-width max-width height min-height max-height)
    (setf (slot-value pane 'override-space-requirement)
          (or space-requirement
              (make-space-requirement
               :width width :min-width min-width :max-width max-width
               :height height :min-height min-height :max-height max-height)))))

(defun explicit-space-requirement (pane)
  (or (when (typep pane 'client-overridability-mixin)
        (slot-value pane 'override-space-requirement))
      (unless (typep pane 'space-requirement-mixin)
        (slot-value pane 'space-requirement))))

(defun sheet-force-fixed-width-p (pane)
  (logtest (sheet-flags pane) %fixed_width))

(defun sheet-force-fixed-height-p (pane)
  (logtest (sheet-flags pane) %fixed_height))

(declaim (inline constrain-size))
(defun constrain-size (preferred-size min-size max-size)
  (max min-size (min max-size preferred-size)))

;; Raw CL leaves retain their natural size unless declared elastic. Their
;; two-value methods remain the source of preferred dimensions.
(defmethod do-compose-space ((pane sheet) &key width height)
  (declare (ignore width height))
  (let ((*composing-preferences-for* pane))
    (multiple-value-bind (w h) (compose-space pane)
      (with-slots (min-width max-width min-height max-height) pane
        (let ((w- (or min-width 0)) (h- (or min-height 0))
              (w+ (or max-width (if (horizontally-elastic-p pane) +fill+ (max w (or min-width 0)))))
              (h+ (or max-height (if (vertically-elastic-p pane) +fill+ (max h (or min-height 0))))))
          (make-space-requirement
           :width (constrain-size w w- w+) :min-width w- :max-width w+
           :height (constrain-size h h- h+) :min-height h- :max-height h+))))))

(defmethod do-compose-space ((pane leaf-layout-mixin) &key width height)
  (with-slots (preferred-width preferred-height min-width max-width min-height max-height) pane
    (default-space-requirement pane :width (or width preferred-width) :height (or height preferred-height)
                               :min-width min-width :max-width max-width
                               :min-height min-height :max-height max-height)))

; Yes, this really is a wrapper on 'compose-space', not on 'DO-compose-space'
; Note that 'compose-space' constrains the width and height to be within the
; newly defined bounds.
(defmethod pane-space-requirement :around ((pane sheet) &key width height)
  (let* ((fixed-width-p (sheet-force-fixed-width-p pane))
         (fixed-height-p (sheet-force-fixed-height-p pane))
         (override (explicit-space-requirement pane))
         (space-req (call-next-method pane
                                      ; Don't take top-down advice for fixed width or height
                                      :width (unless fixed-width-p width)
                                      :height (unless fixed-height-p height))))
    (if (or fixed-width-p fixed-height-p override)
        (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components pane space-req)
          (multiple-value-bind (ow ow- ow+ oh oh- oh+)
              (space-requirement-components pane (or override space-req))
            (let* ((min-width (or ow- w-)) (max-width (or ow+ w+))
                   (min-height (or oh- h-)) (max-height (or oh+ h+))
                   (nw (constrain-size (or ow w) min-width max-width))
                   (nh (constrain-size (or oh h) min-height max-height)))
              (make-space-requirement
               :width nw :min-width (if fixed-width-p nw min-width) :max-width (if fixed-width-p nw max-width)
               :height nh :min-height (if fixed-height-p nh min-height) :max-height (if fixed-height-p nh max-height)))))
        space-req)))


;/ Wrapping Layout Mixin

; This class gets used when the pane in question uses exactly the same
; space requirements as the "sum" of its children's requirements.  Viewport
; panes are good examples of this.
(defclass wrapping-layout-mixin (client-overridability-mixin composite-layout-mixin) ())

(defun maximum-child-requirement (pane children width height border)
  (let* ((extra (* 2 border))
         (child-width (and width (max 0 (- width extra))))
         (child-height (and height (max 0 (- height extra))))
         (w 0) (w- 0) (w+ 0) (h 0) (h- 0) (h+ 0))
    (dolist (child children)
      (let ((sr (pane-space-requirement child :width child-width :height child-height)))
        (multiple-value-bind (cw cw- cw+ ch ch- ch+) (space-requirement-components child sr)
          ;--- sheet-position(child)...
          ;; Offsets are zero.
          (setf w (max w cw) w- (max w- cw-) w+ (max w+ cw+)
                h (max h ch) h- (max h- ch-) h+ (max h+ ch+)))))
    (space-requirement+ pane
      (make-space-requirement
       :width (constrain-size (or child-width w) w- w+) :min-width w- :max-width w+
       :height (constrain-size (or child-height h) h- h+) :min-height h- :max-height h+)
      :width extra :height extra)))

(defgeneric wrapping-layout-children (pane))
(defmethod wrapping-layout-children ((pane wrapping-layout-mixin))
  (remove-if #'sheet-withdrawn-p (sheet-children pane)))

(defmethod do-compose-space ((pane wrapping-layout-mixin) &key width height)
  (let ((children (wrapping-layout-children pane)))
    (cond ((null children) (default-space-requirement pane :width width :height height))
          ((null (rest children))        ; optimize a very common case...
           (pane-space-requirement (first children) :width width :height height))
          (t (maximum-child-requirement pane children width height 0)))))

(defun allocate-preferred-children (pane &optional (children (sheet-children pane)))
  (dolist (child children)
    (unless (sheet-withdrawn-p child)
      (multiple-value-bind (w h) (compose-space child)
        (set-sheet-size child w h)))))

(defmethod do-allocate-space ((pane wrapping-layout-mixin) width height)
  (let ((children (wrapping-layout-children pane)))
    (if (= (length children) 1)
        ;--- Do we also want to set the position to (0,0)?
        (multiple-value-bind (x y) (sheet-bounds pane)
          (allocate-space (first children) x y width height))
        (allocate-preferred-children pane children))))


;/ Generally useful layout function
;/ Used all over to satisfy constraints


; This supa dupa version works by calculating the sizes required
; by the ratios and then constrains these sizes by the max and min
; sizes. Depending on whether the result is larger or smaller than
; the overall required size, the items that cannot be adjusted
; in the right direction to help the fit are then fixed at their
; limiting size. The algorithm then loops back trying to fit the
; remaining items into the remaining space.
;
; SHEET is the sheet on whose behalf the composition is being done.
; DESIRED-SIZE is the desired size for all of the items, and SPACE-REQ
; is a space requirement that describes the items' parent.  The three
; size/min/max functions pull apart space requirements.  ITEMS is a
; sequence of items (sheets or space requirements), and ITEM-COMPOSER
; generates a space requirement from an item.  (For example, when ITEMS
; is a set of sheets, this function is 'compose-space'; when ITEMS is a
; set of space reqs, this function is 'identity'.)
(defun compose-space-for-items
    (sheet desired-size space-req items size-function min-function max-function
     item-composer &key ratios)
  (declare (ignore space-req size-function))
  (let* ((items (coerce items 'vector))
         (n-items (length items))
         (sizes (make-array n-items :initial-element 0))
         (desired-ratios (make-array n-items))
         (sized (make-array n-items :initial-element nil))
         (ratio-denominator 0)
         (size-left desired-size))
    ; Calculate ratios and note withdrawn items
    (loop for item across items for index from 0 do
      (if (and (typep item 'sheet) (sheet-withdrawn-p item))
          (setf (aref sized index) t)
          (let ((ratio (or (and (< index (length ratios)) (elt ratios index)) 1)))
            (check-type ratio (real 0 *))
            (setf (aref desired-ratios index) ratio)
            (incf ratio-denominator ratio))))
    ; Loop until constraints satisfied
    (loop
      ; Calculate desired sizes and note violators
      (let ((constrained-size 0) (constraining-mins nil) (constraining-maxs nil))
        (loop for item across items for index from 0
              unless (aref sized index) do
          (let* ((child (if (typep item 'sheet) item sheet))
                 (item-sr (funcall item-composer item))
                 (ratio (aref desired-ratios index))
                 (desired (if (zerop ratio-denominator) 0
                              (truncate (* size-left ratio) ratio-denominator)))
                 (item-max (funcall max-function child item-sr))
                 (item-min (funcall min-function child item-sr)))
            (cond ((< desired item-min) (push index constraining-mins))
                  ((> desired item-max) (push index constraining-maxs)))
            (setf (aref sizes index) (constrain-size desired item-min item-max))
            (incf constrained-size (aref sizes index))))
        ; Nail down the ones that can't resize in the right direction to help fit
        (let ((limits (cond ((< constrained-size size-left) constraining-maxs)
                            ((> constrained-size size-left) constraining-mins))))
          (unless limits (return sizes))
          (dolist (index limits)
            (decf ratio-denominator (aref desired-ratios index))
            (decf size-left (aref sizes index))
            (setf (aref sized index) t)))))))


;/ The basic layout pane

; The internal layout panes (boxes, tables) are all built on this.
(defclass layout-pane
    (cached-space-requirement-mixin client-overridability-mixin
     composite-layout-mixin multiple-child-mixin)
  ((padding :initarg :padding :initarg :border :initform 0 :accessor layout-padding)))

(defmethod initialize-instance :after ((pane layout-pane) &key)
  (check-type (layout-padding pane) (integer 0 *)))

(defgeneric layout-visible-children (sheet)
  (:documentation "Traverse these children for display, but SHEET-CHILDREN for ownership."))
(defmethod layout-visible-children ((sheet sheet))
  (remove-if #'sheet-withdrawn-p (sheet-children sheet)))

(defmethod horizontally-elastic-p ((sheet layout-pane)) t)
(defmethod vertically-elastic-p ((sheet layout-pane)) t)


;/ Horizontal and vertical layout mixins

(defclass horizontal-layout-mixin (layout)
  ((x-spacing :initarg :x-spacing :initform 0 :accessor layout-x-spacing)
   ; The sequence here allows different alignments for each row in a table
   (y-alignment :initarg :y-alignment :initform :top :accessor layout-y-alignment)
   (x-ratios :initarg :x-ratios :initform nil :accessor layout-x-ratios)))

(defmethod initialize-instance :after
    ((pane horizontal-layout-mixin)
     &key (spacing nil spacing-p) (ratios nil ratios-p))
  (when spacing-p
    (setf (layout-x-spacing pane) spacing))
  (when ratios-p
    (setf (layout-x-ratios pane) ratios))
  (check-type (layout-x-spacing pane) (integer 0 *)))


(defclass vertical-layout-mixin (layout)
  ((y-spacing :initarg :y-spacing :initform 0 :accessor layout-y-spacing)
   ; The sequence here allows different alignments for each row in a table
   (x-alignment :initarg :x-alignment :initform :left :accessor layout-x-alignment)
   (y-ratios :initarg :y-ratios :initform nil :accessor layout-y-ratios)))

(defmethod initialize-instance :after
    ((pane vertical-layout-mixin)
     &key (spacing nil spacing-p) (ratios nil ratios-p))
  (when spacing-p
    (setf (layout-y-spacing pane) spacing))
  (when ratios-p
    (setf (layout-y-ratios pane) ratios))
  (check-type (layout-y-spacing pane) (integer 0 *)))


;/ Layout borders

(defclass layout-border-mixin (layout)
  ((padding :initarg :border :initarg :padding :initform 0 :accessor layout-border)))

(defmethod (setf layout-border) :before (value (pane layout-border-mixin))
  (check-type value (integer 0 *)))

;; Changes to spacing and border affect composition, not just allocation.
(defmethod (setf layout-border) :after (value (pane layout-border-mixin))
  (declare (ignore value))
  (setf (sheet-layed-out-p pane) nil))
(defmethod (setf layout-x-spacing) :after (value (pane horizontal-layout-mixin))
  (declare (ignore value))
  (setf (sheet-layed-out-p pane) nil))
(defmethod (setf layout-y-spacing) :after (value (pane vertical-layout-mixin))
  (declare (ignore value))
  (setf (sheet-layed-out-p pane) nil))

(defun padded-size (pane width height)
  (let ((padding (* 2 (layout-padding pane))))
    (values (max (preferred-width pane) (+ padding width))
            (max (preferred-height pane) (+ padding height)))))

(defun inner-bounds (pane)
  (multiple-value-bind (x y width height) (sheet-bounds pane)
    (let ((dx (min (layout-padding pane) (floor width 2)))
          (dy (min (layout-padding pane) (floor height 2))))
      (values (+ x dx) (+ y dy) (- width (* 2 dx)) (- height (* 2 dy))))))


;/ Alignment hacking

(defmethod sheet-interpret-alignment ((sheet sheet) (alignment symbol) key)
  (declare (ignore key))
  alignment)

(defmethod sheet-interpret-alignment ((sheet sheet) (alignment sequence) key)
  (elt alignment (or key 0)))

(defmethod sheet-x-alignment ((sheet sheet) alignment left right &key key)
  (ecase (sheet-interpret-alignment sheet alignment key)
    (:left left)
    (:right right)
    ((:center :centre) (values (floor (+ left right) 2)))))

(defmethod sheet-y-alignment ((sheet sheet) alignment top bottom &key key)
  (ecase (sheet-interpret-alignment sheet alignment key)
    ((:top :baseline) top)
    (:bottom bottom)
    ((:center :centre) (values (floor (+ top bottom) 2)))))

; Returns the aligned Y value for a sheet
(defmethod layout-align-sheet-x
    ((layout vertical-layout-mixin) (sheet sheet) left right &key key)
  (sheet-x-alignment sheet (layout-x-alignment layout) left right :key key))

; Returns the aligned Y value for a sheet
(defmethod layout-align-sheet-y
    ((layout horizontal-layout-mixin) (sheet sheet) top bottom &key key)
  (sheet-y-alignment sheet (layout-y-alignment layout) top bottom :key key))


;/ Fixed layouts

; Fixed layouts can have any number of children, but there's no layout
; policy at all -- the kids worry about their own geometry
(defclass fixed-layout (layout-pane) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod do-compose-space ((pane fixed-layout) &key width height)
  (default-space-requirement pane :width width :height height))

(defmethod do-allocate-space ((pane fixed-layout) width height)
  (declare (ignore width height))
  nil)


;/ Default implementation

(defclass fixed-layout-pane (fixed-layout) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'fixed-layout)) &key &allow-other-keys)
  (values 'fixed-layout-pane nil))


;/ Pinboards

; Pinboards are like fixed layouts, except that they enforce
; the space constraints of their children.
(defclass pinboard-layout (layout-pane) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod do-compose-space ((pane pinboard-layout) &key width height)
  (default-space-requirement pane :width width :height height))

(defmethod do-allocate-space ((pane pinboard-layout) width height)
  (declare (ignore width height))
  (allocate-preferred-children pane))


;/ Default implementation

(defclass pinboard-layout-pane (pinboard-layout) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'pinboard-layout)) &key &allow-other-keys)
  (values 'pinboard-layout-pane nil))


;/ Stacks

; Stack layouts position all of their children at the top-left
; one on top of the other. They are primarily useful for creating
; tab-controls or wizards where only one child is visible at a time.
(defclass stack-layout (layout-border-mixin layout-pane) ()
  (:default-initargs :accepts-focus-p nil))

(defgeneric stack-layout-mapped-page (stack))
(defgeneric (setf stack-layout-mapped-page) (page stack))

(defmethod initialize-instance :after ((stack stack-layout) &key mapped-page)
  (setf (stack-layout-mapped-page stack) (or mapped-page (first (sheet-children stack)))))

;--- Children get added withdrawn, and need to be mapped using
;--- stack-layout-mapped-page-setter.
(defmethod note-child-added :after ((stack stack-layout) (child sheet))
  (setf (sheet-withdrawn-p child) t))

(defmethod layout-visible-children ((stack stack-layout))
  (let ((page (stack-layout-mapped-page stack))) (when page (list page))))

(defmethod do-compose-space ((pane stack-layout) &key width height)
  (let ((children (sheet-children pane)))
    (if (null children)
        (default-space-requirement pane :width width :height height)
        (maximum-child-requirement pane children width height (layout-border pane)))))

(defmethod do-allocate-space ((pane stack-layout) width height)
  (declare (ignore width height))
  (multiple-value-bind (left top w h) (inner-bounds pane)
    (dolist (child (sheet-children pane))
      (let ((sr (pane-space-requirement child :width w :height h)))
        (multiple-value-bind (cw cw- cw+ ch ch- ch+) (space-requirement-components child sr)
          ;; Raw CL sheets without constraints retain the portable fill behavior.
          (with-slots (min-width max-width min-height max-height) child
            (let ((explicit (explicit-space-requirement child))
                  (layout-page-p (layout-p child)))
              (allocate-space child left top
                              (cond (layout-page-p (constrain-size (min cw w) cw- cw+))
                                    ((or min-width max-width explicit (sheet-force-fixed-width-p child))
                                     (constrain-size w cw- cw+))
                                    (t w))
                              (cond (layout-page-p (constrain-size (min ch h) ch- ch+))
                                    ((or min-height max-height explicit (sheet-force-fixed-height-p child))
                                     (constrain-size h ch- ch+))
                                    (t h))))))))))


;/ Default implementation

(defclass stack-layout-pane (stack-layout) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'stack-layout)) &key &allow-other-keys)
  (values 'stack-layout-pane nil))


(defmethod stack-layout-mapped-page ((stack stack-layout))
  (find-if-not #'sheet-withdrawn-p (sheet-children stack)))

(defmethod (setf stack-layout-mapped-page) (page (stack stack-layout))
  (unless (or (null page) (member page (sheet-children stack)))
    (error "~S is not a page of ~S." page stack))
  (let ((old-page (stack-layout-mapped-page stack)))
    ; Be conservative and ensure that we start with everything withdrawn
    (dolist (child (sheet-children stack))
      (unless (or (sheet-withdrawn-p child) (eq child page))
        (setf (sheet-withdrawn-p child :do-repaint nil) t)))
    (when (and page (not (eq page old-page)))
      ; Un-withdraw the new child so that we can do layout, if necessary
      (setf (sheet-withdrawn-p page) nil)
      (when (sheet-frame stack)
        ; Note that this apparent re-layout will be quite inexpensive
        ; because we've already layed out all the pages in the stack
        ;; CL: allocations already cover the entire inner rectangle.
        ; We repaint if the child isn't mirrored, or if the old damaged
        ; region extends beyond the new child's own region.
        ;; CL: repaint the whole stack; mirror management belongs to the port.
        ;---*** Can this be removed if we fix 'set-sheet-edges'?
        ; Now we can finally display the new child!
        (setf (sheet-mapped-p page :clear nil) (sheet-mapped-p stack))))
    (when (and (sheet-frame stack) (not (eq page old-page))) (repaint stack)))
  page)
