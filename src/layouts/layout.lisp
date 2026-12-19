;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Layout Protocol

; The superclass of all panes that do layout on their children,
; for example, <row-layout>, <column-layout>, and <table-layout>.
; Panes that merely implement 'do-compose-space' (such as all the
; gadgets) aren't subclasses of <layout>.
(define-protocol-class layout <abstract-sheet>)

(defconstant <vertical-position> (one-of :|top| :|bottom|))
(defconstant <horizontal-position> (one-of :|left| :|right|))
(defconstant <y-alignment> (one-of :|top| :|bottom| :|center| :|centre| :|baseline|))
(defconstant <x-alignment> (one-of :|left| :|right| :|center| :|centre|))

(define-protocol <<layout-protocol>>
  function (compose-space
    pane :: <abstract-sheet> &key width height)
 (=> space-req :: <space-requirement>)
  function (do-compose-space
    pane :: <abstract-sheet> &key width height)
 (=> space-req :: <space-requirement>)
  function (allocate-space
    pane :: <abstract-sheet> width :: <integer> height :: <integer>) (=>)
  function (do-allocate-space
    pane :: <abstract-sheet> width :: <integer> height :: <integer>) (=>)
  function (default-space-requirement
    sheet :: <abstract-sheet>
     &key width min-width max-width height min-height max-height &allow-other-keys)
 (=> space-req :: <space-requirement>)
  function (invalidate-space-requirements sheet :: <abstract-sheet>) (=>))


;/ Default methods for layout protocol

(defmethod compose-space
    ((pane <sheet>) &key width height) (declare (dylan-results (space-req <space-requirement>)))
  (let ((space-req (do-compose-space pane :width width :height height))))
  ;--- Maybe remove this if the efficiency loss is too huge...
  (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components pane space-req))
  (assert "Space requirement components are all integers"
           (and (and (and (and (and (instance? w <integer>) (instance? w- <integer>)) (instance? w+ <integer>))
         (instance? h <integer>)) (instance? h- <integer>)) (instance? h+ <integer>)))
  space-req)

(defmethod allocate-space
    ((pane <sheet>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (do-allocate-space pane width height)
  (setf (sheet-layed-out? pane) t))

;--- This seems dubious...
(defmethod do-allocate-space
    ((pane <sheet>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (ignore width height)
  nil)


;/ Layout Mixin

(defclass <layout-mixin> (<layout>) () (declare (dylan-modifiers open abstract)))

(defclass <leaf-layout-mixin> (<layout-mixin>) () (declare (dylan-modifiers open abstract)))

(defclass <composite-layout-mixin> (<layout-mixin>) () (declare (dylan-modifiers open abstract)))

; When the region of a sheet gets changed during layout, we want to
; re-layout its children to conform to the new geometry
(defmethod relayout-children
    ((pane <composite-layout-mixin>)) (declare (dylan-results))
  (multiple-value-bind (width height) (box-size pane))
  (allocate-space pane width height))

(defmethod sheet-layed-out-to-size?
    ((pane <composite-layout-mixin>) (width <integer>) (height <integer>))
 (declare (dylan-results (layed-out? <boolean>)))
  (multiple-value-bind (old-width old-height) (box-size pane))
  (and (and (sheet-layed-out? pane)
  (equal width old-width)) (equal height old-height)))


;/ Space Requirement Mixin

; This class manages a space requirement object for panes that don't
; have a 'compose-space' method.  It's most useful with <layout-mixin>.
(defclass <space-requirement-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot pane-space-requirement :: false-or (<space-requirement>) = nil ,
    :init-keyword :space-requirement)) (declare (dylan-modifiers open abstract)))

(defmethod pane-space-requirement ((sheet <sheet>)) (declare (dylan-results space-req))
  nil)

(defmethod initialize
    ((pane <space-requirement-mixin>) &rest initargs
     &key space-requirement
          width min-width max-width height min-height max-height)
  (dynamic-extent initargs)
  (ignore width min-width max-width height min-height max-height)
  (next-method)
  (let ((space-req (or space-requirement (apply default-space-requirement pane initargs)))))
  (setf (pane-space-requirement pane) space-req))

(defmethod validate-sheet-size
    ((pane <space-requirement-mixin>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((space-req (pane-space-requirement pane))))
  (when space-req
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components pane space-req))
    (ignore w w+ h h+)
    (when (or (< width w-) (< height h-))
      (warn "Resizing sheet %= to be too small -- %dX%d, not %dX%d"
           pane width height w- h-))))

(defmethod do-compose-space
    ((pane <space-requirement-mixin>) &rest keys &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (dynamic-extent keys)
  (ignore width height)
  (or (pane-space-requirement pane)
  (apply default-space-requirement pane keys)))

(defmethod default-space-requirement
    ((sheet <sheet>)
     &key width min-width max-width height min-height max-height)
 (declare (dylan-results (space-req <space-requirement>)))
  (make <space-requirement>
       :width (or width $default-sheet-size) :height (or height $default-sheet-size)
       :min-width (or min-width 0) :min-height (or min-height 0)
       :max-width (or max-width $fill) :max-height (or max-height $fill)))

; Resets and decaches the space requirement for a single pane
(defmethod reset-space-requirement
    ((pane <sheet>)
     &key (space-requirement (false-or <space-requirement>) nil)) (declare (dylan-results))
  (ignore space-requirement)
  nil)

(defmethod reset-space-requirement
    ((pane <space-requirement-mixin>)
     &key (space-requirement (false-or <space-requirement>) nil)) (declare (dylan-results))
  (setf (pane-space-requirement pane) space-requirement))


;/ Cached Space Requirements

; If both <cached-space-requirement-mixin> and <space-requirement-mixin>
; appear in the same CPL, then <cached-space-requirement-mixin> must
; precede <space-requirement-mixin>
(defclass <cached-space-requirement-mixin> (<abstract-sheet>) ((dylan-slot
  ; Contains a triple of [space-req, width, height]
  sealed slot %space-requirement-cache = nil)) (declare (dylan-modifiers open abstract)))

(defmethod validate-sheet-size
    ((pane <cached-space-requirement-mixin>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((cache (%space-requirement-cache pane))))
  (let ((space-req (or (and cache (aref cache 0)) (pane-space-requirement pane)))))
  (when space-req
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components pane space-req))
    (ignore w w+ h h+)
    (when (or (< width w-) (< height h-))
      (warn "Resizing sheet %= to be too small -- %dX%d, not %dX%d"
           pane width height w- h-))))

; Yes, this really is a wrapper on 'compose-space', not on 'DO-compose-space'.
; It's here so we can try using the cache before doing 'do-compose-space'
(defmethod compose-space
    ((pane <cached-space-requirement-mixin>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((cache (%space-requirement-cache pane))))
  (without-bounds-checks
    (cond ((and (and cache (or (not width) (equal width (aref cache 1)))) (or (not height) (equal height (aref cache 2))))
      (aref cache 0))
    (t
      (let ((space-req (next-method))))
      (unless cache
        (setf cache (vector nil nil nil))
        (setf (%space-requirement-cache pane) cache))
      (setf (aref cache 0) space-req)
      (setf (aref cache 1) width)
      (setf (aref cache 2) height)
      space-req))))

(defmethod sheet-layed-out?-setter
    ((layed-out? (eql nil)) (pane <cached-space-requirement-mixin>))
 (declare (dylan-results (layed-out? <boolean>)))
  (setf (%space-requirement-cache pane) nil)
  (next-method))

; Reset an entire sheet hierarchy to an un-layed-out state
(defmethod invalidate-space-requirements ((sheet <sheet>)) (declare (dylan-results))
  (local (local-method invalidate ((sheet <sheet>)) (declare (dylan-results))
          (setf (sheet-layed-out? sheet) nil)))
  (do-sheet-tree invalidate sheet))

(defmethod reset-space-requirement
    ((pane <cached-space-requirement-mixin>)
     &key (space-requirement (false-or <space-requirement>) nil))
  (ignore space-requirement)
  (next-method)
  (setf (%space-requirement-cache pane) nil))


;/ Client Overridability

; Bits 15..16  of 'sheet-flags' are reserved for fixed space requirements
(defconstant %fixed_width #o100000 (declare (dylan-type %fixed_width <integer>)))
(defconstant %fixed_height #o200000 (declare (dylan-type %fixed_height <integer>)))

; The idea here is that a user can specify an "overriding" space req for
; a pane.  Any non-#f component in the space req is used to override the
; space requirement that would normally be used for the pane.
; Note that this needs to precede some class, such as <layout-mixin>, that
; implements a method for 'compose-space'
(defclass <client-overridability-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot %override-space-requirement :: false-or (<space-requirement>) = nil)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((pane <client-overridability-mixin>)
     &key space-requirement
          width min-width max-width height min-height max-height
          (resizable? t)
          (fixed-width? (not resizable?)) (fixed-height? (not resizable?)))
  (next-method)
  (let ((bits (logior (cond (fixed-width? %fixed_width) (t 0))
                    (cond (fixed-height? %fixed_height) (t 0))))))
  (setf (sheet-flags pane) (logior (sheet-flags pane) bits))
  (when (or (or (or (or (or (or space-requirement
        width) min-width) max-width) height) min-height) max-height)
    (setf (%override-space-requirement pane)
      (or space-requirement
         (make <space-requirement>
                :width width :min-width min-width :max-width max-width
                :height height :min-height min-height :max-height max-height)))))

(defmethod sheet-force-fixed-width?
    ((pane <client-overridability-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (fixed-width? <boolean>)))
  (equal (logand (sheet-flags pane) %fixed_width) %fixed_width))

(defmethod sheet-force-fixed-height?
    ((pane <client-overridability-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (fixed-height? <boolean>)))
  (equal (logand (sheet-flags pane) %fixed_height) %fixed_height))

(defun constrain-size
    ((preferred-size <integer>) (min-size <integer>) (max-size <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (preferred-size <integer>)))
  (max min-size (min max-size preferred-size)))

; Yes, this really is a wrapper on 'compose-space', not on 'DO-compose-space'
; Note that 'compose-space' constrains the width and height to be within the
; newly defined bounds.
(defmethod compose-space
    ((pane <client-overridability-mixin>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((fixed-width? (sheet-force-fixed-width? pane))))
  (let ((fixed-height? (sheet-force-fixed-height? pane))))
  (let ((space-req (next-method pane
                  ; Don't take top-down advice for fixed width or height
                  :width (and (not fixed-width?) width)
                  :height (and (not fixed-height?) height)))))
  (let ((override-space-req (%override-space-requirement pane))))
  (cond ((or (or override-space-req fixed-width?) fixed-height?)
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components pane space-req))
    (multiple-value-bind (ow ow- ow+ oh oh- oh+) (space-requirement-components pane (or override-space-req space-req)))
    (let ((nmin-width (or ow- w-))))
    (let ((nmax-width (or ow+ w+))))
    (let ((nmin-height (or oh- h-))))
    (let ((nmax-height (or oh+ h+))))
    (let ((nwidth (constrain-size (or ow w) nmin-width nmax-width))))
    (let ((nheight (constrain-size (or oh h) nmin-height nmax-height))))
    (multiple-value-bind (best-width min-width max-width) (cond (fixed-width?
          (values nwidth nwidth nwidth))
        (t
          (values nwidth nmin-width nmax-width))))
    (multiple-value-bind (best-height min-height max-height) (cond (fixed-height?
          (values nheight nheight nheight))
        (t
          (values nheight nmin-height nmax-height))))
    (make <space-requirement>
         :width best-width :min-width min-width :max-width max-width
         :height best-height :min-height min-height :max-height max-height))
  (t
    space-req)))


;/ Wrapping Layout Mixin

; This class gets used when the pane in question uses exactly the same
; space requirements as the "sum" of its children's requirements.  Viewport
; panes are good examples of this.
(defclass <wrapping-layout-mixin> (<composite-layout-mixin>) () (declare (dylan-modifiers open abstract)))

(defmethod do-compose-space
    ((pane <wrapping-layout-mixin>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((children (sheet-children pane))))
  (dylan-case
    (empty? children) =>
      (default-space-requirement pane :width width :height height)
    (equal (size children) 1) =>        (funcall ; optimize a very common case...
      compose-space (aref children 0) :width width :height height)
    otherwise =>
      (multiple-value-bind ((w <integer>) (w- <integer>) (w+ <integer>)
           (h <integer>) (h- <integer>) (h+ <integer>)) (space-requirement-components pane (compose-space (aref children 0))))
      (loop for child :: <basic-sheet> in children do
        (unless (sheet-withdrawn? child)
          (multiple-value-bind ((srw <integer>) (srw- <integer>) (srw+ <integer>)
               (srh <integer>) (srh- <integer>) (srh+ <integer>)) (space-requirement-components child (compose-space child)))
          (multiple-value-bind (x y) (values 0 0))        (funcall ;--- sheet-position(child)...
          max! w (+ srw x))
          (max! h (+ srh y))
          (max! w- (+ srw- x))
          (max! h- (+ srh- y))
          (max! w+ (+ srw+ x))
          (max! h+ (+ srh+ y))))
      (let ((w (constrain-size (or width w) w- w+))))
      (let ((h (constrain-size (or height h) h- h+))))
      (make <space-requirement>
           :width w :min-width w- :max-width w+
           :height h :min-height h- :max-height h+)))

(defmethod do-allocate-space
    ((pane <wrapping-layout-mixin>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((children (sheet-children pane))))
  (cond ((equal (size children) 1)
    ;--- Do we also want to set the position to (0,0)?
    (let ((child (aref children 0))) (declare (dylan-type child <basic-sheet>)))
    (set-sheet-size child width height))
  (t
    (loop for child :: <basic-sheet> in children do
      (unless (sheet-withdrawn? child)
        (let ((space-req (compose-space child))))
        (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
        (ignore w- w+ h- h+)
        (set-sheet-size child w h))))))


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
    ((sheet <sheet>)
     (desired-size <integer>) (space-req <space-requirement>) (items <sequence>)
     (size-function <function>) (min-function <function>) (max-function <function>)
     (item-composer <function>) &key ratios)
 (declare (dylan-results (sizes <simple-object-vector>)))
  (let ((n-items (size items))) (declare (dylan-type n-items <integer>)))
  (let ((sizes (make <simple-vector> :size n-items))) (declare (dylan-type sizes <simple-object-vector>)))
  (let ((desired-ratios (make <simple-vector> :size n-items))) (declare (dylan-type desired-ratios <simple-object-vector>)))
  (let ((sized? (make (limited <vector> :of <boolean> :size n-items)))) (declare (dylan-type sized? (limited <vector> :of <boolean> :size n-items))))
  (let ((constrained-size 0)) (declare (dylan-type constrained-size <integer>)))
  (let ((ratio-denominator 0)) (declare (dylan-type ratio-denominator <integer>)))
  ; Calculate ratios and note withdrawn items
  (loop for item in items ,
       index :: <integer> from 0 do
    (let ((child (and (sheet? item) item))))
    (cond ((and child (sheet-withdrawn? child))
      (setf (aref sizes index) 0)
      (setf (aref sized? index) t))
    (t
      (let ((ratio (or (and (and ratios (< index (size ratios))) (aref ratios index)) 1))))
      (setf (aref desired-ratios index) ratio)
      (setf ratio-denominator (+ ratio-denominator ratio)))))
  (let ((done? nil)) (declare (dylan-type done? <boolean>)))
  ; Loop until constraints satisfied
  (let ((size-left desired-size)) (declare (dylan-type size-left <integer>)))
  (loop until done? do
    ; Calculate desired sizes and note violators
    (let ((constrained-size 0)) (declare (dylan-type constrained-size <integer>)))
    (let ((constraining-mins (list))) (declare (dylan-type constraining-mins <list>)))
    (let ((constraining-maxs (list))) (declare (dylan-type constraining-maxs <list>)))
    (loop for item in items ,
         item-sized? in sized? ,
         ratio in desired-ratios ,
         index :: <integer> from 0 do
      (unless item-sized?
        (let ((child (and (sheet? item) item))))
        (let ((item-sr (item-composer item))))
        (let ((desired-item-size (truncate/ (* size-left ratio) ratio-denominator))) (declare (dylan-type desired-item-size <integer>)))
        (let ((item-max (max-function (or child sheet) item-sr))))
        (let ((item-min (min-function (or child sheet) item-sr))))
        (let ((constrained-item-size desired-item-size)) (declare (dylan-type constrained-item-size <integer>)))
        (dylan-case
          desired-item-size < item-min =>
            (setf constraining-mins (pair index constraining-mins))
            (setf constrained-item-size item-min)
          (> desired-item-size item-max) =>
            (setf constraining-maxs (pair index constraining-maxs))
            (setf constrained-item-size item-max)
          otherwise => nil)
        (setf (aref sizes index) constrained-item-size)
        (setf constrained-size (+ constrained-size constrained-item-size))))
    ; Nail down the ones that can't resize in the right direction to help fit
    (dylan-case
      (constrained-size < size-left) & ~ empty? (constraining-maxs) =>
        (loop for index in constraining-maxs do
          (setf ratio-denominator (- ratio-denominator (aref desired-ratios index)))
          (setf size-left (- size-left (aref sizes index)))
          (setf (aref sized? index) t))
      (and (> constrained-size size-left) (not (empty? constraining-mins))) =>
        (loop for index in constraining-mins do
          (setf ratio-denominator (- ratio-denominator (aref desired-ratios index)))
          (setf size-left (- size-left (aref sizes index)))
          (setf (aref sized? index) t))
      otherwise =>
        (setf done? t)))
  sizes)


;/ The basic layout pane

; The internal layout panes (boxes, tables) are all built on this.
(defclass <layout-pane>
    (<cached-space-requirement-mixin>
     <client-overridability-mixin>
     <composite-layout-mixin>
     <multiple-child-mixin>
     <basic-sheet>) () (declare (dylan-modifiers open abstract)))


;/ Horizontal and vertical layout mixins

(defclass <horizontal-layout-mixin> (<layout>) ((dylan-slot
  sealed slot layout-x-spacing :: <integer> = 0 ,
    :init-keyword :x-spacing) (dylan-slot
  ; The sequence here allows different alignments for each row in a table
  sealed slot layout-y-alignment :: type-union (<sequence> , <y-alignment>) = :|top| ,
    :init-keyword :y-alignment) (dylan-slot
  sealed slot layout-x-ratios :: false-or (<sequence>) = nil ,
    :init-keyword :x-ratios)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((pane <horizontal-layout-mixin>)
     &key (spacing $unsupplied) (ratios $unsupplied))
  (next-method)
  (when (supplied? spacing)
    (setf (layout-x-spacing pane) spacing))
  (when (supplied? ratios)
    (setf (layout-x-ratios pane) ratios)))


(defclass <vertical-layout-mixin> (<layout>) ((dylan-slot
  sealed slot layout-y-spacing :: <integer> = 0 ,
    :init-keyword :y-spacing) (dylan-slot
  ; The sequence here allows different alignments for each row in a table
  sealed slot layout-x-alignment :: type-union (<sequence> , <x-alignment>) = :|left| ,
    :init-keyword :x-alignment) (dylan-slot
  sealed slot layout-y-ratios :: false-or (<sequence>) = nil ,
    :init-keyword :y-ratios)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((pane <vertical-layout-mixin>)
     &key (spacing $unsupplied) (ratios $unsupplied))
  (next-method)
  (when (supplied? spacing)
    (setf (layout-y-spacing pane) spacing))
  (when (supplied? ratios)
    (setf (layout-y-ratios pane) ratios)))


;/ Layout borders

(defclass <layout-border-mixin> (<layout>) ((dylan-slot
  sealed slot layout-border :: <integer> = 0 ,
    :init-keyword :border)) (declare (dylan-modifiers open abstract)))


;/ Alignment hacking

(defmethod sheet-interpret-alignment
    ((sheet <sheet>) (alignment <symbol>) key)
  alignment)

(defmethod sheet-interpret-alignment
    ((sheet <sheet>) (alignment <collection>) key)
  (aref alignment key))

(defmethod sheet-x-alignment
    ((sheet <sheet>) alignment (left <integer>) (right <integer>) &key key)
 (declare (dylan-results (x-position <integer>)))
  (dylan-select sheet-interpret-alignment (sheet , alignment , key)
    :|left| => left
    :|right| => right
    :|center| , :|centre| => (floor/ (+ left right) 2)))

(defmethod sheet-y-alignment
    ((sheet <sheet>) alignment (top <integer>) (bottom <integer>) &key key)
 (declare (dylan-results (y-position <integer>)))
  (dylan-select sheet-interpret-alignment (sheet , alignment , key)
    :|top| => top
    :|bottom| => bottom
    :|center| , :|centre| => (floor/ (+ top bottom) 2)))

; Returns the aligned Y value for a sheet
(defmethod layout-align-sheet-x
    ((layout <vertical-layout-mixin>) (sheet <sheet>)
     (left <integer>) (right <integer>) &key key)
  (sheet-x-alignment sheet (layout-x-alignment layout) left right :key key))

; Returns the aligned Y value for a sheet
(defmethod layout-align-sheet-y
    ((layout <horizontal-layout-mixin>) (sheet <sheet>)
     (top <integer>) (bottom <integer>) &key key)
  (sheet-y-alignment sheet (layout-y-alignment layout) top bottom :key key))


;/ Fixed layouts

; Fixed layouts can have any number of children, but there's no layout
; policy at all -- the kids worry about their own geometry
(defclass <fixed-layout> (<layout-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod do-compose-space
    ((pane <fixed-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (default-space-requirement pane :width width :height height))

(defmethod do-allocate-space
    ((pane <fixed-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (ignore width height)
  nil)


;/ Default implementation

(defclass <fixed-layout-pane> (<fixed-layout>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <fixed-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <fixed-layout-pane> nil))

(define-domain make sealed singleton (<fixed-layout-pane>))
(define-domain initialize sealed <fixed-layout-pane>)


;/ Pinboards

; Pinboards are like fixed layouts, except that they enforce
; the space constraints of their children.
(defclass <pinboard-layout> (<layout-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod do-compose-space
    ((pane <pinboard-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (default-space-requirement pane :width width :height height))

(defmethod do-allocate-space
    ((pane <pinboard-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (ignore width height)
  (loop for child :: <basic-sheet> in sheet-children (pane) do
    (unless (sheet-withdrawn? child)
      (let ((space-req (compose-space child))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
      (ignore w- w+ h- h+)
      (set-sheet-size child w h))))


;/ Default implementation

(defclass <pinboard-layout-pane> (<pinboard-layout>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <pinboard-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <pinboard-layout-pane> nil))

(define-domain make sealed singleton (<pinboard-layout-pane>))
(define-domain initialize sealed <pinboard-layout-pane>)


;/ Stacks

; Stack layouts position all of their children at the top-left
; one on top of the other. They are primarily useful for creating
; tab-controls or wizards where only one child is visible at a time.
(defclass <stack-layout>
    (<layout-border-mixin>
     <layout-pane>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<stack-layout>>
  getter (stack-layout-mapped-page
    stack :: <stack-layout>)
 (=> page :: (false-or <abstract-sheet>))
  setter (stack-layout-mapped-page-setter
    page :: (false-or <abstract-sheet>) stack :: <stack-layout>)
 (=> page :: (false-or <abstract-sheet>)))

(defmethod initialize
    ((pane <stack-layout>) &key (mapped-page (false-or <sheet>))) (declare (dylan-results))
  (next-method)
  (let ((mapped-page (or mapped-page
        (progn
            (let ((children (sheet-children pane))))
            (and (not (empty? children)) (aref children 0)))))))
  (setf (stack-layout-mapped-page pane) mapped-page))

;--- Children get added withdrawn, and need to be mapped using
;--- stack-layout-mapped-page-setter.
(defmethod note-child-added
    ((sheet <stack-layout>) (child <sheet>)) (declare (dylan-results))
  (next-method)
  (setf (sheet-withdrawn? child) t))

(defmethod do-compose-space
    ((pane <stack-layout>)
     &key :width requested-width :height requested-height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((children (sheet-children pane))))
  (cond ((empty? children)
    (default-space-requirement pane :width requested-width :height requested-height))
  (t
    (let ((border*2 (* (layout-border pane) 2))))
    (let ((extra-width border*2)) (declare (dylan-type extra-width <integer>)))
    (let ((extra-height border*2)) (declare (dylan-type extra-height <integer>)))
    (let ((child-width (and requested-width (- requested-width extra-width)))))
    (let ((child-height (and requested-height (- requested-height extra-height)))))
    (let ((width 0)) (declare (dylan-type width <integer>)))
    (let ((height 0)) (declare (dylan-type height <integer>)))
    (let ((min-width 0)) (declare (dylan-type min-width <integer>)))
    (let ((min-height 0)) (declare (dylan-type min-height <integer>)))
    (let ((max-width 0)) (declare (dylan-type max-width <integer>)))
    (let ((max-height 0)) (declare (dylan-type max-height <integer>)))
    (loop for child in children do
      (let ((space-req (compose-space child :width child-width :height child-height))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
      (max! width w)
      (max! min-width w-)
      (max! max-width w+)
      (max! height h)
      (max! min-height h-)
      (max! max-height h+))
    (inc! width extra-width)
    (inc! min-width extra-width)
    (inc! max-width extra-width)
    (inc! height extra-height)
    (inc! min-height extra-height)
    (inc! max-height extra-height)
    (let ((width (or requested-width width))))
    (let ((height (or requested-height height))))
    (let ((best-width (constrain-size width min-width max-width))))
    (let ((best-height (constrain-size height min-height max-height))))
    (make <space-requirement>
         :width best-width :min-width min-width :max-width max-width
         :height best-height :min-height min-height :max-height max-height))))

(defmethod do-allocate-space
    ((pane <stack-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((border (layout-border pane))))
  (let ((border*2 (* border 2))))
  (let ((width (- width border*2))))
  (let ((height (- height border*2))))
  (loop for child in sheet-children (pane) do
    (let ((space-req (compose-space child :width width :height height))))
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
    (ignore w- w+ h- h+)
    (set-sheet-edges child border border (+ border w) (+ border h))))


;/ Default implementation

(defclass <stack-layout-pane> (<stack-layout>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <stack-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <stack-layout-pane> nil))

(define-domain make sealed singleton (<stack-layout-pane>))
(define-domain initialize sealed <stack-layout-pane>)

(defmethod stack-layout-mapped-page
    ((stack <stack-layout>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (page (false-or <sheet>))))
  (block return
    (loop for child :: <basic-sheet> in sheet-children (stack) do
      (unless (sheet-withdrawn? child)
        (return child)))))

(defmethod stack-layout-mapped-page-setter
    ((page (false-or <sheet>)) (stack <stack-layout>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (page (false-or <sheet>))))
  (let ((damaged-width 0)) (declare (dylan-type damaged-width <integer>)))
  (let ((damaged-height 0)) (declare (dylan-type damaged-height <integer>)))
  (let ((old-page nil)))
  ; Be conservative and ensure that we start with everything withdrawn
  (loop for child :: <basic-sheet> in sheet-children (stack) do
    (cond ((not (sheet-withdrawn? child))
      (setf old-page child)
      (cond ((not (equal child page))
        (setf (sheet-withdrawn? child :do-repaint? nil) t)
        (multiple-value-bind (child-width child-height) (sheet-size child))
        (max! damaged-width child-width)
        (max! damaged-height child-height))))))
  (when (and page (not (equal page old-page)))
    (setf (funcall ; Un-withdraw the new child so that we can do layout, if necessary
    sheet-withdrawn? page) nil)
    (when (sheet-attached? stack)
      (multiple-value-bind (width height) (sheet-size stack))
      ; Note that this apparent re-layout will be quite inexpensive
      ; because we've already layed out all the pages in the stack
      (let ((space-req (compose-space page :width width :height height))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components page space-req))
      (ignore w- w+ h- h+)
      ; We repaint if the child isn't mirrored, or if the old damaged
      ; region extends beyond the new child's own region.
      (cond ((or (or (not (sheet-direct-mirror page)) (> damaged-width w)) (> damaged-height h))
        (clear-box stack 0 0 damaged-width damaged-height)))
      (set-sheet-edges page 0 0 w h)
      (funcall ;---*** Can this be removed if we fix 'set-sheet-edges'?
      update-all-mirror-positions page)
      (setf (funcall ; Now we can finally display the new child!
      sheet-mapped? page :clear? nil) (sheet-mapped? stack))))
  page)
