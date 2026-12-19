;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Viewports, for scrolling

; The single child of the viewport is the pane being scrolled.
; Usually mirrored at the back-end
;--- This should be split into an abstract and concrete class...
(defclass <viewport>
    (<basic-gadget>
     <standard-input-mixin>                ; so we can pass on events to the child...
     <client-overridability-mixin>
     <scrolling-sheet-mixin>
     <single-child-mixin>) ((dylan-slot
  ; This describes the region that we are displaying
  sealed slot viewport-region :: false-or (<region>) = nil)) (declare (dylan-modifiers open abstract)))

(define-protocol-predicate viewport)

(define-protocol <<viewport-protocol>>
  function (sheet-viewport
    sheet :: (type-union <abstract-sheet> <abstract-gadget>))
 (=> viewport :: (false-or <viewport>))
  function (sheet-viewport-region
    sheet :: (type-union <abstract-sheet> <abstract-gadget>))
 (=> region :: <region>)
  function (scroll-viewport
    viewport :: <viewport> x :: <integer> y :: <integer>
     &key update-scroll-bars?) (=>)
  function (scroll-viewport-child
    viewport :: <viewport> sheet :: <abstract-sheet> x :: <integer> y :: <integer>
     &key update-scroll-bars?) (=>)
  function (shift-visible-region
    sheet :: <abstract-sheet>
     oleft :: <integer> otop :: <integer> oright :: <integer> obottom :: <integer>
     nleft :: <integer> ntop :: <integer> nright :: <integer> nbottom :: <integer>) (=>)
  ; Users can define methods on the next two to do things such as
  ; linking two scrollable panes together
  function (note-viewport-position-changed
    frame sheet :: <abstract-sheet> x y) (=>)
  function (note-viewport-region-changed
    sheet :: <abstract-sheet> viewport :: <viewport>) (=>)
  ; These two ask of a sheet, are you capable of scrolling in this direction?
  ; The default methods just query the containing viewport as to whether there
  ; is a scroll bar in that direction
  function (sheet-scrolls-horizontally?
    sheet :: <abstract-sheet>) (=> true? :: <boolean>)
  function (sheet-scrolls-vertically?
    sheet :: <abstract-sheet>) (=> true? :: <boolean>))

(defmethod initialize
    ((viewport <viewport>) &key) (declare (dylan-results))
  (next-method)
  (multiple-value-bind (width height) (box-size viewport))
  (setf (viewport-region viewport) (make-bounding-box 0 0 width height)))

; This is where we pass on events to the right place -- the child
;---*** Maybe this should only happen when the child is unmirrored.
;---*** Also, couldn't it behave the same as <drawing-pane>?
(defmethod handle-event
    ((viewport <viewport>) (event <event>)) (declare (dylan-results))
  (let ((child (sheet-child viewport))))
  (when child
    (handle-event (event-handler child) event)))

; The input focus of a viewport gets redirected to the sheet the
; viewport is looking at
(defmethod sheet-input-focus ((sheet <viewport>)) (declare (dylan-results (focus <sheet>)))
  (sheet-child sheet))


; The idea here is that we allow the viewport to be infinitely
; stretchable and shrinkable.  If no size is specified, we make the
; viewport large enough to contain the entire child.
; We also allow scrolling in only one direction, in which case the
; other direction just picks up everything from the child.
(defmethod do-compose-space
    ((viewport <viewport>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((child (sheet-child viewport))))
  (let ((horizontal? (sheet-scrolls-horizontally? child))))
  (let ((vertical? (sheet-scrolls-vertically? child))))
  (let ((vertical-only? (and vertical? (not horizontal?)))))
  (let ((horizontal-only? (and horizontal? (not vertical?)))))
  (let ((default-space-req (default-space-requirement viewport :width width :height height))))
  (let ((space-req (cond (child
        (compose-space child :width width :height height))
      (t
        default-space-req)))))
  (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components (or child viewport) space-req))
  (multiple-value-bind (dw dw- dw+ dh dh- dh+) (space-requirement-components viewport default-space-req))
  (let ((min-width (cond (vertical-only? w-) (t dw-)))) (declare (dylan-type min-width <integer>)))
  (let ((max-width (cond (vertical-only? w+) (t dw+)))) (declare (dylan-type max-width <integer>)))
  (let ((min-height (cond (horizontal-only? h-) (t dh-)))) (declare (dylan-type min-height <integer>)))
  (let ((max-height (cond (horizontal-only? h+) (t dh+)))) (declare (dylan-type max-height <integer>)))
  ;--- I'm not sure about this.  This says if no size is specified then
  ;--- we make it the size of the child... but the child could be huge
  ;--- so the initial window comes up huge (bounded only by the size of
  ;--- the screen).  An alternative might be to make it some reasonable
  ;--- minimum by default (100 pixels), but this could be just as wrong.
  (let ((best-width (constrain-size (or width (cond (horizontal? w) (t dw))) min-width max-width))) (declare (dylan-type best-width <integer>)))
  (let ((best-height (constrain-size (or height (cond (vertical? h) (t dh))) min-height max-height))) (declare (dylan-type best-height <integer>)))
  (make <space-requirement>
       :width best-width :min-width min-width :max-width max-width
       :height best-height :min-height min-height :max-height max-height))

; Yes, we really do mean to put this wrapper on 'allocate-space', not
; on 'DO-allocate-space'.  The idea is that subclasses of <viewport> might
; want their own 'do-allocate-space' method, but the stuff here should
; be done no matter what.
(defmethod allocate-space
    ((viewport <viewport>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (next-method)
  ; Now reposition the viewport
  (let ((contents (sheet-child viewport))))                ; i.e., the scrollable contents
  (when contents
    (multiple-value-bind (owidth oheight) (box-size (viewport-region viewport)))
    (setf (viewport-region viewport)                        ; might cons a new region...
      (set-box-size (viewport-region viewport) width height))
    ; If previously it was too small to display the entire contents
    ; but now it is large enough, scroll the window
    ;--- Rethink this sometime...
    (multiple-value-bind (ox oy) (box-position (viewport-region viewport)))
    (multiple-value-bind (cleft ctop cright cbottom) (box-edges contents))
    (let ((cw (- cright cleft))))
    (let ((ch (- cbottom ctop))))
    (let ((x ox)))
    (let ((y oy)))
    (when (and (< owidth cw) (<= cw width))
      (setf x cleft))
    (when (and (< oheight ch) (<= ch height))
      (setf y ctop))
    (cond ((or (not (equal x ox)) (not (equal y oy)))
      (scroll-viewport viewport x y))
    (t
      (update-scroll-bars viewport)
      (note-viewport-region-changed (sheet-child viewport) viewport)))))

(defmethod do-allocate-space
    ((viewport <viewport>) (width <integer>) (height <integer>)) (declare (dylan-results))
  ; Resize the child if it is happy to take on the new size
  (let ((child (sheet-child viewport))))
  (let ((horizontal? (not (eq (sheet-horizontal-scroll-bar viewport) nil)))))
  (let ((vertical? (not (eq (sheet-vertical-scroll-bar viewport) nil)))))
  (when child
    (multiple-value-bind (old-width old-height) (box-size child))
    (let ((width (cond (horizontal? (max width old-width)) (t width)))))
    (let ((height (cond (vertical? (max height old-height)) (t height)))))
    (let ((space-req (compose-space child :width width :height height))))
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
    (ignore w- w+ h- h+)
    (let ((child-width w)) (declare (dylan-type child-width <integer>)))
    (let ((child-height h)) (declare (dylan-type child-height <integer>)))
    (unless (and (equal child-width old-width) (equal child-height old-height))
      (set-sheet-size child child-width child-height))))


;/ Back end and user hooks

(defmethod note-viewport-region-changed
    ((sheet <sheet>) (viewport <viewport>)) (declare (dylan-results))
  nil)

; Note that the frame might be #f, which is why we don't specialize on it
(defmethod note-viewport-position-changed
    (frame (sheet <sheet>) x y) (declare (dylan-results))
  (ignore frame sheet x y)
  nil)


;/ User-level control of scrolling

; Returns the viewport of the pane, if there is one
(defmethod sheet-viewport
    ((sheet <sheet>)) (declare (dylan-results (viewport (false-or <viewport>))))
  (let ((parent (sheet-parent sheet))))
  (when parent
    (dylan-case
      (viewport? parent) => parent
      (viewport-fencepost? parent) => nil
      otherwise => (sheet-viewport parent))))

; Given a sheet, return the region of it's viewport.  If the sheet is not
; being scrolled, the viewport region is effectively just the sheet region.
(defmethod sheet-viewport-region
    ((sheet <sheet>)) (declare (dylan-results (region <region>)))
  (let ((viewport (sheet-viewport sheet))))
  (or (and viewport (viewport-region viewport))
  ; Not a scrolling pane, so the sheet's region is the viewport region
  (sheet-region sheet)))

(defmethod scroll-position
    ((sheet <sheet>)) (declare (dylan-results (x <integer>) (y <integer>)))
  (box-position (sheet-viewport-region sheet)))

(defmethod set-scroll-position
    ((sheet <sheet>) (x <integer>) (y <integer>)) (declare (dylan-results))
  (let ((viewport (sheet-viewport sheet))))
  (when viewport
    (scroll-viewport viewport x y)))


(defmethod sheet-scrolls-horizontally?
    ((sheet <sheet>)) (declare (dylan-results (true? <boolean>)))
  (let ((viewport (sheet-viewport sheet))))
  (and viewport (not (eq (sheet-horizontal-scroll-bar viewport) nil))))

(defmethod sheet-scrolls-vertically?
    ((sheet <sheet>)) (declare (dylan-results (true? <boolean>)))
  (let ((viewport (sheet-viewport sheet))))
  (and viewport (not (eq (sheet-vertical-scroll-bar viewport) nil))))


; We need to handle this specially for viewports, because viewports don't
; change size when their kid changes size.  We need to (1) be sure the kid
; really changes size, and (2) update the scroll bars.
;--- Andy still doesn't buy this, and SWM doesn't know for sure
(defmethod relayout-parent
    ((viewport <viewport>) &key width height) (declare (dylan-results (did-layout? <boolean>)))
  (when (sheet-attached? viewport)        ; be forgiving
    (let ((child (sheet-child viewport))))
    (when child
      (let ((space-req (compose-space child :width width :height height))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
      (ignore w- w+ h- h+)
      (let ((new-width w)) (declare (dylan-type new-width <integer>)))
      (let ((new-height h)) (declare (dylan-type new-height <integer>)))
      (unless (sheet-layed-out-to-size? child new-width new-height)
        (set-sheet-size child new-width new-height))
      (update-scroll-bars viewport)
      t)))

#|
//--- This is closer to what we really want, but it doesn't manage to
//--- propagate geometry changes to the scroll bars themselves.  Why not?
define method relayout-parent
    (viewport :: <viewport>, #key width, height) => (did-layout? :: <boolean>)
  ignore(width, height);
  when (sheet-attached?(viewport))        // be forgiving
    block ()
      next-method()
    cleanup
      update-scroll-bars(viewport)
    end
  end
end method relayout-parent;
|#


/// Scrolling protocol

(defmethod sheet-scroll-range
    ((viewport <viewport>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges (sheet-child viewport)))

(defmethod sheet-scroll-range
    ((sheet <sheet>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges sheet))

(defmethod sheet-visible-range
    ((viewport <viewport>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges (viewport-region viewport)))

(defmethod sheet-visible-range
    ((sheet <sheet>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges sheet))

(defmethod set-sheet-visible-range
    ((viewport <viewport>)
     (left <real>) (top <real>) (right <real>) (bottom <real>)) (declare (dylan-results))
  (ignore right bottom)
  (let ((x (truncate left))) (declare (dylan-type x <integer>)))
  (let ((y (truncate top))) (declare (dylan-type y <integer>)))
  (scroll-viewport viewport x y :update-scroll-bars? nil))


(defmethod line-scroll-amount
    ((viewport <viewport>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount <integer>)))
  (or (line-scroll-amount (sheet-child viewport) orientation) (next-method)))

(defmethod page-scroll-amount
    ((viewport <viewport>) (orientation <gadget-orientation>))
 (declare (dylan-results (amount <integer>)))
  (or (page-scroll-amount (sheet-child viewport) orientation) (next-method)))


;/ BITBLT

(defmethod scroll-viewport
    ((viewport <viewport>) (x <integer>) (y <integer>)
     &key (update-scroll-bars? t)) (declare (dylan-results))
  (let ((sheet (sheet-child viewport))))
  (when sheet
    (scroll-viewport-child viewport sheet x y
                          :update-scroll-bars? update-scroll-bars?)))

; For non-mirrored children, we have to do BITBLT and repaint by hand
(defmethod scroll-viewport-child
    ((viewport <viewport>) (sheet <sheet>) (x <integer>) (y <integer>)
     &key (update-scroll-bars? t)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges (sheet-viewport-region sheet)))
  ; Optimize this case, since the rest of this code can be quite
  ; expensive, especially on servers that require 'copy-area' to
  ; be synchronous
  (unless (and (equal x left) (equal y top))
    (setf (funcall ;--- This could actually bash the sheet-transform
    sheet-transform sheet) (make-translation-transform (- x) (- y)))
    (setf (viewport-region viewport)                ; might cons a new region...
      (set-box-position (viewport-region viewport) x y))
    ; Must go after 'set-box-position'
    (when update-scroll-bars?
      (update-scroll-bars viewport))
    (funcall ; When we scroll, we've got to move all mirrored children
    update-all-mirror-positions sheet)
    (multiple-value-bind (nleft ntop nright nbottom) (box-edges (sheet-viewport-region sheet)))
    (dylan-case
      (funcall ; If some of the stuff that was previously on display is still on
      ; display, BITBLT it into the proper place and redraw the rest
      ltrb-intersects-ltrb? left top right bottom
                            nleft ntop nright nbottom) =>
        (funcall ; Move the old stuff to the new position
        shift-visible-region sheet left top right bottom
                                    nleft ntop nright nbottom)
        (let ((rectangles (ltrb-difference nleft ntop nright nbottom
                            left top right bottom))))
        (with-sheet-medium (equal medium sheet)
          (loop for region in rectangles do
            (with-clipping-region medium region
              (clear-box* medium region)
              (repaint-sheet sheet region))))
      ; Otherwise, just redraw the whole visible viewport.
      ; Adjust for the left and top margins by hand so 'clear-box'
      ; doesn't erase the margin components.
      otherwise =>
        (let ((region (viewport-region viewport))))
        (with-sheet-medium (equal medium sheet)
          (clear-box* medium region))
        (repaint-sheet sheet region))
    (let ((frame (sheet-frame sheet))))
    (when (and (or (not (equal left x)) (not (equal top y))) frame)
      (note-viewport-position-changed frame sheet x y))))

; For mirrored children, the act of setting the sheet's transform is
; typically enough to trigger repainting, etc.  Back-ends are, of course,
; free to specialize this behavior further
(defmethod scroll-viewport-child
    ((viewport <viewport>) (sheet <mirrored-sheet-mixin>) (x <integer>) (y <integer>)
     &key (update-scroll-bars? t)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges (sheet-viewport-region sheet)))
  (ignore right bottom)
  (unless (and (equal x left) (equal y top))
    (setf (sheet-transform sheet) (make-translation-transform (- x) (- y)))
    (setf (viewport-region viewport)
      (set-box-position (viewport-region viewport) x y))
    (when update-scroll-bars?
      (update-scroll-bars viewport))
    (update-all-mirror-positions sheet)
    (let ((frame (sheet-frame sheet))))
    (when (and (or (not (equal left x)) (not (equal top y))) frame)
      (note-viewport-position-changed frame sheet x y))))

; This shifts a region of the "host screen" that's visible to some other visible
; location using 'copy-area'.  It does _not_ do any cleaning up after itself.
; It does not side-effect the output history of an output-recording stream.
; Back-ends can specialize this themselves based on the concrete gadget
; class.  For example, Windows uses 'ScrollWindowEx' to do this.
(defmethod shift-visible-region
    ((sheet <sheet>)
     (oleft <integer>) (otop <integer>) (oright <integer>) (obottom <integer>)
     (nleft <integer>) (ntop <integer>) (nright <integer>) (nbottom <integer>)) (declare (dylan-results))
  (ignore oright obottom nright nbottom)
  (let ((dx (- oleft nleft))))
  (let ((dy (- otop ntop))))
  (multiple-value-bind (sheet-width sheet-height) (box-size (sheet-viewport-region sheet)))
  (let ((from-x nil)))
  (let ((from-y nil)))
  (dylan-case
    (and (>= dx 0) (>= dy 0)) =>        (setf ; shifting down and to the right
      from-x 0)
      (setf from-y 0)
    (and (>= dx 0) (<= dy 0)) =>        (setf ; shifting up and to the right
      from-x 0)
      (setf from-y (- dy))
    (>= dy 0) =>                        (setf ; shifting down and to the left
      from-x (- dx))
      (setf from-y 0)
    otherwise =>                (setf ; shifting up and to the left
      from-x (- dx))
      (setf from-y (- dy)))
  (let ((width (- sheet-width (abs dx)))))
  (let ((height (- sheet-height (abs dy)))))
  (let ((transform (sheet-transform sheet))))
  (multiple-value-bind (to-x to-y) (untransform-position transform (+ from-x dx) (+ from-y dy)))
  (multiple-value-bind (width height) (untransform-distance transform width height))
  (multiple-value-bind (from-x from-y) (untransform-position transform from-x from-y))
  (copy-area sheet from-x from-y width height to-x to-y))
