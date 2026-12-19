;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(viewport viewport-p sheet-viewport sheet-viewport-region viewport-region
          scroll-position set-scroll-position note-viewport-position-changed
          note-viewport-region-changed scroll-viewport scroll-viewport-child
          sheet-scrolls-horizontally-p sheet-scrolls-vertically-p
          sheet-horizontal-scroll-bar sheet-vertical-scroll-bar update-scroll-bars
          sheet-scroll-range sheet-visible-range set-sheet-visible-range
          line-scroll-amount page-scroll-amount shift-visible-region
          copy-viewport-area repaint-viewport-region))

;/ Viewports, for scrolling

; The single child of the viewport is the pane being scrolled.
; Usually mirrored at the back-end
;--- This should be split into an abstract and concrete class...
(export '(scrolling-sheet-mixin))

(defclass scrolling-sheet-mixin (sheet)
  ((horizontal-bar :initform nil :reader %horizontal-scroll-bar)
   (vertical-bar :initform nil :reader %vertical-scroll-bar)))

(defgeneric sheet-horizontal-scroll-bar (sheet))
(defgeneric (setf sheet-horizontal-scroll-bar) (bar sheet))
(defgeneric sheet-vertical-scroll-bar (sheet))
(defgeneric (setf sheet-vertical-scroll-bar) (bar sheet))
(defmethod sheet-horizontal-scroll-bar ((sheet scrolling-sheet-mixin))
  (%horizontal-scroll-bar sheet))
(defmethod sheet-vertical-scroll-bar ((sheet scrolling-sheet-mixin))
  (%vertical-scroll-bar sheet))

(defmethod initialize-instance :after ((sheet scrolling-sheet-mixin)
                                       &key horizontal-scroll-bar vertical-scroll-bar)
  (setf (sheet-horizontal-scroll-bar sheet) horizontal-scroll-bar
        (sheet-vertical-scroll-bar sheet) vertical-scroll-bar))

(defclass viewport (standard-input-mixin ; so we can pass on events to the child...
                    single-child-mixin layout-pane scrolling-sheet-mixin)
  (; This describes the region that we are displaying
   (scroll-x :initform 0) (scroll-y :initform 0))
  ;; T enables portable scrolling without a scroll bar gadget.
  (:default-initargs :horizontal-scroll-bar t :vertical-scroll-bar t))

(defun viewport-p (sheet) (typep sheet 'viewport))

(defgeneric sheet-viewport (sheet))
(defgeneric sheet-viewport-region (sheet))
(defgeneric viewport-region (viewport))
(defgeneric scroll-viewport (viewport x y &key update-scroll-bars-p))
(defgeneric scroll-viewport-child (viewport sheet x y &key update-scroll-bars-p))
(defgeneric shift-visible-region (sheet oleft otop oright obottom nleft ntop nright nbottom))
  ; Users can define methods on the next two to do things such as
  ; linking two scrollable panes together
(defgeneric note-viewport-position-changed (frame sheet x y))
(defgeneric note-viewport-region-changed (sheet viewport))
  ; These two ask of a sheet, are you capable of scrolling in this direction?
  ; The default methods just query the containing viewport as to whether there
  ; is a scroll bar in that direction
(defgeneric sheet-scrolls-horizontally-p (sheet))
(defgeneric sheet-scrolls-vertically-p (sheet))

(defmethod initialize-instance :around ((view viewport) &rest args
                                        &key (child nil child-p) (children nil children-p))
  ;; Preserve the CL constructor's missing-child diagnostic. :child NIL
  ;; explicitly requests an empty viewport for deferred installation.
  (unless (or (and child-p (not children-p))
              (and (not child-p) (= (length children) 1)))
    (error "Supply :child or a single element in :children."))
  (remf args :children)
  (remf args :child)
  (apply #'call-next-method view :child (if child-p child (elt children 0)) args))

; This is where we pass on events to the right place -- the child
;---*** Maybe this should only happen when the child is unmirrored.
;---*** Also, couldn't it behave the same as <drawing-pane>?
(defmethod handle-event ((viewport viewport) (event event))
  (let ((child (sheet-child viewport)))
    ;; CL events bubble; don't deliver a child's unhandled event twice.
    (when (and child (or (null (event-sheet event)) (eq viewport (event-sheet event))))
      (handle-event (event-handler child) event))))

; The input focus of a viewport gets redirected to the sheet the
; viewport is looking at
(defmethod sheet-input-focus ((sheet viewport))
  (sheet-child sheet))


; The idea here is that we allow the viewport to be infinitely
; stretchable and shrinkable.  If no size is specified, we make the
; viewport large enough to contain the entire child.
; We also allow scrolling in only one direction, in which case the
; other direction just picks up everything from the child.
(defmethod do-compose-space ((view viewport) &key width height)
  (let* ((child (sheet-child view))
         (horizontal (and child (sheet-scrolls-horizontally-p child)))
         (vertical (and child (sheet-scrolls-vertically-p child)))
         (vertical-only (and vertical (not horizontal)))
         (horizontal-only (and horizontal (not vertical)))
         (padding (* 2 (layout-padding view))))
    (multiple-value-bind (w w- w+ h h- h+)
        (if child
            (space-requirement-components child (pane-space-requirement child))
            (values 100 0 +fill+ 100 0 +fill+))
      (let ((min-width (if vertical-only (+ w- padding) 0))
            (max-width (if vertical-only (+ w+ padding) +fill+))
            (min-height (if horizontal-only (+ h- padding) 0))
            (max-height (if horizontal-only (+ h+ padding) +fill+)))
  ;--- I'm not sure about this.  This says if no size is specified then
  ;--- we make it the size of the child... but the child could be huge
  ;--- so the initial window comes up huge (bounded only by the size of
  ;--- the screen).  An alternative might be to make it some reasonable
  ;--- minimum by default (100 pixels), but this could be just as wrong.
        (make-space-requirement
         :width (constrain-size (or width (when (plusp (preferred-width view)) (preferred-width view))
                                    (+ w padding)) min-width max-width)
         :min-width min-width :max-width max-width
         :height (constrain-size (or height (when (plusp (preferred-height view)) (preferred-height view))
                                     (+ h padding)) min-height max-height)
         :min-height min-height :max-height max-height)))))

(defmethod viewport-region ((view viewport))
  (multiple-value-bind (left top w h) (inner-bounds view)
    (declare (ignore left top))
    (with-slots (scroll-x scroll-y) view
      (make-rectangle scroll-x scroll-y (+ scroll-x w) (+ scroll-y h)))))

(defun constrained-scroll-position (view child x y)
  (multiple-value-bind (left top w h) (inner-bounds view)
    (declare (ignore left top))
    (multiple-value-bind (cw ch) (sheet-size child)
      (values (if (sheet-scrolls-horizontally-p child) (max 0 (min x (- cw w))) 0)
              (if (sheet-scrolls-vertically-p child) (max 0 (min y (- ch h))) 0)))))

(defgeneric update-scroll-bars (viewport))

; Yes, we really do mean to put this wrapper on 'allocate-space', not
; on 'DO-allocate-space'.  The idea is that subclasses of <viewport> might
; want their own 'do-allocate-space' method, but the stuff here should
; be done no matter what.
(defmethod allocate-space :after ((view viewport) x y width height)
  (declare (ignore x y width height))
  ; Now reposition the viewport
  (let ((child (sheet-child view)))                ; i.e., the scrollable contents
    (when child
      ;; CL: viewport-region follows the inner bounds.
      ; might cons a new region...
      ; If previously it was too small to display the entire contents
      ; but now it is large enough, scroll the window
      ;--- Rethink this sometime...
      (with-slots (scroll-x scroll-y) view
        (multiple-value-bind (x y) (constrained-scroll-position view child scroll-x scroll-y)
          (if (and (= x scroll-x) (= y scroll-y))
              (progn (update-scroll-bars view)
                     (note-viewport-region-changed child view))
              (scroll-viewport view x y)))))))

(defmethod do-allocate-space ((view viewport) width height)
  (declare (ignore width height))
  ; Resize the child if it is happy to take on the new size
  (let ((child (sheet-child view)))
    (when child
      (multiple-value-bind (left top w h) (inner-bounds view)
        (multiple-value-bind (cw w- w+ ch h- h+)
            (space-requirement-components child (pane-space-requirement child))
          (with-slots (scroll-x scroll-y) view
            (allocate-space child (- left scroll-x) (- top scroll-y)
                            (constrain-size (if (sheet-scrolls-horizontally-p child) (max w cw) w) w- w+)
                            (constrain-size (if (sheet-scrolls-vertically-p child) (max h ch) h) h- h+))))))))


;/ Back end and user hooks

(defmethod note-viewport-region-changed ((sheet sheet) (viewport viewport))
  nil)

; Note that the frame might be #f, which is why we don't specialize on it
(defmethod note-viewport-position-changed (frame (sheet sheet) x y)
  (declare (ignore frame x y))
  nil)


;/ User-level control of scrolling

; Returns the viewport of the pane, if there is one
(defmethod sheet-viewport ((sheet sheet))
  (loop for parent = (sheet-parent sheet) then (sheet-parent parent)
        while parent when (typep parent 'viewport) return parent))

; Given a sheet, return the region of it's viewport.  If the sheet is not
; being scrolled, the viewport region is effectively just the sheet region.
(defmethod sheet-viewport-region ((sheet sheet))
  (let ((viewport (sheet-viewport sheet)))
    (or (and viewport (viewport-region viewport))
        ; Not a scrolling pane, so the sheet's region is the viewport region
        (multiple-value-bind (x y width height) (sheet-bounds sheet)
          (declare (ignore x y))
          (make-rectangle 0 0 width height)))))

(defgeneric scroll-position (sheet))
(defmethod scroll-position ((sheet sheet))
  (let ((view (sheet-viewport sheet)))
    (if view (scroll-position view) (values 0 0))))
(defmethod scroll-position ((view viewport))
  (with-slots (scroll-x scroll-y) view (values scroll-x scroll-y)))

(defgeneric set-scroll-position (sheet x y))
(defmethod set-scroll-position ((sheet sheet) x y)
  (let ((view (sheet-viewport sheet)))
    (when view (set-scroll-position view x y))))
(defmethod set-scroll-position ((view viewport) x y)
  (scroll-viewport view x y))

(export '(ensure-sheet-visible))

(defun ensure-sheet-visible (sheet &key (margin 2))
  "Scroll containing viewports from inner to outer to reveal SHEET.
Return true if any scroll offset changed."
  (check-type margin (real 0))
  (let ((frame (sheet-frame sheet))
        (adjusted nil))
    (unless (and frame (sheet-parent sheet)
                 (loop for node = sheet then (sheet-parent node)
                       for parent = (sheet-parent node)
                       while parent
                       always (and (find node (layout-visible-children parent))
                                   (or (not (frame-mapped-p frame)) (sheet-mapped-p node)))))
      (return-from ensure-sheet-visible nil))
    (flet ((reveal-axis (start extent origin available offset)
             (cond ((>= (+ extent (* 2 margin)) available)
                    (floor (+ offset (- start origin) (- margin))))
                   ((< start (+ origin margin))
                    (floor (+ offset (- start origin) (- margin))))
                   ((> (+ start extent margin) (+ origin available))
                    (ceiling (+ offset (- start origin) extent margin (- available))))
                   (t offset))))
      (loop for view = (sheet-viewport sheet) then (sheet-viewport view)
            while view
            do (multiple-value-bind (left top width height) (sheet-bounds sheet)
                 (multiple-value-bind (x y w h) (inner-bounds view)
                   (when (every #'plusp (list width height w h))
                     (multiple-value-bind (old-x old-y) (scroll-position view)
                       (set-scroll-position view
                                            (reveal-axis left width x w old-x)
                                            (reveal-axis top height y h old-y))
                       (multiple-value-bind (new-x new-y) (scroll-position view)
                         (unless (and (= old-x new-x) (= old-y new-y))
                           (setf adjusted t)))))))))
    adjusted))

(defmethod handle-event ((view viewport) (event button-press-event))
  (if (member (event-button event) '(4 5))
      (multiple-value-bind (x y) (scroll-position view)
        (let* ((child (sheet-child view))
               (line (or (and child (line-scroll-amount child :vertical)) 16))
               (delta (* (if (= (event-button event) 4) -1 1) 3 line)))
          (set-scroll-position view x (+ y delta))
          (/= y (nth-value 1 (scroll-position view)))))
      (call-next-method)))

(defmethod sheet-scrolls-horizontally-p
    ((sheet sheet))
  (let ((viewport (sheet-viewport sheet)))
    (and viewport (not (null (sheet-horizontal-scroll-bar viewport))))))

(defmethod sheet-scrolls-vertically-p
    ((sheet sheet))
  (let ((viewport (sheet-viewport sheet)))
    (and viewport (not (null (sheet-vertical-scroll-bar viewport))))))


; We need to handle this specially for viewports, because viewports don't
; change size when their kid changes size.  We need to (1) be sure the kid
; really changes size, and (2) update the scroll bars.
;--- Andy still doesn't buy this, and SWM doesn't know for sure
(defmethod relayout-parent ((viewport viewport) &key width height)
  (when (sheet-frame viewport)        ; be forgiving
    (let ((child (sheet-child viewport)))
      (when child
        (multiple-value-bind (w h) (compose-space child)
          (set-sheet-size child (or width w) (or height h)))
        (update-scroll-bars viewport)
        t))))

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


;/ Scrolling protocol

(defmethod sheet-scroll-range ((viewport viewport))
  (let ((child (sheet-child viewport)))
    (if child (box-edges child) (values 0 0 0 0))))

(defmethod sheet-scroll-range ((sheet sheet))
  (box-edges sheet))

(defmethod sheet-visible-range ((viewport viewport))
  (box-edges (viewport-region viewport)))

(defmethod sheet-visible-range ((sheet sheet))
  (box-edges sheet))

(defmethod set-sheet-visible-range
    ((viewport viewport) (left real) (top real) (right real) (bottom real))
  (declare (ignore right bottom))
  (scroll-viewport viewport (truncate left) (truncate top) :update-scroll-bars-p nil))

(defgeneric update-scroll-bar (bar contents-start contents-end visible-start visible-end))

(defmethod update-scroll-bar ((bar function) contents-start contents-end visible-start visible-end)
  (funcall bar contents-start contents-end visible-start visible-end))

(defgeneric update-dynamic-scroll-bars (sheet))

(defmethod update-scroll-bars ((sheet scrolling-sheet-mixin))
  (update-dynamic-scroll-bars sheet)
  (multiple-value-bind (left top right bottom) (sheet-scroll-range sheet)
    (multiple-value-bind (vleft vtop vright vbottom) (sheet-visible-range sheet)
      (let ((horizontal-bar (sheet-horizontal-scroll-bar sheet))
            (vertical-bar (sheet-vertical-scroll-bar sheet)))
        (unless (member horizontal-bar '(nil t))
          (update-scroll-bar horizontal-bar left right vleft vright))
        (unless (member vertical-bar '(nil t))
          (update-scroll-bar vertical-bar top bottom vtop vbottom))))))

(defmethod line-scroll-amount ((sheet sheet) orientation)
  (declare (ignore orientation))
  nil)

(defmethod page-scroll-amount ((sheet sheet) orientation)
  (declare (ignore orientation))
  nil)

(defmethod line-scroll-amount ((viewport viewport) orientation)
  (let ((child (sheet-child viewport)))
    (or (and child (line-scroll-amount child orientation)) 1)))

(defmethod page-scroll-amount ((viewport viewport) orientation)
  (let ((child (sheet-child viewport)))
    (or (and child (page-scroll-amount child orientation))
        (multiple-value-bind (left top right bottom) (sheet-visible-range viewport)
          (max 0 (- (ecase orientation
                      (:horizontal (- right left))
                      (:vertical (- bottom top)))
                    (line-scroll-amount viewport orientation)))))))


;/ BITBLT

(defmethod scroll-viewport ((viewport viewport) (x integer) (y integer)
                            &key (update-scroll-bars-p t))
  (let ((sheet (sheet-child viewport)))
    (when sheet
      (scroll-viewport-child viewport sheet x y :update-scroll-bars-p update-scroll-bars-p)))
  (values))

;; A port without a synchronous area copy returns NIL to request a full repaint.
(defgeneric copy-viewport-area (sheet from-x from-y width height to-x to-y))
(defmethod copy-viewport-area ((sheet sheet) from-x from-y width height to-x to-y)
  (declare (ignore from-x from-y width height to-x to-y))
  nil)

(defgeneric repaint-viewport-region (sheet region))
(defmethod repaint-viewport-region ((sheet sheet) region)
  (let ((medium (sheet-medium sheet)))
    (if medium
        (progn (clear-box* medium region) (repaint-sheet sheet region))
        (repaint (sheet-viewport sheet)))))

; For non-mirrored children, we have to do BITBLT and repaint by hand
(defmethod scroll-viewport-child
    ((viewport viewport) (sheet sheet) (x integer) (y integer) &key (update-scroll-bars-p t))
  (multiple-value-bind (left top right bottom) (sheet-visible-range viewport)
    (multiple-value-setq (x y) (constrained-scroll-position viewport sheet x y))
    ; Optimize this case, since the rest of this code can be quite
    ; expensive, especially on servers that require 'copy-area' to
    ; be synchronous
    (unless (and (= x left) (= y top))
      ;--- This could actually bash the sheet-transform
      (multiple-value-bind (origin-x origin-y) (inner-bounds viewport)
        (multiple-value-call #'allocate-space sheet (- origin-x x) (- origin-y y) (sheet-size sheet)))
      (setf (slot-value viewport 'scroll-x) x       ; might cons a new region...
            (slot-value viewport 'scroll-y) y)
      ; Must go after 'set-box-position'
      (when update-scroll-bars-p (update-scroll-bars viewport))
      ; When we scroll, we've got to move all mirrored children
      (update-all-mirror-positions sheet)
      (multiple-value-bind (nleft ntop nright nbottom) (sheet-visible-range viewport)
        (unless (sheet-direct-mirror sheet)
          (cond
            ; If some of the stuff that was previously on display is still on
            ; display, BITBLT it into the proper place and redraw the rest
            ((and (ltrb-intersects-ltrb-p left top right bottom nleft ntop nright nbottom)
                  ; Move the old stuff to the new position
                  (shift-visible-region sheet left top right bottom nleft ntop nright nbottom))
             (map nil (lambda (region) (repaint-viewport-region sheet region))
                  (ltrb-difference nleft ntop nright nbottom left top right bottom)))
            ; Otherwise, just redraw the whole visible viewport.
            ; Adjust for the left and top margins by hand so 'clear-box'
            ; doesn't erase the margin components.
            (t (repaint-viewport-region sheet (viewport-region viewport))))))
      (note-viewport-position-changed (sheet-frame sheet) sheet x y)))
  (values))

; For mirrored children, the act of setting the sheet's transform is
; typically enough to trigger repainting, etc.  Back-ends are, of course,
; free to specialize this behavior further
 ;; CL: use the actual direct mirror above, not just mixin membership.

; This shifts a region of the "host screen" that's visible to some other visible
; location using 'copy-area'.  It does _not_ do any cleaning up after itself.
; It does not side-effect the output history of an output-recording stream.
; Back-ends can specialize this themselves based on the concrete gadget
; class.  For example, Windows uses 'ScrollWindowEx' to do this.
(defmethod shift-visible-region
    ((sheet sheet) oleft otop oright obottom nleft ntop nright nbottom)
  (declare (ignore nright nbottom))
  (let* ((dx (- oleft nleft)) (dy (- otop ntop))
         (width (- oright oleft (abs dx)))
         (height (- obottom otop (abs dy))))
    (multiple-value-bind (from-x from-y)
        (cond ((and (>= dx 0) (>= dy 0))   ; shifting down and to the right
               (values 0 0))
              ((>= dx 0)                   ; shifting up and to the right
               (values 0 (- dy)))
              ((>= dy 0)                   ; shifting down and to the left
               (values (- dx) 0))
              (t                           ; shifting up and to the left
               (values (- dx) (- dy))))
      ;; Express both endpoints in the child's new coordinates, excluding
      ;; frame origin and viewport padding from the host-screen displacement.
      (when (and (plusp width) (plusp height))
        (copy-viewport-area sheet (+ nleft from-x) (+ ntop from-y) width height
                            (+ nleft from-x dx) (+ ntop from-y dy))))))
