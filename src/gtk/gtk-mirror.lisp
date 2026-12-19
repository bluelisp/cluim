;;; Module:       gtk-duim
;;; Synopsis:     GTK mirror implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK panes

(defclass <gtk-pane-mixin>
    (<standard-input-mixin>
     <mirrored-sheet-mixin>) () (declare (dylan-modifiers open abstract)))

; Returns #t, meaning that the port will take care of repainting
(defmethod port-handles-repaint?
    ((_port <gtk-port>) (sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (true? <boolean>)))
  t)

(defmethod port-handles-repaint?
    ((_port <gtk-port>) (sheet <sheet-with-repainting-mixin>))
 (declare (dylan-results (true? <boolean>)))
  nil)

;/ GTK mirrors

(defclass <gtk-mirror> (<mirror>) ((dylan-slot
  sealed slot mirror-sheet :: <sheet> ,
    :required-init-keyword :sheet) (dylan-slot
  sealed slot signal-handler-ids :: <table> = make (<table>))) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((mirror <gtk-mirror>) &key) (declare (dylan-results))
  (next-method)
  (setf (sheet-direct-mirror (mirror-sheet mirror)) mirror))

(define-protocol <<gtk-mirror-protocol>>
  function (make-gtk-mirror
    sheet :: <abstract-sheet>) (=> mirror :: <gtk-mirror>)
  function (install-event-handlers
    sheet :: <abstract-sheet> mirror :: <gtk-mirror>) (=>)
  function (update-mirror-attributes
    sheet :: <abstract-sheet> mirror :: <gtk-mirror>) (=>)
  function (set-mirror-parent
    mirror :: <gtk-mirror> parent :: <gtk-mirror>) (=>)
  function (move-mirror
    parent :: <gtk-mirror> mirror :: <gtk-mirror>
     x :: <integer> y :: <integer>)
 (=>)
  function (size-mirror
    parent :: <gtk-mirror> mirror :: <gtk-mirror>
     width :: <integer> height :: <integer>)
 (=>))

(defconstant $mirror-widget-table (make <table>) (declare (dylan-type $mirror-widget-table <object-table>)))

(defmethod do-make-mirror
    ((_port <gtk-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gtk-mirror>)))
  (let ((parent (sheet-device-parent sheet))))
  (let ((mirror (make-gtk-mirror sheet))))
  (unless (instance? mirror <top-level-mirror>)
    (with-gdk-lock (gtk-widget-show (mirror-widget mirror))))
  (install-event-handlers sheet mirror)
  (update-mirror-attributes sheet mirror)
  (set-mirror-parent mirror (sheet-direct-mirror parent))
  mirror)

(defmethod widget-mirror
    ((widget <c-pointer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror (false-or <gtk-mirror>))))
  (element $mirror-widget-table (pointer-address widget) :default nil))

(defmethod widget-mirror-setter
    ((mirror <gtk-mirror>) (widget <c-pointer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gtk-mirror>)))
  (setf (element $mirror-widget-table (pointer-address widget)) mirror))

(defmethod widget-mirror-setter
    ((mirror (singleton nil)) (widget <c-pointer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror (singleton nil))))
  (remove-key! $mirror-widget-table (pointer-address widget))
  nil)


;/ Empty methods on non-window mirrors

(defmethod mirror-edges
    ((_port <gtk-port>) (sheet <sheet>) (mirror <gtk-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values 0 0 100 100)        ;--- kludge city
)

; The real methods are on more specific classes, such as <widget-mirror>
(defmethod set-mirror-edges
    ((_port <gtk-port>) (sheet <sheet>) (mirror <gtk-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

; Ditto...
(defmethod map-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <gtk-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

; Ditto...
(defmethod unmap-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <gtk-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

; Ditto...
(defmethod destroy-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <gtk-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (sheet-direct-mirror sheet) nil))

; Ditto...
(defmethod install-event-handlers
    ((sheet <sheet>) (mirror <gtk-mirror>)) (declare (dylan-results))
  nil)

; Ditto...
(defmethod update-mirror-attributes
    ((sheet <sheet>) (mirror <gtk-mirror>)) (declare (dylan-results))
  nil)


;/ Mirror creation and destruction

(defclass <widget-mirror> (<gtk-mirror>) ((dylan-slot
  sealed slot mirror-widget = nil ,
    :init-keyword :widget) (dylan-slot
  sealed slot %region :: <bounding-box> ,
    :required-init-keyword :region)) (declare (dylan-modifiers abstract)))

(define-domain make sealed singleton (<widget-mirror>))
(define-domain initialize sealed <widget-mirror>)

(defmethod make
    ((mirror (subclass <widget-mirror>)) &rest args &key sheet) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (mirror <widget-mirror>)))
  (multiple-value-bind (left top right bottom) (sheet-native-edges sheet))
  (apply next-method mirror
        :region (make-bounding-box left top right bottom)
        args))

(defmethod initialize
    ((mirror <widget-mirror>) &key) (declare (dylan-results))
  (next-method)
  (let ((widget (mirror-widget mirror))))
  (when widget
    (setf (widget-mirror widget) mirror)))

(defmethod destroy-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (setf (mirror-widget mirror) nil)
  (ignoring "destroy-mirror"))

;---*** WHAT ABOUT THIS?  WHO IS SUPPOSED TO CALL IT?
; Called by main WM_DESTROY handler
(defmethod note-mirror-destroyed
    ((sheet <sheet>) (mirror <widget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-mirror-destroyed")
  ; let handle :: <HWND> = window-handle(mirror);
  ; window-mirror(handle) := #f;
  ; window-handle(mirror) := $NULL-HWND
)


;/ Mirror manipulation

; For non-top-level sheets, we just show the window
(defmethod map-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (duim-debug-message "Showing %=" sheet)
  (with-gdk-lock
    (gtk-widget-show widget)))

(defmethod unmap-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gtk-widget-hide widget)))

(defmethod raise-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)
     &key (activate? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (cond (activate?
    (ignoring "activate? keyword to raise-mirror")))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gdk-window-raise (gtk-widget-get-window widget))))

(defmethod lower-mirror
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gdk-window-lower (gtk-widget-get-window widget))))

(defmethod mirror-visible?
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (visible? <boolean>)))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (eq (gdk-window-is-visible (gtk-widget-get-window widget)) nil)))


;/ Window mirrors

(defmethod mirror-edges
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges (%region mirror)))

(defmethod set-mirror-edges
    ((_port <gtk-port>) (sheet <sheet>) (mirror <widget-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (let ((parent (sheet-device-parent sheet))))
  (let ((parent-mirror (sheet-direct-mirror parent))))
  (let ((width (- right left))))
  (let ((height (- bottom top))))
  (let ((old-region (%region mirror))))
  (multiple-value-bind (old-left old-top) (box-position old-region))
  (multiple-value-bind (old-width old-height) (box-size old-region))
  (setf (%region mirror) (set-box-edges (%region mirror) left top right bottom))
  (cond ((or (not (eq left old-left)) (not (eq top old-top)))
    (move-mirror parent-mirror mirror left top)))
  (cond ((or (not (eq width old-width)) (not (eq height old-height)))
    (size-mirror parent-mirror mirror width height))))


; Returns the position of the sheet in "absolute" (screen) coordinates
(defmethod sheet-screen-position
    ((_port <gtk-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((ancestor (sheet-device-parent sheet))))
  (let ((transform (sheet-delta-transform sheet ancestor))))
  ; Get the position of the sheet in its mirrored parent's coordinates
  (multiple-value-bind (x y) (transform-position transform 0 0))
  (let ((mirror (sheet-direct-mirror ancestor))))
  (client-to-screen-position mirror x y))

; Given a position (x, y) within a mirror, convert it to a position on the screen
(defmethod client-to-screen-position
    ((mirror <widget-mirror>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (screen-x <integer>) (screen-y <integer>)))
  (ignoring "client-to-screen-position")
  (values x y))


;/ Fixed container mirrors
;/
;/ The class of mirror that can contain other mirrors

(defclass <fixed-container-mirror> (<widget-mirror>) ())

(defclass <drawing-area-mirror> (<widget-mirror>) ((dylan-slot
  slot drawing-area-fixed-layout :: <gtkfixed> ,
    :required-init-keyword :layout)))

(defmethod make-gtk-mirror
    ((sheet <mirrored-sheet-mixin>))
(declare (dylan-results (mirror <widget-mirror>)))
  (do-make-gtk-mirror sheet))

(defmethod do-make-gtk-mirror
    ((sheet <mirrored-sheet-mixin>))
(declare (dylan-results (mirror <widget-mirror>)))
  (let ((widget (with-gdk-lock (gtk-fixed-new)))))
  (funcall ;---*** We really want to switch this off entirely...
  ;gtk-container-set-resize-mode(widget, $GTK-RESIZE-QUEUE);
  make <fixed-container-mirror>
       :widget widget
       :sheet sheet))

(defmethod do-make-gtk-mirror
    ((sheet <standard-repainting-mixin>))
  (declare (dylan-results (mirror <widget-mirror>)))
  (with-gdk-lock
    (let ((layout (gtk-fixed-new))))
    (let ((widget (gtk-drawing-area-new))))
    (gtk-widget-set-size-request widget 200 200)
    (setf (@can-focus widget) t)
    (make <drawing-area-mirror>
         :widget widget
         :sheet sheet
         :layout layout)))

(define-macro duim-g-signal-connect
 (dylan-brace (duim-g-signal-connect ? sheet:name ? signal-name:expression (values ? args:*) ? body:*))
  => (dylan-brace (progn
         (let ((mirror ?))) (sheet-direct-mirror sheet)
         (let ((widget (mirror-widget mirror))))
         (with-gdk-lock
           (let ((handler-id (g-signal-connect widget (as <string> ? signal-name)
                                (lambda (? args) ? body)))))
           (setf (aref (signal-handler-ids mirror) ? signal-name) handler-id)))))

(define-macro with-disabled-event-handler
  (dylan-brace (with-disabled-event-handler ? mirror:expression ? signal-name:expression
      ? body:*))
 => (dylan-brace let (equal signal-handler-id
        (element ? (signal-handler-ids mirror) ? signal-name :default nil))
      let (equal widget (mirror-widget ? mirror))
      (cond (signal-handler-id
        (block
          (g-signal-handler-block widget signal-handler-id)
          ? body
        (dylan-cleanup
          (g-signal-handler-unblock widget signal-handler-id))))
      (t
        (duim-debug-message "key %= not found in table %=" ? signal-name ? (key-sequence (signal-handler-ids mirror)))))))

(defmethod install-event-handlers
    ((sheet <mirrored-sheet-mixin>) (mirror <fixed-container-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((widget (mirror-widget mirror))))
  (duim-g-signal-connect sheet :|draw| (values widget gcontext) (handle-gtk-draw-event sheet gcontext))
  (with-gdk-lock
    (gtk-widget-add-events widget $gdk-exposure-mask)))

(defmethod install-event-handlers
    ((sheet <mirrored-sheet-mixin>) (mirror <drawing-area-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((widget (mirror-widget mirror))))
  (duim-g-signal-connect sheet :|draw| (values widget gcontext) (handle-gtk-draw-event sheet gcontext))
  (duim-g-signal-connect sheet :|button-press-event| (values widget event)
     (gtk-widget-grab-focus widget)
     (handle-gtk-button-event sheet event))
  (duim-g-signal-connect sheet :|button-release-event| (values widget event) (handle-gtk-button-event sheet event))
  (duim-g-signal-connect sheet :|motion-notify-event| (values widget event) (handle-gtk-motion-event sheet event))
  (duim-g-signal-connect sheet :|key-press-event| (values widget event) (handle-gtk-key-event sheet event))
  (duim-g-signal-connect sheet :|key-release-event| (values widget event) (handle-gtk-key-event sheet event))
  (with-gdk-lock
    (gtk-widget-add-events widget $gdk-button-release-mask)
    (gtk-widget-add-events widget $gdk-exposure-mask)
    (gtk-widget-add-events widget $gdk-button-press-mask)
    (gtk-widget-add-events widget (logior $gdk-pointer-motion-mask $gdk-pointer-motion-hint-mask))
    (gtk-widget-add-events widget (logior $gdk-key-press-mask $gdk-key-release-mask))))

(defmethod handle-gtk-draw-event
    ((sheet <mirrored-sheet-mixin>) (gcontext <cairocontext>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (multiple-value-bind (x1 y1 x2 y2) (cairo-clip-extents gcontext))
  (duim-debug-message "Repainting %=: %d, %d %d x %d"
                     sheet x1 y1 (- x2 x1) (- y2 y1))
  (let ((region (make-bounding-box x1 y1 x2 y2))))
  (funcall ; We call 'handle-event' instead of 'distribute-event' because we
  ; want the repainting to happen between BeginPaint and EndPaint
  distribute-event (port sheet)
                   (make <window-repaint-event>
                        :sheet sheet
                        :region region))
  nil)

(defmethod set-mirror-parent
    ((child <widget-mirror>) (parent <fixed-container-mirror>))
 (declare (dylan-results))
  (multiple-value-bind (x y) (sheet-native-edges (mirror-sheet child)))
  (with-gdk-lock
    (gtk-fixed-put (mirror-widget parent)
                  (mirror-widget child)
                  x y)))

(defmethod set-mirror-parent
    ((child <widget-mirror>) (parent <drawing-area-mirror>))
 (declare (dylan-results))
  (multiple-value-bind (x y) (sheet-native-edges (mirror-sheet child)))
  (let ((layout (drawing-area-fixed-layout parent))))
  (with-gdk-lock
    (gtk-fixed-put layout
                  (mirror-widget child)
                  x y)))

(defmethod set-mirror-parent
    ((child <widget-mirror>) (parent <widget-mirror>))
 (declare (dylan-results))
  (with-gdk-lock
    (gtk-container-add (mirror-widget parent)
                      (mirror-widget child))))

#|
define method set-mirror-parent
    (child :: <popup-menu-mirror>, parent :: <display-mirror>)
 => ()
   gtk-container-add(GTK-CONTAINER(mirror-widget(parent)),
                    mirror-widget(child))
end;
|#

(defmethod move-mirror
    ((parent <fixed-container-mirror>) (child <widget-mirror>)
     (x <integer>) (y <integer>))
 (declare (dylan-results))
  (with-gdk-lock
    (gtk-fixed-move (mirror-widget parent)
                   (mirror-widget child)
                   x y)))

(defmethod move-mirror
    ((parent <fixed-container-mirror>) (child <scrolled-mirror>)
     (x <integer>) (y <integer>))
 (declare (dylan-results))
  (with-gdk-lock
    (gtk-fixed-move (mirror-widget parent)
                   (scrolled-window child)
                   x y)))

(defmethod size-mirror
    ((parent <fixed-container-mirror>) (child <widget-mirror>)
     (width <integer>) (height <integer>))
 (declare (dylan-results))
  (ignore parent)
  (set-mirror-size child width height))

(defmethod size-mirror
    ((parent <drawing-area-mirror>) (child <widget-mirror>)
     (width <integer>) (height <integer>))
 (declare (dylan-results))
  (ignore parent)
  (set-mirror-size child width height))

(defmethod set-mirror-size
    ((mirror <widget-mirror>) (width <integer>) (height <integer>))
 (declare (dylan-results))
  (set-widget-size mirror (mirror-widget mirror) width height))

(defmethod set-widget-size ((mirror <widget-mirror>) (widget <gtkwidget>) (width <integer>) (height <integer>))
  (gtk-debug "set-mirror-size for %= to %=x%=" widget width height)
  (with-gdk-lock
    (gtk-widget-set-size-request widget width height))
#|let (left, top) = box-position(mirror.%region);
  with-stack-structure (allocation :: <GtkAllocation>)
    allocation.GdkRectangle-x      := left;
    allocation.GdkRectangle-y      := top;
    allocation.GdkRectangle-width  := width;
    allocation.GdkRectangle-height := height;
    with-gdk-lock
      gtk-widget-size-allocate(widget, allocation)
    end
  end;|#
)

(defmethod set-mirror-size
    ((mirror <drawing-area-mirror>) (width <integer>) (height <integer>))
 (declare (dylan-results))
(funcall ;  gtk-drawing-area-size(mirror-widget(mirror), width, height);
  gtk-debug "set-mirror-size for %= to %=x%= (ignored)" (mirror-widget mirror) width height)
  (with-gdk-lock
    (gtk-widget-set-size-request (mirror-widget mirror) width height)))

(defmethod set-mirror-size
    ((mirror <top-level-mirror>) (width <integer>) (height <integer>))
 (declare (dylan-results))
  (gtk-debug "set-mirror-size for %= to %=x%= (top-level)" (mirror-widget mirror) width height)
  (with-gdk-lock
    (gtk-window-set-default-size (mirror-widget mirror) width height)))
