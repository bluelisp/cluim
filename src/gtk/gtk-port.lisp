;;; Module:       gtk-duim
;;; Synopsis:     GTK port implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some magic GTK constants

(defconstant $caret-width 2 (declare (dylan-type $caret-width <integer>)))


;/ GTK ports

(defclass <gtk-port> (<basic-port>) ((dylan-slot
  sealed slot %app-context = nil) (dylan-slot
  sealed slot %app-shell = nil) (dylan-slot
  sealed slot %focus = nil) (dylan-slot
  sealed slot %modifier-map :: <simple-object-vector> = #[]) (dylan-slot
  ; Cache for image cursors
  sealed slot %cursor-cache :: <object-table> = make (<object-table>)) (dylan-slot
  keyword :focus-policy = :|sheet-under-pointer|)) (declare (dylan-modifiers sealed)))

(defmethod initialize
    ((_port <gtk-port>) &key server-path) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (gtk-init 0 "")
  (next-method))

(register-port-class :|gtk| <gtk-port> :default? t)

(defmethod class-for-make-port
    ((type (eql :|gtk|)) &rest initargs &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (initargs (false-or <sequence>))))
  (values <gtk-port>
         (concatenate initargs
                     (list :event-processor-type :|n|))))

(defmethod port-type
    ((_port <gtk-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (type <symbol>)))
  :|gtk|)

(defmethod port-name
    ((_port <gtk-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (name (false-or <string>))))
  "No Port Name")

(defmethod destroy-port
    ((_port <gtk-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (funcall ; release-default-text-style-mappings(_port);
  ignoring "destroy-port"))

(defun shutdown-gtk-duim ()
  (let ((ports (make <stretchy-vector>))) (declare (dylan-type ports <stretchy-object-vector>)))
  (do-ports (lambda (_port)
             (when (instance? _port <gtk-port>)
               (add! ports _port))))
  (do destroy-port ports))


;/ Beeping, etc

(defmethod beep
    ((_port <gtk-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (gdk-beep))


;/ Pointer position hacking

(defmethod do-pointer-position
    ((_port <gtk-port>) (pointer <pointer>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (ignoring "do-pointer-position")
  (values 0 0))

(defmethod do-pointer-position
    ((_port <gtk-port>) (pointer <pointer>) (sheet <display>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (ignoring "do-pointer-position")
  (values 0 0))

(defmethod do-set-pointer-position
    ((_port <gtk-port>) (pointer <pointer>) (sheet <sheet>)
     (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (ignoring "do-set-pointer-position"))

(defmethod do-set-pointer-position
    ((_port <gtk-port>) (pointer <pointer>) (sheet <display>)
     (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "do-set-pointer-position"))


;/ Pointer cursor hacking

#|---*** Need a GTK version of this...
define table $cursor-table :: <table>
  = { #"default"           => x/$XC-TOP-LEFT-ARROW,
      #"busy"              => x/$XC-WATCH,
      #"vertical-scroll"   => x/$XC-SB-V-DOUBLE-ARROW,
      #"horizontal-scroll" => x/$XC-SB-H-DOUBLE-ARROW,
      #"scroll-up"         => x/$XC-SB-UP-ARROW,
      #"scroll-down"       => x/$XC-SB-DOWN-ARROW,
      #"scroll-left"       => x/$XC-SB-LEFT-ARROW,
      #"scroll-right"      => x/$XC-SB-RIGHT-ARROW,
      #"upper-left"        => x/$XC-TOP-LEFT-CORNER,
      #"upper-right"       => x/$XC-TOP-RIGHT-CORNER,
      #"lower-left"        => x/$XC-BOTTOM-LEFT-CORNER,
      #"lower-right"       => x/$XC-BOTTOM-RIGHT-CORNER,
      #"vertical-thumb"    => x/$XC-SB-RIGHT-ARROW,
      #"horizontal-thumb"  => x/$XC-SB-UP-ARROW,
      #"button"            => x/$XC-TOP-LEFT-ARROW,
      #"prompt"            => x/$XC-QUESTION-ARROW,
      #"move"              => x/$XC-FLEUR,
      #"position"          => x/$XC-CROSSHAIR,
      #"i-beam"            => x/$XC-SB-UP-ARROW,
      #"cross"             => x/$XC-CROSSHAIR,
      #"starting"          => x/$XC-CLOCK,
      #"hand"              => x/$XC-I-BEAM };
|#

(defmethod do-set-pointer-cursor
    ((_port <gtk-port>) (pointer <pointer>) (cursor <cursor>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "do-set-pointer-cursor"))

(defmethod do-set-sheet-cursor
    ((_port <gtk-port>) (sheet <sheet>) (cursor <cursor>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "do-set-sheet-cursor"))


(defmethod grab-pointer
    ((_port <gtk-port>) (pointer <pointer>) (sheet <sheet>))
 (declare (dylan-results (success? <boolean>)))
  (let ((mirror (sheet-mirror sheet))))
  (let ((widget (and mirror (mirror-widget mirror)))))
  (let ((result 0)) (declare (dylan-type result <integer>)))
  (when widget
    ;---*** Get real current time...
    (let ((current-time 0)))
    (let ((device (gtk-get-current-event-device))))
    (cond ((null-pointer? device)
      (let ((display (gdk-display-get-default))))
      (setf device (gdk-device-manager-get-client-pointer (gdk-display-get-device-manager display)))))
    (setf result (with-gdk-lock
      (gdk-device-grab device
                      (gtk-widget-get-window widget)
                      $gdk-ownership-none
                      nil
                      (logior $gdk-pointer-motion-mask
                             $gdk-button-press-mask
                             $gdk-button-release-mask)
                      (null-pointer <gdkcursor>)
                      current-time))))
  (not (equal result 0)))

(defmethod ungrab-pointer
    ((_port <gtk-port>) (pointer <pointer>))
 (declare (dylan-results (success? <boolean>)))
  (let ((sheet (pointer-grabbed? pointer))))
  (let ((mirror (sheet-mirror sheet))))
  (let ((widget (and mirror (mirror-widget mirror)))))
  (let ((result nil)))
  (cond (widget
    ;---*** How do we get the current time?
    (let ((current-time 0)))
    (let ((device (gtk-get-current-event-device))))
    (cond ((null-pointer? device)
      (let ((display (gdk-display-get-default))))
      (setf device (gdk-device-manager-get-client-pointer (gdk-display-get-device-manager display)))))
    (with-gdk-lock (gdk-device-ungrab device current-time))
    t)))


(defmethod realize-cursor
    ((_port <gtk-port>) (cursor <symbol>)) (declare (dylan-modifiers sealed)) (declare (dylan-results gtk-cursor))
  (ignoring "realize-cursor"))

(defmethod realize-cursor
    ((_port <gtk-port>) (cursor <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results gtk-cursor))
  (or (gethash (%cursor-cache _port) cursor)
  (progn
      (ignoring "realize-cursor"))))


;/ Focus and carets

(defclass <gtk-caret> (<basic-caret>) () (declare (dylan-modifiers sealed)))

(defmethod make-caret
    ((_port <gtk-port>) (sheet <sheet>) &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (caret <gtk-caret>)))
  (make <gtk-caret>
       :port _port :sheet sheet
       :x (or x 0) :y (or y 0)
       :width (or width $caret-width)
       :height (or height (+ (sheet-line-height sheet) (sheet-line-spacing sheet)))))
(defmethod do-set-caret-position
    ((caret <gtk-caret>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "do-set-caret-position"))

(defmethod do-set-caret-size
    ((caret <gtk-caret>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "do-set-caret-size"))

(defmethod do-show-caret
    ((caret <gtk-caret>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore tooltip?)
  (let ((sheet (caret-sheet caret))))
  (let ((widget (and sheet (mirror-widget (sheet-mirror sheet))))))
  (multiple-value-bind (x y) (caret-position caret))
  (multiple-value-bind (width height) (caret-size caret))
  (when widget
    (draw-rectangle (sheet-medium sheet) x y (+ x width) (+ y height) :filled? t)))

(defmethod do-hide-caret
    ((caret <gtk-caret>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore tooltip?)
  (let ((sheet (caret-sheet caret))))
  (let ((widget (and sheet (mirror-widget (sheet-mirror sheet))))))
  (when widget
    (multiple-value-bind (x y) (caret-position caret))
    (multiple-value-bind (width height) (caret-size caret))
    (clear-box (sheet-medium sheet) x y (+ x width) (+ y height))
    ; queue-repaint(sheet, make(<general-box>, left: x, right: x + width, top: y + height, bottom: y));
  ))


;/ Input focus handling

(defmethod note-focus-in
    ((_port <gtk-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-mirror sheet))))
  (let ((widget (and mirror (mirror-widget mirror)))))
  (when widget
    (setf (%focus _port) widget)
    (gtk-widget-grab-focus widget))
  ; let frame = sheet-frame(sheet);
  ; frame & call-in-frame(frame, method () set-focus(sheet) end)
)

(defmethod note-focus-out
    ((_port <gtk-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (setf (%focus _port) nil)
  (ignoring "note-focus-out"))


;/ Port defaults

(defmethod port-default-foreground
    ((_port <gtk-port>) (sheet <sheet>))
 (declare (dylan-results (foreground (false-or <ink>))))
  (query-widget-for-color sheet :|foreground|))

; Most sheets should show up with the standard 3d gray background...
(defmethod port-default-background
    ((_port <gtk-port>) (sheet <sheet>))
 (declare (dylan-results (background (false-or <ink>))))
  (query-widget-for-color sheet :|background|))

; ...but drawing panes should defaultly have a white background
(defmethod port-default-background
    ((_port <gtk-port>) (sheet <drawing-pane>))
 (declare (dylan-results (background (false-or <ink>))))
  $white)

(defmethod query-widget-for-color
    ((sheet <sheet>) (key (one-of :|foreground| :|background|)))
 (declare (dylan-results (color (false-or <ink>))))
  (ignoring "query-widget-for-color")
  (let ((mirror (sheet-mirror sheet))))
  (let ((widget (and mirror (mirror-widget mirror)))))
  (when widget
    nil
    ; query-pixel-for-color(xt/XtGetValues(widget, key), port-default-palette(_port))
  ))


;---*** WHAT TO DO ABOUT THIS?

; FYI, the normal size on GTK is 8-points
; We arrange to map this to something close to ANSI_VAR_FONT
(defconstant $gtk-default-text-style (make <text-style>
           :family :|sans-serif| :weight :|normal|
           :slant :|roman| :size :|normal|))

; Note that this "default default" text style is _not_ the one that we use
; for gadgets.  There's another method for that on <gtk-gadget-mixin>.
(defmethod port-default-text-style
    ((_port <gtk-port>) (sheet <sheet>))
 (declare (dylan-results (text-style (false-or <text-style>))))
  $gtk-default-text-style)
