;;; Module:       gtk-duim
;;; Synopsis:     GTK event processing implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Install event handlers

(defmethod generate-trigger-event
    ((port <gtk-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-mirror sheet))))
  (when mirror
    (let ((widget (mirror-widget mirror))))
    (ignoring "generate-trigger-event")))

(defmethod process-next-event
    ((_port <gtk-port>) &key timeout) (declare (dylan-modifiers sealed))
 (declare (dylan-results (timed-out? <boolean>)))
  (funcall ;--- We should do something with the timeout
  ignore timeout)
  (with-gdk-lock
    (gtk-main-iteration))
  nil)


;/ Event handlers

(defmethod handle-gtk-destroy-event
    ((sheet <sheet>) (widget <gtkwidget>) (event <gdkeventany>))
 (declare (dylan-results (handled? <boolean>)))
  (ignoring "handle-gtk-destroy-event")
  ; frame-can-quit?...
  t)

(defmethod handle-gtk-motion-event
    ((sheet <sheet>) (event <gdkeventmotion>))
 (declare (dylan-results (handled? <boolean>)))
  (let ((_port (port sheet))))
  (when _port
    (ignoring "motion modifiers")
    (multiple-value-bind (unused-widget native-x native-y native-state) (cond ((not (equal (gdk-event-motion-is-hint event) 0))
         (gdk-window-get-pointer (gdk-event-motion-window event)))
      (t
        (values (gdk-event-motion-window event) (gdk-event-motion-x event) (gdk-event-motion-y event) (gdk-event-motion-state event)))))
    (let ((modifiers 0)))
    (let ((state (key-flags->button-state native-state))))
    (multiple-value-bind (x y) (untransform-position (sheet-native-transform sheet) native-x native-y))
    (cond ((not (equal (logand state (logior $left-button $middle-button $right-button)) 0))
      (distribute-event _port
        (make <pointer-drag-event>
             :sheet sheet
             :pointer (port-pointer _port)
             :modifier-state modifiers
             :button state
             :x (round x) :y (round y))))
    (t
      (distribute-event _port
        (make <pointer-motion-event>
             :sheet sheet
             :pointer (port-pointer _port)
             :modifier-state modifiers
             :x (round x) :y (round y))))))
  t)

(defmethod handle-gtk-enter-event
    ((sheet <sheet>) (widget <gtkwidget>) (event <gdkeventcrossing>))
 (declare (dylan-results (handled? <boolean>)))
  (ignore widget)
  (handle-gtk-crossing-event sheet event <pointer-enter-event>))

(defmethod handle-gtk-leave-event
    ((sheet <sheet>) (widget <gtkwidget>) (event <gdkeventcrossing>))
 (declare (dylan-results (handled? <boolean>)))
  (ignore widget)
  (handle-gtk-crossing-event sheet event <pointer-exit-event>))

; Watch out, because leave events show up after window have been killed!
(defmethod handle-gtk-crossing-event
    ((sheet <sheet>) (event <gdkeventcrossing>)
     (event-class (subclass <pointer-motion-event>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((_port (port sheet))))
  (when _port
    (let ((native-x (gdk-event-crossing-x event))))
    (let ((native-y (gdk-event-crossing-y event))))
    (let ((state (gdk-event-crossing-state event))))
    (let ((modifiers 0)))  ;--- Do this properly!
    (let ((detail (gdk-event-crossing-detail event))))
    (multiple-value-bind (x y) (untransform-position (sheet-native-transform sheet) native-x native-y))
    (distribute-event _port
                     (make event-class
                          :sheet sheet
                          :pointer (port-pointer _port)
                          :kind (gtk-detail->duim-crossing-kind detail)
                          :modifier-state modifiers
                          :x x :y y))
    t))

(defun gtk-detail->duim-crossing-kind
    ((detail <integer>)) (declare (dylan-results (kind <symbol>)))
  (dylan-select detail
    $gdk-notify-ancestor => :|ancestor|
    $gdk-notify-virtual => :|virtual|
    $gdk-notify-inferior => :|inferior|
    $gdk-notify-nonlinear => :|nonlinear|
    $gdk-notify-nonlinear-virtual => :|nonlinear-virtual|))

(defmethod handle-gtk-button-event
    ((sheet <sheet>) (event <gdkeventbutton>))
 (declare (dylan-results (handled? <boolean>)))
  (let ((_port (port sheet))))
  (when _port
    (let ((native-x (gdk-event-button-x event))))
    (let ((native-y (gdk-event-button-y event))))
    (let ((button (gtk-button->duim-button (gdk-event-button-button event)))))
    (let ((state (gdk-event-button-state event))))
    (let ((type (gdk-event-button-type event))))
    (let ((modifiers 0)))  ;--- Do this!
    (let ((event-class (dylan-select type
          $gdk-2button-press => <double-click-event>
          $gdk-button-press => <button-press-event>
          $gdk-button-release => <button-release-event>
          otherwise => nil))))
    (cond (event-class
      (multiple-value-bind (x y) (untransform-position (sheet-native-transform sheet)
                               native-x native-y))
      (setf (port-modifier-state _port) modifiers)
      (let ((pointer (port-pointer _port))))
      (setf (pointer-button-state pointer) button)
      (distribute-event _port
                       (make event-class
                            :sheet sheet
                            :pointer pointer
                            :button button
                            :modifier-state modifiers
                            :x (round x) :y (round y)))
      t))))

(defun gtk-button->duim-button
    ((the-gtk-button <integer>)) (declare (dylan-results (duim-button <integer>)))
  (dylan-select the-gtk-button
    1 => $left-button
    2 => $middle-button
    3 => $right-button))

(defmethod handle-gtk-draw-event
    ((sheet <sheet>) (gcontext <cairocontext>))
 (declare (dylan-results (handled? <boolean>)))

  (let ((_port (port sheet))))
  (when _port
    (multiple-value-bind (x1 y1 x2 y2) (cairo-clip-extents gcontext))
    (let ((region (make-bounding-box x1 y1 x2 y2))))
    (distribute-event _port
                     (make <window-repaint-event>
                          :sheet sheet
                          :region region))
    nil))

#|---*** Not handling state changes yet
define xt/xt-event-handler state-change-callback
    (widget, mirror, event)
  ignore(widget);
  handle-gtk-state-change-event(mirror, event);
  #t
end xt/xt-event-handler state-change-callback;

define sealed method handle-gtk-state-change-event
    (mirror :: <gtk-mirror>, event :: x/<XEvent>) => ()
  let sheet = mirror-sheet(mirror);
  let _port = port(sheet);
  when (_port)
    let type = event.x/type-value;
    select (type)
      #"configure-notify" =>
        handle-gtk-configuration-change-event(_port, sheet, event);
      #"map-notify"       =>
        note-mirror-enabled/disabled(_port, sheet, #t);
      #"unmap-notify"     =>
        note-mirror-enabled/disabled(_port, sheet, #f);
      #"circulate-notify" => #f;
      #"destroy-notify"   => #f;
      #"gravity-notify"   => #f;
      #"reparent-notify"  => #f;
    end
  end
end method handle-gtk-state-change-event;


define xt/xt-event-handler state-change-config-callback
    (widget, mirror, event)
  ignore(widget);
  handle-gtk-state-change-config-event(mirror, event);
  #t
end xt/xt-event-handler state-change-config-callback;

define sealed method handle-gtk-state-change-config-event
    (mirror :: <gtk-mirror>, event :: x/<XEvent>) => ()
  let sheet = mirror-sheet(mirror);
  let _port = port(sheet);
  when (_port)
    let type = event.x/type-value;
    select (type)
      #"configure-notify" =>
        handle-gtk-configuration-change-event(_port, sheet, event);
      #"map-notify"       => #f;
      #"unmap-notify"     => #f;
      #"circulate-notify" => #f;
      #"destroy-notify"   => #f;
      #"gravity-notify"   => #f;
      #"reparent-notify"  => #f;
    end
  end
end method handle-gtk-state-change-config-event;


define xt/xt-event-handler state-change-no-config-callback
    (widget, mirror, event)
  ignore(widget);
  handle-gtk-state-change-no-config-event(mirror, event);
  #t
end xt/xt-event-handler state-change-no-config-callback;

define sealed method handle-gtk-state-change-no-config-event
    (mirror :: <gtk-mirror>, event :: x/<XEvent>) => ()
  let sheet = mirror-sheet(mirror);
  let _port = port(sheet);
  when (_port)
    let type = event.x/type-value;
    select (type)
      #"map-notify"       =>
        note-mirror-enabled/disabled(_port, sheet, #t);
      #"unmap-notify"     =>
        note-mirror-enabled/disabled(_port, sheet, #f);
      #"configure-notify" => #f;
      #"circulate-notify" => #f;
      #"destroy-notify"   => #f;
      #"gravity-notify"   => #f;
      #"reparent-notify"  => #f;
    end
  end
end method handle-gtk-state-change-no-config-event;
|#

(defmethod handle-gtk-configure-event
    ((sheet <sheet>) (widget <gtkwidget>) (event <gdkeventconfigure>))
 (declare (dylan-results (handled? <boolean>)))
  (with-stack-structure allocation :: <cairorectangleint>
    (gtk-widget-get-allocation widget allocation)
    (let ((native-x (gdk-event-configure-x event))))
    (let ((native-y (gdk-event-configure-y event))))
    (let ((native-width (cairo-rectangle-int-width allocation))))
    (let ((native-height (cairo-rectangle-int-height allocation))))
    (let ((native-transform (sheet-native-transform sheet))))
    (multiple-value-bind (x y) (untransform-position native-transform native-x native-y))
    (multiple-value-bind (width height) (untransform-distance native-transform native-width native-height))
    (let ((region (make-bounding-box x y (+ x width) (+ y height)))))
    (distribute-event (port sheet)
                     (make <window-configuration-event>
                          :sheet sheet
                          :region region)))
  t)

(defmethod note-mirror-enabled/disabled
    ((_port <gtk-port>) (sheet <sheet>) (enabled? <boolean>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-mirror-enabled/disabled"))

(defmethod note-mirror-enabled/disabled
    ((_port <gtk-port>) (sheet <top-level-sheet>) (enabled? <boolean>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-mirror-enabled/disabled"))

(defun key-flags->button-state
    ((flags <integer>)) (declare (dylan-results (button-state <integer>)))
  (let ((button-state 0)) (declare (dylan-type button-state <integer>)))
  (when (not (zero? (logand flags $gdk-button1-mask)))
    (setf button-state (logior button-state $left-button)))
  (when (not (zero? (logand flags $gdk-button2-mask)))
    (setf button-state (logior button-state $middle-button)))
  (when (not (zero? (logand flags $gdk-button3-mask)))
    (setf button-state (logior button-state $right-button)))
  button-state)

