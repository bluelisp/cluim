;;; Module:       gtk-duim
;;; Synopsis:     GTK gadget implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Useful constants

(defconstant $default-label "")
(defconstant $button-box-x-spacing 3)
(defconstant $button-box-y-spacing 3)


;/ GTK gadgets

(defclass <gadget-mirror> (<widget-mirror>) ())


(defclass <gtk-gadget-mixin>
    (<gadget>
     <gtk-pane-mixin>) () (declare (dylan-modifiers open abstract))
  ; sealed constant each-subclass slot %gtk-fixed-width? :: <boolean> = #f,
  ;   init-keyword: gtk-fixed-width?:;
  ; sealed constant each-subclass slot %gtk-fixed-height? :: <boolean> = #f,
  ;   init-keyword: gtk-fixed-height?:;
)

(defgeneric %gtk-fixed-width?
    ((gadget <gtk-gadget-mixin>)))
 (=> fixed? :: <boolean>)

(defmethod %gtk-fixed-width?
    ((gadget <gtk-gadget-mixin>))
 (declare (dylan-results (fixed? <boolean>)))
  nil)

(defgeneric %gtk-fixed-height?
    ((gadget <gtk-gadget-mixin>)))
 (=> fixed? :: <boolean>)

(defmethod %gtk-fixed-height?
    ((gadget <gtk-gadget-mixin>))
 (declare (dylan-results (fixed? <boolean>)))
  nil)

(defmethod gadget-widget ((sheet <gtk-gadget-mixin>))
 (declare (dylan-results widget))
  (let ((mirror (sheet-mirror sheet))))
  (let ((widget (and mirror (mirror-widget mirror)))))
  widget)

; /*---*** Not used yet!
(defmethod widget-attributes
    ((_port <gtk-port>) (gadget <gtk-gadget-mixin>))
 (declare (dylan-results foreground background font))
  (let ((foreground (get-default-foreground _port gadget))) (declare (dylan-type foreground <color>)))
  (let ((background (get-default-background _port gadget))) (declare (dylan-type background <color>)))
  (let ((text-style (get-default-text-style _port gadget))))
  (let ((foreground (cond ((default-foreground gadget)
        (vector :foreground (allocate-color foreground (port-default-palette _port))))
      (t
        (vector))))))
  (let ((background (cond ((default-background gadget)
        (vector :background (allocate-color background (port-default-palette _port))))
      (t
        (vector))))))
  (let ((font (cond ((default-text-style gadget)
        (vector :text-style (%font-name (text-style-mapping _port text-style))))
      (t
        (vector))))))
  (values foreground background font))
; */


(defmethod do-compose-space
    ((gadget <gtk-gadget-mixin>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (duim-debug-message "do-compose-space(%= , %=, %=)" gadget width height)
  (let ((mirror (sheet-direct-mirror gadget))))
  (cond (mirror
    (let ((widget (mirror-widget mirror))))
    (gtk-space-requirements gadget widget))
  (t
    (gtk-debug "Composing space on an unmirrored gadget!")
    (default-space-requirement gadget :width width :height height))))

; We take the values suggested by GTK as the default sizes
(defmethod gtk-space-requirements
    ((gadget <gtk-gadget-mixin>) (widget <gtkwidget>))
 (declare (dylan-results (space-req <space-requirement>)))
  (multiple-value-bind (width height) (widget-size widget))
  (let ((max-width (cond ((%gtk-fixed-width? gadget) width) (t $fill)))))
  (let ((max-height (cond ((%gtk-fixed-height? gadget) height) (t $fill)))))
  (make <space-requirement>
       :min-width width :width width :max-width max-width
       :min-height height :height height :max-height max-height))

(defmethod widget-size
    ((widget <gtkwidget>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (with-stack-structure request :: <gtkrequisition>
    (with-gdk-lock
      (gtk-widget-get-preferred-size widget (null-pointer <gtkrequisition>) request))
    (duim-debug-message "widget-size for %= is %=x%="
                       widget
                       (gtk-requisition-width request)
                       (gtk-requisition-height request))
    (values (gtk-requisition-width request) (gtk-requisition-height request))))


(defmethod defaulted-gadget-label
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results label))
  (or (gadget-label gadget) $default-label))

(defmethod note-gadget-label-changed
    ((gadget <gtk-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-mirror-label gadget mirror)))

(defmethod update-mirror-label
    ((gadget <gtk-gadget-mixin>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((widget (mirror-widget (sheet-direct-mirror gadget)))))
  (let ((label (defaulted-gadget-label gadget))))
  (let ((label (cond ((instance? label <string>) label) (t "")))) (declare (dylan-type label <string>)))
  (funcall ; xt/XtSetValues(widget, label-string: label)
  ignoring "update-mirror-label"))

(defmethod text-or-image-from-gadget-label
    ((gadget <gadget>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text (false-or <string>)) (image (false-or <image>))
     (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (let ((label (defaulted-gadget-label gadget))))
  (multiple-value-bind (label mnemonic index) (compute-mnemonic-from-label gadget label))
  (let ((mnemonic (and mnemonic (as-uppercase (gesture-character mnemonic))))))
  (dylan-select label by instance?
    <string> =>
      (values (add-gadget-label-postfix gadget label)
             nil mnemonic index)
#|---*** Not ready yet!
    <gtk-bitmap>, <gtk-icon> =>
      values(if (mnemonic) as(<string>, vector(mnemonic)) else "" end,
             label, mnemonic, index);
|#
    <image> =>
      (funcall ;---*** Decode the image and return a pixmap or something
      values "<image>"
             nil mnemonic index)))


(defmethod note-gadget-enabled
    (client (gadget <gtk-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (next-method)
  (let ((widget (gadget-widget gadget))))
  (and widget (with-gdk-lock
    (gtk-widget-set-sensitive widget t))))

(defmethod note-gadget-disabled
    (client (gadget <gtk-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (next-method)
  (let ((widget (gadget-widget gadget))))
  (and widget (with-gdk-lock
    (gtk-widget-set-sensitive widget nil))))

;---*** DO WE NEED THIS?
(defmethod activate-gtk-gadget
    ((gadget <action-gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (activated? <boolean>)))
  (when (gadget-activate-callback gadget)
    (distribute-activate-callback gadget)
    t))

;---*** DO WE NEED THIS?
(defmethod activate-gtk-gadget
    ((gadget <text-field>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (activated? <boolean>)))
  (handle-text-gadget-changed gadget)
  (next-method))


;/ Exit, cancel, default button, etc.

#|---*** Do we need any of this?
define method handle-command-for-id
    (sheet :: <sheet>, id :: <integer>) => (handled? :: <boolean>)
  let frame = sheet-frame(sheet);
  select (id)
    $IDOK =>
      duim-debug-message("Handling IDOK for %=", sheet);
      activate-default-button(frame);
    $IDCANCEL =>
      duim-debug-message("Handling IDCANCEL for %=", sheet);
      handle-cancel(frame);
    otherwise =>
      let gadget = id->gadget(sheet, id);
      if (gadget)
        handle-gadget-activation(gadget)
      else
        handle-id-activation(frame, id)
      end;
  end
end method handle-command-for-id;

define sealed method handle-gadget-activation
    (gadget :: <gadget>) => (handled? :: <boolean>)
  duim-debug-message("Ignoring activation command for gadget %=", gadget);
  #f
end method handle-gadget-activation;

// This handles IDOK commands for more than just buttons...
define method activate-default-button
    (frame :: <frame>) => (activated? :: <boolean>)
  let gadget = gtk-sheet-with-focus();
  duim-debug-message("  Handling IDOK: focus currently %=", gadget);
  let activated? = instance?(gadget, <action-gadget>)
                   & gadget-enabled?(gadget)
                   & activate-gtk-gadget(gadget);
  // If we didn't activate the gadget, try to activate the default button
  unless (activated?)
    let button = frame-default-button(frame);
    // Don't activate an upmapped or disabled default button...
    when (button & sheet-mapped?(button) & gadget-enabled?(button))
      handle-gadget-activation(button)
    end
  end
end method activate-default-button;

define function gtk-sheet-with-focus
    () => (sheet :: false-or(<sheet>))
  let handle = GetFocus();
  let mirror = gadget-mirror(handle);
  when (mirror)
    let sheet = mirror-sheet(mirror);
    if (instance?(sheet, <gtk-subgadget-mixin>))
      subgadget-owner(sheet)
    else
      sheet
    end
  end
end function gtk-sheet-with-focus;


define function handle-cancel
    (frame :: <frame>) => (handled? :: <boolean>)
  let gadget = gtk-sheet-with-focus();
  duim-debug-message("  Handling IDCANCEL: focus currently %=", gadget);
  if (instance?(gadget, <gadget>) & cancel-gadget(gadget))
    #t
  else
    cancel-frame(frame)
  end
end function handle-cancel;

define sealed method cancel-frame
    (frame :: <frame>) => (handled? :: <boolean>)
  //---*** We should handle ESCAPE as canceling popups by default,
  //---*** for example in combo boxes.
  #f
end method cancel-frame;

define sealed method cancel-gadget
    (gadget :: <gadget>) => (handled? :: <boolean>)
  #f
end method cancel-gadget;
|#

//---*** What do we do about setting the color and font of a gadget?


/// Labels

(defclass <gtk-label>
    (<gtk-gadget-mixin>
     <label>
     <leaf-pane>
     <sealed-constructor-mixin>) ((dylan-slot
  keyword :gtk-fixed-width? = t) (dylan-slot
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-label>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod %gtk-fixed-height?
    ((gadget <gtk-label>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <label>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-label> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-label>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (with-c-string (equal c-string (defaulted-gadget-label gadget))
    (with-gdk-lock
      (let ((widget (gtk-label-new c-string))))
      (assert (not (null-pointer? widget)) "gtk-label-new failed")
      (make <gadget-mirror>
           :widget widget
           :sheet gadget))))

(defmethod update-mirror-label
    ((gadget <gtk-label>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gtk-label-set-text widget (defaulted-gadget-label gadget))))


;/ Separators
(defclass <gtk-separator>
    (<gtk-gadget-mixin>
     <separator>
     <leaf-pane>
     <sealed-constructor-mixin>) () (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-separator>))
 (declare (dylan-results (fixed? <boolean>)))
  (dylan-select gadget-orientation (gadget)
    :|horizontal| => nil
    :|vertical| => t))

(defmethod %gtk-fixed-height?
    ((gadget <gtk-separator>))
 (declare (dylan-results (fixed? <boolean>)))
  (dylan-select gadget-orientation (gadget)
    :|horizontal| => t
    :|vertical| => nil))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <separator>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-separator> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-separator>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (with-gdk-lock
    (let ((widget (dylan-select gadget-orientation (gadget)
                   :|horizontal| => (gtk-hseparator-new)
                   :|vertical| => (gtk-vseparator-new)))))
      (make <gadget-mirror>
           :widget widget
           :sheet gadget)))


;/ Buttons

(defclass <gtk-button-mixin> (<gtk-gadget-mixin> <button>) ())

(defmethod install-event-handlers
    ((sheet <gtk-button-mixin>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (duim-g-signal-connect sheet :|clicked| (values &rest args) (handle-button-gadget-click sheet)))

(defmethod handle-gtk-clicked-event
    ((gadget <gtk-button-mixin>) (widget <gtkwidget>)
     (event <gdkeventany>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (gtk-debug "Clicked on button %=" (gadget-label gadget))
  (handle-button-gadget-click gadget))

(defmethod button-box-spacing
    ((framem <gtk-frame-manager>) (box <button-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (spacing <integer>)))
  (dylan-select gadget-orientation (box)
    :|horizontal| => $button-box-x-spacing
    :|vertical| => $button-box-y-spacing))


;/ Push buttons

(defclass <gtk-push-button>
    (<gtk-button-mixin>
     <push-button>
     <leaf-pane>
     <sealed-constructor-mixin>) ((dylan-slot
  keyword :gtk-fixed-width? = t) (dylan-slot
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-push-button>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod %gtk-fixed-height?
    ((gadget <gtk-push-button>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <push-button>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-push-button> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-push-button>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (cond (image
    (ignoring "image label")))
  (with-c-string (equal c-string text)
    (with-gdk-lock
      (let ((widget (gtk-button-new-with-label c-string))))
      (assert (not (null-pointer? widget)) "gtk-button-new-with-label failed")
      (make <gadget-mirror>
           :widget widget
           :sheet gadget))))

(defmethod gadget-default?-setter
    ((default? <boolean>) (gadget <gtk-push-button>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (default? <boolean>)))
  (next-method)
  (ignoring "gadget-default?-setter")
  default?)


;/ Radio buttons

(defclass <gtk-radio-button>
    (<gtk-button-mixin>
     <radio-button>
     <leaf-pane>
     <sealed-constructor-mixin>) ((dylan-slot
  keyword :gtk-fixed-width? = t) (dylan-slot
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-radio-button>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod %gtk-fixed-height?
    ((gadget <gtk-radio-button>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <radio-button>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-radio-button> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-radio-button>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (cond (image
    (ignoring "image label")))
  (with-c-string (equal c-string text)
    (with-gdk-lock
      (let ((widget (cond ((push-button-like? gadget)
            (gtk-toggle-button-new-with-label c-string))
          (t
            (let ((first-mirror (any? sheet-direct-mirror
                                    (gadget-box-buttons (button-gadget-box gadget))))))
            (let ((group (cond (first-mirror
                          (gtk-radio-button-get-group (mirror-widget first-mirror)))
                        (t
                          (null-pointer <gslist>))))))
            (gtk-radio-button-new-with-label group c-string))))))
      (assert (not (null-pointer? widget)) "gtk-toggle/radio-button-new-with-label failed")
      (make <gadget-mirror>
           :widget widget
           :sheet gadget))))

(defmethod update-mirror-attributes
    ((gadget <gtk-radio-button>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((selected? (gadget-value gadget))))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (with-disabled-event-handler mirror :|clicked|
      ; If we set active on a radio button we enter a loop where
      ; value-changed-gadget-event are generated.
      (cond ((push-button-like? gadget)
        (gtk-toggle-button-set-active widget selected?))))))

(defmethod note-gadget-value-changed
    ((gadget <gtk-radio-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-mirror-attributes gadget mirror)))


;/ Check buttons

(defclass <gtk-check-button>
    (<gtk-button-mixin>
     <check-button>
     <leaf-pane>
     <sealed-constructor-mixin>) ((dylan-slot
  keyword :gtk-fixed-width? = t) (dylan-slot
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-check-button>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod %gtk-fixed-height?
    ((gadget <gtk-check-button>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <check-button>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-check-button> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-check-button>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (cond (image
    (ignoring "image label")))
  (with-c-string (equal c-string text)
    (with-gdk-lock
      (let ((widget (cond ((push-button-like? gadget)
            (gtk-toggle-button-new-with-label c-string))
          (t
            (gtk-check-button-new-with-label c-string))))))
      (assert (not (null-pointer? widget)) "gtk-toggle/radio-button-new-with-label failed")
      (make <gadget-mirror>
           :widget widget
           :sheet gadget))))

(defmethod update-mirror-attributes
    ((gadget <gtk-check-button>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((selected? (gadget-value gadget))))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (with-disabled-event-handler mirror :|clicked|
      (gtk-toggle-button-set-active widget selected?))))

(defmethod note-gadget-value-changed
    ((gadget <gtk-check-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-mirror-attributes gadget mirror)))


;/ Text gadgets

(defmethod gtk-copy-text ((text <c-string>)) (declare (dylan-results (str <string>)))
  (funcall ; Convert to gc'able string.
  as <byte-string> text))

; Mixin class for text fields, password fields, and text editors, i.e.
; all GtkEditable objects.
(defclass <gtk-text-gadget-mixin>
    (<gtk-gadget-mixin>
     <text-field>) ((dylan-slot
  sealed slot %changed? :: <boolean> = nil) (dylan-slot
  sealed constant slot %current-selection :: <simple-text-range>
    = make (<text-range> , :start -1 , :end -1))) (declare (dylan-modifiers open abstract)))

(defmethod install-event-handlers
    ((sheet <gtk-text-gadget-mixin>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (duim-g-signal-connect sheet :|activate| (values &rest args) (activate-gtk-gadget sheet))
  (duim-g-signal-connect sheet :|changed| (values &rest args) (handle-text-gadget-changing sheet)))

(defmethod update-mirror-attributes
    ((gadget <gtk-text-gadget-mixin>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (setf (funcall ; Set the initial text selection
  text-selection gadget) (%current-selection gadget)))

; This is called right after gadget buffer text changes in DUIM
(defmethod note-gadget-text-changed
    ((gadget <gtk-text-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (gtk-debug "note-gadget-text-changed")
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-gadget-text gadget mirror)))

(defmethod handle-text-gadget-changing
    ((gadget <gtk-text-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (gtk-debug "handle-text-gadget-changing")
  (let ((old-text (gadget-text-buffer gadget))))
  (let ((widget (gadget-widget gadget))))
  ; --- TODO: use a stretchy buffer to avoid copying on each character?
  (with-gdk-lock
    (let ((chars (gtk-editable-get-chars widget 0 -1))))
    (let ((new-text (unless (equal old-text chars)
                     (setf (gadget-text-buffer gadget) (gtk-copy-text chars))))))
    (g-free chars)
    (when new-text
      (setf (%changed? gadget) t)
      (distribute-text-changing-callback gadget new-text))))

(defmethod handle-text-gadget-changed
    ((gadget <gtk-text-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (gtk-debug "handle-text-gadget-changed")
  (when (%changed? gadget)
    (let ((text (gadget-text-buffer gadget))))
    (distribute-text-changed-callback gadget text)
    (setf (%changed? gadget) nil)))

#| ---*** Implement me
define sealed method text-selection
    (gadget :: <gtk-text-gadget-mixin>) => (range :: type-union(<text-range>, one-of(#f)))
  let widget = gadget-widget(gadget);
  let start-pos = widget.selection-start-pos-value;
  let end-pos = widget.selection-end-pos-value;
  when (start-pos < end-pos)
    make(<text-range>, start: start-pos, end: end-pos)
  end;
end method text-selection;

define sealed method selected-text
    (gadget :: <gtk-text-gadget-mixin>) => (string :: false-or(<string>))
  let widget = gadget-widget(gadget);
  let start-pos = widget.selection-start-pos-value;
  let end-pos = widget.selection-end-pos-value;
  if (start-pos >= end-pos)
    #f
  elseif (start-pos = 0 & end-pos = gadget.gadget-text-buffer.size)
    gadget.gadget-text-buffer
  else
    with-gdk-lock
      let chars = gtk-editable-get-chars(widget, start-pos, end-pos);
      let string = gtk-copy-text(chars);
      g-free(chars);
      string
    end
  end;
end method selected-text;

|#

(defmethod widget-range-bounds (widget (range (eql t)))
 (declare (dylan-results (start-pos <integer>) (end-pos <integer>)))
  (values 0 -1))

(defmethod widget-range-bounds (widget (range (eql nil)))
 (declare (dylan-results (start-pos <integer>) (end-pos <integer>)))
  (let ((pos (with-gdk-lock (gtk-editable-get-position widget)))))
  (values pos pos))

(defmethod widget-range-bounds (widget (range <text-range>))
 (declare (dylan-results (start-pos <integer>) (end-pos <integer>)))
  (let ((start-pos (text-range-start range))))
  (let ((end-pos (text-range-end range))))
  (cond ((< start-pos end-pos)
    (values start-pos end-pos))
  (t
    (widget-range-bounds widget nil))))

(defmethod text-selection-setter
    ((range (type-union <text-range> (one-of t nil)))
     (gadget <gtk-text-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (range (type-union <text-range> (one-of t nil)))))
  (let ((widget (gadget-widget gadget))))
  (multiple-value-bind (start-pos end-pos) (widget-range-bounds widget range))
  (with-gdk-lock
    (gtk-editable-select-region widget start-pos end-pos))
  range)

(defmethod text-caret-position
    ((gadget <gtk-text-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <integer>)))
  (let ((widget (gadget-widget gadget))))
  (with-gdk-lock
    (gtk-editable-get-position widget)))

(defmethod text-caret-position-setter
    ((position (false-or <integer>)) (gadget <gtk-text-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position (false-or <integer>))))
  (cond (position
    (let ((widget (gadget-widget gadget))))
    (with-gdk-lock
      (gtk-editable-set-position widget position))
    position)))


;/ Text and password fields

;/ Text fields

(defclass <gtk-text-field-mixin>
    (<gtk-text-gadget-mixin>
     <text-field>) ((dylan-slot
  ; sealed constant each-subclass slot %gtk-text-visibility,
  ;  required-init-keyword: gtk-text-visibility:;
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers abstract)))

(defgeneric %gtk-text-visibility
    ((gadget <gtk-text-field-mixin>)))
 (=> fixed? :: <boolean>)

(defmethod %gtk-fixed-height?
    ((gadget <gtk-text-field-mixin>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod make-gtk-mirror
    ((gadget <gtk-text-field-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (with-gdk-lock
    (let ((max (text-field-maximum-size gadget))))
    (let ((text (gadget-text-buffer gadget))))
    (let ((visibility (%gtk-text-visibility gadget))))
    (let ((widget (gtk-entry-new))))
    (assert (not (null-pointer? widget)) "gtk-entry-new failed")
    (cond (max
      (gtk-entry-set-max-length widget max)))
    (funcall ; Note that this is happening before install-event-handlers, so don't
    ; need to disable events.
    gtk-entry-set-visibility widget visibility)
    (unless (empty? text)
      (with-c-string (equal c-text text)
        (gtk-entry-set-text widget c-text)))
    (make <gadget-mirror>
         :widget widget
         :sheet gadget)))

; Updates the GTK text field from the DUIM gadget
(defmethod update-gadget-text
    ((gadget <gtk-text-field-mixin>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore mirror)
  (let ((widget (gadget-widget gadget))))
  (let ((new-text (gadget-text-buffer gadget))))
  (with-gdk-lock
    (with-disabled-event-handler mirror :|changed|
      (with-c-string (equal c-text new-text)
        (gtk-entry-set-text widget c-text)))))

;/ Text fields

(defclass <gtk-text-field>
    (<gtk-text-field-mixin>
     <text-field>
     <leaf-pane>
     <sealed-constructor-mixin>) ((dylan-slot
  keyword :gtk-text-visibility = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-text-visibility
    ((gadget <gtk-text-field>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <text-field>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-text-field> nil))

;/ Password fields

(defclass <gtk-password-field>
    (<gtk-text-field-mixin>
     <password-field>
     <leaf-pane>
     <sealed-constructor-mixin>) ((dylan-slot
  keyword :gtk-text-visibility = nil)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-text-visibility
    ((gadget <gtk-password-field>))
 (declare (dylan-results (fixed? <boolean>)))
  nil)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <password-field>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-password-field> nil))


;/ Text editors

(defclass <gtk-text-editor>
    (<gtk-gadget-mixin>
     <text-editor>
     <leaf-pane>
     <sealed-constructor-mixin>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <text-editor>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-text-editor> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-text-editor>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (let ((lines (gadget-lines gadget))))
  (let ((columns (gadget-columns gadget))))
  (let ((word-wrap? (text-field-word-wrap? gadget))))
  (let ((text (gadget-text-buffer gadget))))
  (with-gdk-lock
    (let ((widget (gtk-text-view-new))))
    (assert (not (null-pointer? widget)) "gtk-text-new failed")
    ; Note that this is happening before install-event-handlers, so don't
    ; need to disable events.
    (when (or lines columns)
      (ignoring "lines:/columns:"))
    (cond (word-wrap?
      (setf (@wrap-mode widget) $gtk-wrap-word-char)))
    (let ((buffer (gtk-text-view-get-buffer widget))))
    (funcall ;duim-debug-message("Setting text to %=", text);
    gtk-text-buffer-set-text buffer text -1)
    (make <gadget-mirror>
         :widget widget
         :sheet gadget)))

(defmethod update-gadget-text
    ((gadget <gtk-text-editor>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ;duim-debug-message("Updating text-editors text");
  ignore mirror)
  (note-gadget-text-changed gadget))

(defmethod note-gadget-text-changed
    ((gadget <gtk-text-editor>)) (declare (dylan-results))
  (let ((widget (gadget-widget gadget))))
  (when widget
    (with-gdk-lock
      (let ((buffer (gtk-text-view-get-buffer widget))))
      (let ((new-text (gadget-text-buffer gadget))))
      (gtk-text-buffer-set-text buffer new-text (size new-text)))))

(defmethod gadget-text-setter
    ((text <string>) (gadget <gtk-text-editor>) &key (do-callback? nil))
 (declare (dylan-results (text <string>)))
  (setf (gadget-text-buffer gadget) text)
  (note-gadget-text-changed gadget)
  text)


;/ Scroll bars

(defclass <gtk-scroll-bar>
    (<gtk-gadget-mixin>
     <scroll-bar>
     <leaf-pane>
     <sealed-constructor-mixin>) () (declare (dylan-modifiers sealed)))

(defclass <gtk-horizontal-scroll-bar> (<gtk-scroll-bar>) ((dylan-slot
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-height?
    ((gadget <gtk-horizontal-scroll-bar>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defclass <gtk-vertical-scroll-bar> (<gtk-scroll-bar>) ((dylan-slot
  keyword :gtk-fixed-width? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-vertical-scroll-bar>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <scroll-bar>))
     &key (orientation :|horizontal|)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values (dylan-select orientation
           :|horizontal| => <gtk-horizontal-scroll-bar>
           :|vertical| => <gtk-vertical-scroll-bar>)
         nil))

(defun gadget-range-values
    ((gadget <range-gadget-mixin>))
 (declare (dylan-results (start-value <real>) (end-value <real>) (increment <real>)))
  (let ((range (gadget-value-range gadget))))
  (let ((n (size range))))
  (dylan-select n
    0 =>
      (values 0 0 0)
    1 =>
      (let ((start (aref range 0))))
      (values start start 0)
    otherwise =>
      (let ((start (aref range 0))))
      (values start (aref range (- n 1)) (- (aref range 1) start))))

(defmethod scroll-bar-adjusted-contents
    ((gadget <gtk-scroll-bar>))
 (declare (dylan-results (value <double-float>)
     (lower <double-float>) (upper <double-float>)
     (step-increment <double-float>) (page-increment <double-float>)
     (page-size <double-float>)))
  (let ((range-value (gadget-value gadget))))
  (multiple-value-bind (range-start range-end range-step) (gadget-range-values gadget))
  (let ((slug-size (gadget-slug-size gadget))))

  (let ((lower (as <double-float> range-start))))
  (let ((page-size (as <double-float> slug-size))))
  (let ((step-increment (as <double-float> range-step))))
  (let ((page-increment (max page-size step-increment))))
  (let ((upper (as <double-float> range-end)))) ; this inclues page size.
  (let ((value (as <double-float> range-value))))

  (values value lower upper step-increment page-increment page-size))

(defmethod make-gtk-mirror
    ((gadget <gtk-scroll-bar>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (with-gdk-lock
    (multiple-value-bind (value lower upper step-inc page-inc page-size) (scroll-bar-adjusted-contents gadget))
    (let ((adj (gtk-adjustment-new value
                                 lower
                                 upper
                                 step-inc
                                 page-inc
                                 page-size))))
    (let ((widget (dylan-select gadget-orientation (gadget)
                   :|horizontal| => (gtk-hscrollbar-new adj)
                   :|vertical| => (gtk-vscrollbar-new adj)))))
    (assert (not (null-pointer? widget)) "gtk-h/vscrollbar-new failed")
    (funcall ; --- Does DUIM have anything to select/deselect smooth scrolling?
    ; gtk-range-set-update-policy(widget, $gtk-update-discontinuous);
    make <gadget-mirror>
         :widget widget
         :sheet gadget)))

(defmethod install-event-handlers
    ((sheet <gtk-scroll-bar>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((widget (mirror-widget mirror))))
  (duim-g-signal-connect sheet :|value-changed| (values adjustment &rest args) (gtk-adjustment-value-changed-signal-handler sheet widget)))

(defmethod gtk-adjustment-value-changed-signal-handler
    ((gadget <gtk-scroll-bar>) (widget <gtkwidget>)) (declare (dylan-results))
  (let ((adj (gtk-range-get-adjustment widget))))
  (let ((value (gtk-adjustment-get-value adj))))
  (scroll-to-position gadget value))

(defmethod update-mirror-attributes
    ((gadget <gtk-scroll-bar>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
;  ignoring("update-mirror-attributes on <scroll-bar>")
)

(defmethod note-gadget-slug-size-changed
    ((gadget <gtk-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (note-scroll-bar-changed gadget))

(defmethod note-gadget-value-changed
    ((gadget <gtk-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (note-scroll-bar-changed gadget))

(defmethod note-gadget-value-range-changed
    ((gadget <gtk-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (note-scroll-bar-changed gadget))

(defmethod note-scroll-bar-changed
    ((gadget <gtk-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((widget (gadget-widget gadget))))
  (when widget
    (with-gdk-lock
      (multiple-value-bind (value lower upper step-inc page-inc page-size) (scroll-bar-adjusted-contents gadget))
      (let ((adjustment (gtk-range-get-adjustment widget))) (declare (dylan-type adjustment <gtkadjustment>)))
      (setf (@lower adjustment) lower)
      (setf (@upper adjustment) upper)
      (setf (@value adjustment) value)
      (setf (@step-increment adjustment) step-inc)
      (setf (@page-increment adjustment) page-inc)
      (setf (@page-size adjustment) page-size))))


;/ List gadgets

(defclass <gtk-list-control-mixin>
    (<gtk-gadget-mixin>
     <collection-gadget>
     <sealed-constructor-mixin>) ((dylan-slot
  slot store-model :: false-or (<gtktreemodel>) = nil)) (declare (dylan-modifiers sealed)))

(defclass <gtk-tree-view-control-mixin>
    (<gtk-list-control-mixin>) () (declare (dylan-modifiers sealed)))

(defmethod update-mirror-attributes
    ((gadget <gtk-tree-view-control-mixin>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (with-gdk-lock
    (let ((widget (mirror-widget mirror))))
    (let ((selection (gtk-tree-view-get-selection widget))))
    (gtk-tree-selection-set-mode
      selection
       (dylan-select gadget-selection-mode (gadget)
         :|none| => $gtk-selection-none
         :|single| => $gtk-selection-browse
         :|multiple| => $gtk-selection-multiple))
    (cond ((instance? gadget <table-control>)
      (setf (@headers-visible widget) t))
    (t
      (setf (@headers-visible widget) nil)))))

(defmethod install-event-handlers
    ((sheet <gtk-tree-view-control-mixin>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((widget (mirror-widget mirror))))
  (let ((selection (with-gdk-lock (gtk-tree-view-get-selection widget)))))
  (g-signal-connect selection "changed" (lambda (&rest args) (handle-gtk-select-row-event sheet)))
  (duim-g-signal-connect sheet :|button-press-event| (values widget event &rest args) (handle-gtk-button-press-event sheet event))
  (with-gdk-lock
    (gtk-widget-add-events widget $gdk-button-press-mask)))

(defmethod handle-gtk-select-row-event
    ((gadget <gtk-tree-view-control-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (gtk-debug "Selected list control item!")
  (let ((mirror (sheet-direct-mirror gadget))))
  (let ((widget (mirror-widget mirror))))
  (let ((selection (gtk-tree-view-get-selection widget))))
  (let ((new-selection (make <stretchy-vector>))))

  (multiple-value-bind (selected-path-list model) (gtk-tree-selection-get-selected-rows selection))
  (let ((selected-paths (glist-to-vector selected-path-list <gtktreepath>))))

  (loop for path in selected-paths do
    (with-stack-structure iter :: <gtktreeiter>
      (gtk-tree-model-get-iter model iter path)
      (with-stack-structure value :: <gvalue>
        (g-value-nullify value)
        (gtk-tree-model-get-value model iter 0 value)
        (add! new-selection (g-value-to-dylan value)))))

  (gtk-debug "  Selection now %=" new-selection)
  (distribute-selection-changed-callback gadget new-selection)
  t)

(defmethod handle-gtk-button-press-event
    ((gadget <gtk-list-control-mixin>) (event <gdkeventbutton>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (gtk-debug "Pressed button %=, type %="
            (gdk-event-button-button event)
            (dylan-select event . gdk-event-button-type
              $gdk-button-press => "button press"
              $gdk-2button-press => "double click"
              $gdk-3button-press => "treble click"
              otherwise => (gdk-event-button-type event)))
  (cond ((eq (gdk-event-button-type event) $gdk-2button-press)
    (gtk-debug "Double clicked on list control!")
    (when (gadget-activate-callback gadget)
      (distribute-activate-callback gadget))
    t)
  ((and (eq (gdk-event-button-type event) $gdk-button-press) (eq (gdk-event-button-button event) 3)) (funcall ;right click
    gtk-debug "right clicked on list control!")
    (when (gadget-popup-menu-callback gadget)
      (gtk-set-button-time event)
      (handle-event gadget
                   (make <popup-menu-gadget-event>
                        :gadget gadget
                        :target 0
                        :x (round (gdk-event-button-x event))
                        :y (round (gdk-event-button-y event))))
      ;XXX: fix this when there is some spare time
      ;distribute-popup-menu-callback(gadget, 0,
      ;                               x: round(event.gdk-event-button-x),
      ;                               y: round(event.gdk-event-button-y));
    )
    t)))

(defmethod glist-to-vector
    ((glist <glist>) (type <type>))
 (declare (dylan-results (vector <stretchy-object-vector>)))
  (let ((vector (make <stretchy-object-vector>))))
  (local (local-method process-list
            ((glist <glist>))
          (dylan-case
            (null-pointer? glist) =>
              nil
            otherwise =>
              (add! vector (c-type-cast type (g-list-data glist)))
              (process-list (g-list-next glist)))))
  (process-list glist)
  vector)

(defmethod note-gadget-items-changed
    ((gadget <gtk-list-control-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-list-control-items gadget mirror)))

(defmethod update-gadget
    ((gadget <gtk-list-control-mixin>)) (declare (dylan-results))
  ; No, we don't call 'next-method' here!
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-list-control-items gadget mirror)))

(defun generate-list-model () (declare (dylan-results (res <gtktreemodel>)))
  (with-gdk-lock
    (let ((type-vector (make <gtype*> :element-count 2))))
    (setf (aref type-vector 0) $g-type-int)
    (setf (aref type-vector 1) $g-type-string)
    (gtk-list-store-newv 2 type-vector)))

(defmethod update-list-control-items
    ((gadget <gtk-list-control-mixin>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (let ((items (gadget-items gadget))))
  (let ((label-function (gadget-label-key gadget))))
  (let ((model (or (store-model gadget)
    (progn
        (setf (store-model gadget) (generate-list-model))
        (with-gdk-lock (setf (@model widget) (store-model gadget)))
        (store-model gadget))))))
  (with-gdk-lock
    (gtk-list-store-clear model)
    (with-stack-structure iter :: <gtktreeiter>
      (loop for item in items , i from 0 do
        (let ((label (label-function item))))
        (gtk-list-store-append model iter)
        (with-stack-structure gvalue :: <gvalue>
          (g-value-nullify gvalue)
          (g-value-set-value gvalue i)
          (gtk-list-store-set-value model iter 0 gvalue)
          (g-value-nullify gvalue)
          (g-value-set-value gvalue label)
          (gtk-list-store-set-value model iter 1 gvalue))))))

(defmethod update-mirror-attributes
    ((gadget <gtk-list-control-mixin>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (update-list-control-items gadget mirror))

(defmethod update-gadget-selection
    ((gadget <gtk-list-control-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (dylan-select gadget-selection-mode (gadget)
    :|none| =>
      nil
    :|single| =>
      (ignoring "update-gadget-selection")
    :|multiple| =>
      (ignoring "update-gadget-selection")))

(defmethod note-gadget-value-changed
    ((gadget <gtk-list-control-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-gadget-selection gadget))

(defmethod handle-selection-changed
    ((gadget <gtk-list-control-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (dylan-select gadget-selection-mode (gadget)
    :|none| =>
      nil
    :|single| =>
      (ignoring "handle-selection-changed for <gtk-list-control-mixin>")
    :|multiple| =>
      (ignoring "handle-selection-changed for <gtk-list-control-mixin>"))
  t)


; List boxes

(defclass <gtk-list-box>
    (<gtk-tree-view-control-mixin>
     <list-box>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <list-box>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-list-box> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-list-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (with-gdk-lock
    (let ((widget (gtk-tree-view-new))))
    (let ((renderer (gtk-cell-renderer-text-new))))
    (let ((column (gtk-tree-view-column-new))))
    (gtk-tree-view-column-pack-start column renderer nil)
    (gtk-tree-view-column-add-attribute column renderer "text" 1)
    (gtk-tree-view-append-column widget column)
    (make <gadget-mirror>
         :widget widget
         :sheet gadget)))


; List controls

;---*** Need to implement add-item etc...
(defclass <gtk-list-control>
    (<gtk-tree-view-control-mixin>
     <list-control>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <list-control>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-list-control> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-list-control>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (with-gdk-lock
    (let ((widget (gtk-tree-view-new))))
    (let ((renderer (gtk-cell-renderer-text-new))))
    (let ((column (gtk-tree-view-column-new))))
    (gtk-tree-view-column-pack-start column renderer nil)
    (gtk-tree-view-column-add-attribute column renderer "text" 1)
    (gtk-tree-view-append-column widget column)
    (make <gadget-mirror>
         :widget widget
         :sheet gadget)))

; Scrolled mixins
(defclass <scrolled-mixin>
    (<gtk-gadget-mixin>) () (declare (dylan-modifiers sealed)))

(defclass <scrolled-mirror> (<gadget-mirror>) ((dylan-slot
  constant slot scrolled-window , :required-init-keyword :scrolled-window)) (declare (dylan-modifiers sealed)))

(defmethod set-mirror-parent
    ((child <scrolled-mirror>) (parent <widget-mirror>))
 (declare (dylan-results))
  (with-gdk-lock
    (gtk-container-add (mirror-widget parent) (scrolled-window child))))

(defmethod set-mirror-size
    ((mirror <scrolled-mirror>) (width <integer>) (height <integer>))
 (declare (dylan-results))
  (set-widget-size mirror (scrolled-window mirror) width height))

(defmethod do-compose-space
    ((gadget <scrolled-mixin>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (duim-debug-message "do-compose-space(%= , %=, %=)" gadget width height)
  (let ((mirror (sheet-direct-mirror gadget))))
  (cond (mirror
    (let ((widget (scrolled-window mirror))))
    (gtk-space-requirements gadget widget))
  (t
    (gtk-debug "Composing space on an unmirrored gadget!")
    (default-space-requirement gadget :width width :height height))))

(defmethod init-scrolled-window
    ((widget <gtkwidget>) (gadget <scrolled-mixin>))
  (with-gdk-lock
    (let ((scrolled-win (gtk-scrolled-window-new (null-pointer <gtkadjustment>)
                                (null-pointer <gtkadjustment>)))))
    (gtk-container-add scrolled-win widget)
    (multiple-value-bind (&rest policies) (dylan-select gadget-scroll-bars (gadget)
          nil , :|none| => (values $gtk-policy-never $gtk-policy-never)
          t , :|dynamic| => (values $gtk-policy-automatic $gtk-policy-automatic)
          :|both| => (values $gtk-policy-always $gtk-policy-always)
          ;#"both" => values($GTK-POLICY-AUTOMATIC, $GTK-POLICY-AUTOMATIC);
          :|horizontal| => (values $gtk-policy-always $gtk-policy-automatic)
          :|vertical| => (values $gtk-policy-automatic $gtk-policy-always)))
    (funcall ;duim-debug-message("scroll-bar %=", gadget-scroll-bars(gadget));
    apply gtk-scrolled-window-set-policy scrolled-win policies)
    (gtk-widget-show scrolled-win)
    scrolled-win))


; Table controls

(defclass <gtk-table-control>
    (<scrolled-mixin>
     <gtk-tree-view-control-mixin>
     <table-control>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <table-control>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-table-control> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-table-control>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (let ((columns (table-control-columns gadget))))
  (with-gdk-lock
    (let ((widget (gtk-tree-view-new))))
    (let ((columns (table-control-columns gadget))))
    (loop for c in columns , i from 1 do
      (let ((renderer (gtk-cell-renderer-text-new))))
      (let ((column (gtk-tree-view-column-new))))
      (gtk-tree-view-column-pack-start column renderer nil)
      (gtk-tree-view-column-add-attribute column renderer "text" i)
      (funcall ;gtk-tree-view-column-set-resizable(column, #t);
      gtk-tree-view-append-column widget column))
    (gtk-tree-view-set-fixed-height-mode widget t)
    (let ((scrolled-win (init-scrolled-window widget gadget))))
    (make <scrolled-mirror>
         :widget widget
         :scrolled-window scrolled-win
         :sheet gadget)))

(defmethod update-mirror-attributes
    ((gadget <gtk-table-control>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((widget (mirror-widget mirror))))
  (let ((columns (table-control-columns gadget))))
  (with-gdk-lock
    (loop for c in columns , i from 0 do
      (let ((column (gtk-tree-view-get-column widget i))))
      (setf (@title column) (table-column-heading c))
      (setf (@alignment column)
        (dylan-select c . table-column-alignment
             :|left| => $gtk-justify-left
             :|right| => $gtk-justify-right
             :|center| => $gtk-justify-center))
      (setf (@fixed-width column) (table-column-width c))))
  ;gtk-clist-column-titles-active(widget);
)

(defclass <gtk-table-item> (<table-item>) ((dylan-slot
  sealed slot %table :: false-or (<table-control>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<gtk-table-item>))
(define-domain initialize sealed <gtk-table-item>)

(defmethod do-make-item
    ((pane <gtk-table-control>) (class (eql <table-item>)) &key object) (declare (dylan-modifiers sealed))
 (declare (dylan-results (item <gtk-table-item>)))
  (make <gtk-table-item> :object object))

(defmethod do-add-item
    ((gadget <gtk-table-control>) (item <gtk-table-item>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror gadget))))
  (let ((columns (table-control-columns gadget))))
  (let ((model (store-model gadget))))
  (let ((item (item-object item))))
  (and mirror (with-gdk-lock
    (with-stack-structure iter :: <gtktreeiter>
      (gtk-list-store-append model iter)
      (with-stack-structure gvalue :: <gvalue>
        (g-value-nullify gvalue)
        (g-value-set-value gvalue (- (size (gadget-items gadget)) 1))
        (gtk-list-store-set-value model iter 0 gvalue)
        (loop for c in columns , j from 1 do
          (let ((generator (table-column-generator c))))
          (let ((label (gadget-item-label gadget (generator item)))))
          (unless (instance? label <string>)
            (setf label (format-to-string "%=" label)))
          (g-value-nullify gvalue)
          (g-value-set-value gvalue label)
          (gtk-list-store-set-value model iter j gvalue)))))))

#|
define method install-event-handlers
    (sheet :: <gtk-table-control>, mirror :: <gadget-mirror>) => ()
  next-method();
  install-named-handlers(mirror, #[#"click_column", #"resize_column"])
end method install-event-handlers;

define sealed method handle-gtk-click-column-event
    (gadget :: <gtk-table-control>, widget :: <GtkWidget>,
     event :: <GdkEventAny>)
 => (handled? :: <boolean>)
  gtk-debug("Clicked on column!");
  #t
end method handle-gtk-click-column-event;

define sealed method handle-gtk-resize-column-event
    (gadget :: <gtk-list-control-mixin>, widget :: <GtkWidget>,
     event :: <GdkEventAny>)
 => (handled? :: <boolean>)
  gtk-debug("Resized column!");
  #t
end method handle-gtk-resize-column-event;
|#

(defun generate-table-model ((no-of-columns <integer>))
 (declare (dylan-results (res <gtktreemodel>)))
  (with-gdk-lock
    (let ((type-vector (make <gtype*> :element-count (+ 1 no-of-columns)))))
    (setf (aref type-vector 0) $g-type-int)
    (loop for i from 1 to no-of-columns do
      (setf (aref type-vector i) $g-type-string))
    (gtk-list-store-newv (+ no-of-columns 1) type-vector)))

(defmethod update-list-control-items
    ((gadget <gtk-table-control>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (let ((items (gadget-items gadget))))
  (let ((columns (table-control-columns gadget))))
  (let ((no-of-columns (size columns))))
  (let ((model (or (store-model gadget)
    (progn
      (setf (store-model gadget) (generate-table-model no-of-columns))
      (setf (@model widget) (with-gdk-lock (store-model gadget)))
      (store-model gadget))))))
  (with-gdk-lock
    (gtk-list-store-clear model)
    (with-stack-structure iter :: <gtktreeiter>
      (loop for item in items , i from 0 do
        (gtk-list-store-append model iter)
        (with-stack-structure gvalue :: <gvalue>
          (g-value-nullify gvalue)
          (g-value-set-value gvalue i)
          (gtk-list-store-set-value model iter 0 gvalue)
          (loop for c in columns , j from 1 do
            (let ((generator (table-column-generator c))))
            (let ((label (gadget-item-label gadget (generator item)))))
            (unless (instance? label <string>)
              (setf label (format-to-string "%=" label)))
            (g-value-nullify gvalue)
            (g-value-set-value gvalue label)
            (gtk-list-store-set-value model iter j gvalue)))))
    ;gtk-tree-view-columns-autosize(widget);
  ))

; Tree control

(defclass <gtk-tree-control>
    (<scrolled-mixin>
     <gtk-tree-view-control-mixin>
     <tree-control>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <tree-control>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-tree-control> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-tree-control>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror <gadget-mirror>)))
  (with-gdk-lock
    (let ((widget (gtk-tree-view-new))))
    (let ((renderer (gtk-cell-renderer-text-new))))
    (let ((column (gtk-tree-view-column-new))))
    (gtk-tree-view-column-pack-start column renderer nil)
    (gtk-tree-view-column-add-attribute column renderer "text" 1)
    (gtk-tree-view-append-column widget column)
    (let ((type-vector (make <gtype*> :element-count 2))))
    (setf (aref type-vector 0) $g-type-int)
    (setf (aref type-vector 1) $g-type-string)
    (let ((model (gtk-tree-store-newv 2 type-vector))))
    (setf (store-model gadget) model)
    (setf (@model widget) model)
    (let ((scrolled-win (init-scrolled-window widget gadget))))
    (make <scrolled-mirror>
         :widget widget
         :scrolled-window scrolled-win
         :sheet gadget)))

(defclass <gtk-tree-node> (<tree-node>) ((dylan-slot
  sealed slot gtk-iter :: false-or (<gtktreeiter>) = nil ,
    :init-keyword :gtk-iter)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<gtk-tree-node>))
(define-domain initialize sealed <gtk-tree-node>)

(defmethod do-make-node
    ((pane <gtk-tree-control>) (class (eql <tree-node>)) &rest rest &key &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (item <gtk-tree-node>)))
  (apply make <gtk-tree-node> rest))

(defmethod do-add-node
    ((pane <gtk-tree-control>) parent (item <gtk-tree-node>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    ;insert into tree control and gadget-items
    ;remember index into gadget-items (for selection)
    (let ((index (- (size (gadget-items pane)) 1))))
    (let ((np (null-pointer <gtktreeiter>))))
    (let ((gtk-parent (or (and (> (node-generation item) 0) (gtk-iter parent)) np))))
    (let ((children? (tree-control-children-predicate pane))))
    (with-gdk-lock
      (with-stack-structure iter :: <gtktreeiter>
        (let ((model (store-model pane))))
        (gtk-tree-store-insert-before model iter gtk-parent np)
        (with-stack-structure data :: <gvalue>
          (g-value-nullify data)
          (g-value-set-value data index)
          (gtk-tree-store-set-value model iter 0 data)
          (let ((label (gadget-label-key pane (node-object item)))))
          (unless (instance? label <string>)
            (setf label (format-to-string "%=" label)))
          (g-value-nullify data)
          (g-value-set-value data label)
          (gtk-tree-store-set-value model iter 1 data)
          (cond ((children? (node-object item))
            (with-stack-structure dummy :: <gtktreeiter>
              (with-stack-structure dummy-value :: <gvalue>
                (gtk-tree-store-insert-before model dummy iter np)
                (g-value-nullify dummy-value)
                (g-value-set-value dummy-value "this is just a dummy")
                (gtk-tree-store-set-value model dummy 1 dummy-value)
                (g-value-nullify dummy-value)
                (g-value-set-value dummy-value -1)
                (gtk-tree-store-set-value model dummy 0 dummy-value))))))))))

(defmethod do-add-nodes
    ((pane <gtk-tree-control>) parent (nodes <sequence>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;let selected-nodes = gadget-selected-nodes(pane);
  ;gadget-selection(pane) := #[];
  (loop for node in nodes do
    (add-node pane parent node :after after))
  ;gadget-selection(pane) := compute-gadget-selection(pane, selected-nodes)
)

(defmethod do-expand-node
    ((pane <gtk-tree-control>) (node <gtk-tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-gdk-lock
    (let ((path (gtk-tree-model-get-path (store-model pane) (gtk-iter node)))))
    (gtk-tree-view-expand-row (mirror-widget (sheet-direct-mirror pane)) path nil)))

(defmethod update-list-control-items
    ((gadget <gtk-tree-control>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (let ((model (store-model gadget))))
  (let ((roots (tree-control-roots gadget))))
  (with-gdk-lock
    (gtk-tree-store-clear model))
  (setf (gadget-selection gadget) (vector))
  (setf (size (gadget-items gadget)) 0)
  (setf (tree-control-root-nodes gadget) (make <stretchy-vector>))
  (loop for tln in roots do
    (let ((node (make-node gadget tln))))
    (add-node gadget gadget node :setting-roots? t)))

(defmethod install-event-handlers
    ((sheet <gtk-tree-control>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (duim-g-signal-connect sheet :|row-expanded|
    (values treeview treeiter treepath &rest args)
    (handle-row-expanded sheet treeiter treepath)))

(defun find-node-list
    ((gadget <gtk-tree-control>) (indices <collection>))
 (declare (dylan-results (res (false-or <tree-node>))))
  (let ((roots (tree-control-root-nodes gadget))))
  (let ((node (aref roots (aref indices 0)))))
  (loop for i from 1 below indices . size do
    (setf node (aref (node-children node) (aref indices i))))
  node)

(defmethod note-tree-control-roots-changed
     ((pane <gtk-tree-control>) &key (value $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ;change root nodes!
  ;clear store and gadget-items
  update-list-control-items pane (sheet-direct-mirror pane)))

(defmethod handle-row-expanded
  ((sheet <gtk-tree-control>) (iter <gtktreeiter>) (path <gtktreepath>))
  ;duim-debug-message("handling row expansion signal");
  (let ((model (store-model sheet))))
  (let ((path (map string-to-integer
                 (split (as <byte-string> (gtk-tree-path-to-string path))
                       #\:)))))
  (let ((node (find-node-list sheet path))))
  (setf (gtk-iter node) iter)
  (let ((tree sheet)))
  (unless (node-state node)
    (with-busy-cursor tree
      ; If no items have ever been added, do it now
      (let ((children-predicate (tree-control-children-predicate tree))))
      (when (children-predicate (node-object node))
        (let ((children-generator (tree-control-children-generator tree))))
        (let ((objects (children-generator (node-object node)))))
        (let ((nodes (map-as <simple-vector>
                           (lambda (object) (make-node tree object)) objects))))
        (do-add-nodes tree node nodes))
      (setf (node-state node) :|expanded|)))

  (with-stack-structure iter2 :: <gtktreeiter>
    ;remove the dummy entry
    (let ((res (gtk-tree-model-iter-children model iter2 iter))))
    (with-stack-structure value :: <gvalue>
      (g-value-nullify value)
      (gtk-tree-model-get-value model iter2 0 value)
      (cond ((eq (g-value-to-dylan value) -1)
        (gtk-tree-store-remove model iter2)))))
  t)


;/ Option boxes

(defclass <gtk-option-box>
    (<gtk-list-control-mixin>
     <option-box>
     <leaf-pane>
     <sealed-constructor-mixin>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <option-box>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-option-box> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-option-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (let ((widget (with-gdk-lock (gtk-combo-box-new)))))
  (assert (not (null-pointer? widget)) "gtk-combo-box-new failed")
  (make <gadget-mirror>
       :widget widget
       :sheet gadget))

(defmethod note-gadget-items-changed
    ((gadget <gtk-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (ignoring "note-gadget-items-changed on <option-box>"))

(defmethod update-gadget-selection
    ((gadget <gtk-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "update-gadget-selection on <option-box>"))

(defmethod note-gadget-value-changed
    ((gadget <gtk-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-gadget-selection gadget))


;/ Combo boxes

(defclass <gtk-combo-box>
    (<gtk-list-control-mixin>
     <combo-box>
     <leaf-pane>
     <sealed-constructor-mixin>) () (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-height? ((obj <gtk-combo-box>)) (declare (dylan-results (res <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <combo-box>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-combo-box> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-combo-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (with-gdk-lock
    (let ((widget (gtk-combo-box-text-new-with-entry))))
    (make <gadget-mirror>
         :widget widget
         :sheet gadget)))

(defmethod update-mirror-attributes
    ((gadget <gtk-combo-box>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (with-gdk-lock
    (setf (@entry-text-column (mirror-widget mirror)) 1)))

(defmethod install-event-handlers
    ((sheet <gtk-combo-box>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (duim-g-signal-connect sheet :|changed| (values &rest args) (handle-changing-selection sheet))
  (let ((gtkentry (with-gdk-lock (gtk-bin-get-child (mirror-widget mirror))))))
  (g-signal-connect gtkentry "activate" (lambda (&rest args) (handle-changed-selection sheet))))

(defmethod handle-changed-selection ((gadget <gtk-combo-box>)) (declare (dylan-results (handled? <boolean>)))
  (let ((widget (mirror-widget (sheet-direct-mirror gadget)))))
  (let ((text (as <byte-string> (gtk-combo-box-text-get-active-text widget)))))
  (distribute-text-changed-callback gadget text)
  t)

(defmethod handle-changing-selection ((gadget <gtk-combo-box>)) (declare (dylan-results (handled? <boolean>)))
  (let ((widget (mirror-widget (sheet-direct-mirror gadget)))))
  (let ((row (gtk-combo-box-get-active widget))))
  (let ((text
    (cond ((equal row -1)
      (as <byte-string> (gtk-combo-box-text-get-active-text widget)))
    (t
      (let ((gtkentry (gtk-bin-get-child widget))))
      (gtk-entry-set-text gtkentry (aref (gadget-items gadget) row))
      (gtk-widget-grab-focus gtkentry)
      (aref (gadget-items gadget) row))))))
  (distribute-text-changing-callback gadget text)
  t)

(defmethod note-gadget-items-changed
    ((gadget <gtk-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (when mirror
    (update-list-control-items gadget mirror)))


;/ Viewports

(defclass <gtk-viewport>
    (<viewport>
     <gtk-pane-mixin>
     <permanent-medium-mixin>
     <single-child-composite-pane>
     <sealed-constructor-mixin>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <viewport>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-viewport> nil))

(defmethod make-gtk-mirror
    ((sheet <gtk-viewport>))
 (declare (dylan-results (mirror <widget-mirror>)))
  (with-gdk-lock
   (let ((widget (gtk-viewport-new (gtk-adjustment-new 0.0d0 0.0d0 0.0d0 0.0d0 0.0d0 0.0d0)
                                 (gtk-adjustment-new 0.0d0 0.0d0 0.0d0 0.0d0 0.0d0 0.0d0)))))
   (let ((layout (gtk-fixed-new))))
   (make <drawing-area-mirror>
        :widget widget
        :sheet sheet
        :layout layout)))


;/ Borders

#|---*** Use the fake border for now...
define sealed class <gtk-border>
    (<standard-repainting-mixin>,
     <border>,
     <basic-sheet>,
     <sealed-constructor-mixin>)
  sealed slot %pen   :: false-or(<standard-pen>) = #f;
  sealed slot %brush :: false-or(type-union(<standard-brush>, <ink>)) = #f;
end class <gtk-border>;

define sealed method class-for-make-pane
    (framem :: <gtk-frame-manager>, class == <border>, #key label)
 => (class :: <class>, options :: false-or(<sequence>))
  let border-class = if (label) <gtk-group-box> else <gtk-border> end;
  values(border-class, #f)
end method class-for-make-pane;

define constant $gadget-border-thickness :: <integer> = 2;

define sealed method do-compose-space
    (pane :: <gtk-border>, #key width, height)
 => (space-req :: <space-requirement>)
  let thickness*2 = $gadget-border-thickness * 2;
  space-requirement+(pane,
                     next-method(pane,
                                 width:  width  & width  - thickness*2,
                                 height: height & height - thickness*2),
                     width: thickness*2, height: thickness*2)
end method do-compose-space;

define sealed method do-allocate-space
    (pane :: <gtk-border>, width :: <integer>, height :: <integer>) => ()
  let child = sheet-child(pane);
  let thickness = $gadget-border-thickness;
  when (child)
    set-sheet-edges(child,
                    thickness, thickness,
                    width - thickness, height - thickness)
  end
end method do-allocate-space;

define sealed method handle-repaint
    (pane :: <gtk-border>, medium :: <gtk-medium>, region :: <region>) => ()
  ignore(region);        // not worth checking
  let (left, top, right, bottom) = box-edges(pane);
  draw-border(pane, medium, border-type(pane), left, top, right, bottom)
end method handle-repaint;

//---*** DO THE RIGHT THING
define sealed method draw-border
    (pane :: <sheet>, medium :: <gtk-medium>, type :: <border-type>,
     left  :: <integer>, top    :: <integer>,
     right :: <integer>, bottom :: <integer>) => ()
  let hDC :: <HDC> = get-DC(medium);
  let transform = medium-device-transform(medium);
  with-device-coordinates (transform, left, top, right, bottom)
    with-stack-structure (rect :: <LPRECT>)
      rect.left-value   := left;
      rect.top-value    := top;
      rect.right-value  := right;
      rect.bottom-value := bottom;
      let (edges, flags)
        = select (type)
            #"flat", #"none" =>
              values(0, %logior($BF-FLAT, $BF-RECT));
            #f, #"sunken", #"input", #"output" =>
              values($EDGE-SUNKEN, $BF-RECT);
            #"raised" =>
              values($EDGE-RAISED, $BF-RECT);
            #"ridge" =>
              values($EDGE-BUMP,   $BF-RECT);
            #"groove" =>
              values($EDGE-ETCHED, $BF-RECT);
          end;
      check-result("DrawEdge", DrawEdge(hdc, rect, edges, flags))
    end
  end
end method draw-border;
|#


/// Sliders

(defclass <gtk-slider>
    (<gtk-gadget-mixin>
     <slider>
     <leaf-pane>
     <sealed-constructor-mixin>) () (declare (dylan-modifiers sealed)))

(defclass <gtk-horizontal-slider> (<gtk-slider>) ((dylan-slot
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-height?
    ((gadget <gtk-horizontal-slider>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defclass <gtk-vertical-slider> (<gtk-slider>) ((dylan-slot
  keyword :gtk-fixed-width? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-vertical-slider>))
 (declare (dylan-results (fixed? <boolean>)))
  t)

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <slider>))
     &key (orientation :|horizontal|)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values (dylan-select orientation
           :|horizontal| => <gtk-horizontal-slider>
           :|vertical| => <gtk-vertical-slider>)
         nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-horizontal-slider>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (let ((widget (with-gdk-lock (gtk-hscale-new (null-pointer <gtkadjustment>))))))
  (assert (not (null-pointer? widget)) "gtk-hscale-new failed")
  (make <gadget-mirror>
       :widget widget
       :sheet gadget))

(defmethod make-gtk-mirror
    ((gadget <gtk-vertical-slider>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (let ((widget (with-gdk-lock (gtk-vscale-new (null-pointer <gtkadjustment>))))))
  (assert (not (null-pointer? widget)) "gtk-vscale-new failed")
  (make <gadget-mirror>
       :widget widget
       :sheet gadget))

(defmethod note-gadget-value-changed
    ((gadget <gtk-slider>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (ignoring "note-gadget-value-changed on <slider>"))

(defmethod note-gadget-value-range-changed
    ((gadget <gtk-slider>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (ignoring "note-gadget-value-range-changed on <slider>"))


;/ Tool bars

;---*** Someday we should do these for real!

(defclass <gtk-tool-bar>
    (<tool-bar> <single-child-wrapping-pane> <sealed-constructor-mixin>) ((dylan-slot
  ;--- The way we do this separator stuff is just loathsome...
  slot tool-bar-decoration :: <sheet>) (dylan-slot
  slot %separator :: false-or (<separator>) = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <tool-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-tool-bar> nil))

(defmethod initialize
    ((gadget <gtk-tool-bar>) &key :frame-manager framem) (declare (dylan-results))
  (next-method)
  (let ((framem (or framem (port-default-frame-manager (default-port))))))
  (with-frame-manager framem
    (setf (%separator gadget) (make <separator>))
    (setf (tool-bar-decoration gadget)
      (vertically :spacing 2
           (%separator gadget)
           gadget))))

; When we map a tool-bar, we also map its enclosing decoration.
; This manages to avoid an infinite loop because Silica is careful
; not to map any sheet that is already mapped.
(defmethod note-sheet-mapped ((gadget <gtk-tool-bar>)) (declare (dylan-results))
  (next-method)
  (when (sheet-direct-mirror (%separator gadget))
    (setf (sheet-mapped? (tool-bar-decoration gadget)) t)))

; Ditto, for unmapping
(defmethod note-sheet-unmapped ((gadget <gtk-tool-bar>)) (declare (dylan-results))
  (next-method)
  (when (sheet-direct-mirror (%separator gadget))
    (setf (sheet-mapped? (tool-bar-decoration gadget)) nil)))


;/ Status bars


#|---*** No status bar for now...
define sealed class <gtk-status-bar>
    (<gtk-gadget-mixin>,
     <status-bar>,
     <row-layout>,
     <sealed-constructor-mixin>)
  slot status-bar-simple? :: <boolean> = #f,
    setter: %simple?-setter;
  slot status-bar-simple-text :: <string> = "";
  keyword border:      = $status-bar-border;
  keyword spacing:     = $status-bar-spacing;
  keyword y-alignment: = #"center";
end class <gtk-status-bar>;

define sealed method class-for-make-pane
    (framem :: <gtk-frame-manager>, class == <status-bar>, #key)
 => (class :: <class>, options :: false-or(<sequence>))
  values(<gtk-status-bar>, #f)
end method class-for-make-pane;

define sealed method make-gadget-control
    (gadget :: <gtk-status-bar>,
     parent :: <HWND>,
     options :: <options-type>,
     #key x, y, width, height)
 => (handle :: <HWND>)
  let handle :: <HWND>
    = CreateWindowEx(0,
                     $STATUSCLASSNAME,
                     "",
                     %logior(options, $SBARS-SIZEGRIP),
                     0, 0, 0, 0,
                     parent,
                     $null-hMenu,
                     application-instance-handle(),
                     $NULL-VOID);
  check-result("CreateWindowEx (STATUSCLASSNAME)", handle);
  handle
end method make-gadget-control;

define sealed method do-compose-space
    (gadget :: <gtk-status-bar>, #key width, height)
 => (space-requirement :: <space-requirement>)
  // We want a little extra width to keep the final field from being
  // obscured by the resize grip
  let extra-width :: <integer> = GetSystemMetrics($SM-CXVSCROLL);
  let space-req = next-method(gadget,
                              width:  width & (width - extra-width),
                              height: height);
  space-requirement+(gadget, space-req,
                     width: extra-width, min-width: extra-width, max-width: extra-width)
end method do-compose-space;

//---*** We should be more careful that the height is set up right, taking
//---*** into account borders etc.
define sealed method do-allocate-space
    (gadget :: <gtk-status-bar>, width :: <integer>, height :: <integer>) => ()
  let extra-width :: <integer> = GetSystemMetrics($SM-CXVSCROLL);
  // Do the usual allocation on the child sheets, but don't let them
  // use the extra space we need for the resize grip
  next-method(gadget, width - extra-width, height);
  let handle   = window-handle(gadget);
  let children = sheet-children(gadget);
  // The idea here is to allocate a new part at the end if the final
  // field is not a label, otherwise we stretch out the final label
  let final-child  = last(children);
  let final-label? = instance?(final-child, <label>);
  let n-children :: <integer> = size(children);
  let n-parts    :: <integer> = n-children + if (final-label?) 0 else 1 end;
  with-stack-structure (widths :: <c-unsigned-int*>, element-count: n-parts)
    let min-height :: <integer> = 0;
    let final-x    :: <integer> = 0;
    duim-debug-message("Laying out %=:", gadget);
    for (i :: <integer> from 0 below n-children,
         child in children)
      let (left, top, right, bottom) = sheet-device-edges(child);
      ignore(left);
      min-height := max(min-height, bottom - top);
      final-x    := right;
      duim-debug-message("  part %= has right edge at %=", i, right);
      pointer-value(widths, index: i) := right
    end;
    // Allocate a little extra space so the size grip doesn't
    // overlap the final part
    pointer-value(widths, index: n-parts - 1) := final-x + extra-width;
    inc!(min-height, $status-bar-border * 2);
    duim-debug-message("  fixed height %=", min-height);
    SendMessage(handle, $SB-SETMINHEIGHT, min-height, 0);
    SendMessage(handle, $SB-SETPARTS, n-parts, pointer-address(widths))
  end;
  if (final-label?)
    // If the last child needs the extra space, extend it
    let (w, h) = sheet-size(final-child);
    set-sheet-size(final-child, w + extra-width, h)
  else
    // Otherwise, ensure the part that holds the size grip has no border
    SendMessage(handle, $SB-SETTEXT,
                %logior(n-parts - 1, $SBT-NOBORDERS),
                pointer-address($empty-c-string))
  end;
  // Remove the borders for the non-label parts
  for (i :: <integer> from 0 below n-children,
       child in children)
    unless (instance?(child, <label>))
      SendMessage(handle, $SB-SETTEXT,
                  %logior(i, $SBT-NOBORDERS),
                  pointer-address($empty-c-string));
    end
  end
end method do-allocate-space;

define class <status-label-mirror> (<gtk-mirror>)
  sealed slot status-label-status-bar :: <status-bar>,
    required-init-keyword: status-bar:;
  sealed slot status-label-part-number :: <integer>,
    required-init-keyword: part-number:;
end class <status-label-mirror>;

define sealed method make-gadget-mirror
    (status-bar :: <gtk-status-bar>, gadget :: <gtk-label>)
 => (mirror :: <status-label-mirror>)
  let children = sheet-children(status-bar);
  let part-number
    = position(children, gadget)
      | error("Gadget %= not a direct child of status bar %=",
              gadget, status-bar);
  make(<status-label-mirror>,
       sheet: gadget,
       status-bar: status-bar,
       part-number: part-number)
end method make-gadget-mirror;

define sealed method update-mirror-label
    (gadget :: <gtk-label>, mirror :: <status-label-mirror>) => ()
  let status-bar = status-label-status-bar(mirror);
  let primary-label = status-bar-label-pane(status-bar);
  let label
    = if (status-bar-simple?(status-bar) & gadget = primary-label)
        status-bar-simple-text(status-bar)
      else
        defaulted-gadget-label(gadget)
      end;
  let label :: <string> = if (instance?(label, <string>)) label else "" end;
  let handle = window-handle(status-bar);
  let part-number = status-label-part-number(mirror);
  with-c-string (c-string = label)
    SendMessage(handle, $SB-SETTEXT,
                %logior(part-number, 0),
                pointer-address(c-string));
    UpdateWindow(handle)
  end
end method update-mirror-label;


/// Simple status bars

//--- Note that this protocol isn't part of DUIM, it is just used
//--- to show the documentation for the currently highlighted menu.
define sealed method status-bar-simple?-setter
    (simple? :: <boolean>, gadget :: <gtk-status-bar>)
 => (simple? :: <boolean>)
  when (status-bar-simple?(gadget) ~= simple?)
#|---*** This doesn't work, so let's just fix up the label by hand
    let handle = window-handle(gadget);
    duim-debug-message("Making %= simple status bar %=", gadget, simple?);
    SendMessage(handle, $SB-SIMPLE, if (simple?) $true else $false end, 0);
|#
    gadget.%simple? := simple?;
    //--- The following code is just a hack because the $SB-SIMPLE stuff
    //--- doesn't work (why?)
    update-status-bar-label(gadget)
  end;
  simple?
end method status-bar-simple?-setter;

define sealed method status-bar-simple-label-setter
    (label :: <string>, gadget :: <gtk-status-bar>)
 => (label :: <string>)
  let handle = window-handle(gadget);
  gadget.%simple? := #t;
  status-bar-simple-text(gadget) := label;
#|---*** The simple label code doesn't work for some reason
  with-c-string (c-string = label)
    duim-debug-message("Setting simple label for %= to '%s'", gadget, label);
    SendMessage(handle, $WM-SETTEXT, 255, pointer-address(c-string));
    UpdateWindow(handle)
  end;
|#
  //--- The following code is just a hack because the $SB-SIMPLE stuff
  //--- doesn't seem to work (why?)
  update-status-bar-label(gadget);
  label
end method status-bar-simple-label-setter;

//---*** This shouldn't be needed if we could get $SB-SIMPLE to work
define function update-status-bar-label
    (gadget :: <gtk-status-bar>) => ()
  let label = status-bar-label-pane(gadget);
  let mirror = label & sheet-direct-mirror(label);
  mirror & update-mirror-label(label, mirror)
end function update-status-bar-label;

define sealed method frame-status-bar-simple?-setter
    (simple? :: <boolean>, frame :: <frame>)
 => (simple? :: <boolean>)
  let status-bar = frame-status-bar(frame);
  when (status-bar)
    status-bar-simple?(status-bar) := simple?
  end;
  simple?
end method frame-status-bar-simple?-setter;

// Note: this is open to allow methods to be added for OLE support
define open generic update-frame-documentation
    (frame :: <frame>, documentation :: false-or(<string>)) => ();

define method update-frame-documentation
    (frame :: <frame>, documentation :: false-or(<string>)) => ()
  let status-bar = frame-status-bar(frame);
  when (status-bar)
    if (documentation)
      status-bar-simple-label(status-bar) := documentation | ""
    else
      status-bar-simple?(status-bar) := #f
    end
  end
end method update-frame-documentation;
|#
