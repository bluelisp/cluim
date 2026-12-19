;;; Module:       gtk-duim
;;; Synopsis:     GTK dialog implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Useful constants

(defconstant $dialog-border 10)
(defconstant $dialog-spacing 10)
(defconstant $exit-button-min-width 100)


;/ DUIM dialogs

(defclass <dialog-mirror> (<top-level-mirror>) ((dylan-slot
  sealed constant slot %owner :: false-or (<frame>) ,
    :required-init-keyword :owner)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dialog-mirror>))
(define-domain initialize sealed <dialog-mirror>)

(ignore mirror-registered-dialogs)

(defmethod make-top-level-mirror
    ((sheet <top-level-sheet>) (frame <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <top-level-mirror>)))

  (let ((widget (with-gdk-lock (gtk-window-new $gtk-window-toplevel)))))
  (let ((owner (frame-owner frame))))
  (make <dialog-mirror>
       :widget widget
       :sheet sheet
       :owner owner))

(defmethod cancel-frame
    ((dialog <dialog-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((button (dialog-cancel-button dialog))))
  (when (and button (gadget-enabled? button))
    (handle-gadget-activation button)))

(defmethod map-mirror
    ((_port <gtk-port>)
     (sheet <gtk-top-level-sheet-mixin>) (mirror <dialog-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ensure-dialog-position (sheet-frame sheet) mirror)
  (next-method)
  (let ((dialog (sheet-frame sheet))))
  (let ((owner (frame-owner dialog))))
  (and owner (register-dialog-mirror owner mirror)))

(defmethod unmap-mirror
    ((_port <gtk-port>)
     (sheet <gtk-top-level-sheet-mixin>) (mirror <dialog-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((dialog (sheet-frame sheet))))
  (let ((owner (frame-owner dialog))))
  (and owner (unregister-dialog-mirror owner mirror)))

(defmethod ensure-dialog-position
    ((frame <dialog-frame>) (mirror <dialog-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "ensure-dialog-position"))

(defmethod compute-dialog-position
    ((frame <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  ;--- Is there a better way to get this?  'frame-position' always
  ;--- gets the info from the top level sheet which isn't what
  ;--- we want here.
  (let ((sheet (top-level-sheet frame))))
  (multiple-value-bind (width height) (sheet-size sheet))
  (let ((geometry (frame-geometry frame))))
  (let ((frame-x (aref geometry 0))))
  (let ((frame-y (aref geometry 1))))
  (let ((frame-width (aref geometry 2))))
  (let ((frame-height (aref geometry 3))))
  (let ((width (or frame-width width))))
  (let ((height (or frame-height height))))
  (cond ((and frame-x frame-y)
    (values frame-x frame-y))
  (t
    (let ((_display (display sheet))))
    (let ((owner (frame-owner frame))))
    (let ((owner-top-sheet (and owner (top-level-sheet owner)))))
    (let ((owner-mirror (and owner-top-sheet (sheet-direct-mirror owner-top-sheet)))))
    (multiple-value-bind (screen-width screen-height) (sheet-size _display))
    (cond (owner-mirror
      ; Center the dialog over the client area
      (multiple-value-bind (owner-x owner-y) (client-to-screen-position owner-mirror 0 0))
      ; let owner-handle = window-handle(owner-mirror);
      ; let (owner-width, owner-height) = get-client-size(owner-handle);
      (multiple-value-bind (owner-width owner-height) (sheet-size owner))
      (duim-debug-message "  Owner currently %d x %d, at %d, %d"
                         owner-width owner-height owner-x owner-y)
      (duim-debug-message "  Dialog currently %d x %d"
                         width height)
      (let ((x (max (min (- screen-width width)
                  (+ owner-x (floor/ (- owner-width width) 2)))
              0))))
      (let ((y (max (min (- screen-height height)
                  (+ owner-y (floor/ (- owner-height height) 2)))
              0))))
      (values x y))
    (t
      (funcall ; Center the dialog on the screen
      values (max (floor/ (- screen-width width) 2) 0)
             (max (floor/ (- screen-height height) 2) 0)))))))


;/ Piggy-back on the default dialogs from gadget-panes for now

(defmethod top-level-layout-child
    ((framem <gtk-frame-manager>)
     (dialog <dialog-frame>)
     (layout (false-or <sheet>)))
 (declare (dylan-results (layout (false-or <sheet>))))
  (default-dialog-frame-wrapper framem dialog layout))

(defmethod update-frame-layout
    ((framem <gtk-frame-manager>) (frame <dialog-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (update-default-dialog-layout framem frame))

(defmethod make-exit-button
    ((framem <gtk-frame-manager>) (dialog <dialog-frame>)
     (callback (false-or <callback-type>)) (label <string>)
     &rest initargs
     &key (enabled? (not (equal callback nil))) &allow-other-keys)
 (declare (dylan-results (button (false-or <push-button>))))
  (when callback
    (with-frame-manager framem
      (apply make <push-button>
            :activate-callback (lambda (button)
                                 (let ((dialog (sheet-frame button))))
                                 (execute-callback dialog callback dialog))
            :label label
            :enabled? enabled?
            :min-width $exit-button-min-width
            initargs))))

(defmethod default-dialog-border
    ((framem <gtk-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (border <integer>)))
  $dialog-border)

(defmethod default-dialog-spacing
    ((framem <gtk-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (border <integer>)))
  $dialog-spacing)

(defmethod default-dialog-button-spacing
    ((framem <gtk-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (border <integer>)))
  (dylan-select dialog-exit-buttons-position (dialog)
    :|left| , :|right| => 8
    :|top| , :|bottom| => 8
    otherwise => 8))

(defmethod default-dialog-extra-size
    ((framem <gtk-frame-manager>) (dialog <dialog-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (ignore framem)
  (ignoring "default-dialog-extra-size")
  (values 0 0))


;/ Dialog flow control

; Generate an ordinary exit event
(defmethod do-exit-dialog
    ((framem <gtk-frame-manager>) (dialog <dialog-frame>) &key (destroy? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; Under GTK, we need to re-enable the owner before we dismiss
  ; the dialog so that the focus gets returned to the right place
  (let ((owner (frame-owner dialog))))
  (let ((modal? (eq (frame-mode dialog) :|modal|))))
  (when (and owner modal?)
    (setf (frame-enabled? owner) t))
  (setf (frame-mapped? dialog) nil)
  (distribute-event (port dialog)
                   (make <dialog-exit-event>
                        :frame dialog
                        :destroy-frame? destroy?)))

; Generate an "error" exit event
(defmethod do-cancel-dialog
    ((framem <gtk-frame-manager>) (dialog <dialog-frame>) &key (destroy? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((owner (frame-owner dialog))))
  (let ((modal? (eq (frame-mode dialog) :|modal|))))
  (when (and owner modal?)
    (setf (frame-enabled? owner) t))
  (setf (frame-mapped? dialog) nil)
  (distribute-event (port dialog)
                   (make <dialog-cancel-event>
                        :frame dialog
                        :destroy-frame? destroy?)))


;/ Notify user

(defclass <notification-dialog> (<dialog-frame>) ((dylan-slot
  slot notification-dialog-result :: one-of (:|yes| , :|no| , :|ok| , :|cancel|) ,
    :init-value :|cancel|) (dylan-slot
  constant slot notification-dialog-exit-style :: <notification-exit-style> ,
    :required-init-keyword :exit-style) (dylan-slot
  constant slot notification-dialog-yes-callback :: false-or (<function>) = nil ,
    :init-keyword :yes-callback) (dylan-slot
  constant slot notification-dialog-no-callback :: false-or (<function>) = nil ,
    :init-keyword :no-callback)))

(defmethod do-notify-user
    ((framem <gtk-frame-manager>) (owner <sheet>)
     (message <string>) (style <notification-style>)
     &key title documentation exit-boxes name
          (exit-style (false-or <notification-exit-style>) nil)
          foreground background text-style) (declare (dylan-modifiers sealed))
 (declare (dylan-results (ok? <boolean>) exit-type))
  (ignore exit-boxes)
  (multiple-value-bind (x y) (progn
        (multiple-value-bind (x y) (sheet-size owner))
        (multiple-value-bind (x y) (values (floor/ x 2) (floor/ y 2)))
        (with-device-coordinates (sheet-device-transform owner) x y
          (values x y))))
  (let ((title (or title (dylan-select style
                :|information| => "Note"
                :|question| => "Note"
                :|warning| => "Warning"
                :|error| => "Error"
                :|serious-error| => "Error"
                :|fatal-error| => "Error")))))
  (let ((exit-style (or exit-style (cond ((eq style :|question|) :|yes-no|) (t :|ok|))))))
  (local
    (local-method notify-callback ((dialog <notification-dialog>)
                           (result (one-of :|yes| :|no| :|ok|)))
     (declare (dylan-results))
      (setf (notification-dialog-result dialog) result)
      (exit-dialog dialog)))
  (let ((exit-options (dylan-select exit-style
        :|ok| =>
          (vector :exit-callback (rcurry notify-callback :|ok|)
                 :cancel-callback nil)
        :|ok-cancel| =>
          (vector :exit-callback (rcurry notify-callback :|ok|))
        :|yes-no| =>
          (vector :yes-callback (rcurry notify-callback :|yes|)
                 :no-callback (rcurry notify-callback :|no|)
                 :exit-callback nil
                 :cancel-callback nil)
        :|yes-no-cancel| =>
          (vector :yes-callback (rcurry notify-callback :|yes|)
                 :no-callback (rcurry notify-callback :|no|)
                 :exit-callback nil)))))

  (let ((dialog (apply make
                     <notification-dialog>
                     :x x :y y
                     :title title
                     :foreground foreground
                     :background background
                     :exit-style exit-style
                     :layout (make <label>
                                 :label message
                                 :text-style text-style)
                     exit-options))))
  (cond ((start-dialog dialog)
    (dylan-select dialog . notification-dialog-result
      :|yes| => (values t :|yes|)
      :|no| => (values nil :|no|)
      :|ok| => (values t :|ok|)
      :|cancel| => (values nil :|cancel|)))
  (t
    (values nil :|cancel|))))

(defmethod make-exit-buttons
    ((framem <gtk-frame-manager>) (dialog <notification-dialog>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (buttons <sequence>)))
  (dylan-select dialog . notification-dialog-exit-style
    :|ok| , :|ok-cancel| =>
      (next-method)
    :|yes-no| , :|yes-no-cancel| =>
      (let ((yes-button (make-exit-button framem dialog
                           (notification-dialog-yes-callback dialog) "Yes"))))
      (let ((no-button (make-exit-button framem dialog
                           (notification-dialog-no-callback dialog) "No"))))
      (unless (frame-default-button dialog)
        (setf (frame-default-button dialog) yes-button))
      (concatenate (vector yes-button no-button) (next-method))))


;/ Choose file
(defmethod do-choose-file
    ((framem <gtk-frame-manager>) (owner <sheet>)
     (direction (one-of :|input| :|output|))
     &key (title (false-or <string>)) (documentation (false-or <string>)) exit-boxes
          if-exists (if-does-not-exist :|ask|)
          (default (false-or <string>)) (default-type $unsupplied)
          filters default-filter selection-mode
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (locator (false-or <string>)) (filter (false-or <integer>))))
  (ignore if-exists)
  (let ((_port (port owner))))
  (let ((parent-widget (mirror-widget (sheet-mirror owner)))))
  (multiple-value-bind (mtitle action second-name) (cond ((eq direction :|output|)
        (values "Save File" $gtk-file-chooser-action-save $gtk-stock-save))
      (t
        (values "Open File" $gtk-file-chooser-action-open $gtk-stock-open))))
  (with-gdk-lock
    (let ((dialog (gtk-file-chooser-dialog-new (or title mtitle) parent-widget action))))
    (gtk-dialog-add-button dialog $gtk-stock-cancel $gtk-response-cancel)
    (gtk-dialog-add-button dialog second-name $gtk-response-accept)
    (cond (default
      (gtk-file-chooser-set-filename dialog default)))
    (let ((filename
      (cond ((eq (gtk-dialog-run dialog) $gtk-response-accept)
        (gtk-file-chooser-get-filename dialog)) ; FIXME: leaks the filename C string
      ))))
    (gtk-widget-destroy dialog)
    (cond (filename
      (values (as <byte-string> filename) nil))
    (t
      (values nil nil)))))


#|---
define xm/xm-callback-function choose-file-button-press-callback
    (widget, client-data :: <callback-client-data>, call-data :: xm/<XmFileSelectionBoxCallbackStruct>)
  ignore(widget);
  select (call-data.xm/reason-value)
    $XmCR-OK  =>
      let filename = xm/XmStringGetLToR(call-data.xm/value-value);
      client-data.%setter(filename);
    otherwise =>
      client-data.%setter(#"cancel");
  end
end xm/xm-callback-function choose-file-button-press-callback;

define function gtk-directory-and-pattern
    (default :: false-or(<string>), default-type)
 => (directory :: false-or(<string>), pattern :: false-or(<string>))
  if (~default)
    values(#f, #f)
  else
    let type
      = select (type by instance?)
          <string> =>
            type;
          <symbol> =>
            gethash($file-type-table, type) | as-lowercase(as(<string>, type));
          otherwise =>
            "";
        end;
    //---*** USE PROPER LOCATORS FUNCTIONS
    let default    = as(<locator>, default);
    let directory  = DIRECTORY-NAMESTRING(DEFAULT);
    let wild-name? = (LOCATOR-NAME(DEFAULT) = "*");
    let wild-type? = (LOCATOR-TYPE(DEFAULT) = "*");
    let pattern    = when (wild-name? ~== wild-type?)
                       as(<string>, make-locator(name: LOCATOR-NAME(DEFAULT),
                                                 type: LOCATOR-type(DEFAULT)))
                     end;
    values(directory, pattern)
  end
end function gtk-directory-and-pattern;

//---*** This should be in Locators or File-System
define table $file-type-table :: <table>
  = { #"dylan"       => "dylan",
      #"c"           => "c",
      #"c-include"   => "h",
      #"cpp"         => "cpp",
      #"cpp-include" => "hpp",
      #"text"        => "text",
      #"project"     => "hdp",
      #"lid"         => "lid",
      #"executable"  => "exe",
      #"resource"    => "res",
      #"library"     => "lib" };


/// Choose directory

define variable $Shell-IMalloc :: false-or(<C-Interface>) = #f;

define function get-shell-IMalloc () => (IMalloc :: false-or(<C-Interface>))
  unless ($Shell-IMalloc)
    let (result, IMalloc) = SHGetMalloc();
    when (result = $NOERROR)
      $Shell-IMalloc := IMalloc
    end
  end;
  $Shell-IMalloc
end function get-shell-IMalloc;
|#
(defmethod do-choose-directory
    ((framem <gtk-frame-manager>) (owner <sheet>)
     &key (title (false-or <string>)) (documentation (false-or <string>)) exit-boxes
          (default (false-or <string>))
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (locator (false-or <string>))))
  (let ((locator nil)))
  (let ((parent-widget (mirror-widget (sheet-mirror owner)))))
  (with-gdk-lock
    (let ((dialog (gtk-file-chooser-dialog-new (or title "Choose Directory") parent-widget
                                     $gtk-file-chooser-action-select-folder))))
    (gtk-dialog-add-button dialog $gtk-stock-cancel $gtk-response-cancel)
    (gtk-dialog-add-button dialog $gtk-stock-open $gtk-response-accept)
    (cond (default
      (gtk-file-chooser-set-filename dialog default)))
    (let ((filename
      (cond ((eq (gtk-dialog-run dialog) $gtk-response-accept)
        (gtk-file-chooser-get-filename dialog)) ; FIXME: leaks the filename C string
      ))))
    (gtk-widget-destroy dialog)
    (cond (filename
      (setf locator (as <byte-string> filename)))))
  locator)
#|
// This callback allows the dialog to open with its selection set to
// the 'default:' passed in to 'do-choose-directory'
define sealed method browse-for-folder-function
    (handle :: <HWND>,                // window handle
     message :: <message-type>,        // type of message
     lParam  :: <wparam-type>,        // additional information
     lpData  :: <lparam-type>)        // additional information
 => (result :: <lresult-type>)
  ignore(lParam);
  when (message = $BFFM-INITIALIZED)
    PostMessage(handle, $BFFM-SETSELECTION, 1, lpData)
  end;
  0
end method browse-for-folder-function;

define callback browse-for-folder :: <LPBFFCALLBACK> = browse-for-folder-function;


/// Color chooser

define variable *custom-colors* :: <LPCOLORREF>
    = make(<LPCOLORREF>, element-count: 16);

define sealed method do-choose-color
    (framem :: <gtk-frame-manager>, owner :: <sheet>,
     #key title :: false-or(<string>), documentation :: false-or(<string>), exit-boxes,
          default :: false-or(<color>),
     #all-keys)
 => (color :: false-or(<color>));
  let handle = dialog-owner-handle(owner);
  with-stack-structure (color :: <LPCHOOSECOLOR>)
    color.lStructSize-value  := size-of(<CHOOSECOLOR>);
    color.hwndOwner-value    := handle;
    color.hInstance-value    := application-instance-handle();
    color.rgbResult-value    := if (default) %color->native-color(default)
                                else $native-black end;
    color.Flags-value        := %logior($CC-ANYCOLOR,
                                        if (default) $CC-RGBINIT else 0 end,
                                        $CC-SHOWHELP);
    color.lpCustColors-value := *custom-colors*;
    if (ChooseColor(color))
      let colorref = color.rgbResult-value;
      %native-color->color(colorref)
    else
      ensure-no-dialog-error("ChooseColor")
    end
  end
end method do-choose-color;


/// Text style chooser

define sealed method do-choose-text-style
    (framem :: <gtk-frame-manager>, owner :: <sheet>,
     #key title :: false-or(<string>), documentation :: false-or(<string>), exit-boxes,
          default :: false-or(<text-style>),
     #all-keys)
 => (text-style :: false-or(<text-style>));
  let _port = port(framem);
  let hDC :: <hDC> = _port.%memory-hDC;
  let handle = dialog-owner-handle(owner);
  with-stack-structure (logfont :: <LPLOGFONT>)
    with-stack-structure (cf :: <LPCHOOSEFONT>)
      cf.lStructSize-value := size-of(<CHOOSEFONT>);
      cf.hwndOwner-value   := handle;
      cf.hInstance-value   := application-instance-handle();
      cf.hDC-value         := hDC;
      cf.lpLogFont-value   := logfont;
      cf.Flags-value       := %logior($CF-SHOWHELP,
                                      $CF-FORCEFONTEXIST,
                                      $CF-SCREENFONTS,
                                      $CF-EFFECTS);
      cf.lpszStyle-value   := $NULL-string;
      if (ChooseFont(cf))
        make-text-style-from-font(_port, logfont)
      else
        ensure-no-dialog-error("ChooseFont")
      end
    end
  end
end method do-choose-text-style;
|#
