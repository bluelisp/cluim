;;; Module:       gtk-duim
;;; Synopsis:     GTK top level window handling
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Useful constants

;---*** This should really be computed
(defconstant $top-level-border 0)
(defconstant $top-level-y-spacing 3)                ; in pixels
(defconstant $default-window-title "DUIM Window")


;/ Top level mirrors

(defclass <top-level-mirror> (<widget-mirror>) ((dylan-slot
  sealed slot %dialog-mirrors :: <stretchy-object-vector>
    = make (<stretchy-vector>))) (declare (dylan-modifiers sealed)))

(defmethod top-level-mirror
    ((sheet <sheet>) &key (error? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror (false-or <top-level-mirror>))))
  (let ((sheet (top-level-sheet sheet))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (or mirror
    (and error? (error "Failed to find top-level mirror for %=" sheet))))

(defmethod top-level-mirror
    ((frame <frame>) &key (error? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror (false-or <top-level-mirror>))))
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (or mirror
    (and error? (error "Failed to find top-level mirror for %=" sheet))))

(defmethod set-mirror-parent
    ((child <widget-mirror>) (parent <top-level-mirror>))
 (declare (dylan-results))
  (with-gdk-lock
    (gtk-container-add (mirror-widget parent)
                      (mirror-widget child))))

(defmethod move-mirror
    ((parent <top-level-mirror>) (child <widget-mirror>)
     (x <integer>) (y <integer>))
 (declare (dylan-results))
  (unless (and (eq x 0) (eq y 0))
    (ignoring "move-mirror for <top-level-mirror>")))

(defmethod size-mirror
    ((parent <top-level-mirror>) (child <widget-mirror>)
     (width <integer>) (height <integer>))
 (declare (dylan-results))
  (ignore parent)
  (set-mirror-size child width height))


;/ Accelerator handling

(defun make-keyboard-gesture
    ((keysym <symbol>) &rest modifiers)
 (declare (dylan-results (gesture <keyboard-gesture>)))
  (make <keyboard-gesture> :keysym keysym :modifiers modifiers))

(defun gesture-modifiers
    ((gesture <keyboard-gesture>))
 (declare (dylan-results (shift? <boolean>) (control? <boolean>) (alt? <boolean>)))
  (let ((modifier-state (gesture-modifier-state gesture))))
  (values (not (zero? (logand modifier-state $shift-key)))
         (not (zero? (logand modifier-state $control-key)))
         (not (zero? (logand modifier-state $alt-key)))))

;---*** WHAT ABOUT ALL THIS ACCELERATOR STUFF?
(define-table $accelerator-table :: (equal <object-table>
  (dylan-brace (=> ; This is the set defined by WIG, Appendix B, Table B.2, page 438
      :|Copy| (make-keyboard-gesture :|c| :|control|))
      (=> :|Cut| (make-keyboard-gesture :|x| :|control|))
      (=> :|Help| (make-keyboard-gesture :|f1|))
      (=> :|Open| (make-keyboard-gesture :|o| :|control|))
      (=> :|Open...| (make-keyboard-gesture :|o| :|control|))
      (=> :|Paste| (make-keyboard-gesture :|v| :|control|))
      (=> :|Print| (make-keyboard-gesture :|p| :|control|))
      (=> :|Print...| (make-keyboard-gesture :|p| :|control|))
      (=> :|Save| (make-keyboard-gesture :|s| :|control|))
      (=> :|Undo| (make-keyboard-gesture :|z| :|control|))

      (=> ; The same set with the mnemonics already in (a bit of a hack!)
      :|&Copy| (make-keyboard-gesture :|c| :|control|))
      (=> :|Cu&t| (make-keyboard-gesture :|x| :|control|))
      (=> :|&Help| (make-keyboard-gesture :|f1|))
      (=> :|&Open| (make-keyboard-gesture :|o| :|control|))
      (=> :|&Open...| (make-keyboard-gesture :|o| :|control|))
      (=> :|&Paste| (make-keyboard-gesture :|v| :|control|))
      (=> :|&Print| (make-keyboard-gesture :|p| :|control|))
      (=> :|&Print...| (make-keyboard-gesture :|p| :|control|))
      (=> :|&Save| (make-keyboard-gesture :|s| :|control|))
      (=> :|&Undo| (make-keyboard-gesture :|z| :|control|))

      (=> ; Some extras that seemed to be missing
      :|Delete| (make-keyboard-gesture :|delete|))
      (=> :|Find| (make-keyboard-gesture :|f| :|control|))
      (=> :|Find...| (make-keyboard-gesture :|f| :|control|))
      (=> :|New| (make-keyboard-gesture :|n| :|control|))
      (=> :|New...| (make-keyboard-gesture :|n| :|control|))
      (=> :|Redo| (make-keyboard-gesture :|y| :|control|))
      (=> :|Select All| (make-keyboard-gesture :|a| :|control|))

      (=> ; The same set with the mnemonics already in (a bit of a hack!)
      :|&Delete| (make-keyboard-gesture :|delete|))
      (=> :|&Find| (make-keyboard-gesture :|f| :|control|))
      (=> :|&Find...| (make-keyboard-gesture :|f| :|control|))
      (=> :|&New| (make-keyboard-gesture :|n| :|control|))
      (=> :|&New...| (make-keyboard-gesture :|n| :|control|))
      (=> :|&Redo| (make-keyboard-gesture :|y| :|control|))
      (=> :|&Select All| (make-keyboard-gesture :|a| :|control|))))

(defmethod defaulted-gadget-accelerator
    ((framem <gtk-frame-manager>) (gadget <accelerator-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (accelerator (false-or <accelerator>))))
  (let ((accelerator (gadget-accelerator gadget))))
  (cond ((unsupplied? accelerator)
    (let ((label (gadget-label gadget))))
    (let ((key (and (instance? label <string>) (as <symbol> label)))))
    (element $accelerator-table key :default nil))
  (t
    accelerator)))


(defmethod add-gadget-label-postfix
    ((gadget <gtk-gadget-mixin>) (label <string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label <string>)))
  label)

(defmethod add-gadget-label-postfix
    ((gadget <accelerator-mixin>) (label <string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label <string>)))
  (let ((framem (frame-manager gadget))))
  (let ((gesture (defaulted-gadget-accelerator framem gadget))))
  (cond (gesture
    (let ((keysym (gesture-keysym gesture))))
    (multiple-value-bind (shift? control? alt?) (gesture-modifiers gesture))
    (concatenate-as <string>
                   label
                   "	"
                   (cond (shift? "Shift+") (t ""))
                   (cond (control? "Ctrl+") (t ""))
                   (cond (alt? "Alt+") (t ""))
                   (keysym->key-name keysym)))
  (t
    label)))

; Map keysyms to their labels on a typical keyboard
(define-table $keysym->key-name :: (equal <object-table>
  (dylan-brace (=> :|return| "Enter")
      (=> :|newline| "Shift+Enter")
      (=> :|linefeed| "Line Feed")
      (=> :|up| "Up Arrow")
      (=> :|down| "Down Arrow")
      (=> :|left| "Left Arrow")
      (=> :|right| "Right Arrow")
      (=> :|prior| "Page Up")
      (=> :|next| "Page Down")
      (=> :|lwin| "Left Windows")
      (=> :|rwin| "Right Windows")
      (=> :|numpad0| "Num 0")
      (=> :|numpad1| "Num 1")
      (=> :|numpad2| "Num 2")
      (=> :|numpad3| "Num 3")
      (=> :|numpad4| "Num 4")
      (=> :|numpad5| "Num 5")
      (=> :|numpad6| "Num 6")
      (=> :|numpad7| "Num 7")
      (=> :|numpad8| "Num 8")
      (=> :|numpad9| "Num 9")
      (=> :|num-lock| "Num Lock")
      (=> :|caps-lock| "Caps Lock")))

(defun keysym->key-name
    (keysym) (declare (dylan-results (name <string>)))
  (or (element $keysym->key-name keysym :default nil)
  (string-capitalize (as <string> keysym))))

#|---*** What should we do here?
define sealed method accelerator-table
    (sheet :: <top-level-sheet>) => (accelerators :: false-or(<HACCEL>))
  let mirror = sheet-direct-mirror(sheet);
  // Ensure that we don't build the accelerator table too early (i.e.,
  // before all of the resource ids have been created).  This isn't as bad
  // as it seems, since users won't have been able to use an accelerator
  // before the top-level sheet is mapped anyway...
  when (sheet-mapped?(sheet))
    mirror.%accelerator-table
    | (mirror.%accelerator-table := make-accelerator-table(sheet))
  end
end method accelerator-table;

define sealed method accelerator-table
    (sheet :: <sheet>) => (accelerators :: false-or(<HACCEL>))
  let top-sheet = top-level-sheet(sheet);
  top-sheet & accelerator-table(top-sheet)
end method accelerator-table;

define method make-accelerator-table
    (sheet :: <top-level-sheet>) => (accelerators :: <HACCEL>)
  local method fill-accelerator-entry
            (gadget :: <accelerator-mixin>, accelerator :: <accelerator>,
             entry :: <LPACCEL>) => ()
          let keysym    = gesture-keysym(accelerator);
          let modifiers = gesture-modifier-state(accelerator);
          let char      = gesture-character(accelerator);
          let (vkey :: <integer>, fVirt :: <integer>)
            = case
                char
                & zero?(logand(modifiers, logior($control-key, $meta-key)))
                & character->virtual-key(char) =>
                  values(character->virtual-key(char), 0);
                keysym->virtual-key(keysym) =>
                  values(keysym->virtual-key(keysym),
                         logior($ACCEL-FVIRTKEY,
                                if (zero?(logand(modifiers, $shift-key)))   0 else $ACCEL-FSHIFT end,
                                if (zero?(logand(modifiers, $control-key))) 0 else $ACCEL-FCONTROL end,
                                if (zero?(logand(modifiers, $alt-key)))     0 else $ACCEL-FALT end));
                otherwise =>
                  error("Can't decode the gesture with keysym %=, modifiers #o%o",
                        keysym, modifiers);
              end;
          let cmd :: <integer>
            = sheet-resource-id(gadget) | gadget->id(gadget);
          entry.fVirt-value := fVirt;
          entry.key-value   := vkey;
          entry.cmd-value   := cmd;
        end method;
  let accelerators   = frame-accelerators(sheet-frame(sheet));
  let n :: <integer> = size(accelerators);
  if (n > 0)
    with-stack-structure (entries :: <LPACCEL>, element-count: n)
      for (i :: <integer> from 0 below n)
        let entry  = accelerators[i];
        let gadget = entry[0];
        let accel  = entry[1];
        let entry  = pointer-value-address(entries, index: i);
        fill-accelerator-entry(gadget, accel, entry)
      end;
      check-result("CreateAcceleratorTable", CreateAcceleratorTable(entries, n))
    end
  else
    $null-HACCEL
  end
end method make-accelerator-table;

define sealed method destroy-accelerator-table
    (sheet :: <top-level-sheet>) => ()
  let accelerator-table = accelerator-table(sheet);
  when (accelerator-table & ~null-handle?(accelerator-table))
    DestroyAcceleratorTable(accelerator-table)
  end;
  let mirror = sheet-direct-mirror(sheet);
  mirror.%accelerator-table := #f
end method destroy-accelerator-table;
|#

(defmethod note-accelerators-changed
    ((framem <gtk-frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  ; Force the accelerators to be recomputed
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (ignoring "note-accelerators-changed")))


;/ Dialog handling

(defmethod mirror-registered-dialogs
    ((mirror <top-level-mirror>)) (declare (dylan-results (dialogs <sequence>)))
  (%dialog-mirrors mirror))

(defmethod register-dialog-mirror
    ((frame <simple-frame>) (dialog-mirror <dialog-mirror>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((top-mirror (sheet-direct-mirror top-sheet))))
    (add! (%dialog-mirrors top-mirror) dialog-mirror)))

(defmethod unregister-dialog-mirror
    ((frame <simple-frame>) (dialog-mirror <dialog-mirror>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((top-mirror (sheet-direct-mirror top-sheet))))
    (remove! (%dialog-mirrors top-mirror) dialog-mirror)))


;/ Top level sheets

(defclass <gtk-top-level-sheet-mixin>
    (<standard-repainting-mixin>
     <permanent-medium-mixin>
     <gtk-pane-mixin>) () (declare (dylan-modifiers open abstract)))

(defclass <gtk-top-level-sheet>
    (<gtk-top-level-sheet-mixin>
     <top-level-sheet>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <top-level-sheet>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-top-level-sheet> nil))

; Like a top-level sheet, but for embedded apps such as OLE parts
(defclass <gtk-embedded-top-level-sheet>
    (<gtk-top-level-sheet-mixin>
     <embedded-top-level-sheet>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <embedded-top-level-sheet>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-embedded-top-level-sheet> nil))

(defmethod make-gtk-mirror
    ((sheet <gtk-top-level-sheet-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <top-level-mirror>)))
  (let ((frame (sheet-frame sheet))))
  (make-top-level-mirror sheet frame))

(defmethod make-top-level-mirror
    ((sheet <top-level-sheet>) (frame <basic-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <top-level-mirror>)))
  (let ((widget (with-gdk-lock (gtk-window-new $gtk-window-toplevel)))))
  (make <top-level-mirror>
       :widget widget
       :sheet sheet))

(defmethod update-mirror-attributes
    ((sheet <top-level-sheet>) (mirror <top-level-mirror>))
 (declare (dylan-results))
  (next-method)
  (let ((frame (sheet-frame sheet))))
  (let ((widget (mirror-widget mirror))))
  (let ((modal? (eq (frame-mode frame) :|modal|))))
  (let ((title (or (frame-title frame) $default-window-title))))
  (with-gdk-lock
    (gtk-window-set-title widget title)
    (gtk-window-set-modal widget modal?)
    (gtk-container-set-border-width widget $top-level-border)))

(defmethod install-event-handlers
    ((sheet <gtk-top-level-sheet-mixin>) (mirror <top-level-mirror>)) (declare (dylan-results))
  (next-method)
  (duim-g-signal-connect sheet :|delete-event| (values &rest args) (handle-gtk-delete-event sheet))
  (duim-g-signal-connect sheet :|configure-event| (values widget event &rest args) (handle-gtk-configure-event sheet widget event)))


(defmethod map-mirror
    ((_port <gtk-port>) (sheet <gtk-top-level-sheet-mixin>)
     (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gtk-widget-show widget)))

(defmethod unmap-mirror
    ((_port <gtk-port>)
     (sheet <gtk-top-level-sheet-mixin>) (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gtk-widget-hide widget)))

(defmethod raise-mirror
    ((_port <gtk-port>) (sheet <gtk-top-level-sheet-mixin>)
     (mirror <top-level-mirror>)
     &key (activate? <boolean> nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gtk-window-present widget)))

(defmethod lower-mirror
    ((_port <gtk-port>) (sheet <gtk-top-level-sheet-mixin>)
     (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (ignoring "lower-mirror"))

(defmethod handle-gtk-delete-event
    ((sheet <top-level-sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (let ((controller (and frame (frame-controlling-frame frame)))))
  (when controller
    (duim-debug-message "Exiting frame")
    (exit-frame frame :destroy? t))
  (duim-debug-message "Handled delete event")
  t)

(defmethod destroy-mirror
    ((_port <gtk-port>)
     (sheet <gtk-top-level-sheet-mixin>) (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results))
  (duim-debug-message "destroy-mirror of %=" mirror)
  (let ((widget (mirror-widget mirror))))
  (with-gdk-lock
    (gtk-widget-destroy widget))
  (next-method))


;/ Top level layout

(defclass <top-level-layout>
    (<mirrored-sheet-mixin>
     <single-child-wrapping-pane>) ())

(defmethod frame-wrapper
    ((framem <gtk-frame-manager>)
     (frame <simple-frame>)
     (layout (false-or <sheet>)))
 (declare (dylan-results (wrapper (false-or <top-level-layout>))))
  (with-frame-manager framem
    (make <top-level-layout>
         :child (top-level-layout-child framem frame layout))))

(defmethod top-level-layout-child
    ((framem <gtk-frame-manager>)
     (frame <simple-frame>)
     (layout (false-or <sheet>)))
 (declare (dylan-results (layout (false-or <column-layout>))))
  (let ((menu-bar (frame-menu-bar frame))))
  (let ((tool-bar (frame-tool-bar frame))))
  (let ((status-bar (frame-status-bar frame))))
  (with-frame-manager framem
    (let ((indented-children (make-children (and tool-bar (tool-bar-decoration tool-bar)) layout))))
    (let ((indented-children-layout (unless (empty? indented-children)
          (with-spacing :spacing 2
            (make <column-layout>
                 :children indented-children
                 :y-spacing $top-level-y-spacing))))))
    (make <column-layout>
         :children (make-children menu-bar indented-children-layout status-bar)
         :y-spacing $top-level-y-spacing)))

(defun make-children
    (&rest maybe-children)
 (declare (dylan-results (children <sequence>)))
  (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
  (loop for child in maybe-children do
    (when child
      (add! children child)))
  children)


(defmethod update-frame-layout
    ((framem <gtk-frame-manager>) (frame <simple-frame>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (let ((wrapper (sheet-child top-sheet))))
  (let ((layout (frame-layout frame))))
  (let ((new-child (top-level-layout-child framem frame layout))))
  (setf (sheet-child wrapper) new-child)
  (relayout-parent new-child))

(defmethod update-frame-wrapper
    ((framem <gtk-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (cond (top-sheet
    (let ((wrapper (sheet-child top-sheet))))
    (let ((layout (frame-layout frame))))
    (let ((new-child (top-level-layout-child framem frame layout))))
    (setf (sheet-child wrapper) new-child)
    (relayout-parent new-child))))


;/ Geometry updating

(defmethod handle-move
    ((sheet <top-level-sheet>) (mirror <top-level-mirror>)
     (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (multiple-value-bind (old-x old-y) (sheet-position sheet))
  (unless (and (equal x old-x) (equal y old-y))
    (let ((frame (sheet-frame sheet))))
    (duim-debug-message "Sheet %= moved to %=, %= (from %=, %=)"
                       sheet x y old-x old-y)
    (set-sheet-position sheet x y))
  t)

(defmethod handle-gtk-configure-event
    ((sheet <top-level-sheet>) (widget <gtkwidget>)
     (event <gdkeventconfigure>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (let ((left (gdk-event-configure-x event))))
  (let ((top (gdk-event-configure-y event))))
  (let ((width (gdk-event-configure-width event))))
  (let ((height (gdk-event-configure-height event))))
  (let ((region (make-bounding-box left top (+ left width) (+ top height)))))
  (multiple-value-bind (old-width old-height) (box-size (sheet-region sheet)))
  (duim-debug-message "Resizing %= to %dx%d -- was %dx%d"
                     sheet width height old-width old-height)
  (distribute-event (port sheet)
                   (make <window-configuration-event>
                        :sheet sheet
                        :region region))
  t)))
