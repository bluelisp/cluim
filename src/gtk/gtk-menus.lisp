;;; Module:       gtk-duim
;;; Synopsis:     GTK menus implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK menu mirrors

(defclass <menu-button-mirror> (<gadget-mirror>) () (declare (dylan-modifiers sealed)))

(defclass <menu-mirror> (<gadget-mirror>) ((dylan-slot
  sealed slot %created? :: <boolean> = nil) (dylan-slot
  sealed slot mirror-selection-owner :: false-or (<menu>) = nil ,
    :init-keyword :selection-owner) (dylan-slot
  sealed slot %used-mnemonics :: <stretchy-object-vector> = make (<stretchy-vector>))) (declare (dylan-modifiers sealed)))

(defmethod set-mirror-parent
    ((child <menu-button-mirror>) (parent <menu-mirror>))
 (declare (dylan-results))
  (duim-debug-message "Adding %= to menu %="
                (gadget-label (mirror-sheet child))
                (gadget-label (mirror-sheet parent)))
  (with-gdk-lock
    (gtk-menu-shell-append (gtk-menu-item-get-submenu (mirror-widget parent))
                          (mirror-widget child))))

(defmethod set-mirror-parent
    ((child <menu-button-mirror>) (parent <popup-menu-mirror>))
 (declare (dylan-results))
  (duim-debug-message "Adding %= to popup menu %="
                (gadget-label (mirror-sheet child))
                (gadget-label (mirror-sheet parent)))
  (with-gdk-lock
    (gtk-menu-shell-append (mirror-widget parent)
                          (mirror-widget child))))

(defmethod set-mirror-parent
    ((child <menu-mirror>) (parent <menu-mirror>))
 (declare (dylan-results))
  (with-gdk-lock
    (let ((widget (mirror-widget child))))
    (let ((menu (gtk-menu-new))))
    (duim-debug-message "Creating submenu for %s"
                       (gadget-label (mirror-sheet child)))
    (gtk-menu-item-set-submenu widget menu)
    (gtk-menu-shell-append (gtk-menu-item-get-submenu (mirror-widget parent)) widget)))

(defmethod set-mirror-parent
    ((child <menu-mirror>) (parent <gadget-mirror>))
 (declare (dylan-results))
  (cond ((instance? (mirror-sheet parent) <menu-bar>)
    (let ((widget (mirror-widget child))))
    (with-gdk-lock
      (cond ((equal (gadget-label (mirror-sheet child)) "Help")
        (gtk-menu-item-set-right-justified widget t)))
      (let ((menu (gtk-menu-new))))
      (duim-debug-message "Creating submenu for menu bar")
      (gtk-menu-item-set-submenu widget menu)
      (gtk-menu-shell-append (mirror-widget parent)
                            widget)))
  (t
    (next-method))))

(defmethod destroy-mirror
    ((_port <gtk-port>) (menu <menu>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "destroy-mirror for <menu>"))

(defmethod note-mirror-destroyed
    ((menu <menu>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-mirror-destroyed for menu"))


(defclass <popup-menu-mirror> (<menu-mirror>) ((dylan-slot
  sealed slot mirror-selected-gadget :: false-or (<gadget>) = nil)) (declare (dylan-modifiers sealed)))


;/ Mnemonic handling
(define-table $mnemonic-table :: (equal <object-table>
  (dylan-brace (=> ; This is the set defined by WIG, Appendix B, Table B.5, page 441
      :|About| "_About")
      (=> :|Always on Top| "Always on _Top")
      (=> :|Apply| "_Apply")
      (=> :|Back| "_Back")
      (=> :|< Back| "< _Back")
      (=> :|Browse| "_Browse")
      (=> :|Close| "_Close")
      (=> :|Copy| "_Copy")
      (=> :|Copy Here| "_Copy Here")
      (=> :|Create Shortcut| "Create _Shortcut")
      (=> :|Create Shortcut Here| "Create _Shortcut Here")
      (=> :|Cut| "Cu_t")
      (=> :|Delete| "_Delete")
      (=> :|Edit| "_Edit")
      (=> :|Exit| "E_xit")
      (=> :|Explore| "_Explore")
      (=> :|File| "_File")
      (=> :|Find| "_Find")
      (=> :|Help| "_Help")
      (=> :|Help Topics| "Help _Topics")
      (=> :|Hide| "_Hide")
      (=> :|Insert| "_Insert")
      (=> :|Insert Object| "Insert _Object")
      (=> :|Link Here| "_Link Here")
      (=> :|Maximize| "Ma_ximize")
      (=> :|Minimize| "Mi_nimize")
      (=> :|Move| "_Move")
      (=> :|Move Here| "_Move Here")
      (=> :|New| "_New")
      (=> :|Next| "_Next")
      (=> :|Next >| "_Next >")
      (=> :|No| "_No")
      (=> :|Open| "_Open")
      (=> :|Open With| "Open _With")
      (=> :|Paste| "_Paste")
      (=> :|Paste Link| "Paste _Link")
      (=> :|Paste Shortcut| "Paste _Shortcut")
      (=> :|Page Setup| "Page Set_up")
      (=> :|Paste Special| "Paste _Special")
      (=> :|Pause| "_Pause")
      (=> :|Play| "_Play")
      (=> :|Print| "_Print")
      (=> :|Print Here| "_Print Here")
      (=> :|Properties| "P_roperties")
      (=> :|Quick View| "_Quick View")
      (=> :|Redo| "_Redo")
      (=> :|Repeat| "_Repeat")
      (=> :|Restore| "_Restore")
      (=> :|Resume| "_Resume")
      (=> :|Retry| "_Retry")
      (=> :|Run| "_Run")
      (=> :|Save| "_Save")
      (=> :|Save As| "Save _As")
      (=> :|Select All| "Select _All")
      (=> :|Send To| "Se_nd To")
      (=> :|Show| "_Show")
      (=> :|Size| "_Size")
      (=> :|Split| "S_plit")
      (=> :|Stop| "_Stop")
      (=> :|Undo| "_Undo")
      (=> :|View| "_View")
      (=> :|What's This?| "_What's This?")
      (=> :|Window| "_Window")
      (=> :|Yes| "_Yes")

      (=> ; Some extras that seemed to be missing
      :|Find Next| "Find _Next")
      (=> :|Find Previous| "Find _Previous")
      (=> :|Forward| "_Forward")
      (=> :|Previous| "_Previous")
      (=> :|Replace| "R_eplace")
      (=> :|Replace All| "Replace _All")
      (=> :|Save All| "Save Al_l")
      (=> :|Status Bar| "Status _Bar")))

(defmethod compute-mnemonic-from-label
    ((gadget <gtk-gadget-mixin>) (label <string>)
     &key (remove-ampersand? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results label (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (multiple-value-bind (label mnemonic index) (next-method))
  (cond (mnemonic
    (values label mnemonic index))
  (t
    (compute-standard-gtk-mnemonic
      gadget label :remove-ampersand? remove-ampersand?))))

; Don't use mnemonics for push buttons
(defmethod compute-standard-gtk-mnemonic
    ((gadget <gtk-push-button>) (label <string>) &key (remove-ampersand? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results label (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (values label nil nil))

(defmethod compute-standard-gtk-mnemonic
    ((gadget <gadget>) (label <string>) &key (remove-ampersand? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results label (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (let ((length (size label))) (declare (dylan-type length <integer>)))
  (let ((dots "...")) (declare (dylan-type dots <byte-string>)))
  (let ((dots? (and (> length 3) (string-equal? label dots :start1 (- length 3))))))
  (let ((dotless-label (cond (dots? (copy-sequence label :end (- length 3)))
      (t label)))))
  (let ((new-label (element $mnemonic-table (as <symbol> dotless-label) :default nil))))
  (cond (new-label
    (when dots?
      (setf new-label (concatenate-as <string> new-label dots)))
    (compute-mnemonic-from-label
      gadget new-label :remove-ampersand? remove-ampersand?))
  (t
    (values label nil nil))))

(defun vowel?
    ((char <character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (vowel? <boolean>)))
  (member? (as-uppercase char) "AEIOU"))

(defun consonant?
    ((char <character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (consonant? <boolean>)))
  (member? (as-uppercase char) "BCDFGHJKLMNPQRSTVWXYZ"))

(defmethod compute-used-mnemonics
    ((gadget <gtk-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-mirror gadget))))
  (let ((used-mnemonics (%used-mnemonics mirror))))
  (setf (size used-mnemonics) 0)
  (local (local-method maybe-add-mnemonic
            ((mnemonic (false-or <character>)))
          (cond (mnemonic
            (add! used-mnemonics
                 (as-uppercase (gesture-character mnemonic)))))))
  (loop for child in sheet-children (gadget) do
    (dylan-select child by instance?
      <menu> , <menu-button> =>
        (multiple-value-bind (label mnemonic index) (compute-mnemonic-from-label child (defaulted-gadget-label child)))
        (ignore label index)
        (maybe-add-mnemonic mnemonic)
      <menu-box> =>
        (loop for sub-child in sheet-children (child) do
          (dylan-select sub-child by instance?
            <menu> , <menu-button> =>
              (multiple-value-bind (label mnemonic index) (compute-mnemonic-from-label
                    sub-child (defaulted-gadget-label sub-child)))
              (ignore label index)
              (maybe-add-mnemonic mnemonic)
            <menu-box> =>
              (error "Found menu-box %= as child of menu-box %="
                    sub-child child))))))

; Mnemonics are allocated on GTK in the following order:
;   - first letter (or digit -- our own rule)
;   - any consonant
;   - any vowel
;   - any digit (our own rule)
; Note that all of the standard mnemonics and any user chosen ones
; have already been removed from consideration by 'compute-used-mnemonics'.
(defmethod allocate-unique-mnemonic
    ((gadget <gtk-gadget-mixin>) (string <string>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (char (false-or <character>))))
  (assert (not (empty? string))
         "Menu label for %= must have contents" gadget)
  (let ((mirror (sheet-mirror gadget))))
  (let ((used-mnemonics (%used-mnemonics mirror))))
  (block return
    (local (local-method maybe-return-char (char)
            (let ((uppercase-char (as-uppercase char))))
            (unless (member? uppercase-char used-mnemonics)
              (add! used-mnemonics uppercase-char)
              (return uppercase-char))))
    (cond ((> (size string) 0)
      (let ((first-char (aref string 0))))
      (when (or (or (consonant? first-char)
            (vowel? first-char))
            (digit-char? first-char))
        (maybe-return-char (aref string 0)))
      (loop for char in string do
        (when (consonant? char)
          (maybe-return-char char)))
      (loop for char in string do
        (when (vowel? char)
          (maybe-return-char char)))
      (loop for char in string do
        (when (digit-char? char)
          (maybe-return-char char)))))))


;/ Menu bars

(defclass <gtk-menu-bar>
    (<gtk-gadget-mixin>
     <menu-bar>
     <multiple-child-composite-pane>) ((dylan-slot
  keyword :gtk-fixed-height? = t)) (declare (dylan-modifiers sealed)))

(defmethod %gtk-fixed-width?
    ((gadget <gtk-menu-bar>))
 (declare (dylan-results (fixed? <boolean>)))
  nil)

(defmethod %gtk-fixed-height?
    ((gadget <gtk-menu-bar>))
 (declare (dylan-results (fixed? <boolean>)))
  t)


(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <menu-bar>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-menu-bar> nil))

(defmethod make-gtk-mirror
    ((gadget <gtk-menu-bar>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <gadget-mirror>)))
  (let ((widget (with-gdk-lock (gtk-menu-bar-new)))))
  (make <gadget-mirror>
       :widget widget
       :sheet gadget))

(defmethod make-gtk-menu-bar-contents
    ((menu-bar <gtk-menu-bar>) (mirror <gadget-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((_port (port menu-bar))))
  (compute-used-mnemonics menu-bar)
  (do (lambda (menu)
       (setf (%port menu) _port)                (funcall ;--- normally done in 'graft-sheet'
       make-mirror _port menu))
     (sheet-children menu-bar))
  (setf (%created? mirror) t))

(defmethod refresh-menu-bar
    ((menu-bar <gtk-menu-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror menu-bar))))
  (cond (mirror
    (ignoring "refresh-menu-bar"))))


;/ Menu buttons

(defclass <gtk-menu-button-mixin>
    (<gtk-gadget-mixin>
     <value-gadget>) () (declare (dylan-modifiers abstract)))

(defmethod make-gtk-mirror
    ((gadget <gtk-menu-button-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <menu-button-mirror>)))
  (let ((selection-mode (gadget-selection-mode gadget))))
  (let ((radio-button? (eq selection-mode :|single|))))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (cond (image
    (ignoring "menu button with image")))
  (unless mnemonic
    (setf mnemonic (allocate-unique-mnemonic gadget text)))
  (setf text (replace-substrings text "&" "_"))
  (let ((widget (cond (radio-button?
                 (let ((first-mirror (any? sheet-direct-mirror
                                        (gadget-box-buttons (button-gadget-box gadget))))))
                 (let ((group (cond (first-mirror
                               (gtk-radio-menu-item-get-group (mirror-widget first-mirror)))
                             (t
                               (null-pointer <gslist>))))))
                 (gtk-radio-menu-item-new-with-mnemonic group text))
               (t
                 (gtk-menu-item-new-with-mnemonic text))))))
  (make <menu-button-mirror>
       :widget widget
       :sheet gadget))

(defmethod install-event-handlers
    ((sheet <gtk-menu-button-mixin>) (mirror <gadget-mirror>)) (declare (dylan-results))
  (next-method)
  (duim-g-signal-connect sheet :|activate| (values &rest args) (handle-button-gadget-click sheet)))

(defmethod update-mirror-attributes
    ((gadget <gtk-menu-button-mixin>) (mirror <menu-button-mirror>)) (declare (dylan-results))
  (next-method)
  (let ((widget (mirror-widget mirror)))))

(defmethod note-gadget-label-changed
    ((gadget <gtk-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (ignoring "note-gadget-label-changed for menu button"))


;/ Menu handling

(defclass <gtk-menu>
    (<gtk-gadget-mixin>
     <menu>
     <multiple-child-composite-pane>) ((dylan-slot
  sealed slot menu-record-selection? = nil)) (declare (dylan-modifiers sealed)))

(defclass <gtk-popup-menu> (<gtk-menu>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <menu>)) &key owner) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (cond (owner
    (values <gtk-popup-menu> nil))
  (t
    (values <gtk-menu> nil))))

(defmethod make-gtk-mirror
  ((gadget <gtk-popup-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror <menu-mirror>)))
  (let ((widget (with-gdk-lock (gtk-menu-new)))))
  (let ((selection-owner (and (menu-record-selection? gadget) gadget))))
  (make <popup-menu-mirror>
       :widget widget
       :sheet gadget
       :selection-owner selection-owner))

(defmethod make-gtk-mirror
    ((gadget <gtk-menu>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <menu-mirror>)))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (cond (image
    (ignoring "menu with image")))
  (setf text (replace-substrings text "&" "_"))
  (let ((widget (with-gdk-lock (gtk-menu-item-new-with-mnemonic text)))))
  (make <menu-mirror>
       :widget widget
       :sheet gadget))

(defmethod map-mirror
    ((_port <gtk-port>) (menu <gtk-popup-menu>)
     (mirror <popup-menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-gdk-lock (popup-gtk-menu (mirror-widget mirror) 3)))

(defmethod sheet-mapped?-setter
    ((mapped? (eql nil)) (menu <gtk-popup-menu>)
     &key (do-repaint? t) (clear? do-repaint?))
 (declare (dylan-results (mapped? <boolean>)))
  nil)

(defmethod set-mirror-parent
    ((menu <popup-menu-mirror>) (widget <gtk-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;what are we supposed to do here?
  ;nothing works just great!
)

#|---*** Should be called just before a menu pops up
define method handle-menu-update
    (menu :: <gtk-menu>) => ()
  local method update-child-menu-boxes
            (gadget :: <gadget>) => ()
          execute-update-callback
            (gadget, gadget-client(gadget), gadget-id(gadget));
          for (child in sheet-children(gadget))
            if (instance?(child, <menu-box>))
              update-child-menu-boxes(child)
            end
          end
        end method update-child-menu-boxes;
  update-child-menu-boxes(menu);
  ensure-menus-mirrored(menu)
end method handle-menu-update;

define sealed method ensure-menus-mirrored
    (gadget :: <gadget>) => ()
  let mirrored?
    = begin
        if (instance?(gadget, <gtk-menu>))
          let mirror = sheet-direct-mirror(gadget);
          if (mirror & ~mirror.%created?)
            make-gtk-menu-contents(gadget, mirror);
            #t
          end
        end
      end;
  unless (mirrored?)
    do(ensure-menus-mirrored, sheet-children(gadget))
  end
end method ensure-menus-mirrored;
|#


/// Menu handling

(defmethod make-gtk-menu-contents
    ((menu <menu>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((_port (port menu))))
  (let ((widget (mirror-widget mirror))))
  (let ((need-separator? nil)))
  (let ((seen-item? nil)))
  (local
    (local-method add-separator () (declare (dylan-results))
      (let ((separator (gtk-separator-menu-item-new))))
      (duim-debug-message "Creating separator for menu %="
                         (gadget-label menu))
      (gtk-menu-shell-append widget separator)
      (setf need-separator? nil)
      (setf seen-item? nil))

    (local-method add-menu-children
        ((gadget <gadget>)) (declare (dylan-results))
      (loop for child in sheet-children (gadget) do
        (dylan-select child by instance?
          <menu> =>
            (setf (%port child) _port)        (funcall ;--- normally done in 'graft-sheet'
            make-mirror _port child)
            (setf seen-item? t)
          <menu-box> =>
            (cond (seen-item? (setf need-separator? t)))
            (add-menu-children child)
            (setf need-separator? t)
          <menu-button> =>
            (when need-separator? (add-separator))
            (make-mirror _port child)
            (setf seen-item? t)))
      (setf (%created? mirror) t)))
  (add-menu-children menu))

(defmethod remove-gtk-menu-contents
    ((gadget <gtk-gadget-mixin>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "remove-gtk-menu-contents"))

(defmethod refresh-menu ((menu <gtk-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror menu))))
  (cond (mirror
    (remove-gtk-menu-contents menu mirror)
    (setf (%created? mirror) nil))))

(defmethod note-child-added
    ((menu-bar <gtk-menu-bar>) (menu <gtk-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore menu)
  (next-method)
  (refresh-menu-bar menu-bar))

(defmethod note-child-added
    ((menu <gtk-menu>) (child <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore child)
  (next-method)
  (refresh-menu menu))

(defmethod note-child-added
    ((gadget <menu-box>) (child <gtk-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore child)
  (next-method)
  (let ((menu (find-ancestor-of-type gadget <menu>))))
  (and menu (refresh-menu menu)))

(defmethod note-child-removed
    ((menu-bar <gtk-menu-bar>) (menu <gtk-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore menu)
  (next-method)
  (refresh-menu-bar menu-bar))

(defmethod note-child-removed
    ((menu <gtk-menu>) (child <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore child)
  (next-method)
  (refresh-menu menu))

(defmethod note-child-removed
    ((gadget <menu-box>) (child <gtk-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore child)
  (next-method)
  (let ((menu (find-ancestor-of-type gadget <menu>))))
  (and menu (refresh-menu menu)))

; Record the activation if necessary for popup menus, rather than
; doing it.  This is to handle 'choose-from-menu'.
(defmethod handle-gadget-activation
    ((gadget <menu-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((mirror (sheet-mirror gadget))))
  (let ((selection-owner (and mirror (mirror-selection-owner mirror)))))
  (cond (selection-owner
    (let ((selection-mirror (sheet-direct-mirror selection-owner))))
    (setf (mirror-selected-gadget selection-mirror) gadget)
    t)
  (t
    (handle-button-gadget-click gadget))))

(defmethod note-gadget-value-changed
    ((gadget <gtk-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-gadget-value-changed for <menu-button>"))

(defmethod note-gadget-enabled
    (client (gadget <gtk-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-gadget-enabled for <menu-button>"))

(defmethod note-gadget-disabled
    (client (gadget <gtk-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-gadget-disabled for <menu-button>"))

(defmethod note-gadget-enabled
    (client (gadget <gtk-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-gadget-enabled for <menu>"))

(defmethod note-gadget-disabled
    (client (gadget <gtk-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignoring "note-gadget-disabled for <menu>"))


;/ The concrete menu button classes

(defclass <gtk-push-menu-button>
    (<gtk-menu-button-mixin>
     <push-menu-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <push-menu-button>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-push-menu-button> nil))

(defmethod gadget-default?-setter
    ((default? <boolean>) (gadget <gtk-push-menu-button>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (default? <boolean>)))
  (next-method)
  (ignoring "gadget-default?-setter for a menu button")
  default?)


(defclass <gtk-radio-menu-button>
    (<gtk-menu-button-mixin>
     <radio-menu-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <radio-menu-button>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-radio-menu-button> nil))

; Because we don't have <action-gadget-mixin> in radio menu buttons
(defmethod activate-gtk-gadget
    ((gadget <gtk-radio-menu-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (activated? <boolean>)))
  (activate-gadget gadget))

(defclass <gtk-check-menu-button>
    (<gtk-menu-button-mixin>
     <check-menu-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <gtk-frame-manager>) (class (eql <check-menu-button>)) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <gtk-check-menu-button> nil))


;/ Choose from menu

(defmethod do-choose-from-menu
    ((framem <gtk-frame-manager>) (owner <sheet>) (menu <menu>)
     &key title value label-key value-key
          width height foreground background text-style
          multiple-sets?
     &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results value (success? <boolean>)))
  (ignore title value label-key value-key
         width height foreground background text-style multiple-sets?)
  (setf (funcall ; record-selection? determines whether the events are distributed or
  ; just recorded so that we can pick them up afterwards.
  menu-record-selection? menu) t)
  (setf (menu-owner menu) owner)
  (setf (sheet-mapped? menu) t)
  (let ((mirror (sheet-mirror menu))))
  (let ((selected-button (mirror-selected-gadget mirror))))
  (values (and selected-button (button-gadget-value selected-button))
         (and selected-button t))))
