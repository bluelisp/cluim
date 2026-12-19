;;; Module:    win32-duim
;;; Synopsis:  Win32 menus implementation
;;; Author:    Andy Armstrong, Scott McKay, David Gray
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some magic Win32 constants

;---*** All of the following should be computed
(defconstant $menu-bar-border-width 8 (declare (dylan-type $menu-bar-border-width <integer>)))
(defconstant $menu-bar-label-spacing 14 (declare (dylan-type $menu-bar-label-spacing <integer>)))


;/ Win32 menus

(defclass <menu-mirror> (<win32-mirror>) ((dylan-slot
  sealed slot window-handle :: <hmenu> ,
     :required-init-keyword :handle) (dylan-slot
  sealed slot %created? :: <boolean> = nil) (dylan-slot
  sealed slot mirror-selection-owner :: false-or (<menu>) = nil ,
    :init-keyword :selection-owner) (dylan-slot
  sealed slot %used-mnemonics :: <stretchy-object-vector> = make (<stretchy-vector>))) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<menu-mirror>))
(define-domain initialize sealed <menu-mirror>)

(defmethod destroy-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hmenu>)))
  (unless (null-handle? handle)
    (check-result "DestroyMenu" (destroymenu handle)))
  (funcall ; We have to explicitly do this here, since menus don't receive
  ; WM_DESTROY events from Windows
  note-mirror-destroyed sheet mirror)
  (setf (sheet-direct-mirror sheet) nil))

(defmethod note-mirror-destroyed
    ((sheet <sheet>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hmenu>)))
  (setf (window-mirror handle) nil)
  (setf (window-handle mirror) $null-hmenu))


(defclass <popup-menu-mirror> (<menu-mirror>) ((dylan-slot
  sealed slot mirror-selected-gadget :: false-or (<gadget>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<popup-menu-mirror>))
(define-domain initialize sealed <popup-menu-mirror>)


;/ Mnemonic handling

(define-table $mnemonic-table :: (equal <object-table>
  (dylan-brace (=> ; This is the set defined by WIG, Appendix B, Table B.5, page 441
      :|About| "&About")
      (=> :|Always on Top| "Always on &Top")
      (=> :|Apply| "&Apply")
      (=> :|Back| "&Back")
      (=> :|< Back| "< &Back")
      (=> :|Browse| "&Browse")
      (=> :|Close| "&Close")
      (=> :|Copy| "&Copy")
      (=> :|Copy Here| "&Copy Here")
      (=> :|Create Shortcut| "Create &Shortcut")
      (=> :|Create Shortcut Here| "Create &Shortcut Here")
      (=> :|Cut| "Cu&t")
      (=> :|Delete| "&Delete")
      (=> :|Edit| "&Edit")
      (=> :|Exit| "E&xit")
      (=> :|Explore| "&Explore")
      (=> :|File| "&File")
      (=> :|Find| "&Find")
      (=> :|Help| "&Help")
      (=> :|Help Topics| "Help &Topics")
      (=> :|Hide| "&Hide")
      (=> :|Insert| "&Insert")
      (=> :|Insert Object| "Insert &Object")
      (=> :|Link Here| "&Link Here")
      (=> :|Maximize| "Ma&ximize")
      (=> :|Minimize| "Mi&nimize")
      (=> :|Move| "&Move")
      (=> :|Move Here| "&Move Here")
      (=> :|New| "&New")
      (=> :|Next| "&Next")
      (=> :|Next >| "&Next >")
      (=> :|No| "&No")
      (=> :|Open| "&Open")
      (=> :|Open With| "Open &With")
      (=> :|Paste| "&Paste")
      (=> :|Paste Link| "Paste &Link")
      (=> :|Paste Shortcut| "Paste &Shortcut")
      (=> :|Page Setup| "Page Set&up")
      (=> :|Paste Special| "Paste &Special")
      (=> :|Pause| "&Pause")
      (=> :|Play| "&Play")
      (=> :|Print| "&Print")
      (=> :|Print Here| "&Print Here")
      (=> :|Properties| "P&roperties")
      (=> :|Quick View| "&Quick View")
      (=> :|Redo| "&Redo")
      (=> :|Repeat| "&Repeat")
      (=> :|Restore| "&Restore")
      (=> :|Resume| "&Resume")
      (=> :|Retry| "&Retry")
      (=> :|Run| "&Run")
      (=> :|Save| "&Save")
      (=> :|Save As| "Save &As")
      (=> :|Select All| "Select &All")
      (=> :|Send To| "Se&nd To")
      (=> :|Show| "&Show")
      (=> :|Size| "&Size")
      (=> :|Split| "S&plit")
      (=> :|Stop| "&Stop")
      (=> :|Undo| "&Undo")
      (=> :|View| "&View")
      (=> :|What's This?| "&What's This?")
      (=> :|Window| "&Window")
      (=> :|Yes| "&Yes")

      (=> ; Some extras that seemed to be missing
      :|Find Next| "Find &Next")
      (=> :|Find Previous| "Find &Previous")
      (=> :|Forward| "&Forward")
      (=> :|Previous| "&Previous")
      (=> :|Replace| "R&eplace")
      (=> :|Replace All| "Replace &All")
      (=> :|Save All| "Save Al&l")
      (=> :|Status Bar| "Status &Bar")))

(defmethod compute-mnemonic-from-label
    ((gadget <win32-gadget-mixin>) (label <string>) &key (remove-ampersand? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results label (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (multiple-value-bind (label mnemonic index) (next-method))
  (cond (mnemonic
    (values label mnemonic index))
  (t
    (compute-standard-win32-mnemonic gadget label :remove-ampersand? remove-ampersand?))))

(defmethod compute-standard-win32-mnemonic
    ((gadget <gadget>) (label <string>) &key (remove-ampersand? nil)) (declare (dylan-modifiers sealed))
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
    (compute-mnemonic-from-label gadget new-label :remove-ampersand? remove-ampersand?))
  (t
    (values label nil nil))))

(defun vowel?
    ((char <character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (vowel? <boolean>)))
  (member? (as-uppercase char) "AEIOU"))

(defun consonant?
    ((char <character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (consonant? <boolean>)))
  (member? (as-uppercase char) "BCDFGHJKLMNPQRSTVWXYZ"))

(defmethod compute-used-mnemonics
    ((gadget <win32-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-mirror gadget))))
  (let ((used-mnemonics (%used-mnemonics mirror))))
  (setf (size used-mnemonics) 0)
  (loop for child in sheet-children (gadget) do
    (dylan-select child by instance?
      <menu> , <menu-button> =>
        (multiple-value-bind (label mnemonic index) (compute-mnemonic-from-label child (defaulted-gadget-label child)))
        (ignore label index)
        (and mnemonic (add! used-mnemonics (as-uppercase (gesture-character mnemonic))))
      <menu-box> =>
        (loop for sub-child in sheet-children (child) do
          (dylan-select sub-child by instance?
            <menu> , <menu-button> =>
              (multiple-value-bind (label mnemonic index) (compute-mnemonic-from-label sub-child (defaulted-gadget-label sub-child)))
              (ignore label index)
              (and mnemonic (add! used-mnemonics (as-uppercase (gesture-character mnemonic))))
            <menu-box> =>
              (error "Found menu-box %= as child of menu-box %="
                    sub-child child))))))

; Mnemonics are allocated on Windows in the following order,
; according to WIG pg.34:
;   - first letter (or digit -- our own rule)
;   - first character after a space (our own rule)
;   - any consonant
;   - any vowel
;   - any digit (our own rule)
; Note that all of the standard mnemonics and any user chosen ones
; have already been removed from consideration by 'compute-used-mnemonics'.
; Also note that we stop the processing at the first tab we find.
(defmethod allocate-unique-mnemonic
    ((gadget <gadget>) (string <string>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (assert (not (empty? string))
         "Menu label for %= must have contents" gadget)
  (let ((mirror (sheet-mirror gadget))))
  (let ((used-mnemonics (%used-mnemonics mirror))))
  (block return
    (local (local-method maybe-return-index ((index <integer>))
            (let ((char (as-uppercase (aref string index)))))
            (unless (member? char used-mnemonics)
              (add! used-mnemonics char)
              (return index))))
    (let ((string-size (size string))))
    (cond ((> string-size 0)
      (let ((_end (or (position string #\Tab) string-size))))
      (let ((first-char (aref string 0))))
      (when (or (or (consonant? first-char)
            (vowel? first-char))
            (digit-char? first-char))
        (maybe-return-index 0))
      (loop for i :: <integer> from 0 below _end - 1 do
        (let ((char (aref string i))))
        (and (eq char #\Space) (maybe-return-index (+ i 1))))
      (loop for i :: <integer> from 0 below _end do
        (let ((char (aref string i))))
        (and (consonant? char) (maybe-return-index i)))
      (loop for i :: <integer> from 0 below _end do
        (let ((char (aref string i))))
        (and (vowel? char) (maybe-return-index i)))
      (loop for i :: <integer> from 0 below _end do
        (let ((char (aref string i))))
        (and (digit-char? char) (maybe-return-index i)))))))


;/ Menu bars

;---*** What is the multiple-child-composite-pane for?
(defclass <win32-menu-bar>
    (<win32-gadget-mixin>
     <menu-bar>
     <multiple-child-composite-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <menu-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-menu-bar> nil))

(define-domain make sealed singleton (<win32-menu-bar>))
(define-domain initialize sealed <win32-menu-bar>)

;--- This still doesn't account for the fact that Windows menus
;--- can span multiple lines...
(defmethod do-compose-space
    ((sheet <win32-menu-bar>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (let ((width (compute-menu-bar-width sheet))))
  (let ((height (getsystemmetrics $sm-cymenu))))
  (make <space-requirement>
       :width width :height height
       :min-width width :min-height height
       :max-width $fill :max-height height))

; Sum up the widths of the menu bar labels, including inter-label spacing
;--- Is there a better way to do this?
(defmethod compute-menu-bar-width
    ((menu <win32-menu-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>)))
  (let ((_port (port menu))))
  (let ((text-style (get-default-text-style _port menu))))
  (let ((width 0)) (declare (dylan-type width <integer>)))
  (let ((n-items 0)) (declare (dylan-type n-items <integer>)))
  (loop for child in sheet-children (menu) do
    (dylan-select child by instance?
      <menu> , <menu-button> =>
        (let ((label (defaulted-gadget-label child))))
        (dylan-select label by instance?
          <string> =>
            (let ((ampersand (position label #\&))))
            (when (and ampersand (< ampersand (- (size label) 1)))
              (setf label (remove label #\& :count 1)))
            (inc! width (text-size _port label :text-style text-style))
          <image> =>
            (inc! width (image-width label)))
        (inc! n-items)
      <menu-box> =>
        nil))
  (+ (+ width (* $menu-bar-border-width 2)) (* $menu-bar-label-spacing (- n-items 1))))

(defclass <menu-bar-mirror> (<menu-mirror>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<menu-bar-mirror>))
(define-domain initialize sealed <menu-bar-mirror>)

(defmethod do-make-mirror
    ((_port <win32-port>) (menu-bar <win32-menu-bar>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <win32-mirror>)))
  (let ((parent (top-level-sheet menu-bar))))
  (let ((parent-handle (window-handle parent))))
  (let ((resource-id (sheet-resource-id menu-bar))))
  (cond (resource-id
    (let ((handle (getmenu parent-handle))))
    (make <menu-bar-mirror> :sheet menu-bar :handle handle))
  (t
    ; Note that we mirror the menus in the menu bar explicitly in order
    ; to have closer control of the order in which things are created
    (let ((handle (createmenu))) (declare (dylan-type handle <hmenu>)))
    (let ((mirror (make <menu-bar-mirror> :sheet menu-bar :handle handle))))
    (setf (sheet-direct-mirror menu-bar) mirror)
    (make-win32-menu-bar-contents menu-bar mirror)
    (setmenu parent-handle handle)
    mirror)))

(defmethod make-win32-menu-bar-contents
    ((menu-bar <win32-menu-bar>) (mirror <menu-bar-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((_port (port menu-bar))))
  (compute-used-mnemonics menu-bar)
  (do (lambda (menu)
       (setf (%port menu) _port)             (funcall ;--- normally done in 'graft-sheet'
       make-mirror _port menu))
     (sheet-children menu-bar))
  (setf (%created? mirror) t))

(defmethod refresh-menu-bar ((menu-bar <win32-menu-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror menu-bar))))
  (cond (mirror
    (remove-win32-menu-contents menu-bar mirror)
    (make-win32-menu-bar-contents menu-bar mirror)
    (drawmenubar mirror))))


;/ Menu buttons

; Menu buttons are unmirrored, but have to update themselves on their
; menu which will be mirrored.

(defclass <win32-menu-button-mixin>
    (<value-gadget>
     <sheet-with-resource-mixin>
     <standard-input-mixin>
     <sheet>) ((dylan-slot
  sealed slot %mirror-id :: false-or (<integer>) = nil)) (declare (dylan-modifiers abstract)))

(defmethod compute-mnemonic-from-label
    ((gadget <win32-menu-button-mixin>) (label <string>) &key (remove-ampersand? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results label (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (multiple-value-bind (label mnemonic index) (next-method))
  (cond (mnemonic
    (values label mnemonic index))
  (t
    (compute-standard-win32-mnemonic gadget label :remove-ampersand? remove-ampersand?))))

(defmethod compute-menu-button-label
    ((button <win32-menu-button-mixin>) &key (add-mnemonic? t))
 (declare (dylan-results (label <string>) (image (false-or <image>))))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label button))
  (let ((new-index (and (and add-mnemonic? (not mnemonic)) (allocate-unique-mnemonic button text)))))
  (let ((label (make-win32-mnemonic-label text mnemonic index new-index
                                :postfix (gadget-label-postfix button)))))
  (values label image))

(defmethod note-gadget-label-changed
    ((gadget <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (multiple-value-bind (handle id) (menu-item-handle-and-id gadget))
  (when handle
    (multiple-value-bind (label image) (compute-menu-button-label gadget :add-mnemonic? nil))
    (ignore image)      ;---*** we need to handle images at some point
    (with-stack-structure item-info :: <lpmenuiteminfo>
      (setf (cbsize-value item-info) (safe-size-of <menuiteminfo>))
      (setf (fmask-value item-info) (%logior $miim-type))
      (setf (dwtypedata-value item-info) label)
      (setmenuiteminfo handle id nil item-info))
    (unless (equal label $null-string) (destroy label))))


;/ Menu handling

(defclass <win32-menu>
    (<win32-gadget-mixin>
     <menu>
     <multiple-child-composite-pane>) ((dylan-slot
  sealed slot menu-record-selection? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <menu>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-menu> nil))

(define-domain make sealed singleton (<win32-menu>))
(define-domain initialize sealed <win32-menu>)

(defmethod do-make-mirror
    ((_port <win32-port>) (menu <win32-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror <menu-mirror>)))
  (ignore _port)
  (let ((owner (menu-owner menu))))
  (let ((owner (cond ((frame? owner) (top-level-sheet owner)) (t owner)))))
  (let ((handle (createpopupmenu))) (declare (dylan-type handle <hmenu>)))
  (let ((mirror (make-menu-mirror-for-owner owner menu handle))))
  (setf (sheet-direct-mirror menu) mirror)
  (make-win32-menu-contents menu mirror)
  mirror)

;--- Used by the OLE library, can we integrate it any better?
;--- Also doesn't have a selection-owner, does that matter?
(defmethod make-win32-menu
    ((menu <menu>) &key frame) (declare (dylan-modifiers sealed)) (declare (dylan-results (hmenu <hmenu>)))
  (setf (menu-owner menu) frame)
  (let ((handle (createpopupmenu))) (declare (dylan-type handle <hmenu>)))
  (let ((mirror (make <menu-mirror> :sheet menu :handle handle))))
  (setf (sheet-direct-mirror menu) mirror)
  (make-win32-menu-contents menu mirror)
  handle)

(defmethod make-menu-mirror-for-owner
    ((owner <sheet>) (menu <win32-menu>) (handle <hmenu>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <popup-menu-mirror>)))
  (let ((selection-owner (and (menu-record-selection? menu) menu))))
  (make <popup-menu-mirror>
       :selection-owner selection-owner
       :sheet menu
       :handle handle))

(defmethod make-menu-mirror-for-owner
    ((owner (eql nil)) (menu <win32-menu>) (handle <hmenu>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <menu-mirror>)))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label menu))
  (ignore image)        ;---*** we need to handle images at some point
  (let ((new-index (and (not mnemonic) (allocate-unique-mnemonic menu text)))))
  (let ((parent (sheet-device-parent menu))))
  (let ((label (make-win32-mnemonic-label text mnemonic index new-index))))
  (appendmenu (window-handle parent)
             (%logior $mf-popup $mf-string)
             (pointer-address handle)
             label)
  (unless (equal label $null-string) (destroy label))
  (let ((selection-owner (mirror-selection-owner (sheet-direct-mirror parent)))))
  (make <menu-mirror>
       :selection-owner selection-owner
       :sheet menu
       :handle handle))

;--- Windows lies about the type returned by TrackPopupMenu!
(define-c-function trackpopupmenu-cmd inline-only
  parameter hmenu :: <hmenu>
  parameter uflags :: <uint>
  parameter x :: <c-int>
  parameter y :: <c-int>
  parameter nreserved :: <c-int>
  parameter hwnd :: <hwnd>
  parameter prcrect ::  #| const |# <lprect>
  result value :: <c-int>
  :c-name "TrackPopupMenu" , :c-modifiers "__stdcall")

(defmethod map-mirror
    ((_port <win32-port>) (menu <win32-menu>)
     (mirror <popup-menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((owner (menu-owner menu))))
  (let ((owner (cond ((frame? owner) (top-level-sheet owner)) (t owner)))))
  (let ((handle (window-handle mirror))))
  (multiple-value-bind (owner-x owner-y) (sheet-screen-position _port owner))
  (multiple-value-bind (menu-x menu-y) (sheet-position menu))
  (update-menu menu :submenus? t)
  (let ((x-align (dylan-select gadget-x-alignment (menu)
                  :|left| => $tpm-leftalign
                  :|right| => $tpm-rightalign
                  :|center| => $tpm-centeralign))))
  (let ((y-align (dylan-select gadget-y-alignment (menu)
                  :|top| => $tpm-topalign
                  :|bottom| => $tpm-bottomalign
                  :|baseline| => $tpm-bottomalign
                  :|center| => $tpm-vcenteralign))))
  (let ((result (trackpopupmenu-cmd handle
                        (%logior x-align y-align
                                $tpm-rightbutton       ; allow both left and right buttons
                                $tpm-nonotify $tpm-returncmd)
                        (+ owner-x menu-x)
                        (+ owner-y menu-y)
                        0
                        (window-handle (sheet-mirror owner))
                        $null-rect))))
  (funcall ; Ensure pop-up menu messages get handled "soon" (see article Q135788)
  sendmessage handle $wm-null 0 0)
  (setf (mirror-selected-gadget mirror) nil)
  (unless (equal result 0)
    (block break
      (funcall ; Find the button the user clicked on, set the result for
      ; 'choose-from-menu' and then simulate the button click
      do-sheet-tree (lambda (button)
                      (when (and (instance? button <win32-menu-button-mixin>)
                            (equal (%mirror-id button) result))
                        (handle-gadget-activation button)
                        (break))) menu))))

#|
//--- Old asynchronous menu code
define sealed method map-mirror
    (_port :: <win32-port>, menu :: <win32-menu>,
     mirror :: <popup-menu-mirror>) => ()
  let owner  = menu-owner(menu);
  let owner  = if (frame?(owner)) top-level-sheet(owner) else owner end;
  let handle = window-handle(mirror);
  let (owner-x, owner-y) = sheet-screen-position(_port, owner);
  let (menu-x, menu-y)   = sheet-position(menu);
  check-result
    ("TrackPopupMenu",
     TrackPopupMenu(handle,
                    %logior($TPM-LEFTALIGN, $TPM-TOPALIGN, $TPM-LEFTBUTTON),
                    owner-x + menu-x,
                    owner-y + menu-y,
                    0,
                    window-handle(sheet-mirror(owner)),
                    $NULL-RECT));
  // Ensure pop-up menu messages get handled "soon" (see article Q135788)
  SendMessage(handle, $WM-NULL, 0, 0)
end method map-mirror;
|#

(defmethod handle-menu-update
    ((menu <win32-menu>)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror menu))))
  ; Popup menus are run inside an event handler, so the
  ; $WM-INITMENUPOPUP event isn't seen until the menu
  ; pops down again. So instead we update the menu before
  ; popping it up, and do nothing here.
  (unless (instance? mirror <popup-menu-mirror>)
    (update-menu menu :submenus? nil)))

;---*** Should this be on update-gadget?
(defmethod update-menu
    ((menu <win32-menu>) &key (submenus? t)) (declare (dylan-results))
  (local (local-method update-menus
            ((gadget <gadget>)) (declare (dylan-results))
          (execute-update-callback
            gadget (gadget-client gadget) (gadget-id gadget))
          (loop for child in sheet-children (gadget) do
            (cond ((or (instance? child <menu-box>)
                  (and submenus? (instance? child <menu>)))
              (update-menus child))))))
  (update-menus menu)
  (funcall ;--- Now make sure any new submenus are mirrored...
  ensure-menus-mirrored menu))

(defmethod ensure-menus-mirrored
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirrored? (progn
        (cond ((instance? gadget <win32-menu>)
          (let ((mirror (sheet-direct-mirror gadget))))
          (cond ((and mirror (not (%created? mirror)))
            (make-win32-menu-contents gadget mirror)
            t))))))))
  (unless mirrored?
    (do ensure-menus-mirrored (sheet-children gadget))))


;/ Menu handling

(defmethod make-win32-menu-contents
    ((menu <menu>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (compute-used-mnemonics menu)
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hmenu>)))
  (let ((_port (port menu))))
  (let ((need-separator? nil)))
  (let ((seen-item? nil)))
  (local (local-method add-separator () (declare (dylan-results))
          (appendmenu handle $mf-separator 0 "")
          (setf need-separator? nil)
          (setf seen-item? nil)))
  (local (local-method add-menu-children
            ((gadget <gadget>)) (declare (dylan-results))
          (loop for child in sheet-children (gadget) do
            (dylan-select child by instance?
              <menu> =>
                (setf (%port child) _port)   (funcall ;--- normally done in 'graft-sheet'
                make-mirror _port child)
                (setf seen-item? t)
              <menu-box> =>
                (cond (seen-item? (setf need-separator? t)))
                (add-menu-children child)
                (setf need-separator? t)
              <menu-button> =>
                (when need-separator? (add-separator))
                (add-menu-item menu handle child)
                (setf seen-item? t)))
          (setf (%created? mirror) t)))
  (add-menu-children menu)
  (setf (%created? mirror) t))

(defmethod remove-win32-menu-contents
    ((gadget <win32-gadget-mixin>) (mirror <menu-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (let ((count (getmenuitemcount handle))))
  (funcall ;--- Remove all mirrors, as we're going to rebuild them
  do-sheet-tree (lambda ((g <gadget>))
                  (cond ((and (not (equal g gadget)) (sheet-direct-mirror g))
                    (setf (sheet-direct-mirror g) nil))))
                gadget)
  ;--- Delete items backwards, so the positions don't change
  (loop for i :: <integer> from (count - 1) to 0 by -1 do
    (deletemenu handle i $mf-byposition)))

(defmethod refresh-menu ((menu <win32-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror menu))))
  (cond (mirror
    (remove-win32-menu-contents menu mirror)
    (setf (%created? mirror) nil))))

(defmethod add-menu-item
    ((menu <win32-menu>)
     (handle <hmenu>)
     (button <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((selection-mode (gadget-selection-mode button))))
  (let ((radio-button? (eq selection-mode :|single|))))
  (let ((id (ensure-gadget-id button))))
  (setf (%mirror-id button) id)
  (multiple-value-bind (label image) (compute-menu-button-label button))
  (ignore image)        ;---*** we need to handle images at some point
  (with-stack-structure item-info :: <lpmenuiteminfo>
    (setf (cbsize-value item-info) (safe-size-of <menuiteminfo>))
    (setf (wid-value item-info) id)
    (setf (fmask-value item-info)
      (%logior $miim-id $miim-type $miim-state $miim-data))
    (setf (ftype-value item-info)
      (%logior $mft-string (cond (radio-button? $mft-radiocheck) (t 0))))
    (setf (fstate-value item-info) (menu-button-item-state button))
    (setf (dwtypedata-value item-info) label)
    (insertmenuitem handle id nil item-info))
  (unless (equal label $null-string) (destroy label)))

(defmethod menu-button-item-state
    ((button <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (state <unsigned-int>)))
  (let ((selection-mode (gadget-selection-mode button))))
  (let ((push-button? (eq selection-mode :|none|))))
  (let ((enabled? (gadget-enabled? button))))
  (let ((selected? (and (not push-button?) (gadget-value button)))))
  (let ((default? (and push-button? (gadget-default? button)))))
  (%logior (cond (default? $mfs-default) (t 0))
          (cond (enabled? $mfs-enabled) (t $mfs-disabled))
          (cond (selected? $mfs-checked) (t 0))))

(defmethod note-child-added
    ((menu-bar <win32-menu-bar>) (menu <win32-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore menu)
  (next-method)
  (refresh-menu-bar menu-bar))

(defmethod note-child-added
    ((menu <win32-menu>) (child <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore child)
  (next-method)
  (refresh-menu menu))

(defmethod note-child-added
    ((gadget <menu-box>) (child <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore child)
  (next-method)
  (let ((menu (find-ancestor-of-type gadget <menu>))))
  (and menu (refresh-menu menu)))

(defmethod note-child-removed
    ((menu-bar <win32-menu-bar>) (menu <win32-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore menu)
  (next-method)
  (refresh-menu-bar menu-bar))

(defmethod note-child-removed
    ((menu <win32-menu>) (child <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore child)
  (next-method)
  (refresh-menu menu))

(defmethod note-child-removed
    ((gadget <menu-box>) (child <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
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

;--- This code is getting tricky... maybe we should cache the
;--- item position in the button itself?
(defmethod menu-button-position
    ((menu <menu>) (button <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <integer>)))
  (let ((position 0)))
  (let ((need-separator? nil)))
  (let ((seen-item? nil)))
  (local (local-method add-separator-position ()
          (setf position (+ position 1))
          (setf need-separator? nil)
          (setf seen-item? nil)))
  (block return
    (loop for child in sheet-children (menu) do
      (when need-separator? (add-separator-position))
      (dylan-select child by instance?
        <menu-button> =>
          (when (equal child button)
            (return position))
        <menu-box> =>
          (when seen-item? (add-separator-position))
          (loop for subchild in sheet-children (child) do
            (when (equal subchild button)
              (return position))
            (setf position (+ position 1))
            (setf need-separator? t))
        <menu> =>
          nil)
      (setf seen-item? t)
      (setf position (+ position 1)))
    (error "Cannot find menu button position for %=" button)))

(defmethod menu-item-handle-and-position
    ((gadget <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle (false-or <hmenu>)) (position (false-or <integer>))))
  (let ((menu (find-ancestor-of-type gadget <menu>))))
  (let ((handle (and menu (window-handle menu)))))
  (cond (handle
    (values handle (menu-button-position menu gadget)))
  (t
    (values nil nil))))

(defmethod menu-item-handle-and-position
    ((menu <win32-menu>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle (false-or <hmenu>)) (position (false-or <integer>))))
  (let ((handle (window-handle menu))))
  (let ((parent (and handle (find-ancestor-of-type menu (type-union <menu> <menu-bar>))))))
  (let ((parent-handle (and parent (window-handle parent)))))
  ; The parent (or its handle) can be #f if the menu is parented on the display
  (cond ((and handle parent-handle)
    (let ((count (getmenuitemcount parent-handle))))
    (let ((position (block return
          (loop for i :: <integer> from 0 below count do
            (let ((submenu (getsubmenu parent-handle i))))
            (cond ((equal submenu handle) (return i))))
          (error "Failed to find menu position for %= in %="
                (or (gadget-label menu) menu)
                (or (and (instance? parent <menu>) (gadget-label parent)) parent))))))
    (values handle position))
  (t
    (values nil nil))))

(defmethod menu-item-handle-and-id
    ((gadget <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle (false-or <hmenu>)) (id (false-or <integer>))))
  (let ((menu (find-ancestor-of-type gadget <menu>))))
  (let ((handle (and menu (window-handle menu)))))
  (let ((mirror-id (%mirror-id gadget))))
  (cond ((and handle mirror-id)
    (values handle mirror-id))
  (t
    (values nil nil))))

(defmethod note-gadget-value-changed
    ((gadget <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (handle id) (menu-item-handle-and-id gadget))
  (when handle
    (checkmenuitem handle id
                  (%logior $mf-bycommand
                          (cond ((gadget-value gadget) $mf-checked) (t $mf-unchecked))))))

(defmethod note-gadget-enabled
    (client (gadget <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (multiple-value-bind (handle id) (menu-item-handle-and-id gadget))
  (when handle
    (enablemenuitem handle id (%logior $mf-bycommand $mf-enabled))))

(defmethod note-gadget-disabled
    (client (gadget <win32-menu-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (multiple-value-bind (handle id) (menu-item-handle-and-id gadget))
  (when handle
    (enablemenuitem handle id (%logior $mf-bycommand $mf-grayed))))

(defmethod note-gadget-enabled
    (client (gadget <win32-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (multiple-value-bind (handle position) (menu-item-handle-and-position gadget))
  (when handle
    (enablemenuitem handle position (%logior $mf-byposition $mf-enabled))))

(defmethod note-gadget-disabled
    (client (gadget <win32-menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (multiple-value-bind (handle position) (menu-item-handle-and-position gadget))
  (when handle
    (enablemenuitem handle position (%logior $mf-byposition $mf-grayed))))


;/ The concrete menu button classes
(defclass <win32-push-menu-button>
    (<win32-menu-button-mixin>
     <push-menu-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <push-menu-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-push-menu-button> nil))

(define-domain make sealed singleton (<win32-push-menu-button>))
(define-domain initialize sealed <win32-push-menu-button>)

(defmethod gadget-default?-setter
    ((default? <boolean>) (gadget <win32-push-menu-button>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (default? <boolean>)))
  (next-method)
  (multiple-value-bind (handle id) (menu-item-handle-and-id gadget))
  (when handle
    (let ((state (menu-button-item-state gadget))))
    (with-stack-structure item-info :: <lpmenuiteminfo>
      (setf (cbsize-value item-info) (safe-size-of <menuiteminfo>))
      (setf (fmask-value item-info) (%logior $miim-state))
      (setf (fstate-value item-info) state)
      (setmenuiteminfo handle id nil item-info)))
  default?)


(defclass <win32-radio-menu-button>
    (<win32-menu-button-mixin>
     <radio-menu-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <radio-menu-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-radio-menu-button> nil))

(define-domain make sealed singleton (<win32-radio-menu-button>))
(define-domain initialize sealed <win32-radio-menu-button>)


(defclass <win32-check-menu-button>
    (<win32-menu-button-mixin>
     <check-menu-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <check-menu-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-check-menu-button> nil))

(define-domain make sealed singleton (<win32-check-menu-button>))
(define-domain initialize sealed <win32-check-menu-button>)


;/ Choose from menu

(defmethod do-choose-from-menu
    ((framem <win32-frame-manager>) (owner <sheet>) (menu <menu>)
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
