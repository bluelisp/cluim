;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Menus

(defclass <menu-bar>
    (<no-value-gadget-mixin>
     <gadget-bar-mixin>
     <basic-gadget>) () (declare (dylan-modifiers open abstract)))

;--- Maybe this should just be <sheet>, but it's often convenient
;--- to specify a frame
(defconstant <menu-owner> (false-or (type-union <sheet> <frame>)))

; A menu will have three kinds of children:
;  - one of the subclasses of <menu-button>
;  - one of the subclasses of <menu-box>
;  - other <menu>'s
(defclass <menu>
    (<no-value-gadget-mixin>
     <gadget-command-mixin>
     <gadget-bar-mixin>
     <mnemonic-mixin>
     <updatable-gadget-mixin>
     <labelled-gadget-mixin>
     <basic-gadget>) ((dylan-slot
  sealed slot menu-owner :: <menu-owner> = nil ,                ; for pop-up menus
    :init-keyword :owner)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((menu <menu>)
     &key (tear-off? nil) (help-menu? nil)
          (x-alignment :|left|) (y-alignment :|top|))
  (next-method)
  (let ((bits (logior (cond (tear-off? %tear_off_menu) (t 0))
                    (cond (help-menu? %help_menu) (t 0))))))
  ; <labelled-gadget-mixin> also does this, but we do it again
  ; here because the defaults are different for menus...
  (let ((xa (dylan-select x-alignment
             :|left| => %x_alignment_left
             :|right| => %x_alignment_right
             :|center| , :|centre| => %x_alignment_center))))
  (let ((ya (dylan-select y-alignment
             :|top| => %y_alignment_top
             :|bottom| => %y_alignment_bottom
             :|baseline| => %y_alignment_baseline
             :|center| , :|centre| => %y_alignment_center))))
  (setf (gadget-flags menu)
    (logior (logand (gadget-flags menu)
                     (lognot (logior %tear_off_menu %help_menu
                                   %x_alignment_mask %y_alignment_mask)))
              bits xa ya)))

(defmethod tear-off-menu?
    ((menu <menu>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (tear-off? <boolean>)))
  (equal (logand (gadget-flags menu) %tear_off_menu) %tear_off_menu))

(defmethod help-menu?
    ((menu <menu>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (help? <boolean>)))
  (equal (logand (gadget-flags menu) %help_menu) %help_menu))

(defmethod top-level-sheet
    ((menu <menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (sheet (false-or <sheet>))))
  (let ((owner (menu-owner menu))))
  (cond (owner
    (top-level-sheet owner))
  (t
    (next-method))))

(defmethod display
    ((sheet <menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (display (false-or <display>))))
  (cond ((menu-owner sheet)
    (display (menu-owner sheet)))
  (t
    (next-method))))

(defmethod gadget-selection-mode
    ((menu <menu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|none|)

(defgeneric note-menu-attached
    ((frame <abstract-frame>) (menu <menu>)) (declare (dylan-modifiers open))) (=>)

(defgeneric note-menu-detached
    ((frame <abstract-frame>) (menu <menu>)) (declare (dylan-modifiers open))) (=>)

; If this is a pop-up menu, ensure that it's mirrored before we map it.
; Then unmap it when we're done.
(defmethod sheet-mapped?-setter
    ((mapped? (eql t)) (menu <menu>)
     &key (do-repaint? t) (clear? do-repaint?))
 (declare (dylan-results (mapped? <boolean>)))
  (ignore do-repaint? clear?)
  (let ((owner (menu-owner menu))))
  (let ((top-sheet (and owner (top-level-sheet owner)))))
  (cond (top-sheet
    (block
      (unless (sheet-attached? menu)
        (funcall ;--- We should add this to the owner's top-level sheet,
        ;--- but <top-level-sheet> only allows a single child
        add-child (display top-sheet) menu)        (funcall ; ensure the menu is attached
        note-menu-attached (sheet-frame menu) menu))
      (next-method)
    (dylan-cleanup
      (setf (sheet-mapped? menu) nil)))
    mapped?)
  (t
    (next-method))))

(defmethod note-sheet-detached
    ((menu <menu>)) (declare (dylan-results))
  (next-method)
  (let ((owner (menu-owner menu))))
  (let ((top-sheet (and owner (top-level-sheet owner)))))
  (when top-sheet
    (note-menu-detached (sheet-frame top-sheet) menu)))

(defmethod note-menu-attached
    ((frame <frame>) (menu <menu>)) (declare (dylan-results))
  nil)

(defmethod note-menu-detached
    ((frame <frame>) (menu <menu>)) (declare (dylan-results))
  nil)

(defmethod display-menu
    ((menu <menu>)
     &key (x (false-or <integer>)) (y (false-or <integer>))) (declare (dylan-results))
  (let ((owner (menu-owner menu))))
  (assert owner
         "Cannot display a popup menu without an owner: %=" menu)
  (cond ((and x y)
    (set-sheet-position menu x y))
  (t
    (let ((_port (port owner))))
    (let ((pointer (port-pointer _port))))
    ;--- It would be much simpler if the owner was always a sheet
    (let ((sheet (dylan-select owner by instance?
          <frame> => (top-level-sheet owner)
          <sheet> => owner))))
    (when sheet
      (multiple-value-bind (x y) (pointer-position pointer :sheet sheet))
      (set-sheet-position menu x y))))
  (setf (sheet-mapped? menu) t))


;/ Menu boxes

(defclass <menu-box>
    (<gadget-box>
     <basic-gadget>) () (declare (dylan-modifiers open abstract)))

(defun menu-box-selection-mode-class
    ((selection-mode <selection-mode>)) (declare (dylan-results (class <class>)))
  (dylan-select selection-mode
    :|none| => <push-menu-box>
    :|single| => <radio-menu-box>
    :|multiple| => <check-menu-box>))

(defmethod make
    ((class (eql <menu-box>)) &rest initargs
     &key (selection-mode <selection-mode> :|none|) &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (menu-box <menu-box>)))
  (apply make (menu-box-selection-mode-class selection-mode) initargs))


(defclass <push-menu-box>
    (<action-gadget-mixin>
     <menu-box>
     <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((menu <push-menu-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|none|)


(defclass <radio-menu-box>
    (<gadget-selection-mixin> <menu-box>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((menu <radio-menu-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|single|)


(defclass <check-menu-box>
    (<gadget-selection-mixin> <menu-box>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((menu <check-menu-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|multiple|)


;/ Menu buttons

(defclass <menu-button>
    (<updatable-gadget-mixin>
     <button>) () (declare (dylan-modifiers open abstract)))


(defclass <push-menu-button>
    (<menu-button> <default-gadget-mixin> <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((button <push-menu-button>) &key) (declare (dylan-results))
  (next-method)
  (when (and (gadget-command button) (not (gadget-activate-callback button)))
    (setf (gadget-activate-callback button) (callback-for-command (gadget-command button)))))

(defmethod gadget-selection-mode
    ((button <push-menu-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|none|)


(defclass <radio-menu-button>
    (<menu-button> <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((button <radio-menu-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|single|)

; Because we don't have <action-gadget-mixin> in radio menu buttons
(defmethod activate-gadget
    ((gadget <radio-menu-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))


(defclass <check-menu-button>
    (<menu-button> <basic-value-gadget>) () (declare (dylan-modifiers open abstract)))

(defmethod gadget-selection-mode
    ((button <check-menu-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection-mode <selection-mode>)))
  :|multiple|)

; Because we don't have <action-gadget-mixin> in check menu buttons
(defmethod activate-gadget
    ((gadget <check-menu-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))


(defun menu-button-selection-mode-class
    ((selection-mode <selection-mode>)) (declare (dylan-results (class <class>)))
  (dylan-select selection-mode
    :|none| => <push-menu-button>
    :|single| => <radio-menu-button>
    :|multiple| => <check-menu-button>))

(defmethod make
    ((class (eql <menu-button>)) &rest initargs
     &key (selection-mode <selection-mode> :|none|) &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (button <menu-button>)))
  (apply make (menu-button-selection-mode-class selection-mode) initargs))


;/ Popup menus

; Default implementation of menu chooser when handed a sequence of items.
; This is "sideways" because it is a forward reference from DUIM-Sheets.
(defmethod do-choose-from-menu
    ((framem <frame-manager>) (owner <sheet>) (items <sequence>)
     &rest keys
     &key (title nil) value
          (label-key collection-gadget-default-label-key)
          (value-key collection-gadget-default-value-key)
          width height foreground background text-style
          (multiple-sets? nil)
     &allow-other-keys) (declare (dylan-modifiers sideways))
 (declare (dylan-results value (success? <boolean>)))
  (dynamic-extent keys)
  (ignore value)
  (let ((menu (make-menu-from-items framem items
                           :label-key label-key
                           :value-key value-key
                           :width width
                           :height height
                           :foreground foreground
                           :background background
                           :text-style text-style
                           :title title
                           :owner owner
                           :multiple-sets? multiple-sets?))))
  (block
    (apply do-choose-from-menu framem owner menu keys)
  (dylan-cleanup
    (funcall ; We're done with it, so get rid of all back-end resources
    destroy-sheet menu))))

(defmethod make-menu-from-items
    ((framem <frame-manager>) (items <sequence>)
     &key owner (title "Menu")
          (label-key collection-gadget-default-label-key)
          (value-key collection-gadget-default-value-key)
          width height foreground background text-style (multiple-sets? nil))
 (declare (dylan-results (menu <menu>)))
  (with-frame-manager framem
    (let ((menu-boxes (make <stretchy-vector>))) (declare (dylan-type menu-boxes <stretchy-object-vector>)))
    (local (local-method make-menu-box (items)
            (add! menu-boxes (make <menu-box>
                                  :items items
                                  :label-key label-key
                                  :value-key value-key
                                  :foreground foreground
                                  :background background
                                  :text-style text-style))))
    (cond (multiple-sets?
      (do make-menu-box items))
    (t
      (make-menu-box items)))
    (make <menu>
         :owner owner
         :label title
         :width width
         :height height
         :children menu-boxes
         :foreground foreground
         :background background
         :text-style text-style)))


;/ Menu creation macros

#|--- The problem with this is that we lose the variable 'menu'!
define macro menu
  { menu (?label:expression, #rest ?options:expression)
      ?entries:*
    end }
    => { make(<menu>, label: ?label, children: vector(?entries), ?options) }
end macro menu;

define macro menu-box
  { menu-box (?label:expression, #rest ?options:expression)
      ?entries:*
    end }
    => { make(<menu-box>, label: ?label, children: vector(?entries), ?options) }
 entries:
  { } => { }
  { item ?label:expression => ?callback:expression; ... }
    => { make(<menu-button>, label: ?label, activate-callback: ?callback), ... }
end macro menu-box;
|#
