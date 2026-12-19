;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(menu-bar menu menu-owner tear-off-menu-p help-menu-p top-level-sheet
          menu-x-alignment menu-y-alignment note-menu-attached note-menu-detached
          menu-box make-menu-box push-menu-box radio-menu-box check-menu-box
          menu-button make-menu-button push-menu-button radio-menu-button check-menu-button
          gadget-selection-mode gadget-value menu-separator menu-button-command
          menu-button-accelerator make-menu-bar show-message-dialog display-menu
          make-menu-from-items do-choose-from-menu))

;/ Menus

(defclass menu-group (multiple-child-mixin gadget) ())

(defclass menu-bar (menu-group) ()
  (:default-initargs :height 32 :max-width +fill+))

;--- Maybe this should just be <sheet>, but it's often convenient
;--- to specify a frame
(deftype menu-owner () '(or null sheet simple-frame))

; A menu will have three kinds of children:
;  - one of the subclasses of <menu-button>
;  - one of the subclasses of <menu-box>
;  - other <menu>'s
(defclass menu
    (gadget-command-mixin mnemonic-mixin updatable-gadget-mixin menu-group)
  ((owner :initarg :owner :initform nil :accessor menu-owner)  ; for pop-up menus
   (tear-off :initarg :tear-off :initform nil :reader tear-off-menu-p)
   (help-menu :initarg :help-menu :initform nil :reader help-menu-p)
   (x-alignment :initarg :x-alignment :initform :left :reader menu-x-alignment)
   (y-alignment :initarg :y-alignment :initform :top :reader menu-y-alignment)))

(defmethod (setf menu-owner) :before (owner (menu menu))
  (check-type owner menu-owner)
  (loop for parent = owner then (menu-owner parent) while (typep parent 'menu)
        when (eq parent menu) do (error "Circular menu ownership.")))

(defmethod initialize-instance :after
    ((menu menu) &key)
  (check-type (menu-owner menu) menu-owner)
  ; <labelled-gadget-mixin> also does this, but we do it again
  ; here because the defaults are different for menus...
  (with-slots (x-alignment y-alignment) menu
    (check-type x-alignment (member :left :right :center :centre))
    (check-type y-alignment (member :top :bottom :baseline :center :centre))
    (when (eq x-alignment :centre) (setf x-alignment :center))
    (when (eq y-alignment :centre) (setf y-alignment :center))))

;; SIMPLE-FRAME's TOP-LEVEL-SHEET method is defined with the frame protocol.

(defmethod top-level-sheet
    ((menu menu))
  (let ((owner (menu-owner menu)))
    (if owner (top-level-sheet owner) (call-next-method))))

(defmethod display ((sheet menu))
  (if (menu-owner sheet)
      (display (menu-owner sheet))
      (call-next-method)))

; If this is a pop-up menu, ensure that it's mirrored before we map it.
; Then unmap it when we're done.
(defmethod (setf sheet-mapped-p)
    ((mapped-p (eql t)) (menu menu) &key (do-repaint t) (clear do-repaint))
  (declare (ignore clear))
  (let* ((owner (menu-owner menu))
         (top-sheet (and owner (top-level-sheet owner))))
    (if top-sheet
        (unwind-protect
             (progn
               (unless (sheet-attached-p menu)
                 ;--- We should add this to the owner's top-level sheet,
                 ;--- but <top-level-sheet> only allows a single child
                 (add-child (display top-sheet) menu)        ; ensure the menu is attached
                 (let ((frame (or (sheet-frame menu) (sheet-frame top-sheet))))
                   (when frame (note-menu-attached frame menu))))
               (call-next-method))
          (setf (sheet-mapped-p menu) nil))
        (call-next-method))))

(defmethod note-sheet-detached ((menu menu))
  (call-next-method)
  (let* ((owner (menu-owner menu))
         (top-sheet (and owner (top-level-sheet owner))))
    (when top-sheet
      (let ((frame (sheet-frame top-sheet)))
        (when frame (note-menu-detached frame menu))))))

(defgeneric display-menu (menu &key x y))
(defgeneric port-display-menu (port menu owner x y))
(defmethod port-display-menu (port menu owner x y)
  (declare (ignore port menu owner x y))
  nil)

(defmethod display-menu ((menu menu) &key x y)
  (let ((owner (menu-owner menu)))
    (assert owner () "Cannot display a popup menu without an owner: ~S" menu)
    (let* ((frame (if (typep owner 'frame) owner (sheet-frame owner)))
           (port (or (port owner) (and frame (frame-port frame)))))
      (when (port-display-menu port menu owner x y)
        (return-from display-menu t)))
    (if (and x y)
        (set-sheet-position menu x y)
        (let* ((port (port owner))
               (pointer (and port (port-pointer port)))
               ;--- It would be much simpler if the owner was always a sheet
               (sheet (typecase owner
                        (frame (top-level-sheet owner))
                        (sheet owner))))
          (when (and pointer sheet)
            (multiple-value-bind (x y) (pointer-position pointer :sheet sheet)
              (set-sheet-position menu x y)))))
    (setf (sheet-mapped-p menu) t)))
(defmethod gadget-selection-mode
    ((menu menu))
  :none)

(defgeneric note-menu-attached (frame menu))
(defgeneric note-menu-detached (frame menu))

(defmethod note-menu-attached
    ((frame simple-frame) (menu menu))
  (unless (find menu (frame-owned-menus frame))
    (vector-push-extend menu (frame-owned-menus frame))))

(defmethod note-menu-detached
    ((frame simple-frame) (menu menu))
  (let* ((menus (frame-owned-menus frame))
         (i (position menu menus :from-end t)))
    (when i
      (replace menus menus :start1 i :start2 (1+ i))
      (vector-pop menus))))


;/ Menu boxes

(defclass menu-box (collection-gadget-mixin gadget-command-mixin menu-group) ())

(defmethod initialize-instance :after ((box menu-box) &key)
  ; The portable collection protocol supplies item labels, values and selection.
  (when (and (plusp (length (gadget-items box)))
             (zerop (length (sheet-children box))))
    (setf (sheet-children box)
          (map 'list
               (lambda (item)
                 (make-menu-button :selection-mode (gadget-selection-mode box)
                                   :label (gadget-item-label box item)
                                   :value (gadget-item-value box item)
                                   :client box))
               (gadget-items box)))))

(defun menu-box-selection-mode-class
    (selection-mode)
  (ecase selection-mode
    (:none     'push-menu-box)
    (:single   'radio-menu-box)
    (:multiple 'check-menu-box)))

(defun make-menu-box
    (&rest initargs &key (selection-mode :none) &allow-other-keys)
  (let ((options (copy-list initargs)))
    (remf options :selection-mode)
    (apply #'make-instance (menu-box-selection-mode-class selection-mode) options)))


(defclass push-menu-box (menu-box) ())

(defmethod gadget-selection-mode
    ((menu menu-box))
  :none)


(defclass radio-menu-box (gadget-selection-mixin menu-box) ())

(defmethod gadget-selection-mode
    ((menu radio-menu-box))
  :single)


(defclass check-menu-box (gadget-selection-mixin menu-box) ())

(defmethod gadget-selection-mode
    ((menu check-menu-box))
  :multiple)


;/ Menu buttons

(defclass menu-button (button) ())

(defmethod menu-button-command (button)
  (gadget-command button))

(defmethod menu-button-accelerator ((button menu-button))
  (gadget-accelerator button))


(defclass push-menu-button (menu-button) ())

(defun check-menu-label (label)
  ;; & marks the following character as the keyboard mnemonic.
  (check-type label string)
  (when (or (zerop (length label)) (char= #\& (char label (1- (length label)))))
    (error "Invalid menu label ~S." label)))

(defmethod initialize-instance :before ((menu menu) &key label)
  (when label (check-menu-label label)))

(defmethod initialize-instance :after
    ((button menu-button) &key)
  (check-menu-label (gadget-label button))
  (when (and (menu-button-command button) (not (activate-callback button)))
    (setf (gadget-activate-callback button)
          (lambda (item)
            (execute-command-type (menu-button-command item)
                                  :server (sheet-frame item) :invoker item)))))

(defmethod update-gadget ((button menu-button))
  (call-next-method)
  (let ((command (menu-button-command button))
        (frame (sheet-frame button)))
    (when (and command frame)
      (setf (gadget-enabled-p button) (command-enabled-p command frame))))
  (values))

(defmethod update-gadget ((menu menu))
  (call-next-method)
  (do-sheet-tree
   (lambda (sheet)
     (when (and (typep sheet 'updatable-gadget-mixin) (not (eq sheet menu)))
       (update-gadget sheet)))
   menu)
  (values))


(defmethod gadget-selection-mode
    ((button menu-button))
  :none)


(defclass radio-menu-button (menu-button) ())

(defmethod gadget-selection-mode
    ((button radio-menu-button))
  :single)

; Because we don't have <action-gadget-mixin> in radio menu buttons
(defmethod activate-gadget
    ((gadget radio-menu-button))
  (when (gadget-enabled-p gadget)
    (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget))))


(defclass check-menu-button (menu-button) ())

(defmethod gadget-selection-mode
    ((button check-menu-button))
  :multiple)

; Because we don't have <action-gadget-mixin> in check menu buttons
(defmethod activate-gadget
    ((gadget check-menu-button))
  (when (gadget-enabled-p gadget)
    (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget))))


(defun menu-button-selection-mode-class
    (selection-mode)
  (ecase selection-mode
    (:none     'push-menu-button)
    (:single   'radio-menu-button)
    (:multiple 'check-menu-button)))

(defun make-menu-button
    (&rest initargs &key (selection-mode :none) &allow-other-keys)
  (let ((options (copy-list initargs)))
    (remf options :selection-mode)
    (apply #'make-instance (menu-button-selection-mode-class selection-mode) options)))

(defclass menu-separator (sheet) ())

(defun check-menu-child (group item)
  (etypecase group
    (menu-bar (check-type item (or menu menu-separator)))
    (menu (check-type item (or menu menu-separator menu-box menu-button)))
    (menu-box (check-type item menu-button))))

(defmethod (setf sheet-children) :before (items (group menu-group))
  (map nil (lambda (item) (check-menu-child group item)) items))

(defmethod do-add-child :before ((group menu-group) (child sheet) &key &allow-other-keys)
  (check-menu-child group child))

(defmethod do-replace-child :before ((group menu-group) (old sheet) (child sheet))
  (check-menu-child group child))


;/ Popup menus

;; The frame manager specializes this operation on MENU, owns any native popup for
;; the duration of that call, and returns the selection and a success flag.
(defgeneric make-menu-from-items (port items &key owner title label-key value-key
                                            width height multiple-sets-p))
(defgeneric port-choose-from-menu (port owner menu value))

(defmethod do-choose-from-menu ((framem frame-manager) (owner sheet) (menu menu)
                                &rest keys &key value &allow-other-keys)
  (declare (ignore keys))
  (port-choose-from-menu (port framem) owner menu value))

(defmethod port-choose-from-menu (port owner menu value)
  (declare (ignore port owner menu value))
  (values nil nil))

; Default implementation of menu chooser when handed a sequence of items.
; This is "sideways" because it is a forward reference from DUIM-Sheets.
(defmethod do-choose-from-menu
    ((framem frame-manager) (owner sheet) (items sequence)
     &rest keys
     &key title value
          (label-key #'princ-to-string)
          (value-key #'identity)
          width height
          (multiple-sets-p nil)
     &allow-other-keys)
  (declare (ignore value))
  (let ((frame (sheet-frame owner))
        (menu (make-menu-from-items (port framem) items
                           :label-key label-key
                           :value-key value-key
                           :width width
                           :height height
                           :title title
                           :owner owner
                           :multiple-sets-p multiple-sets-p)))
    (when frame (note-menu-attached frame menu))
    (unwind-protect
         (apply #'do-choose-from-menu framem owner menu keys)
      ; We're done with it, so get rid of all back-end resources
      (when frame (note-menu-detached frame menu))
      (destroy-sheet menu))))

(defmethod make-menu-from-items
    ((port port) (items sequence)
     &key owner (title "Menu")
          (label-key #'princ-to-string)
          (value-key #'identity)
          width height (multiple-sets-p nil))
  (flet ((make-box (items)
           (make-menu-box
            :children (map 'list (lambda (item)
                                   (make-menu-button
                                    :label (funcall label-key item)
                                    :value (funcall value-key item)
                                    :activate-callback #'gadget-value))
                           items))))
    (let ((menu-boxes (if multiple-sets-p
                          (map 'list #'make-box items)
                          (list (make-box items)))))
      (make-instance 'menu
           :owner owner
           :label (or title "Menu")
           :width (or width 100)
           :height (or height 28)
           :children menu-boxes))))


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


(defgeneric show-message-dialog (port owner title text)
  (:documentation "Show a dismissible message owned by a running frame."))

;;; Command-table menu creation

(defun menu-item-label (item)
  (let ((label (decorator-label item)) (key (decorator-mnemonic item)))
    (if (and key (not (position #\& label)))
        (let ((index (or (position key label :test #'char-equal)
                         (error "Mnemonic ~S missing from ~S." key label))))
          (concatenate 'string (subseq label 0 index) "&" (subseq label index)))
        label)))

(defun make-menu-bar (table)
  "Snapshot a command table as a tree of menu panes. Top-level entries name
subtables. A MENU-BUTTON entry with no command is a disabled placeholder.
Unlabelled shortcut-only commands do not produce menu entries."
  (labels ((children (current ancestors)
             (check-type current command-table)
             (when (member current ancestors) (error "Circular submenu in ~S." current))
             (let ((path (cons current ancestors)))
               (loop for item in (command-table-menu current)
                     for object = (decorator-object item)
                     for kind = (decorator-type item)
                     when (eq kind 'menu-separator)
                       collect (make-instance 'menu-separator)
                       and when object append (children object path) end
                     else when (decorator-label item)
                       collect (ecase kind
                                 (command-table
                                  (make-instance 'menu :label (menu-item-label item)
                                   :children (children object path)))
                                 (menu-button
                                  (make-menu-button :label (menu-item-label item)
                                   :command object :enabled (not (null object))))
                                 ((command function)
                                  (make-menu-button :label (menu-item-label item)
                                   :command object :accelerator (decorator-accelerator item))))))))
    (make-instance 'menu-bar :children (children table nil))))
