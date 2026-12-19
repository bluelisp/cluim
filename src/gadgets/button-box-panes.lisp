;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(push-box-pane radio-box-pane check-box-pane))

;/ Gadget box pane implementation class

; Implements the adding of buttons to a gadget box to represent the items
(defclass gadget-box-pane-mixin (collection-gadget)
  ((frame-manager :initarg :frame-manager :initform nil :reader frame-manager)
   (button-class :initarg :button-class :initform nil :reader gadget-box-button-class)
   (orientation :initarg :orientation :initform :horizontal :reader gadget-orientation)
   (appearance :initarg :appearance :initform :default :accessor gadget-appearance)
   (buttons :initform #() :accessor gadget-box-buttons)))

(defmethod (setf gadget-appearance) :before (appearance (box gadget-box-pane-mixin))
  (check-type appearance (member :default :compact)))

(defmethod (setf gadget-appearance) :after (appearance (box gadget-box-pane-mixin))
  (map nil (lambda (button) (setf (gadget-appearance button) appearance))
       (gadget-box-buttons box)))

(defgeneric button-class-for-gadget-box (box))
(defgeneric button-gadget-box (gadget))

; These defaults belong to the oriented and basic gadget protocols.  Keeping
; their small CL definitions here makes the generic pane implementation
; independently loadable while preserving the same extension points.
(defgeneric gadget-pane-default-layout-class (gadget))
(defmethod gadget-pane-default-layout-class ((gadget oriented-gadget-mixin))
  (ecase (gadget-orientation gadget)
    (:horizontal 'row-layout)
    (:vertical 'column-layout)
    (:none 'pinboard-layout)))

(defconstant +push-button-like-flag+ (ash 1 24))
(defgeneric push-button-like-p (gadget))
(defmethod initialize-instance :after ((gadget basic-gadget) &key button-style)
  (setf (sheet-flags gadget)
        (logior (logandc2 (sheet-flags gadget) +push-button-like-flag+)
                (if (eq button-style :push-button) +push-button-like-flag+ 0))))
(defmethod push-button-like-p ((gadget basic-gadget))
  (logtest +push-button-like-flag+ (sheet-flags gadget)))

(defmethod gadget-box-button-value ((box gadget-box-pane-mixin) item)
  (let ((value-key (gadget-value-key box)))
    (ecase (gadget-selection-mode box)
      (:none (funcall value-key item))
      ((:single :multiple) nil))))

(defmethod make-button-for-gadget-box ((box gadget-box-pane-mixin) item button-class)
  (let ((selection-mode (gadget-selection-mode box))
        (documentation (gadget-documentation box))
        (label (gadget-item-label box item))
        (framem (frame-manager box)))
    (with-frame-manager (framem)
      (apply (if framem #'make-pane #'make-instance) button-class
             (list :selection-mode selection-mode
                   :button-style (and (push-button-like-p box) :push-button)
                   :appearance (gadget-appearance box)
                   :enabled (gadget-enabled-p box)
                   :client box
                   :label label
                   :documentation documentation
                   :value (gadget-box-button-value box item)
                   :foreground (default-foreground box)
                   :background (default-background box)
                   :text-style (default-text-style box))))))

(defun make-buttons-for-gadget-box (box items)
  (let ((button-class (or (gadget-box-button-class box)
                          (button-class-for-gadget-box box))))
    ; Make a stretchy vector of the buttons because these are going
    ; to go into the children of some lucky sheet...
    (let ((buttons (make-array (length items) :adjustable t)))
      (map-into buttons
                (lambda (item)
                  (make-button-for-gadget-box box item button-class))
                items)
      (setf (gadget-box-buttons box) buttons))))

(defmethod gadget-box-button-index ((box gadget-box-pane-mixin) (button button))
  (position button (gadget-box-buttons box)))

(defmethod update-button-selections ((box gadget-box-pane-mixin) selection)
  (let ((buttons (gadget-box-buttons box)))
    (when buttons
      (dotimes (index (length buttons))
        (setf (gadget-value (aref buttons index))
              (and selection
                   (not (null (find index selection)))))))))

;--- Could we make this more general via 'layout-default-spacing' or something?
(defgeneric button-box-spacing (framem box))

(defmethod button-box-spacing ((framem frame-manager) (box button-box)) 2)
(defmethod button-box-spacing ((framem null) (box button-box)) 2)

(defmethod initialize-instance :after
    ((box gadget-box-pane-mixin) &rest initargs
     &key layout-class spacing rows columns &allow-other-keys)
  (when (zerop (length (sheet-children box)))
    (let ((framem (frame-manager box)))
      (with-frame-manager (framem)
        (let* ((items (gadget-items box))
               (layout-class (or layout-class
                                 (and (or rows columns) 'table-layout)
                                 (gadget-pane-default-layout-class box)))
               (layout
                 (cond (layout-class
                        (let ((pane-args (%remove-plist-keys
                                          initargs '(:layout-class :border :x :y))))
                          (apply (if framem #'make-pane #'make-instance) layout-class
                                 :spacing (or spacing
                                              (and (eq (gadget-appearance box) :compact)
                                                   (push-button-like-p box)
                                                   (typep box 'radio-box) 0)
                                              (button-box-spacing framem box))
                                 :parent box
                                 pane-args)))
                       (t box)))
               (buttons (make-buttons-for-gadget-box box items)))
          (setf (sheet-children layout) buttons)
          (unless (eq (gadget-selection-mode box) :none)
            (update-button-selections box (gadget-selection box))))))))

(defmethod gadget-box-buttons-parent ((box gadget-box-pane-mixin))
  (sheet-child box))

(defmethod button-first-in-group-p ((gadget button))
  (let ((box (button-gadget-box gadget)))
    (cond ((typep box 'gadget-box-pane-mixin)
           (let ((buttons (gadget-box-buttons box)))
             (and (plusp (length buttons)) (eq gadget (aref buttons 0)))))
          (t
           ;--- This is not a very good approximation, and maybe the first
           ;--- select case above is enough on its own.
           (let* ((parent (sheet-parent gadget))
                  (children (and parent (sheet-children parent)))
                  (index (and children (position gadget children))))
             (or (eql index 0)
                 (and index (> index 0)
                      (not (eq (class-of (aref children (1- index)))
                               (class-of gadget))))))))))

(defmethod button-in-tool-bar-p ((gadget button))
  (loop for parent = (sheet-parent gadget) then (sheet-parent parent)
        while parent do
    (when (typep parent 'tool-bar)
      (return t))
        finally (return nil)))

(defmethod button-gadget-box ((gadget button))
  (let ((client (gadget-client gadget)))
    (and (typep client 'gadget-box) client)))

(defmethod note-gadget-items-changed ((box gadget-box-pane-mixin))
  (call-next-method)
  (let ((layout (gadget-box-buttons-parent box))
        (buttons (make-buttons-for-gadget-box box (gadget-items box))))
    ;--- 'sheet-children-setter' doesn't do relayout so that it remains
    ;--- inexpensive.  Is this really what we want?
    ;---*** Also, won't the layout be the wrong size if box isn't mapped
    ;---*** (hence we don't call 'relayout-parent')?  But we can't call it
    ;---*** because nothing will have been mirrored!
    (setf (sheet-children layout) buttons)
    (relayout-parent layout)
    (when (sheet-mapped-p layout)
      (map nil (lambda (button) (setf (sheet-mapped-p button) t)) buttons))))

(defmethod note-gadget-selection-changed ((box gadget-box-pane-mixin))
  (call-next-method)
  (update-button-selections box (gadget-selection box)))

(defmethod update-button-enabled-states ((box gadget-box-pane-mixin) enabled-p)
  (let ((buttons (gadget-box-buttons box)))
    (loop for button across buttons do
      (setf (gadget-enabled-p button) enabled-p))))

(defmethod note-gadget-enabled (client (box gadget-box-pane-mixin))
  (declare (ignore client))
  (update-button-enabled-states box t))

(defmethod note-gadget-disabled (client (box gadget-box-pane-mixin))
  (declare (ignore client))
  (update-button-enabled-states box nil))


;/ Generic implementation of button-box using just buttons

(defclass button-box-pane-mixin (gadget-box-pane-mixin) ())

(defgeneric find-button-box-buttons (box child))

(defmethod initialize-instance :after ((box button-box-pane-mixin) &key child)
  (check-type (gadget-appearance box) (member :default :compact))
  (check-type (gadget-orientation box) (member :horizontal :vertical :none))
  (when child
    ; Reverse engineer the buttons from the sheet hierarchy
    ;--- One flaw is that we can't notice any new buttons that get added
    (let ((buttons (find-button-box-buttons box child)))
      (setf (gadget-box-buttons box) buttons)
      (setf (%collection-items box) (map 'vector #'gadget-id buttons))
      (when (eq (gadget-appearance box) :compact)
        (map nil (lambda (button) (setf (gadget-appearance button) :compact)) buttons)))))

(defmethod find-button-box-buttons ((box button-box-pane-mixin) (child sheet))
  (let ((button-class (button-class-for-gadget-box box))
        (buttons (make-array 0 :adjustable t :fill-pointer 0)))
    (do-sheet-tree (lambda (sheet)
                     (when (typep sheet button-class)
                       (setf (gadget-client sheet) box)
                       (vector-push-extend sheet buttons)))
                   child)
    buttons))


;/ Push box panes

(defclass push-box-pane (button-box-pane-mixin push-box single-child-wrapping-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'push-box)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'push-box-pane nil))

(defmethod button-class-for-gadget-box ((box push-box-pane)) 'push-button)

(defmethod do-execute-activate-callback ((button push-button) (box push-box-pane) id)
  (declare (ignore id))
  (setf (gadget-value box) (gadget-value button))
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (call-next-method))


;/ Radio box panes

(defclass radio-box-pane (button-box-pane-mixin radio-box single-child-wrapping-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'radio-box)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'radio-box-pane nil))

(defmethod button-class-for-gadget-box ((box radio-box-pane)) 'radio-button)

(defmethod gadget-selection-setter :around (selection (box radio-box-pane) &key do-callback-p)
  (let ((old (gadget-selection box)))
    (prog1 (call-next-method selection box :do-callback-p nil)
      (when (and do-callback-p (not (equalp old (gadget-selection box))))
        (notify-gadget-value-changed box)))))

(defmethod execute-value-changed-callback :before ((button radio-button) (box radio-box-pane) id)
  (declare (ignore id))
  (let ((index (gadget-box-button-index box button)))
    (when index
      (gadget-selection-setter
       (if (eq (gadget-value button) t) (vector index) #())
       box :do-callback-p t))))

(defmethod do-execute-activate-callback ((button radio-button) (box radio-box-pane) id)
  (declare (ignore id))
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (call-next-method))


;/ Check box panes

(defclass check-box-pane (button-box-pane-mixin check-box single-child-wrapping-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'check-box)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'check-box-pane nil))

(defmethod button-class-for-gadget-box ((box check-box-pane)) 'check-button)

(defmethod do-execute-value-changed-callback ((button check-button) (box check-box-pane) id)
  (declare (ignore id))
  (let* ((index (gadget-box-button-index box button))
         (old-selection (gadget-selection box))
         (new-selection
           (cond ((eq (gadget-value button) t)
                  (if (find index old-selection)
                      old-selection
                      (concatenate 'vector old-selection (vector index))))
                 (t (remove index old-selection)))))
    (gadget-selection-setter new-selection box :do-callback-p t))
  (call-next-method))

(defmethod do-execute-activate-callback ((button check-button) (box check-box-pane) id)
  (declare (ignore id))
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (call-next-method))
