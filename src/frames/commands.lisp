;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Enabling and disabling of commands

; A <command-oid> is something that acts like a command:
;  - a command class, or
;  - a command object, or
;  - a function that acts like a command
(defconstant <command-oid> (type-union (subclass <command>) <command> <function>))


; 'command' can be a <command-oid> or a <command-table>
(defgeneric command-enabled?
    (command (frame <abstract-frame>) &key command-table) (declare (dylan-modifiers open)))
 (=> enabled? :: <boolean>)
(defgeneric command-enabled?-setter
    ((enabled? <boolean>) command (frame <abstract-frame>) &key do-inherited?) (declare (dylan-modifiers open)))
 (=> enabled? :: <boolean>)

(defmethod command-enabled?
    ((command <command-oid>) (frame <basic-frame>)
     &key (command-table (frame-command-table frame)))
 (declare (dylan-results (enabled? <boolean>)))
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (not (gethash disabled-commands command))
  ;--- CLIM used to do this, but do we need to?
  ;  & command-accessible?(command-table, command)
)

(defmethod command-enabled?-setter
    ((enabled? (eql t)) (command <command-oid>) (frame <basic-frame>)
     &key (do-inherited? nil))
 (declare (dylan-results (enabled? <boolean>)))
  (ignore do-inherited?)
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (remhash disabled-commands command)
  (note-command-enabled (frame-manager frame) frame command)
  enabled?)

(defmethod command-enabled?-setter
    ((enabled? (eql nil)) (command <command-oid>) (frame <basic-frame>)
     &key (do-inherited? nil))
 (declare (dylan-results (enabled? <boolean>)))
  (ignore do-inherited?)
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (setf (gethash disabled-commands command) t)
  (note-command-disabled (frame-manager frame) frame command)
  enabled?)


(defmethod command-enabled?
    ((command <functional-command>) (frame <basic-frame>)
     &key (command-table (frame-command-table frame)))
 (declare (dylan-results (enabled? <boolean>)))
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (let ((command (command-function command))) (declare (dylan-type command <function>)))
  (not (gethash disabled-commands command))
  ;--- CLIM used to do this, but do we need to?
  ;  & command-accessible?(command-table, command)
)

(defmethod command-enabled?-setter
    ((enabled? (eql t)) (command <functional-command>) (frame <basic-frame>)
     &key (do-inherited? nil))
 (declare (dylan-results (enabled? <boolean>)))
  (ignore do-inherited?)
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (let ((command (command-function command))) (declare (dylan-type command <function>)))
  (remhash disabled-commands command)
  (note-command-enabled (frame-manager frame) frame command)
  enabled?)

(defmethod command-enabled?-setter
    ((enabled? (eql nil)) (command <functional-command>) (frame <basic-frame>)
     &key (do-inherited? nil))
 (declare (dylan-results (enabled? <boolean>)))
  (ignore do-inherited?)
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (let ((command (command-function command))) (declare (dylan-type command <function>)))
  (setf (gethash disabled-commands command) t)
  (note-command-disabled (frame-manager frame) frame command)
  enabled?)


; 'command-enabled?' and friends also work on command tables...
(defmethod command-enabled?
    ((comtab <command-table>) (frame <basic-frame>)
     &key command-table)
 (declare (dylan-results (enabled? <boolean>)))
  (ignore command-table)
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (not (gethash disabled-commands comtab)))

(defmethod command-enabled?-setter
    ((enabled? (eql t)) (comtab <command-table>) (frame <basic-frame>)
     &key (do-inherited? nil))
 (declare (dylan-results (enabled? <boolean>)))
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (remhash disabled-commands comtab)
  (when do-inherited?
    (do-command-table-commands (lambda (c ct)
                                (ignore ct)
                                (setf (command-enabled? c frame) t)) comtab))
  (note-command-enabled (frame-manager frame) frame comtab)
  enabled?)

(defmethod command-enabled?-setter
    ((enabled? (eql nil)) (comtab <command-table>) (frame <basic-frame>)
     &key (do-inherited? nil))
 (declare (dylan-results (enabled? <boolean>)))
  (let ((disabled-commands (frame-disabled-commands frame))) (declare (dylan-type disabled-commands <object-table>)))
  (setf (gethash disabled-commands comtab) t)
  (when do-inherited?
    (do-command-table-commands (lambda (c ct)
                                (ignore ct)
                                (setf (command-enabled? c frame) nil)) comtab))
  (note-command-disabled (frame-manager frame) frame comtab)
  enabled?)


; This is where a command button might get ungrayed
; Note that COMMAND can be a <command>, <function>, or <command-table>
(defgeneric note-command-enabled
    ((framem <abstract-frame-manager>) (frame <abstract-frame>) command) (declare (dylan-modifiers open))) (=>)

(defmethod note-command-enabled
    ((framem <frame-manager>) (frame <frame>) command) (declare (dylan-results))
  (funcall ; Enable all the gadgets in this frame corresponding to the command
  do-command-menu-gadgets
    (lambda (gadget) (setf (gadget-enabled? gadget) t))
     frame command))


; This is where a command button might get grayed out
; 'command' can be a <command-oid> or a <command-table>
(defgeneric note-command-disabled
    ((framem <abstract-frame-manager>) (frame <abstract-frame>) command) (declare (dylan-modifiers open))) (=>)

(defmethod note-command-disabled
    ((framem <frame-manager>) (frame <frame>) command) (declare (dylan-results))
  (funcall ; Disable all the gadgets in this frame corresponding to the command
  do-command-menu-gadgets
    (lambda (gadget) (setf (gadget-enabled? gadget) nil))
     frame command))


;/ Callbacks on command menus generate these events

;/ Command events

(defclass <command-event> (<frame-event>) ((dylan-slot
  sealed constant slot event-command :: <command-oid> ,
    :required-init-keyword :command)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<command-event>))
(define-domain initialize sealed <command-event>)

(defmethod handle-event
    ((handler <event-handler>) (event <command-event>)) (declare (dylan-results))
  (let ((command (event-command event))))
  (execute-command-type command :server (event-frame event) :client handler))

(defmethod distribute-command-event
    ((sheet <sheet>) (command <command-oid>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (when frame
    (distribute-command-event frame command)))

(defmethod distribute-command-event
    ((frame <frame>) (command <command-oid>)) (declare (dylan-results))
  (let ((_port (port frame))))
  (when _port
    (distribute-event _port (make <command-event>
                                 :frame frame
                                 :command command))
    (let ((top-sheet (top-level-sheet frame))))
    (when top-sheet
      (generate-trigger-event _port top-sheet))))


;/ Make commands be legal callbacks for gadgets and frames

;--- Should we be worried that the arguments are being ignored?
;--- It means that putting commands in for value callbacks will lose...
(defmethod execute-callback
    ((gadget <gadget>) (command <command>) &rest args) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (ignore args)
  (funcall ;--- This could copy the command and plug in the new server and client...
  execute-command command))

(defmethod execute-callback
    ((gadget <gadget>) (command-type (subclass <command>)) &rest args) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (ignore args)
  (execute-command-type command-type :server (sheet-frame gadget) :client gadget))

(defmethod execute-callback
    ((gadget <gadget>) (command-type <list>) &rest args) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (ignore args)
  (execute-command-type command-type :server (sheet-frame gadget) :client gadget))

(defmethod execute-callback
    ((frame <frame>) (command <command>) &rest args) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (ignore args)
  (funcall ;--- This could copy the command and plug in the new server and client...
  execute-command command))

(defmethod execute-callback
    ((frame <frame>) (command-type (subclass <command>)) &rest args) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (ignore args)
  (execute-command-type command-type :server frame :client frame))

(defmethod execute-callback
    ((frame <frame>) (command-type <list>) &rest args) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (ignore args)
  (execute-command-type command-type :server frame :client frame))
