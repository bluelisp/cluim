;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(command-enabled-p command-enabled-p-setter command-event event-command
          distribute-command-event note-command-enabled note-command-disabled))

;/ Enabling and disabling of commands

; A <command-oid> is something that acts like a command:
;  - a command class, or
;  - a command object, or
;  - a function that acts like a command
;; The CL type is declared with the command protocol.

; 'command' can be a <command-oid> or a <command-table>
(defgeneric command-enabled-p (command frame &key command-table))
(defgeneric (setf command-enabled-p) (enabled-p command frame &key do-inherited))
(defun command-enabled-p-setter (enabled-p command frame &key do-inherited)
  (funcall #'(setf command-enabled-p) enabled-p command frame :do-inherited do-inherited))

(defmethod command-enabled-p
    (command (frame basic-frame) &key (command-table (frame-command-table frame)))
  (declare (ignore command-table))
  (not (gethash command (frame-disabled-commands frame)))
  ;--- CLIM used to do this, but do we need to?
  ;  & command-accessible?(command-table, command)
  )

(defmethod (setf command-enabled-p)
    ((enabled-p (eql t)) command (frame basic-frame) &key (do-inherited nil))
  (declare (ignore do-inherited))
  (remhash command (frame-disabled-commands frame))
  (note-command-enabled (frame-manager frame) frame command)
  enabled-p)

(defmethod (setf command-enabled-p)
    ((enabled-p (eql nil)) command (frame basic-frame) &key (do-inherited nil))
  (declare (ignore do-inherited))
  (setf (gethash command (frame-disabled-commands frame)) t)
  (note-command-disabled (frame-manager frame) frame command)
  enabled-p)


(defmethod command-enabled-p
    ((command functional-command) (frame basic-frame)
     &key (command-table (frame-command-table frame)))
  (declare (ignore command-table))
  (let ((function (command-function command)))
    (not (gethash function (frame-disabled-commands frame))))
  ;--- CLIM used to do this, but do we need to?
  ;  & command-accessible?(command-table, command)
  )

(defmethod (setf command-enabled-p)
    ((enabled-p (eql t)) (command functional-command) (frame basic-frame)
     &key (do-inherited nil))
  (declare (ignore do-inherited))
  (let ((function (command-function command)))
    (remhash function (frame-disabled-commands frame))
    (note-command-enabled (frame-manager frame) frame function))
  enabled-p)

(defmethod (setf command-enabled-p)
    ((enabled-p (eql nil)) (command functional-command) (frame basic-frame)
     &key (do-inherited nil))
  (declare (ignore do-inherited))
  (let ((function (command-function command)))
    (setf (gethash function (frame-disabled-commands frame)) t)
    (note-command-disabled (frame-manager frame) frame function))
  enabled-p)


; 'command-enabled?' and friends also work on command tables...
(defmethod command-enabled-p
    ((comtab command-table) (frame basic-frame) &key command-table)
  (declare (ignore command-table))
  (not (gethash comtab (frame-disabled-commands frame))))

(defmethod (setf command-enabled-p)
    ((enabled-p (eql t)) (comtab command-table) (frame basic-frame)
     &key (do-inherited nil))
  (remhash comtab (frame-disabled-commands frame))
  (when do-inherited
    (do-command-table-commands
     (lambda (command owner)
       (declare (ignore owner))
       (setf (command-enabled-p command frame) t)) comtab :do-inherited t))
  (note-command-enabled (frame-manager frame) frame comtab)
  enabled-p)

(defmethod (setf command-enabled-p)
    ((enabled-p (eql nil)) (comtab command-table) (frame basic-frame)
     &key (do-inherited nil))
  (setf (gethash comtab (frame-disabled-commands frame)) t)
  (when do-inherited
    (do-command-table-commands
     (lambda (command owner)
       (declare (ignore owner))
       (setf (command-enabled-p command frame) nil)) comtab :do-inherited t))
  (note-command-disabled (frame-manager frame) frame comtab)
  enabled-p)


; This is where a command button might get ungrayed
; Note that COMMAND can be a <command>, <function>, or <command-table>
(defgeneric note-command-enabled (framem frame command))
(defmethod note-command-enabled (framem (frame frame) command)
  (declare (ignore framem))
  ; Enable all the gadgets in this frame corresponding to the command
  (do-command-menu-gadgets
   (lambda (gadget) (setf (gadget-enabled-p gadget) t)) frame command)
  (values))

; This is where a command button might get grayed out
; 'command' can be a <command-oid> or a <command-table>
(defgeneric note-command-disabled (framem frame command))
(defmethod note-command-disabled (framem (frame frame) command)
  (declare (ignore framem))
  ; Disable all the gadgets in this frame corresponding to the command
  (do-command-menu-gadgets
   (lambda (gadget) (setf (gadget-enabled-p gadget) nil)) frame command)
  (values))


;/ Callbacks on command menus generate these events

;/ Command events

(defclass command-event (frame-event)
  ((command :initarg :command :initform (error "Command event requires :COMMAND.")
            :reader event-command)))

(defmethod handle-event ((handler event-handler) (event command-event))
  (let ((command (event-command event))
        (frame (event-frame event)))
    (when (command-enabled-p command frame)
      (execute-command-type command :server frame :client handler
                            :invoker (and (typep handler 'sheet) handler)))
    t))

(defgeneric distribute-command-event (client command))
(defmethod distribute-command-event ((sheet sheet) command)
  (let ((frame (sheet-frame sheet)))
    (when frame (distribute-command-event frame command))))

(defmethod distribute-command-event ((frame frame) command)
  (let ((port (frame-port frame)))
    (when port
      (distribute-event port (make-instance 'command-event :frame frame :command command))
      (let ((top-sheet (top-level-sheet frame)))
        (when top-sheet (generate-trigger-event port top-sheet))))))


;/ Make commands be legal callbacks for gadgets and frames

;--- Should we be worried that the arguments are being ignored?
;--- It means that putting commands in for value callbacks will lose...
(defmethod execute-callback ((gadget gadget) (command command) &rest args)
  (declare (ignore args))
  ;--- This could copy the command and plug in the new server and client...
  (execute-command command))

(defmethod execute-callback ((gadget gadget) (command-type class) &rest args)
  (declare (ignore args))
  (execute-command-type command-type :server (sheet-frame gadget) :client gadget
                        :invoker gadget))

(defmethod execute-callback ((gadget gadget) (command-type symbol) &rest args)
  (declare (ignore args))
  (execute-command-type command-type :server (sheet-frame gadget) :client gadget
                        :invoker gadget))

(defmethod execute-callback ((gadget gadget) (command-type cons) &rest args)
  (declare (ignore args))
  (execute-command-type command-type :server (sheet-frame gadget) :client gadget
                        :invoker gadget))

(defmethod execute-callback ((frame frame) (command command) &rest args)
  (declare (ignore args))
  ;--- This could copy the command and plug in the new server and client...
  (execute-command command))

(defmethod execute-callback ((frame frame) (command-type class) &rest args)
  (declare (ignore args))
  (execute-command-type command-type :server frame :client frame :invoker frame))

(defmethod execute-callback ((frame frame) (command-type symbol) &rest args)
  (declare (ignore args))
  (execute-command-type command-type :server frame :client frame :invoker frame))

(defmethod execute-callback ((frame frame) (command-type cons) &rest args)
  (declare (ignore args))
  (execute-command-type command-type :server frame :client frame :invoker frame))
