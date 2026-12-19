;;; Module:       commands-internals
;;; Synopsis:     Commands protocols and basic classes
;;; Author:       Scott McKay, Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Command protocol

(defclass <command> (<object>) () (declare (dylan-modifiers open abstract)))

(defconstant <command-oid> (type-union <command> <function>))

(defgeneric make-command
    ((command-type <type>) &rest initargs
     &key client server invoker results-to &allow-other-keys) (declare (dylan-modifiers open)))
 (=> command :: <command>)

(defgeneric execute-command-type
    (command-type &rest initargs
     &key client server invoker results-to &allow-other-keys) (declare (dylan-modifiers open)))
 (=> &rest values)			;--- should be (results :: false-or(<command-results>))
(defgeneric execute-command
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> &rest values)
(defgeneric do-execute-command
    (server (command <command-oid>)) (declare (dylan-modifiers open))) (=> &rest values)

(defgeneric command-client
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> client)
(defgeneric command-server
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> server)
(defgeneric command-invoker
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> invoker)
(defgeneric command-results-to
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> results-to)

(defgeneric command-undoable?
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> undoable? :: <boolean>)
(defgeneric undo-command
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> &rest values)
(defgeneric redo-command
    ((command <command-oid>)) (declare (dylan-modifiers open))) (=> &rest values)


;/ Command results

(defclass <command-results> (<object>) () (declare (dylan-modifiers open abstract)))

(defgeneric command-results
    ((results <command-results>)) (declare (dylan-modifiers open))) (=> &rest values)
(defgeneric command-results-available?
    ((results <command-results>)) (declare (dylan-modifiers open))) (=> available? :: <boolean>)
(defgeneric wait-for-command-results
    ((results <command-results>) &key timeout) (declare (dylan-modifiers open))) (=> timed-out? :: <boolean>)


;/ Default methods for <command>

(defmethod make-command
    ((command-type (subclass <command>)) &rest initargs
     &key client server invoker results-to)
 (declare (dylan-results (command <command>)))
  (ignore client server invoker results-to)
  (apply make command-type initargs))

(defmethod execute-command-type
    ((command <command>) &rest initargs
     &key client server invoker results-to)
 (declare (dylan-results &rest values))			(funcall ;--- should be (results :: false-or(<command-results>))
  ignore initargs client server invoker results-to)
  (execute-command command))

(defmethod execute-command-type
    ((command-type (subclass <command>)) &rest initargs
     &key client server invoker results-to)
 (declare (dylan-results &rest values))			(funcall ;--- should be (results :: false-or(<command-results>))
  ignore client server invoker results-to)
  (let ((command (apply make-command command-type initargs))))
  (execute-command command))

(defmethod execute-command-type
    ((command-type <list>) &rest initargs
     &key client server invoker results-to)
 (declare (dylan-results &rest values))			(funcall ;--- should be (results :: false-or(<command-results>))
  ignore client server invoker results-to)
  (let ((initargs (concatenate-as <vector> initargs (tail command-type)))))
  (let ((command-type (head command-type))))
  (let ((command (apply make-command command-type initargs))))
  (execute-command command))

(defmethod execute-command
    ((command <command>)) (declare (dylan-results &rest values))
  (funcall ; Ask the server to execute the command
  do-execute-command (command-server command) command))


; By default, we have a single-thread model where the client, server,
; invoker, and results-to are all the same.  Concrete subclasses of
; <command> must implement a method for 'command-server'.
(defmethod command-client
    ((command <command>)) (declare (dylan-results client))
  (command-server command))

(defmethod command-invoker
    ((command <command>)) (declare (dylan-results invoker))
  (command-server command))

(defmethod command-results-to
    ((command <command>)) (declare (dylan-results results-to))
  (command-invoker command))


(defmethod command-undoable?
    ((command <command>)) (declare (dylan-results (undoable? <boolean>)))
  nil)


;/ Default methods for <function>

; No applicable methods if you try to 'make' a function command type
(define-domain make-command sealed subclass (<function>))

(defmethod execute-command-type
    ((function <function>) &rest initargs
     &key client server invoker results-to) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))			(funcall ;--- should be (results :: false-or(<command-results>))
  ignore initargs client invoker results-to)
  (function server))


(defmethod command-client
    ((command <function>)) (declare (dylan-modifiers sealed)) (declare (dylan-results client))
  nil)

(defmethod command-server
    ((command <function>)) (declare (dylan-modifiers sealed)) (declare (dylan-results server))
  nil)

(defmethod command-invoker
    ((command <function>)) (declare (dylan-modifiers sealed)) (declare (dylan-results invoker))
  nil)

(defmethod command-results-to
    ((command <function>)) (declare (dylan-modifiers sealed)) (declare (dylan-results results-to))
  nil)


(defmethod command-undoable?
    ((command <function>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (undoable? <boolean>)))
  nil)


;/ Simple command classes

(defclass <basic-command> (<command>) ((dylan-slot
  sealed slot command-client = nil ,
    :init-keyword :client) (dylan-slot
  sealed constant slot command-server ,
    :required-init-keyword :server) (dylan-slot
  sealed slot command-invoker = nil ,
    :init-keyword :invoker) (dylan-slot
  sealed slot command-results-to = nil ,
    :init-keyword :results-to)) (declare (dylan-modifiers open abstract primary)))

(defmethod initialize
    ((command <basic-command>) &key client server invoker results-to) (declare (dylan-results))
  (unless client (setf (command-client command) server))
  (unless invoker (setf (command-invoker command) server))
  (unless results-to (setf (command-results-to command) (or invoker server))))


(defclass <basic-undoable-command> (<basic-command>) ((dylan-slot
  sealed constant slot %undo-command :: false-or (<command>) = nil ,
    :init-keyword :undo-command)) (declare (dylan-modifiers open abstract primary)))

(defmethod command-undoable?
    ((command <basic-undoable-command>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod undo-command
    ((command <basic-undoable-command>)) (declare (dylan-results &rest values))
  (when (%undo-command command)
    (execute-command (%undo-command command))))

(defmethod redo-command
    ((command <basic-undoable-command>)) (declare (dylan-results &rest values))
  (execute-command command))


; A functional command has a function and some arguments, and isn't undoable.
; The first argument to the function is always the server (e.g., DUIM frame).
(defclass <functional-command> (<basic-command>) ((dylan-slot
  sealed constant slot command-function ,
    :required-init-keyword :function) (dylan-slot
  sealed constant slot command-arguments = #[] ,
    :init-keyword :arguments)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<functional-command>))
(define-domain initialize sealed <functional-command>)

(defmethod make
    ((class (eql <command>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (command <functional-command>)))
  (apply make <functional-command> initargs))

(defmethod =
    ((command1 <functional-command>) (command2 <functional-command>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (or (eq command1 command2)			;---*** what other slots should we compare?
  (and (equal (command-function command1) (command-function command2))
     (equal (command-arguments command1) (command-arguments command2)))))

(defmethod do-execute-command
    (server (command <functional-command>)) (declare (dylan-modifiers sealed)) (declare (dylan-results &rest values))
  (funcall ; Apply the command function to the server and the arguments
  apply (command-function command) server (command-arguments command)))
