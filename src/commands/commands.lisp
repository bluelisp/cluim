;;; Module:       commands-internals
;;; Synopsis:     Commands protocols and basic classes
;;; Author:       Scott McKay, Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(command basic-command basic-undoable-command functional-command
          command-client command-server command-invoker command-results-to
          command-function command-arguments command-undoable-p undo-command redo-command
          make-command execute-command-type execute-command do-execute-command
          command-results command-results-available-p wait-for-command-results command-equal))

;/ Command protocol

(defclass command () ())

(deftype command-oid () '(or command function class symbol cons))

(defgeneric make-command
    (command-type &rest initargs
     &key client server invoker results-to &allow-other-keys))

(defgeneric execute-command-type
    (command-type &rest initargs
     &key client server invoker results-to &allow-other-keys))			;--- should be (results :: false-or(<command-results>))
(defgeneric execute-command
    (command))
(defgeneric do-execute-command
    (server command))

(defgeneric command-client
    (command))
(defgeneric command-server
    (command))
(defgeneric command-invoker
    (command))
(defgeneric command-results-to
    (command))

(defgeneric command-undoable-p
    (command))
(defgeneric undo-command
    (command))
(defgeneric redo-command
    (command))


;/ Command results

(defclass command-results () ())

(defgeneric command-results
    (results))
(defgeneric command-results-available-p
    (results))
(defgeneric wait-for-command-results
    (results &key timeout))


;/ Default methods for <command>

(defmethod make-command
    ((command-type class) &rest initargs
     &key client server invoker results-to &allow-other-keys)
  (declare (ignore client server invoker results-to))
  (unless (subtypep command-type 'command)
    (error "Not a command class: ~S" command-type))
  (apply #'make-instance command-type initargs))

;; Accept a class name wherever Dylan takes a class object.
(defmethod make-command
    ((command-type symbol) &rest initargs &key &allow-other-keys)
  (apply #'make-command (find-class command-type) initargs))

(defmethod execute-command-type
    ((command command) &rest initargs
     &key client server invoker results-to &allow-other-keys)			;--- should be (results :: false-or(<command-results>))
  (declare (ignore initargs client server invoker results-to))
  (execute-command command))

(defmethod execute-command-type
    ((command-type class) &rest initargs
     &key client server invoker results-to &allow-other-keys)			;--- should be (results :: false-or(<command-results>))
  (declare (ignore client server invoker results-to))
  (let ((command (apply #'make-command command-type initargs)))
    (execute-command command)))

(defmethod execute-command-type
    ((command-type symbol) &rest initargs &key &allow-other-keys)
  (apply #'execute-command-type (find-class command-type) initargs))

(defmethod execute-command-type
    ((command-type cons) &rest initargs
     &key client server invoker results-to &allow-other-keys)			;--- should be (results :: false-or(<command-results>))
  (declare (ignore client server invoker results-to))
  (let* ((initargs (append initargs (cdr command-type)))
         (command-type (car command-type))
         (command (apply #'make-command command-type initargs)))
    (execute-command command)))

(defmethod execute-command
    ((command command))
  ; Ask the server to execute the command
  (do-execute-command (command-server command) command))


; By default, we have a single-thread model where the client, server,
; invoker, and results-to are all the same.  Concrete subclasses of
; <command> must implement a method for 'command-server'.
(defmethod command-client
    ((command command))
  (command-server command))

(defmethod command-invoker
    ((command command))
  (command-server command))

(defmethod command-results-to
    ((command command))
  (command-invoker command))


(defmethod command-undoable-p
    ((command command))
  nil)


;/ Default methods for <function>

; No applicable methods if you try to 'make' a function command type
;; CLOS has no sealed domains; MAKE-COMMAND checks class membership.

(defmethod execute-command-type
    ((function function) &rest initargs
     &key client server invoker results-to &allow-other-keys)			;--- should be (results :: false-or(<command-results>))
  (declare (ignore initargs client invoker results-to))
  (funcall function server))

(defmethod execute-command
    ((function function))
  (execute-command-type function))


(defmethod command-client
    ((command function))
  nil)

(defmethod command-server
    ((command function))
  nil)

(defmethod command-invoker
    ((command function))
  nil)

(defmethod command-results-to
    ((command function))
  nil)


(defmethod command-undoable-p
    ((command function))
  nil)


;/ Simple command classes

(defclass basic-command (command)
  ((command-client :initform nil :accessor command-client
                   :initarg :client)
   (command-server :initform (error "Command requires :SERVER.") :reader command-server
                   :initarg :server)
   (command-invoker :initform nil :accessor command-invoker
                    :initarg :invoker)
   (command-results-to :initform nil :accessor command-results-to
                       :initarg :results-to)))

(defmethod initialize-instance :after
    ((command basic-command) &key client server invoker results-to)
  (unless client (setf (command-client command) server))
  (unless invoker (setf (command-invoker command) server))
  (unless results-to (setf (command-results-to command) (or invoker server))))


(defclass basic-undoable-command (basic-command)
  ((%undo-command :initform nil :reader %undo-command
                  :initarg :undo-command)))

(defmethod command-undoable-p
    ((command basic-undoable-command))
  t)

(defmethod undo-command
    ((command basic-undoable-command))
  (when (%undo-command command)
    (execute-command (%undo-command command))))

(defmethod redo-command
    ((command basic-undoable-command))
  (execute-command command))


; A functional command has a function and some arguments, and isn't undoable.
; The first argument to the function is always the server (e.g., DUIM frame).
(defclass functional-command (basic-command)
  ((command-function :initform (error "Command requires :FUNCTION.") :reader command-function
                     :initarg :function)
   (command-arguments :initform #() :reader command-arguments
                      :initarg :arguments)))

;; Dispatch on the class object through the command factory, not CL:MAKE-INSTANCE.
(defmethod make-command
    ((class (eql (find-class 'command))) &rest initargs &key &allow-other-keys)
  (apply #'make-instance 'functional-command initargs))

;; CL:= is restricted to numbers. Compare argument sequences element by element.
(defgeneric command-equal (command1 command2))
(defmethod command-equal (command1 command2) (eq command1 command2))
(defmethod command-equal
    ((command1 functional-command) (command2 functional-command))
  (or (eq command1 command2)			;---*** what other slots should we compare?
      (and (equal (command-function command1) (command-function command2))
           (equal (coerce (command-arguments command1) 'list)
                  (coerce (command-arguments command2) 'list)))))

(defmethod do-execute-command
    (server (command functional-command))
  ; Apply the command function to the server and the arguments
  (apply (command-function command) server (coerce (command-arguments command) 'list)))
