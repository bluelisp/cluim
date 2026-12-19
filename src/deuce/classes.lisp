;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Protocol classes

(defclass bp () ()) ; _not_ open!

(defclass line () ())

(defclass interval ()
  ((start :initarg :start :reader interval-start-bp)
   (end :initarg :end :reader interval-end-bp)))

(defclass node (interval) ())

(defclass source-container () ())

(defclass section () ())

(defclass command-table () ())

(defclass command-set () ())

(defclass mode () ())

(defclass buffer (interval)
  ((name :initarg :name :initform "Untitled" :accessor buffer-name)
   (read-only :initarg :read-only :initform nil :accessor buffer-read-only-p)
   (major-mode :initform nil :reader buffer-major-mode)
   (minor-modes :initform nil :reader buffer-minor-modes)
   (container :initarg :container :initform nil :reader buffer-source-container)
   (nodes :initform nil :reader buffer-nodes)
   (lines :accessor lines)
   (parse :initform nil)
   (tick :initform 0 :reader buffer-modification-tick)
   (past :initform nil :accessor past)
   (future :initform nil :accessor future)
   (saved :initform nil :accessor saved)))

(defclass window () ())

(defclass editor () ())

(defclass editor-frame () ())

(defclass presentation () ())


(define-condition command-error (error)
  ((window :initarg :window :reader command-error-window)
   (format-string :initarg :format-string :initform nil :reader command-error-format-string)
   (format-arguments :initarg :format-arguments :initform #() :reader command-error-format-arguments))
  (:report (lambda (condition stream)
             (apply #'format stream (or (command-error-format-string condition) "Deuce command error")
                    (coerce (command-error-format-arguments condition) 'list)))))
