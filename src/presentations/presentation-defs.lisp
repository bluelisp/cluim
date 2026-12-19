;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Presentation record protocol classes

(export '(abstract-presentation-record view textual-view +textual-view+
          *input-context* presentation-object presentation-type presentation-view
          presentation-context-type))

(defvar *input-context* nil)

(defclass abstract-presentation-record (abstract-sheet) ()
  (:documentation "The independent-extension protocol for selectable records."))

; The protocol class for all output records
;; PRESENTATION-RECORD remains the instantiable compatibility class.  Its
;; definition follows SEQUENCE-RECORD in presentation-records.lisp; independent
;; implementers can instead subclass ABSTRACT-PRESENTATION-RECORD and provide
;; these readers without inheriting any concrete history representation.
(defgeneric presentation-object (record))
(defgeneric (setf presentation-object) (object record))
(defgeneric presentation-type (record))
(defgeneric (setf presentation-type) (type record))
(defgeneric presentation-view (record))
(defgeneric presentation-context-type (record))


; The protocol class for views
(defclass view () ()
  (:documentation "Presentation view protocol. Views affect printing and prompting, not selection identity."))

(defclass textual-view (view) ())
(defvar +textual-view+ (make-instance 'textual-view))
