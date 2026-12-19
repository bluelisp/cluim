;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Presentation macros

(export '(with-output-as-presentation with-input-context))

(defmacro with-output-as-presentation ((medium object type) &body body)
  "Rebind MEDIUM to collect BODY's drawings in a single selectable record."
  `(do-with-output-as-presentation ,medium ,object ,type (lambda (,medium) ,@body)))

(defmacro with-input-context ((type &key tag override) &body body)
  `(do-with-input-context ,type ,override (lambda () ,@body) ,tag))
