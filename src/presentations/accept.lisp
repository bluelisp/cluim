;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ 'accept' and friends

; A list of conses
(defparameter *input-context* (list) (declare (dylan-modifiers thread)) (declare (dylan-type *input-context* <list>)))

(defun input-context-type
    (context-entry) (declare (dylan-modifiers inline)) (declare (dylan-results (type <type>)))
  (head context-entry))

(defun input-context-tag
    (context-entry) (declare (dylan-modifiers inline)) (declare (dylan-results (tag <function>)))
  (tail context-entry))


(defgeneric sheet-accept
    ((sheet <sheet>) (type <type>) (view <view>)
     &key default (default-type (false-or <type>)) provide-default
          prompt prompt-mode))
 (=> object type :: (false-or <type>))

(defun accept
    ((type <type>) (sheet <sheet>)
     &key (view (false-or <view>) nil)
          (default $unsupplied) (default-type (false-or <type>) nil) (provide-default t)
          (prompt t) (prompt-mode :|normal|))
 (declare (dylan-results object (type (false-or <type>))))
  (funcall ;---*** Massage arguments...
  sheet-accept sheet type view
               :default default :default-type default-type :provide-default provide-default
               :prompt prompt :prompt-mode prompt-mode))

(defmethod sheet-accept
    ((sheet <presentation-sheet>) (type <type>) (view <view>)
     &key (default $unsupplied) (default-type (false-or <type>) nil) (provide-default t)
          (prompt t) (prompt-mode :|normal|))
 (declare (dylan-results object (type (false-or <type>)))))

(defun do-with-input-context
    (type override body-function context-function))

(defun find-applicable-presentation (...))

(defun highlight-applicable-presentation (...))
