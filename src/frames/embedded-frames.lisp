;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Embedded frames

(defclass <basic-embedded-frame> (<basic-frame>) ((dylan-slot
  sealed slot %layout :: false-or (<sheet>) = nil ,
    :init-keyword :layout)) (declare (dylan-modifiers open abstract primary)))


(defmethod frame-menu-bar
    ((frame <basic-embedded-frame>)) (declare (dylan-results (menu-bar (singleton nil))))
  nil)

(defmethod frame-tool-bar
    ((frame <basic-embedded-frame>)) (declare (dylan-results (menu-bar (singleton nil))))
  nil)

(defmethod frame-status-bar
    ((frame <basic-embedded-frame>)) (declare (dylan-results (menu-bar (singleton nil))))
  nil)


(defclass <embedded-top-level-sheet>
    (<top-level-sheet>) () (declare (dylan-modifiers open abstract)))

(defmethod frame-top-level-sheet-class
    ((frame <basic-embedded-frame>) &key) (declare (dylan-results (class <class>)))
  <embedded-top-level-sheet>)


; Embedded frames don't have any decorations
(defmethod frame-wrapper
    ((framem <frame-manager>) (frame <basic-embedded-frame>) (sheet (false-or <sheet>)))
 (declare (dylan-results (wrapper (false-or <sheet>))))
  sheet)
