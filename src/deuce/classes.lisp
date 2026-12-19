;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Protocol classes

(defclass <bp> (<stream-position>) () (declare (dylan-modifiers abstract))) ; _not_ open!

(defclass <line> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <interval> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <node> (<interval>) () (declare (dylan-modifiers open abstract)))

(defclass <source-container> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <section> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <command-table> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <command-set> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <mode> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <buffer> (<interval>) () (declare (dylan-modifiers open abstract)))

(defclass <window> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <editor> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <editor-frame> (<object>) () (declare (dylan-modifiers open abstract)))

(defclass <presentation> (<object>) () (declare (dylan-modifiers open abstract)))


(defclass <command-error> (<condition>) ((dylan-slot
  sealed constant slot command-error-window :: <window> ,
    :required-init-keyword :window) (dylan-slot
  sealed constant slot command-error-format-string :: false-or (<string>) = nil ,
    :init-keyword :format-string) (dylan-slot
  sealed constant slot command-error-format-arguments :: <sequence> = #[] ,
    :init-keyword :format-arguments)) (declare (dylan-modifiers open abstract primary)))
