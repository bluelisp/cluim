;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Splitters

(define-protocol <<splitter-protocol>>
  getter (gadget-ratios
    gadget :: <abstract-gadget>) (=> ratios :: (false-or <sequence>))
  setter (gadget-ratios-setter
    ratios :: (false-or <sequence>) gadget :: <abstract-gadget>)
 (=> ratios :: (false-or <sequence>)))

(defclass <splitter> (<layout> <basic-gadget>) ((dylan-slot
  ; Initial set of layout ratios for the splitter
  slot gadget-ratios :: false-or (<sequence>) = nil ,
    :init-keyword :ratios) (dylan-slot
  ; This callback gets called when the split box is clicked on;
  ; the callback is responsible for doing the actual splitting
  sealed slot splitter-split-box-callback :: <callback-type> = nil ,
    :init-keyword :split-box-callback) (dylan-slot
  ; This callback gets called after a draggable border has been
  ; moved and after the relayout has been done
  sealed slot splitter-split-bar-moved-callback :: <callback-type> = nil ,
    :init-keyword :split-bar-moved-callback) (dylan-slot
  sealed slot %horizontal-split-box? = t ,
    :init-keyword :horizontal-split-box?) (dylan-slot
  sealed slot %vertical-split-box? = t ,
    :init-keyword :vertical-split-box?)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((pane <splitter>) &key (split-box? $unsupplied)) (declare (dylan-results))
  (next-method)
  (when (supplied? split-box?)
    (setf (%horizontal-split-box? pane) split-box?)
    (setf (%vertical-split-box? pane) split-box?)))


; Arranges kids in a row, allows a vertical split box
(defclass <row-splitter> (<splitter>) ((dylan-slot
  keyword :horizontal-split-box? = nil) (dylan-slot
  keyword :vertical-split-box? = t)) (declare (dylan-modifiers open abstract)))

; Arranges kids in a column, allows a horizontal split box
(defclass <column-splitter> (<splitter>) ((dylan-slot
  keyword :horizontal-split-box? = t) (dylan-slot
  keyword :vertical-split-box? = nil)) (declare (dylan-modifiers open abstract)))


(defmethod execute-split-box-callback
    ((gadget <splitter>) client id box) (declare (dylan-results))
  (ignore client id)
  (let ((callback (splitter-split-box-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget box))
  (t
    (do-execute-split-box-callback gadget client id box))))

(defmethod do-execute-split-box-callback
    ((gadget <splitter>) client id box) (declare (dylan-results))
  (ignore client id box)
  nil)

(defmethod execute-split-bar-moved-callback
    ((gadget <splitter>) client id pane1 pane2) (declare (dylan-results))
  (ignore client id)
  (let ((callback (splitter-split-bar-moved-callback gadget))))
  (cond (callback
    (execute-callback gadget callback gadget pane1 pane2))
  (t
    (do-execute-split-bar-moved-callback gadget client id pane1 pane2))))

(defmethod do-execute-split-bar-moved-callback
    ((gadget <splitter>) client id pane1 pane2) (declare (dylan-results))
  (ignore client id)
  nil)
