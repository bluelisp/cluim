;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Sheet mapping test

(defconstant $initial-selection (vector 1))

(define-frame <sheet-mapping-frame> <simple-frame>
  pane (mapping-buttons frame)
    (make <check-box>
         :items (list "One" "Two" "Three" "Four" "Five")
         :selection $initial-selection
         :value-changed-callback (lambda (gadget)
                                   (update-sheet-mapping (sheet-frame gadget))))
  pane (sheet-one frame)
    (make <radio-box> :items (list 1 2 3)
         :x 50 :y 50 :withdrawn? t)
  pane (sheet-two frame)
    (make <text-field> :text "Sheet Two"
         :x 250 :y 50 :withdrawn? nil)
  pane (sheet-three frame)
    (make <label> :label "Sheet Three"
         :x 50 :y 150 :withdrawn? t)
  pane (sheet-four frame)
    (make <progress-bar> :value 10 :value-range (range :from 0 :to 100)
         :x 250 :y 150 :withdrawn? t)
  pane (sheet-five frame)
    (make <push-button> :label "Sheet Five"
         :x 50 :y 250 :withdrawn? t)
  pane (pinboard frame)
    (make <pinboard-layout>
         :width 400 :height 300
         :children (vector (sheet-one frame)
                          (sheet-two frame)
                          (sheet-three frame)
                          (sheet-four frame)
                          (sheet-five frame)))
  pane (main-layout frame)
    (vertically :spacing 5 :x-alignment :|centre|
      (mapping-buttons frame)
      (with-border :type :|sunken|
        (pinboard frame)))
  (layout frame) (main-layout frame))

(defmethod update-sheet-mapping
    ((frame <sheet-mapping-frame>)) (declare (dylan-results))
  (let ((buttons (mapping-buttons frame))))
  (let ((pinboard (pinboard frame))))
  (let ((selection (gadget-selection buttons))))
  (loop for child in sheet-children (pinboard) ,
       index from 0 do
    (let ((mapped? (member? index selection))))
    (setf (sheet-withdrawn? child) (not mapped?)))
  (relayout-children pinboard)
  (loop for child in sheet-children (pinboard) ,
       index from 0 do
    (let ((mapped? (member? index selection))))
    (cond (mapped?
      (setf (sheet-mapped? child) t)))))

(install-test <sheet-mapping-frame> "Sheet mapping")
