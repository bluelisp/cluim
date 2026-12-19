;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     An interactive test-suite for DUIM objects
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Border tests

(define-frame <border-test-frame> <simple-frame>
  pane (flat-border frame)
    (with-border :type :|flat| (make-ellipse-with-space))
  pane (raised-border frame)
    (with-border :type :|raised| (make-ellipse-with-space))
  pane (sunken-border frame)
    (with-border :type :|sunken| (make-ellipse-with-space))
  pane (ridge-border frame)
    (with-border :type :|ridge| (make-ellipse-with-space))
  pane (groove-border frame)
    (with-border :type :|groove| (make-ellipse-with-space))
  pane (group-box-border frame)
    (grouping "Test") (make <ellipse-pane>))
  (layout frame)
    (make <table-layout>
         :columns 2
         :height 500
         :x-alignment (vector :|right| :|left|) :y-alignment :|center|
         :x-spacing 4 :y-spacing 4
         :children (vector (make <label> :label "Flat:")
                          (flat-border frame)
                          (make <label> :label "Raised:")
                          (raised-border frame)
                          (make <label> :label "Sunken:")
                          (sunken-border frame)
                          (make <label> :label "Ridged:")
                          (ridge-border frame)
                          (make <label> :label "Groove:")
                          (groove-border frame)
                          (make <label> :label "Group:")
                          (group-box-border frame)))
end frame <border-test-frame>

(defun make-ellipse-with-space
    () (declare (dylan-results (sheet <sheet>)))
  (with-spacing :spacing 4
    (make <ellipse-pane>)))

(install-test <border-test-frame> "Borders")
