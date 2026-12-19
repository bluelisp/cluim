;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Number graph controls

(define-frame <number-graph-frame> <simple-frame>
  pane (roots-pane frame)
    (make <check-box>
         :items (vector 1 2 3 4)
         :value (vector 1)
         :value-changed-callback (lambda (gadget)
                                   (setf (tree-control-roots (tree-pane frame))
                                     (sort (gadget-value gadget)))
                                   (setf (tree-control-roots (tree-graph-pane frame))
                                     (sort (gadget-value gadget)))
                                   (setf (tree-control-roots (dag-graph-pane frame))
                                     (sort (gadget-value gadget)))))
  pane (tree-pane frame)
    (make <tree-control>
         :roots (vector 1)
         :depth 2
         :children-generator (lambda (x) (vector (* x 2) (+ (* x 2) 1)))
         :min-height 150 :min-width 250)
  pane (tree-graph-pane frame)
    (make <graph-control>
         :graph-type :|tree|
         :roots (vector 1)
         :depth 2
         :children-generator (lambda (x) (vector (* x 2) (+ (* x 2) 1)))
         :min-height 150 :min-width 250)
  pane (dag-graph-pane frame)
    (make <graph-control>
         :graph-type :|dag|
         :roots (vector 1)
         :depth 2
         :children-generator (lambda (x) (vector (* x 2) (+ (* x 2) 1)))
         :min-height 150 :min-width 250)
  pane (main-layout frame)
    (vertically :spacing 2
      (roots-pane frame)
      (make <separator>)
      (tree-pane frame)
      (tree-graph-pane frame)
      (dag-graph-pane frame))
  (layout frame) (main-layout frame))


;/ Class graph controls

(define-frame <class-graph-frame> <simple-frame>
  pane (tree-pane frame)
    (make <tree-control>
         :roots (vector <graph-control>)
         :depth 2
         :activate-callback tab-control-activate-callback
         :children-generator direct-superclasses
         :label-key (lambda (c) (as <string> (debug-name c)))
         :min-height 150 :min-width 250)
  pane (tree-graph-pane frame)
    (make <graph-control>
         :graph-type :|tree|
         :roots (vector <graph-control>)
         :depth 2
         :activate-callback tab-control-activate-callback
         :children-generator direct-superclasses
         :label-key (lambda (c) (as <string> (debug-name c)))
         :min-height 150 :min-width 250)
  pane (dag-graph-pane frame)
    (make <graph-control>
         :graph-type :|dag|
         :roots (vector <graph-control>)
         :depth 2
         :activate-callback tab-control-activate-callback
         :children-generator direct-superclasses
         :label-key (lambda (c) (as <string> (debug-name c)))
         :min-height 150 :min-width 250)
  pane (main-layout frame)
    (vertically :spacing 2
      (tree-pane frame)
      (tree-graph-pane frame)
      (dag-graph-pane frame))
  (layout frame) (main-layout frame))


;/ Install the test

(defparameter $graph-control-tests (vector (vector "Number graphs" <number-graph-frame>)
           (vector "Class graphs" <class-graph-frame>)))

(define-frame <graph-control-frame> <simple-frame>
  pane (examples frame)
    (make <list-control>
         :scroll-bars :|none|
         :documentation "Double-click on a test name to run it"
         :items $graph-control-tests
         :lines (size $graph-control-tests)
         :label-key first
         :activate-callback (lambda ((gadget <gadget>))
                              (let ((frame (sheet-frame gadget))))
                              (let ((value (gadget-value gadget))))
                              (let ((title (first value))))
                              (let ((class (second value))))
                              (let ((test-frame (make class :title title :owner frame))))
                              (start-frame test-frame)))
  pane (main-layout frame)
    (examples frame)
  (layout frame) (main-layout frame))

(install-test <graph-control-frame> "Graph controls")
