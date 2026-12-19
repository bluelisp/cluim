;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Tab control tests

(define-frame <tab-control-frame> <simple-frame>
  slot first-tab-pages :: (equal (false-or <sequence>) nil)
  slot second-tab-pages :: (equal (false-or <sequence>) nil)
  pane (which-pages frame)
    (make <radio-box>
         :items (vector (vector "First pages" 1)
                  (vector "Second pages" 2))
         :label-key first
         :value-key second
         :value-changed-callback (lambda (gadget)
                                   (let ((frame (sheet-frame gadget))))
                                   (update-tab-control-pages frame (gadget-value gadget))))
  pane (button frame)
    (make <button>
         :activate-callback tab-control-activate-callback
         :label "Press Me")
  pane (list-box frame)
    (make <list-box>
         :activate-callback tab-control-activate-callback
         :items (range :from 1 :to 10))
  pane (tree-control frame)
    (make <tree-control>
         :roots (list 1)
         :children-generator (lambda (x) (vector (* x 2) (+ 1 (* x 2))))
         :activate-callback tab-control-activate-callback)
  pane (table-control frame)
    (make <table-control>
         :items (range :from 1 :to 10)
         :activate-callback tab-control-activate-callback
         :headings (list "Identity" "Doubled" "Squared")
         :generators (vector identity
                            (lambda (x) (+ x x))
                            (lambda (x) (* x x))))
  pane (ellipse-pane frame)
    (make <ellipse-pane>)
  pane (table-layout-pane frame)
    (make <table-layout>
         :columns 2
         :x-alignment (vector :|right| :|left|)
         :y-alignment :|center|
         :children (vector (make <label> :label "Name:")
                          (make <text-field>)
                          (make <label> :label "Organization:")
                          (make <text-field>)))
  pane (tab-control frame)
    (progn
      (let ((first-pages (vector (make <tab-control-page>
                      :label "Button" :child (button frame))
                 (make <tab-control-page>
                      :label "List Box" :child (list-box frame))
                 (make <tab-control-page>
                      :label "Layout" :child (table-layout-pane frame))))))
      (let ((second-pages (vector (make <tab-control-page>
                      :label "Tree" :child (tree-control frame))
                 (make <tab-control-page>
                      :label "Table" :child (table-control frame))
                 (make <tab-control-page>
                      :label "Ellipse" :child (ellipse-pane frame))))))
      (setf (first-tab-pages frame) first-pages)
      (setf (second-tab-pages frame) second-pages)
      (make <tab-control> :pages first-pages))
  pane (main-layout frame)
    (vertically :y-spacing 4 :height 300
      (make <table-layout>
           :columns 2
           :x-alignment (list :|right| :|left|)
           :children (vector (make <label> :label "Pages:")
                            (which-pages frame)))
      (make <separator>)
      (tab-control frame))
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>))

(defun tab-control-activate-callback
    ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (setf (frame-status-message frame)
    (format-to-string "Activated gadget: value %=" (gadget-value gadget))))

(defmethod update-tab-control-pages
    ((frame <tab-control-frame>) (value <integer>)) (declare (dylan-results))
  (let ((gadget (tab-control frame))))
  (setf (tab-control-pages gadget)
    (dylan-select value
         1 => (first-tab-pages frame)
         2 => (second-tab-pages frame))))


(funcall ;/ Install the test

install-test <tab-control-frame> "Tab controls")
