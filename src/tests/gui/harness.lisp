;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong, Shri Amit
;;; Synopsis:     An interactive test-suite for DUIM objects
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ A simple harness for all of the tests

(defparameter *test-frames* (make <stretchy-vector>))

(defparameter *use-threads?* nil (declare (dylan-type *use-threads?* <boolean>)))

(defmethod find-test-class ((class <class>))
  (block return
    (loop for test in *test-frames* do
      (cond ((equal (aref test 0) class)
        (return test))))))

(defmethod install-test
    ((frame-class <class>) (title <string>))
  (let ((test (find-test-class frame-class))))
  (cond (test
    (setf (aref test 1) title))
  (t
    (add! *test-frames* (vector frame-class title))))
  frame-class)

(defmethod start-test-frame
    ((frame <frame>) (class <class>)
     &rest args
     &key :frame-manager framem)
 (declare (dylan-results))
  (with-busy-cursor frame
    (let ((test (find-test-class class))))
    (let ((frame-class (aref test 0))))
    (let ((title (aref test 1))))
    (local (local-method create-test-frame
              (&key owner) (declare (dylan-results))
            (with-abort-restart
              (let ((test-frame (cond (test
                    (apply make frame-class :title title :owner owner args))
                  (t
                    (apply make class :title "Test" :owner owner args))))))
              (start-frame test-frame))))
    (cond (*use-threads?*
      (make <thread>
           :name title
           :function create-test-frame))
    (t
      (create-test-frame :owner frame)))))

(defmethod sorted-test-frames ()
  (sort *test-frames*
       :test (lambda (test1 test2)
               (< (aref test1 1) (aref test2 1)))))


;/ A frame to show them in

(define-frame <tests-harness> <simple-frame>
  pane (update frame)
    (make <push-button>
         :label "Update"
         :documentation "Update the list of available tests"
         :activate-callback update-tests-harness)
  pane (tests frame)
    (progn
      (let ((frames (sorted-test-frames))))
      (make <list-box>
           :documentation "Double-click on a test name to run it"
           :items frames
           :lines (size frames)
           :label-key second
           :value-key first
           :activate-callback (lambda ((sheet <sheet>))
                                (let ((frame (sheet-frame sheet))))
                                (let ((test (gadget-value sheet))))
                                (start-test-frame frame test))))
  pane (main-layout frame)
    (vertically :spacing 2
      (update frame)
      (tests frame))
  (layout frame) (main-layout frame))

(defmethod update-tests-harness
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (setf (gadget-items (tests frame)) (sorted-test-frames)))

(defmethod start-tests
    () (declare (dylan-results (status-code <integer>)))
  (let ((frame (make <tests-harness> :title "Tests"))))
  (setf (frame-input-focus frame) (tests frame))
  (or (start-frame frame) 0))


;/ A useful graphic class

(defclass <ellipse-pane> (<drawing-pane>) ((dylan-slot
  slot ellipse-foreground :: <color> = $red ,
    :init-keyword :foreground)))

(defmethod handle-repaint
    ((sheet <ellipse-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (let ((center-x (floor/ (- (+ right left) 1) 2))))
  (let ((center-y (floor/ (- (+ top bottom) 1) 2))))
  (let ((x-radius (- center-x left))))
  (let ((y-radius (- center-y top))))
  (with-drawing-options medium :brush (ellipse-foreground sheet)
    (draw-ellipse medium center-x center-y x-radius 0 0 y-radius)))


;/ A useful text class

(defclass <text-pane> (<drawing-pane>) ((dylan-slot
  slot pane-text-style :: <text-style> = $default-text-style ,
    :init-keyword :text-style) (dylan-slot
  keyword :min-width = 200) (dylan-slot
  keyword :min-height = 50) (dylan-slot
  keyword :max-height = 50)))

(defmethod handle-repaint
    ((pane <text-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (with-drawing-options medium :text-style (pane-text-style pane)
    (draw-text medium "abcdefgABCDEFG" 0 0 :align-y :|top|)))
