;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ A simple harness for all of the examples

(defparameter *example-frames* (make <stretchy-vector>))

(defmethod find-example-class ((class <class>))
  (block return
    (loop for example in *example-frames* do
      (cond ((equal (aref example 0) class)
        (return example))))))

(defmethod install-example
    ((frame-class <class>) (title <string>))
  (let ((example (find-example-class frame-class))))
  (cond (example
    (setf (aref example 1) title))
  (t
    (add! *example-frames* (vector frame-class title))))
  frame-class)

(defmethod start-example-frame
    ((frame <frame>) (class <class>)
     &rest args
     &key :frame-manager framem)
 (declare (dylan-results (example-frame <frame>)))
  (let ((example-frame (with-busy-cursor frame
        (let ((example (find-example-class class))))
        (let ((frame-class (aref example 0))))
        (let ((title (aref example 1))))
        (let ((example-frame (cond (example
              (apply make frame-class :owner frame :title title args))
            (t
              (apply make class :owner frame :title "Example" args))))))
        (setf (frame-mapped? example-frame) t)
        example-frame))))
  (start-frame example-frame)
  example-frame)

(defmethod sorted-example-frames ()
  (sort *example-frames*
       :test (lambda (example1 example2)
               (< (aref example1 1) (aref example2 1)))))


;/ A frame to show them in

(define-frame <examples-harness> <simple-frame>
  pane (update frame)
    (make <push-button>
              :label "Update"
              :activate-callback update-examples-harness)
  pane (examples frame)
    (make <list-control>
         :items (sorted-example-frames)
         :label-key second
         :value-key first
         :activate-callback (lambda ((sheet <sheet>))
                              (let ((frame (sheet-frame sheet))))
                              (let ((example (gadget-value sheet))))
                              (start-example-frame frame example)))
  pane (main-layout frame)
    (vertically :spacing 2
      (update frame)
      (examples frame))
  (layout frame) (main-layout frame))

(defmethod update-examples-harness
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (setf (gadget-items (examples frame)) (sorted-example-frames)))

(defmethod start-examples
    () (declare (dylan-results (status-code <integer>)))
  (let ((frame (make <examples-harness> :title "Examples"))))
  (start-frame frame))
