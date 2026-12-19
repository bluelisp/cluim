;;; Module:    duim-graphics-benchmarks
;;; Author:    Andy Armstrong
;;; Synopsis:  Interactive benchmarks for DUIM graphics
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ A simple harness for all of the benchmarks

(defparameter *benchmark-frames* (make <stretchy-vector>))

(defmethod find-benchmark-class ((class <class>))
  (block return
    (loop for benchmark in *benchmark-frames* do
      (cond ((equal (aref benchmark 0) class)
        (return benchmark))))))

(defmethod install-benchmark
    ((frame-class <class>) (title <string>))
  (let ((benchmark (find-benchmark-class frame-class))))
  (cond (benchmark
    (setf (aref benchmark 1) title))
  (t
    (add! *benchmark-frames* (vector frame-class title))))
  frame-class)

(defmethod start-benchmark-frame
    ((frame <frame>) (class <class>)
     &rest args
     &key :frame-manager framem)
 (declare (dylan-results (thread <thread>)))
  (with-busy-cursor frame
    (let ((benchmark (find-benchmark-class class))))
    (let ((frame-class (aref benchmark 0))))
    (let ((title (aref benchmark 1))))
    (local (local-method create-benchmark-frame () (declare (dylan-results))
            (with-abort-restart
              (let ((benchmark-frame (cond (benchmark
                    (apply make frame-class :title title args))
                  (t
                    (apply make class :title "Benchmark" args))))))
              (start-frame benchmark-frame))))
    (make <thread>
         :name title
         :function create-benchmark-frame)))

(defmethod sorted-benchmark-frames ()
  (sort *benchmark-frames*
       :test (lambda (benchmark1 benchmark2)
               (< (aref benchmark1 1) (aref benchmark2 1)))))


;/ A frame to show them in

(define-frame <benchmarks-harness> <simple-frame>
  pane (update frame)
    (make <push-button>
         :label "Update"
         :documentation "Update the list of available benchmarks"
         :activate-callback update-benchmarks-harness)
  pane (benchmarks frame)
    (progn
      (let ((frames (sorted-benchmark-frames))))
      (make <list-box>
           :documentation "Double-click on a benchmark name to run it"
           :items frames
           :lines (size frames)
           :label-key second
           :value-key first
           :activate-callback (lambda ((sheet <sheet>))
                                (let ((frame (sheet-frame sheet))))
                                (let ((benchmark (gadget-value sheet))))
                                (start-benchmark-frame frame benchmark))))
  pane (main-layout frame)
    (vertically :spacing 2
      (update frame)
      (benchmarks frame))
  (layout frame) (main-layout frame))

(defmethod update-benchmarks-harness
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (setf (gadget-items (benchmarks frame)) (sorted-benchmark-frames)))

(defmethod start-benchmarks
    () (declare (dylan-results (status-code <integer>)))
  (let ((frame (make <benchmarks-harness> :title "Graphics Benchmarks"))))
  (setf (frame-input-focus frame) (benchmarks frame))
  (start-frame frame))
