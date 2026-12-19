;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ A simple harness for all of the examples

(defvar *example-frames* (make-array 0 :adjustable t :fill-pointer 0))

(defparameter *standalone-examples*
  (vector (vector #'cluim.graphing:run-bar-chart "Bar Chart")
          (vector #'run-inspector-demo "Inspector")
          (vector #'cluim.interface-builder:start-interface-builder "Interface Builder")
          (vector #'cluim.life:life "Life")
          (vector #'cluim.pente:play-pente "Pente")
          (vector #'cluim.reversi:play-reversi "Reversi")
          (vector #'cluim.scribble:scribble "Scribble (Standalone)")
          (vector #'cluim.tetris:main "Tetris")
          (vector #'cluim.tic-tac-toe:play-tic-tac-toe "Tic-Tac-Toe")))

(defun example-class-name (class)
  (if (symbolp class) class (class-name class)))

(defun find-example-class (class)
  (let ((name (example-class-name class)))
    (find name *example-frames* :test #'eq :key (lambda (example) (aref example 0)))))

(defun install-example (frame-class title)
  (check-type title string)
  (let* ((name (example-class-name frame-class))
         (example (find-example-class name)))
    (if example
        (setf (aref example 1) title)
        (vector-push-extend (vector name title) *example-frames*)))
  frame-class)

(defun start-example-frame (frame class &rest args &key frame-manager)
  (let ((example-frame
          (with-busy-cursor (frame)
            (let* ((example (find-example-class class))
                   (frame-class (if example (aref example 0) class))
                   (title (if example (aref example 1) "Example"))
                   (manager (or frame-manager (frame-manager frame)))
                   (options (copy-list args)))
              (remf options :frame-manager)
              (when manager (setf options (list* :frame-manager manager options)))
              (with-frame-manager (manager)
                (apply #'make-instance frame-class :owner frame :title title options))))))
    (start-frame example-frame)
    example-frame))

(defun sorted-examples ()
  (sort (concatenate 'vector *example-frames* *standalone-examples*)
        #'string< :key (lambda (example) (aref example 1))))


;/ A frame to show them in

(define-frame examples-harness (simple-frame)
  (:pane (update frame)
    (make-instance 'push-button
                   :label "Update"
                   :activate-callback #'update-examples-harness))
  (:pane (examples frame)
    (let ((items (sorted-examples)))
      (make-instance 'list-control
                     :items items
                     :lines (max 1 (length items))
                     :label-key (lambda (example) (aref example 1))
                     :value-key (lambda (example) (aref example 0))
                     :activate-callback
                     (lambda (sheet)
                       (let ((frame (sheet-frame sheet))
                             (example (gadget-value sheet)))
                         (when example
                           (if (functionp example)
                               (funcall example :port (frame-port frame))
                               (start-example-frame frame example))))))))
  (:pane (main-layout frame)
    (vertically (:spacing 2)
      (update frame)
      (examples frame)))
  (:layout (frame) (main-layout frame)))

(defun update-examples-harness (sheet)
  (let ((frame (sheet-frame sheet)))
    (setf (gadget-items (examples frame)) (sorted-examples)))
  (values))

(defun start-examples (&key smoke)
  (let* ((frame (make-instance 'examples-harness :title "Examples"))
         (smoke-closed nil))
    (if smoke
        (start-frame
         frame
         :port (make-instance
                'cluim.barium:barium-port
                :on-open
                (lambda (port opened-frame)
                  (declare (ignore port))
                  (assert (eq frame opened-frame))
                  (assert (equalp (gadget-items (examples frame)) (sorted-examples)))
                  (barium:add-event-source
                   (barium-base:make-deferred-lambda (1/2)
                     (setf smoke-closed t)
                     (exit-frame opened-frame)))
                  (barium:add-event-source
                   (barium-base:make-deferred-lambda (5)
                     (error "Cookbook harness smoke check timed out."))))))
        (start-frame frame))
    (when smoke (assert smoke-closed))
    0))
