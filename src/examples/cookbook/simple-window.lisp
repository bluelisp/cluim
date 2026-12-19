;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ DUIM version of windows-ffi-example

(defparameter *message* "Dylan lives!")
(defparameter *title* "Simple Example")
(defparameter *long-dash-pen* (make-pen :dashes #(18 6)))

(defun draw-graphics (pane medium region)
  (declare (ignore pane region))
  (draw-text medium *message* 100 50)
  (with-drawing-options (medium :brush +green+)
    (draw-rectangle medium 20 20 70 70))
  (draw-rectangle medium 20 20 70 70 :filled nil)
  (with-drawing-options (medium :pen *long-dash-pen*)
    (draw-line medium 100 100 250 100)))

(define-frame simple-window (simple-frame)
  (:pane (drawing-surface frame)
    (make-instance 'drawing-pane
                   :display-function #'draw-graphics))
  (:pane (file-component frame)
    (make-instance 'menu-box
                   :children
                   (vector (make-instance 'menu-button :label "&New" :enabled nil)
                           (make-instance 'menu-button :label "&Open..." :enabled nil)
                           (make-instance 'menu-button :label "&Save" :enabled nil)
                           (make-instance 'menu-button :label "Save &As..." :enabled nil))))
  (:pane (print-component frame)
    (make-instance 'menu-box
                   :children
                   (vector (make-instance 'menu-button :label "&Print..." :enabled nil)
                           (make-instance 'menu-button :label "P&rint Setup..." :enabled nil))))
  (:pane (exit-button frame)
    (make-instance 'menu-button
                   :label "E&xit"
                   :activate-callback (lambda (sheet)
                                        (exit-frame (sheet-frame sheet)))))
  (:pane (file-menu frame)
    (make-instance 'menu
                   :label "&File"
                   :children (vector (file-component frame)
                                     (print-component frame)
                                     (exit-button frame))))
  (:pane (undo-button frame)
    (make-instance 'menu-button
                   :label "&Undo"
                   :enabled nil))
  (:pane (clipboard-component frame)
    (make-instance 'menu-box
                   :children
                   (vector (make-instance 'menu-button :label "Cu&t" :enabled nil)
                           (make-instance 'menu-button :label "&Copy" :enabled nil)
                           (make-instance 'menu-button :label "&Paste" :enabled nil)
                           (make-instance 'menu-button :label "Paste &Link" :enabled nil))))
  (:pane (links-button frame)
    (make-instance 'menu-button
                   :label "Lin&ks..."
                   :enabled nil))
  (:pane (edit-menu frame)
    (make-instance 'menu
                   :label "&Edit"
                   :children (vector (undo-button frame)
                                     (clipboard-component frame)
                                     (links-button frame))))
  (:pane (help-component frame)
    (make-instance 'menu-box
                   :children
                   (vector (make-instance 'menu-button :label "&Contents")
                           (make-instance 'menu-button :label "&Search for Help On...")
                           (make-instance 'menu-button :label "&How to Use Help"))))
  (:pane (about-button frame)
    (make-instance 'menu-button
                   :label "&About Example..."
                   :activate-callback (lambda (sheet)
                                        (about-example (sheet-frame sheet)))))
  (:pane (help-menu frame)
    (make-instance 'menu
                   :label "&Help"
                   :children (vector (help-component frame)
                                     (about-button frame))))
  (:layout (frame) (drawing-surface frame))
  (:menu-bar (frame)
    (make-instance 'menu-bar
                   :children (vector (file-menu frame)
                                     (edit-menu frame)
                                     (help-menu frame)))))

(defmethod about-example ((frame simple-window))
  (with-frame-manager ((frame-manager frame))
    (let* ((text-layout
             (make-instance 'column-layout
                            :x-alignment :center
                            :children
                            (vector (make-instance 'label-pane :label "Functional Objects, Inc.")
                                    (make-instance 'label-pane :label "Dylan example program")
                                    (make-instance 'label-pane :label "Version 0.0"))))
           (dialog (make-instance 'dialog-frame
                                  :layout text-layout
                                  :title "About Example"
                                  :owner frame
                                  :frame-manager (frame-manager frame)
                                  :cancel-callback nil)))
      ;; CL: START-FRAME performs the mapping requested by MAPPED?: #t in
      ;; the original and returns a portable DIALOG-FRAME, not a native dialog.
      (if (frame-port frame)
          (start-frame dialog :port (frame-port frame))
          (start-frame dialog))
      dialog)))

(install-example 'simple-window *title*)


;;; Auxiliary regression entry point; the original frame above remains the
;;; default cookbook example and is also launched by the examples harness.
(defun run-simple-window (&key smoke)
  "Open the original cookbook window. With SMOKE, paint and close automatically."
  (let ((frame (make-instance 'simple-window :title *title* :width 440 :height 300))
        (painted nil)
        (closed-by-timer nil)
        (close-scheduled nil))
    (if smoke
        (start-frame
         frame
         :port (make-instance
                'cluim.barium:barium-port
                :on-paint
                (lambda (sheet)
                  (when (and (eq sheet (drawing-surface frame)) (not close-scheduled))
                    (setf painted t close-scheduled t)
                    (barium:add-event-source
                     (barium-base:make-deferred-lambda (1/10)
                       (setf closed-by-timer t)
                       (exit-frame frame)))))
                :on-open
                (lambda (port opened-frame)
                  (declare (ignore port))
                  (assert (eq frame opened-frame))
                  (assert (typep (frame-menu-bar frame) 'menu-bar))
                  (assert (equal (map 'list #'gadget-label
                                      (sheet-children (frame-menu-bar frame)))
                                 '("&File" "&Edit" "&Help")))
                  (barium:add-event-source
                   (barium-base:make-deferred-lambda (5)
                     (error "Simple-window smoke check timed out."))))))
        (start-frame frame))
    (when smoke
      (unless (and painted closed-by-timer)
        (error "Simple-window smoke check failed (painted: ~S, timer closed: ~S)."
               painted closed-by-timer))
      t)))
