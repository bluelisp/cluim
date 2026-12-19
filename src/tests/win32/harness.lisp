;;; Module:       win32-duim-gui-test-suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     An interactive test-suite for Win32 DUIM
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Images for use by the tests

(defparameter *bitmaps-initialized?* nil (declare (dylan-type *bitmaps-initialized?* <boolean>)))

(define-macro initialize-bitmap
  (dylan-brace (initialize-bitmap ? bitmap:name ? resource-id:expression))
    => (dylan-brace let (equal _id (as <byte-string> ? resource-id))
         let (equal _bitmap (read-image-as <win32-bitmap> _id :|bitmap|
                                     ;--- Strictly speaking, we shouldn't need to do this
                                     :width 16 :height 16))
         (when _bitmap
           ? (setf bitmap _bitmap))))

(define-macro initialize-icon
  (dylan-brace (initialize-icon ? icon:name ? resource-id:expression))
    => (dylan-brace let (equal _id (as <byte-string> ? resource-id))
         let (equal _icon (read-image-as <win32-icon> _id :|small-icon|))
         (when _icon
           ? (setf icon _icon))))

(defparameter $cut-icon nil)
(defparameter $copy-icon nil)
(defparameter $paste-icon nil)

(defparameter $wizard-icon nil)

(defparameter $location-bitmap nil)
(defparameter $prompt-bitmap nil)
(defparameter $values-bitmap nil)

(defun initialize-images ()
  (unless *bitmaps-initialized?*
    (initialize-icon $cut-icon "CUT")
    (initialize-icon $copy-icon "COPY")
    (initialize-icon $paste-icon "PASTE")
    (initialize-icon $wizard-icon "WIZARD")
    (initialize-bitmap $location-bitmap "CURRENTLOCATION")
    (initialize-bitmap $prompt-bitmap "PROMPT")
    (initialize-bitmap $values-bitmap "VALUES")
    (setf *bitmaps-initialized?* t)))

(initialize-images)


;/ A simple harness for all of the tests

(defparameter *test-frames* (make <stretchy-vector>))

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
 (declare (dylan-results (thread <thread>)))
  (with-busy-cursor frame
    (let ((test (find-test-class class))))
    (let ((frame-class (aref test 0))))
    (let ((title (aref test 1))))
    (local (local-method create-test-frame () (declare (dylan-results))
            (with-abort-restart
              (let ((test-frame (cond (test
                    (apply make frame-class :title title args))
                  (t
                    (apply make class :title "Test" args))))))
              (start-frame test-frame))))
    (make <thread>
         :name title
         :function create-test-frame)))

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
    (make <list-box>
         :documentation "Double-click on a test name to run it"
         :items (sorted-test-frames)
         :label-key second
         :value-key first
         :activate-callback (lambda ((sheet <sheet>))
                              (let ((frame (sheet-frame sheet))))
                              (let ((test (gadget-value sheet))))
                              (start-test-frame frame test)))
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
  constant slot ellipse-foreground :: <color> = $red ,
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
  constant slot pane-text-style :: <text-style> = $default-text-style ,
    :init-keyword :text-style) (dylan-slot
  keyword :min-width = 200) (dylan-slot
  keyword :min-height = 50) (dylan-slot
  keyword :max-height = 50)))

(defmethod handle-repaint
    ((pane <text-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (with-drawing-options medium :text-style (pane-text-style pane)
    (draw-text medium "abcdefgABCDEFG" 0 0 :align-y :|top|)))
