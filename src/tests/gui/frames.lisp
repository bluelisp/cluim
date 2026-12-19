;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM testing code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Frame tests

(define-frame <abstract-test-frame> abstract <frame>
  constant slot frame-destroyed-callback :: (equal (false-or <function>) nil) ,
    :init-keyword :destroyed-callback)

(defmethod frame-can-exit?
    ((frame <abstract-test-frame>)) (declare (dylan-results (can-exit? <boolean>)))
  (notify-user "Really exit?" :frame frame :style :|question|))

(defmethod handle-event
    ((frame <abstract-test-frame>) (event <frame-created-event>)) (declare (dylan-results))
  (notify-user (format-to-string "Frame %= created" frame)))

(defmethod handle-event
    ((frame <abstract-test-frame>) (event <frame-mapped-event>)) (declare (dylan-results))
  (notify-user (format-to-string "Frame %= mapped" frame)))

(defmethod handle-event
    ((frame <abstract-test-frame>) (event <frame-unmapped-event>)) (declare (dylan-results))
  (notify-user (format-to-string "Frame %= unmapped" frame)))

(defmethod handle-event
    ((frame <abstract-test-frame>) (event <frame-exited-event>)) (declare (dylan-results))
  (notify-user (format-to-string "Frame %= exited" frame)))

(defmethod handle-event
    ((frame <abstract-test-frame>) (event <application-exited-event>)) (declare (dylan-results))
  (notify-user (format-to-string "Application %= exited" frame)))

(defmethod handle-event
    ((frame <abstract-test-frame>) (event <frame-destroyed-event>)) (declare (dylan-results))
  (let ((callback (frame-destroyed-callback frame))))
  (notify-user (format-to-string "Frame %= destroyed" frame))
  (cond (callback
    (callback frame))))

(define-frame <test-simple-frame> <abstract-test-frame> , <simple-frame>)

(define-frame <test-dialog-frame> <abstract-test-frame> , <dialog-frame>)


;/ Frame tests

(define-frame <frame-test-frame> <simple-frame>
  slot frame-test-frame :: (equal (false-or <frame>) nil)
  pane (frame-type-pane frame)
    (make <radio-box>
         :orientation :|vertical|
         :items (vector (pair "Simple Frame" <test-simple-frame>)
                       (pair "Dialog" <test-dialog-frame>))
         :value-changed-callback (lambda (gadget)
                                   (let ((enabled? (eq (gadget-value gadget) <test-simple-frame>))))
                                   (setf (gadget-enabled? (frame-extras-pane frame)) enabled?))
         :label-key head
         :value-key tail)
  pane (frame-title-pane frame)
    (make <text-field> :text "My Frame")
  pane (frame-extras-pane frame)
    (make <check-box>
         :orientation :|vertical|
         :items (vector (pair "Menu Bar" :|menu-bar|)
                       (pair "Tool Bar" :|tool-bar|)
                       (pair "Status Bar" :|status-bar|))
         :label-key head
         :value-key tail)
  pane (frame-layout-pane frame)
    (make <radio-box>
         :orientation :|vertical|
         :items (vector (pair "None" nil)
                       (pair "Button" <button>)
                       (pair "Tree" <tree-control>))
         :label-key head
         :value-key tail)
  pane (frame-x-pane frame)
    (make <text-field> :value-type <integer> :value 0)
  pane (frame-y-pane frame)
    (make <text-field> :value-type <integer> :value 100)
  pane (frame-width-pane frame)
    (make <text-field> :value-type <integer> :value 200)
  pane (frame-height-pane frame)
    (make <text-field> :value-type <integer> :value 300)
  pane (make-frame-button frame)
    (make <push-button>
         :label "Make the frame"
         :activate-callback (lambda (gadget)
                              (frame-test-make-frame (sheet-frame gadget))))
  pane (update-frame-button frame)
    (make <push-button>
         :label "Update it"
         :enabled? nil
         :activate-callback (lambda (gadget)
                              (frame-test-update-frame (sheet-frame gadget)))
         :default? t)
  pane (main-layout frame)
    (vertically :y-spacing 4
      (make <table-layout>
           :columns 2
           :x-alignment (list :|right| :|left|)
           :y-alignment :|center|
           :y-spacing 5
           :children (vector (make <label> :label "Frame type:")
                            (frame-type-pane frame)
                            (make <label> :label "Title:")
                            (frame-title-pane frame)
                            (make <label> :label "Gadgets:")
                            (frame-extras-pane frame)
                            (make <label> :label "Layout:")
                            (frame-layout-pane frame)
                            (make <label> :label "X:")
                            (frame-x-pane frame)
                            (make <label> :label "Y:")
                            (frame-y-pane frame)
                            (make <label> :label "Width:")
                            (frame-width-pane frame)
                            (make <label> :label "Height:")
                            (frame-height-pane frame)))
      (make <separator>)
      (horizontally :spacing 4
        (make-frame-button frame)
        (update-frame-button frame)))
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>))

(defmethod frame-test-make-frame ((frame <frame-test-frame>)) (declare (dylan-results))
  (let ((x (gadget-value (frame-x-pane frame)))))
  (let ((y (gadget-value (frame-y-pane frame)))))
  (let ((width (gadget-value (frame-width-pane frame)))))
  (let ((height (gadget-value (frame-height-pane frame)))))
  (let ((title (gadget-value (frame-title-pane frame)))))
  (let ((class (gadget-value (frame-type-pane frame)))))
  (let ((extras (gadget-value (frame-extras-pane frame)))))
  (let ((layout-option (gadget-value (frame-layout-pane frame)))))
  (let ((status-bar (and (member? :|status-bar| extras) (make <status-bar>)))))
  (let ((tool-bar (and (member? :|tool-bar| extras)
        (make <tool-bar>
               :child (horizontally
                        (make <button> :label "Shortcut...")))))))
  (let ((menu-bar (cond ((member? :|menu-bar| extras)
        (let ((menu (make <menu>
                 :label "Menu"
                 :children (vector (make <menu-box> :items (list 1 2 3)))))))
        (make <menu-bar> :children (vector menu)))))))
  (let ((layout (dylan-select layout-option
        <button> =>
          (make <button> :label "Press Me!")
        <tree-control> =>
          (make <tree-control>
               :roots (list 1)
               :children-generator (lambda (x)
                                    (vector (* x 2) (+ 1 (* x 2)))))
        nil =>
          nil))))
  (let ((new-frame (make class
           :owner frame
           :title title
           :layout layout
           :menu-bar menu-bar :tool-bar tool-bar :status-bar status-bar
           :x x :y y :width width :height height
           :destroyed-callback (lambda (test-frame)
                                 (setf (gadget-enabled? (update-frame-button frame)) nil))))))
  (setf (frame-test-frame frame) new-frame)
  (setf (gadget-enabled? (update-frame-button frame)) t)
  (start-frame new-frame))

(defmethod frame-test-update-frame ((frame <frame-test-frame>)) (declare (dylan-results))
  (let ((x (gadget-value (frame-x-pane frame)))))
  (let ((y (gadget-value (frame-y-pane frame)))))
  (let ((width (gadget-value (frame-width-pane frame)))))
  (let ((height (gadget-value (frame-height-pane frame)))))
  (let ((title (gadget-value (frame-title-pane frame)))))
  (let ((class (gadget-value (frame-type-pane frame)))))
  (let ((extras (gadget-value (frame-extras-pane frame)))))
  (let ((layout-option (gadget-value (frame-layout-pane frame)))))
  (let ((test-frame (frame-test-frame frame))))
  (setf (frame-title test-frame) title)
  (let ((current-layout-option (dylan-select frame-layout (test-frame) by instance?
        <button> => <button>
        <tree-control> => <tree-control>
        otherwise => nil))))
  (cond ((not (equal layout-option current-layout-option))
    (let ((layout (dylan-select layout-option
          <button> =>
            (make <button> :label "Press Me!")
          <tree-control> =>
            (make <tree-control>
                 :roots (list 1)
                 :children-generator (lambda (x)
                                      (vector (* x 2) (+ 1 (* x 2)))))
          nil =>
            nil))))
    (setf (frame-layout test-frame) layout)))
  (cond ((and x y)
    (set-frame-position test-frame x y)))
  (cond ((and width height)
    (set-frame-size test-frame width height))))


;/ Multiple layout frame

(define-frame <multiple-layout-frame> <simple-frame>
  slot (equal current-layout :|debugging|)
  pane (file-menu frame)
    (make <menu>
         :label "File"
         :children (vector (switch-button frame)
                          (exit-button frame)))
  pane (switch-button frame)
    (make <menu-button>
         :label "Switch layouts"
         :activate-callback (lambda (button)
                              (dylan-select frame . current-layout
                                 :|debugging| =>
                                   (setf (current-layout frame) :|interacting|)
                                   (setf (frame-layout frame) (interacting-layout frame))
                                 :|interacting| =>
                                   (setf (current-layout frame) :|debugging|)
                                   (setf (frame-layout frame) (debugging-layout frame)))))
  pane (exit-button frame)
    (make <menu-button>
         :label "Exit"
         :activate-callback (lambda (button)
                              (exit-frame (sheet-frame button))))
  pane (context-pane frame)
    (make <drawing-pane>
         :display-function
           (lambda (pane medium region)
             (draw-text medium "[Error message]" 0 0
                       :align-x :|left| :align-y :|top|)))
  pane (stack-pane frame)
    (make <drawing-pane>
         :display-function
           (lambda (pane medium region)
             (draw-text medium "[Stack trace]" 0 0
                       :align-x :|left| :align-y :|top|)))
  pane (source-pane frame)
    (make <drawing-pane>
         :display-function
           (lambda (pane medium region)
             (draw-text medium "[Source code]" 0 0
                       :align-x :|left| :align-y :|top|)))
  pane (interactor-pane frame)
    (make <drawing-pane>
         :display-function
           (lambda (pane medium region)
             (draw-text medium "[Interactor]" 0 0
                       :align-x :|left| :align-y :|top|))
         :height $fill)
  pane (message-pane frame)
    (make <drawing-pane>
         :display-function
           (lambda (pane medium region)
             (draw-text medium "[Other messages]" 0 0
                       :align-x :|left| :align-y :|top|)))
  pane (debugging-layout frame)
    (vertically
      (with-border :type :|sunken| (context-pane frame))
      (horizontally
        (with-border :type :|sunken| (stack-pane frame))
        (with-border :type :|sunken| (source-pane frame)))
      (with-border :type :|sunken| (interactor-pane frame))
      (with-border :type :|sunken| (message-pane frame)))
  pane (interacting-layout frame)
    (vertically
      (with-border :type :|sunken| (interactor-pane frame))
      (with-border :type :|sunken| (message-pane frame)))
  (layout frame)
    (debugging-layout frame)
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame)))
  keyword (equal :width 300)
  keyword (equal :height 400))


(funcall ;/ Install the tests

install-test <frame-test-frame> "Frames")
(install-test <multiple-layout-frame> "Multiple layout frame")
