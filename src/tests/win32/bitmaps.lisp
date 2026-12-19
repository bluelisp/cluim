;;; Module:       win32-duim-gui-test-suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Bitmaps test

(define-frame <bitmap-test-frame> <simple-frame>
  pane (%clipboard-text frame)
    (make <text-field>)
  pane (%label-pane frame)
    (make <label> :label (or $wizard-icon "Whoops, wizard icon should be here!"))
  pane (%push-button frame)
    (make <push-button> :label (or $cut-icon "X"))
  pane (%push-box frame)
    (make <push-box>
         :items (vector $cut-icon $copy-icon $paste-icon)
         :label-key identity)
  pane (%radio-box frame)
    (make <radio-box>
         :items (vector $cut-icon $copy-icon $paste-icon)
         :label-key identity)
  pane (%check-box frame)
    (make <check-box>
         :items (vector $cut-icon $copy-icon $paste-icon)
         :label-key identity)
  pane (%drawing-pane frame)
    (make <drawing-pane>
         :width 200 :height 100
         :max-width $fill :max-height $fill)
  pane (cut-button frame)
    (make <button>
         :label (or $cut-icon "X")
         :documentation "Cut"
         :activate-callback (lambda (button)
                              (frame-cut frame)))
  pane (copy-button frame)
    (make <button>
         :label (or $copy-icon "C")
         :documentation "Copy"
         :activate-callback (lambda (button)
                              (frame-copy frame)))
  pane (paste-button frame)
    (make <button>
         :label (or $paste-icon "P")
         :documentation "Paste"
         :activate-callback (lambda (button)
                              (frame-paste frame)))
  pane (rotate-button frame)
    (make <button>
         :label (or $values-bitmap ">")
         :documentation "Rotate images"
         :activate-callback (lambda (button)
                              (frame-rotate-images frame)))
  (layout frame)
    (vertically :spacing 2
      (tabling :columns 2
               :x-spacing 4 :y-spacing 6
               :x-alignment (vector :|right| :|left|) :y-alignment :|center|
        (make <label> :label "Clipboard:")
        (%clipboard-text frame)
        (make <label> :label "Label:")
        (%label-pane frame)
        (make <label> :label "Button:")
        (%push-button frame)
        (make <label> :label "Buttons:")
        (%push-box frame)
        (make <label> :label "Radio box:")
        (%radio-box frame)
        (make <label> :label "Check box:")
        (%check-box frame))
      (make <label> :label "Drawing pane:")
      (with-border :type :|sunken|
        (%drawing-pane frame)))
  (command-table frame)
    *bitmap-command-table*
  (tool-bar frame)
    (make <tool-bar>
         :child (horizontally :spacing 6
                  (horizontally :spacing 0
                    (cut-button frame)
                    (copy-button frame)
                    (paste-button frame))
                  (rotate-button frame)))
  keyword (equal :icon $paste-icon))


(define-command-table *file-command-table* *global-command-table*
  menu-item (equal "Draw &icons" frame-draw-icons) ,
    :documentation "Draw the icons"
  menu-item (equal "Draw &bitmaps" frame-draw-bitmaps) ,
    :documentation "Draw the bitmaps"
  separator
  menu-item (equal "Close" exit-frame) ,
    :documentation "Close the window")

(define-command-table *edit-command-table* *global-command-table*
  menu-item (equal "Cut" frame-cut) ,
    :image (or $cut-icon "X") ,
    :documentation "Cut to the clipboard"
  menu-item (equal "Copy" frame-copy) ,
    :image (or $copy-icon "C") ,
    :documentation "Copy to the clipboard"
  menu-item (equal "Paste" frame-paste) ,
    :image (or $paste-icon "P") ,
    :documentation "Paste from the clipboard")

(define-command-table *bitmap-command-table* *global-command-table*
  menu-item (equal "File" *file-command-table*)
  menu-item (equal "Edit" *edit-command-table*))



(defmethod frame-cut
    ((frame <bitmap-test-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (%clipboard-text frame))))
  (when (frame-copy frame)
    (setf (gadget-value gadget) "")
    t))

(defmethod frame-copy
    ((frame <bitmap-test-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (%clipboard-text frame))))
  (with-clipboard (equal clipboard gadget)
    (cond (clipboard
      (cond ((add-clipboard-data clipboard (gadget-value gadget))
        t)
      (t
        (notify-user "Failed to put text onto clipboard" :owner gadget)
        nil)))
    (t
      (notify-user "Clipboard not available" :owner gadget)
      nil))))

(defmethod frame-paste
    ((frame <bitmap-test-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (%clipboard-text frame))))
  (with-clipboard (equal clipboard gadget)
    (cond (clipboard
      (let ((text (get-clipboard-data-as <string> clipboard))))
      (cond (text
        (setf (gadget-value gadget) text)
        t)
      (t
        (notify-user "No text on clipboard" :owner gadget)
        nil)))
    (t
      (notify-user "Clipboard not available" :owner gadget)
      nil))))

(defmethod frame-rotate-images
    ((frame <bitmap-test-frame>)) (declare (dylan-results))
  (setf (gadget-label (%label-pane frame))
    (cond ((eq (gadget-label (%label-pane frame)) $paste-icon)
         $wizard-icon)
       (t
         $paste-icon)))
  (setf (gadget-label (%push-button frame))
    (cond ((eq (gadget-label (%push-button frame)) $cut-icon)
         $copy-icon)
       (t
         $cut-icon)))
  (rotate-gadget-items (%push-box frame))
  (rotate-gadget-items (%radio-box frame))
  (rotate-gadget-items (%check-box frame)))

(defmethod rotate-gadget-items
    ((gadget <collection-gadget>)) (declare (dylan-results))
  (let ((items (gadget-items gadget))))
  (setf (gadget-items gadget)
    (concatenate (copy-sequence items :start 1) (vector (aref items 0)))))

(defmethod frame-draw-icons
    ((frame <bitmap-test-frame>)) (declare (dylan-results))
  (let ((sheet (%drawing-pane frame))))
  (cond ((and (and $cut-icon $copy-icon) $paste-icon)
    (clear-box* sheet (sheet-region sheet))
    (draw-image sheet $cut-icon 10 10)
    (draw-image sheet $copy-icon 10 40)
    (draw-image sheet $paste-icon 10 70))
  (t
    (notify-user "Icons did not get loaded" :owner sheet))))

(defmethod frame-draw-bitmaps
    ((frame <bitmap-test-frame>)) (declare (dylan-results))
  (let ((sheet (%drawing-pane frame))))
  (cond ((and (and $location-bitmap $prompt-bitmap) $values-bitmap)
    (clear-box* sheet (sheet-region sheet))
    (draw-image sheet $location-bitmap 10 10)
    (draw-image sheet $prompt-bitmap 10 40)
    (draw-image sheet $values-bitmap 10 70))
  (t
    (notify-user "Bitmaps did not get loaded" :owner sheet))))



(funcall ;/ Install the test
install-test <bitmap-test-frame> "Bitmaps and Icons")
