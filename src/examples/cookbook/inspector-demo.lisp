(in-package #:cluim.examples)

(export '(make-inspector-demo run-inspector-demo))

(defun make-inspector-demo (&key (width 320) (height 300) (icon-size 12))
  "Build a generic inspector example with a scrollable control layout."
  (let* ((icon (make-pattern (loop for y below icon-size
                                  collect (loop for x below icon-size
                                                collect (if (or (= x y) (= (+ x y) (1- icon-size))) 1 0)))
                             (vector (make-rgb-color 0 0 0 :opacity 0) #x245bb4)))
         (help (make-instance 'label :label "Reset to Mixed" :width 250 :height 20))
         (result (make-instance 'label :label "Change a value" :height 20))
         (choice (make-instance 'segmented-choice :items '("One" "Two" "Three")
                                :value "Two" :test #'equal
                                :documentation-key (lambda (item) (format nil "Select ~A" item))))
         (colors (make-instance 'color-choice :colors (list +white+ +black+ +blue+ :transparent)
                                :value +gadget-mixed-value+ :width 260))
         (opacity (make-instance 'slider :appearance :compact :label "Opacity" :value-range '(0 1)
                                 :value 3/4 :increment 1/100
                                 :value-formatter (lambda (value) (format nil "~D%" (round (* 100 value))))))
         (reset (make-instance 'push-button :appearance :compact :icon icon
                               :documentation "Reset to Mixed"))
         (select (make-instance 'push-button :appearance :compact :icon icon :label "Select Two"
                                :documentation "Select the second segment")))
    (setf (gadget-activate-callback reset)
          (lambda (button)
            (declare (ignore button))
            (setf (gadget-value choice) +gadget-mixed-value+
                  (gadget-value colors) +gadget-mixed-value+))
          (gadget-activate-callback select)
          (lambda (button)
            (declare (ignore button))
            (setf (gadget-value choice) "Two"))
          (gadget-value-changing-callback opacity)
          (lambda (slider) (setf (gadget-label result) (format nil "Preview ~D%"
                                                            (round (* 100 (gadget-value slider))))))
          (gadget-value-changed-callback opacity)
          (lambda (slider) (setf (gadget-label result) (format nil "Committed ~D%"
                                                            (round (* 100 (gadget-value slider)))))))
    (let* ((controls (make-instance 'column-layout :padding 8 :spacing 9
                                    :children (list (make-instance 'row-layout :spacing 6
                                                                   :children (list reset select))
                                                    (make-instance 'label :label "Choice")
                                                    choice (make-instance 'label :label "Color")
                                                    colors opacity result)))
           (scroller (make-instance 'scroller-pane :contents controls :scroll-bars :both)))
      (make-instance 'simple-frame :title "CLUIM Inspector" :width width :height height
                     :pointer-documentation help :input-focus reset
                     :layout (make-instance 'column-layout :children (list scroller help))))))

(defun run-inspector-demo (&key port (width 320) (height 300) (icon-size 12))
  "Open the inspector on PORT, or use the default port when omitted."
  (let ((frame (make-inspector-demo :width width :height height :icon-size icon-size)))
    (if port (start-frame frame :port port) (start-frame frame))))
