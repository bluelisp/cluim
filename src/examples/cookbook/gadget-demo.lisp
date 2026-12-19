(in-package #:cluim.examples)

(export 'run-gadget-demo)

(defun make-gadget-demo ()
  (let ((status (make-instance 'label :label "Try a control" :width 600)))
    (flet ((report-value (gadget)
             (setf (gadget-label status) (format nil "Value: ~S" (gadget-value gadget)))))
      (let* ((push (make-button :label "Push me" :value :pressed
                                :activate-callback #'report-value))
             (check (make-button :selection-mode :multiple :label "Check me"
                                 :value-changed-callback #'report-value))
             (slider (make-instance 'slider :label "Slider" :value-range '(0 100) :value 25
                                    :value-changing-callback #'report-value
                                    :value-changed-callback #'report-value))
             (text (make-instance 'text-field :text "Edit me"
                                  :value-changing-callback #'report-value
                                  :value-changed-callback #'report-value))
             (list (make-list-box :items #("Alpha" "Beta" "Gamma") :lines 3
                                  :value-changed-callback #'report-value))
             (table (make-table-control
                     :items #(1 2 3) :lines 3 :headings #("Number" "Squared")
                     :generators (vector #'princ-to-string (lambda (n) (princ-to-string (* n n))))
                     :widths #(100 100) :value-changed-callback #'report-value))
             (tree (make-tree-control
                    :roots '(1) :depth 1 :height 100
                    :children-generator (lambda (n) (if (< n 4) (vector (* 2 n) (1+ (* 2 n))) #()))
                    :value-changed-callback #'report-value
                    :node-state-changed-callback
                    (lambda (control node) (declare (ignore node)) (report-value control))))
             (bar (make-instance 'scroll-bar :orientation :horizontal :value-range '(0 100)
                                 :slug-size 20 :value 10 :value-changed-callback #'report-value))
             (drawing (make-instance
                       'drawing-pane :width 900 :height 400
                       :display-function
                       (lambda (sheet medium region)
                         (declare (ignore sheet region))
                         (draw-rectangle medium 0 0 900 400 :color +white+ :filled t)
                         (loop for x from 0 below 900 by 30 do
                           (draw-line medium x 0 x 400 :color #xddeeff))
                         (loop for y from 0 below 400 by 25 do
                           (draw-line medium 0 y 900 y :color #xddeeff))
                         (draw-circle medium 150 100 60 :color #x7799dd :filled t)
                         (draw-text medium "Scroll this drawing" 75 105 :color +black+))))
             (scroller (make-instance 'scroller-pane :contents drawing :width 240 :height 120
                                      :scroll-bars :both))
             (basic (make-instance 'tab-control-page :label "Basic"
                                   :child (make-instance 'column-layout
                                                         :children (list push check slider text))))
             (collections (make-instance 'tab-control-page :label "Collections"
                                         :child (make-instance 'column-layout
                                                               :children (list list table tree))))
             (scrolling (make-instance 'tab-control-page :label "Scrolling"
                                       :child (make-instance 'column-layout :children (list bar scroller))))
             (tabs (make-instance 'tab-control :pages (list basic collections scrolling)
                                  :width 620 :height 340 :value-changed-callback #'report-value))
             (frame (make-instance 'simple-frame :title "CLUIM Gadget Demo" :width 640 :height 390
                                   :layout (make-instance 'column-layout :children (list status tabs)))))
        (values frame status
                (list :push push :check check :slider slider :text text :list list :table table
                      :tree tree :scroll-bar bar :scroller scroller :tabs tabs))))))

(defun run-gadget-demo ()
  "Open a window showing the portable gadgets and their callback values."
  (start-frame (make-gadget-demo)))
