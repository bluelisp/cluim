(defpackage #:cluim.tests
  (:use #:cl #:cluim)
  (:export #:run-tests))

(in-package #:cluim.tests)

(defclass mock-port (port)
  ((events :initform nil :accessor port-events)
   (during-run :initarg :during-run :reader during-run)))

(defclass mock-medium (medium)
  ((operations :initform nil :accessor operations)))

(defmethod run-frame ((port mock-port) (frame simple-frame))
  (push (list :run frame) (port-events port))
  (funcall (during-run port) frame))

(defmethod close-frame ((port mock-port) (frame simple-frame))
  (push (list :close frame) (port-events port)))

(defmethod repaint-sheet ((port mock-port) sheet)
  (push (list :repaint sheet) (port-events port)))

(defmethod draw-text ((medium mock-medium) text x y &key color)
  (push (list :text text x y color) (operations medium)))

(defmethod draw-line ((medium mock-medium) x1 y1 x2 y2 &key color line-width dashes)
  (push (list :line x1 y1 x2 y2 color line-width dashes) (operations medium)))

(defmethod draw-rectangle ((medium mock-medium) left top right bottom &key color filled)
  (push (list :rectangle left top right bottom color filled) (operations medium)))

(defun test-layout ()
  (let* ((pane (make-instance 'drawing-pane :width 40 :height 20))
         (inner-pane (make-instance 'drawing-pane :width 50 :height 30))
         (inner (make-instance 'column-layout :children (list inner-pane)))
         (label (make-instance 'label :label "Status" :width 25 :height 10))
         (layout (make-instance 'column-layout :children (vector label pane inner)
                                               :padding 4 :spacing 3))
         (frame (make-instance 'simple-frame :title "Test frame" :width 120
                                             :height 94 :layout layout)))
    (assert (string= "Test frame" (frame-title frame)))
    (assert (= 120 (frame-width frame)))
    (assert (= 94 (frame-height frame)))
    (assert (eq layout (frame-layout frame)))
    (assert (equal (sheet-children layout) (list label pane inner)))
    (assert (equal (sheet-children inner) (list inner-pane)))
    (dolist (sheet (list layout label pane inner inner-pane))
      (assert (eq frame (sheet-frame sheet))))
    (assert (equal '(58 74) (multiple-value-list (compose-space layout))))
    (allocate-space layout 10 20 120 94)
    (assert (equal '(10 20 120 94) (multiple-value-list (sheet-bounds layout))))
    (assert (equal '(14 24 25 10) (multiple-value-list (sheet-bounds label))))
    (assert (equal '(14 37 112 35) (multiple-value-list (sheet-bounds pane))))
    (assert (equal '(14 75 112 35) (multiple-value-list (sheet-bounds inner))))
    (assert (equal '(14 75 112 35) (multiple-value-list (sheet-bounds inner-pane))))
    (allocate-space layout 10 20 120 44)
    (assert (equal '(14 24 25 10) (multiple-value-list (sheet-bounds label))))
    (assert (equal '(14 37 112 10) (multiple-value-list (sheet-bounds pane))))
    (assert (equal '(14 50 112 10) (multiple-value-list (sheet-bounds inner-pane))))))

(defun test-paint ()
  (let* ((medium (make-instance 'mock-medium))
         (region (make-rectangle 0 0 50 30))
         (dashes #(18 6))
         (seen nil)
         (pane (make-instance
                'drawing-pane :display-function
                (lambda (sheet target clip)
                  (setf seen (list sheet target clip))
                  (draw-text target "Drawn" 8 10 :color #x000000)
                  (draw-rectangle target 1 2 3 4 :color #x00ff00 :filled t)
                  (draw-rectangle target 1 2 3 4 :color #x000000 :filled nil)
                  (draw-line target 5 6 7 8 :color #x000000 :line-width 2 :dashes dashes)))))
    (paint-sheet pane medium region)
    (assert (equal seen (list pane medium region)))
    (assert (equal (nreverse (operations medium))
                   (list '(:text "Drawn" 8 10 0)
                         '(:rectangle 1 2 3 4 #x00ff00 t)
                         '(:rectangle 1 2 3 4 0 nil)
                         (list :line 5 6 7 8 0 2 dashes))))))

(defun test-lifecycle ()
  (let* ((*port* nil)
         (label (make-instance 'label :label "Ready"))
         (activated nil)
         (running-port nil)
         (button (make-instance 'push-button :label "Done"
                                :activate-callback
                                (lambda (gadget)
                                  (setf activated gadget
                                        (gadget-label label) "Done")
                                  (exit-frame (sheet-frame gadget)))))
         (frame (make-instance 'simple-frame
                               :layout (make-instance 'column-layout
                                                      :children (list label button))))
         (port (make-instance 'mock-port :during-run
                              (lambda (running-frame)
                                (assert (eq running-frame frame))
                                (setf running-port *port*)
                                (assert (string= "Ready" (gadget-label label)))
                                (assert (string= "Done" (gadget-label button)))
                                (activate-gadget button)))))
    (start-frame frame :port port)
    (assert (eq port running-port))
    (assert (null *port*))
    (assert (eq button activated))
    (assert (string= "Done" (gadget-label label)))
    (setf (gadget-label label) "Not running")
    (exit-frame frame)
    (assert (equal (reverse (port-events port))
                   (list (list :run frame) (list :repaint label) (list :close frame))))
    (setf (gadget-label label) "Ready"
          (port-events port) nil)
    (let ((*port* port))
      (start-frame frame))
    (assert (equal (reverse (port-events port))
                   (list (list :run frame) (list :repaint label) (list :close frame))))))

(defun test-frame-invariants ()
  (let* ((pane (make-instance 'drawing-pane :width 30 :height 40))
         (rejected (handler-case
                       (make-instance 'simple-frame :layout
                                      (make-instance 'column-layout :children (list pane pane)))
                     (error () t))))
    (assert rejected)
    (assert (null (sheet-frame pane)))
    (let* ((frame (make-instance 'simple-frame :layout pane))
           (port (make-instance 'mock-port :during-run
                                           (lambda (frame)
                                             (assert (eq *port* (frame-port frame)))
                                             (throw 'leave-frame :left)))))
      (assert (= 30 (frame-width frame)))
      (assert (= 40 (frame-height frame)))
      (assert (eq :left (catch 'leave-frame (start-frame frame :port port))))
      (assert (null (frame-port frame)))
      (exit-frame frame)
      (assert (equal (port-events port) (list (list :run frame)))))))

(defun run-tests ()
  "Run the portable core tests without opening a native window."
  (test-layout)
  (test-paint)
  (test-lifecycle)
  (test-frame-invariants)
  t)
