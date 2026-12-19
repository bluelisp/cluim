;;; Module:       DUIM-Recording-Internals
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(run-recording-examples start-recording-examples))

;/ Recording test harness

;---*** This is all stolen intact from duim/examples/harness.dylan
(defvar *recording-example-frames* nil)

(defun find-recording-example-class (class)
  (find class *recording-example-frames* :key #'first))

(defun install-recording-example (class title)
  (let ((entry (find-recording-example-class class)))
    (if entry
        (setf (second entry) title)
        (push (list class title) *recording-example-frames*)))
  class)

(defun start-recording-example-frame (owner class &rest args &key frame-manager &allow-other-keys)
  (let* ((entry (find-recording-example-class class))
         (manager (or frame-manager (frame-manager owner)))
         (frame (with-busy-cursor (owner)
                  (with-frame-manager (manager)
                    (apply #'make-instance class :owner owner :title (or (second entry) "Example")
                           :frame-manager manager args)))))
    (start-frame frame)
    frame))

(defun sorted-recording-example-frames ()
  (sort (copy-list *recording-example-frames*) #'string< :key #'second))

(define-frame recording-examples-harness (simple-frame)
  (:pane (recording-examples-update frame)
    (make-instance 'push-button :label "Update"
                   :activate-callback #'update-recording-examples-harness))
  (:pane (recording-examples-list frame)
    (make-instance 'list-control :items (sorted-recording-example-frames)
                   :label-key #'second :value-key #'first
                   :activate-callback
                   (lambda (sheet)
                     (when (gadget-value sheet)
                       (start-recording-example-frame (sheet-frame sheet) (gadget-value sheet))))))
  (:layout (frame)
    (vertically (:spacing 2)
      (recording-examples-update frame)
      (recording-examples-list frame))))

(defun update-recording-examples-harness (sheet)
  (setf (gadget-items (recording-examples-list (sheet-frame sheet)))
        (sorted-recording-example-frames)))

(defun start-recording-examples (&key port)
  (let ((frame (make-instance 'recording-examples-harness :title "Recording Examples")))
    (if port (start-frame frame :port port) (start-frame frame)))
  nil)


;/ Simple drawing tests

;---*** This is all based on duim/tests/gui/graphics.dylan

(defparameter +default-graphic-width+ 60)
(defparameter +default-graphic-height+ 60)
(defparameter +default-graphic-spacing+ 30)
(defparameter +default-graphic-border+ 10)

(defclass recording-example-metrics (medium) ())
(defmethod text-size ((medium recording-example-metrics) text
                      &key text-style start end do-newlines do-tabs)
  (declare (ignore medium text-style start end do-newlines do-tabs))
  (let ((width (* 5 (length text))))
    (values width 10 width 0 7)))

(define-pattern +recording-pixmap-to-test+ (vector +red+ +green+ +blue+)
  (2 1 1 1 1 1 1 1 1 1 2)
  (1 2 0 0 0 0 0 0 0 2 1)
  (1 0 2 0 0 1 0 0 2 0 1)
  (1 0 0 2 0 1 0 2 0 0 1)
  (1 0 0 0 2 1 2 0 0 0 1)
  (1 0 1 1 1 2 1 1 1 0 1)
  (1 0 0 0 2 1 2 0 0 0 1)
  (1 0 0 2 0 1 0 2 0 0 1)
  (1 0 2 0 0 1 0 0 2 0 1)
  (1 2 0 0 0 0 0 0 0 2 1)
  (2 1 1 1 1 1 1 1 1 1 2))

(defun draw-test-graphics (medium graphics
                           &key (width +default-graphic-width+)
                                (height +default-graphic-height+)
                                (spacing +default-graphic-spacing+)
                                (border +default-graphic-border+))
  (clear-output-history medium)
  (let ((x1 border)
        (y1 border)
        (x2 (+ border width))
        (y2 (+ border height))
        (x3 (+ border width spacing))
        (x4 (+ border width spacing width)))
    (draw-text medium "Unfilled" x1 y1 :align-y :top)
    (draw-text medium "Filled" x3 y1 :align-y :top)
    (draw-line medium x1 (+ y1 12) x4 (+ y1 12))
    (incf y1 16)
    (incf y2 16)
    (dolist (graphic graphics)
      (draw-graphic graphic medium nil x1 x2 y1 y2)
      (draw-graphic graphic medium t x3 x4 y1 y2)
      (incf y1 (+ height spacing))
      (incf y2 (+ height spacing))))
  (sheet-output-history medium))

(defgeneric draw-graphic (graphic-type medium filled left right top bottom))

(defmethod draw-graphic ((graphic-type (eql :rectangle)) medium filled left right top bottom)
  (draw-rectangle medium left top right bottom :filled filled))

(defmethod draw-graphic ((graphic-type (eql :arrow)) medium filled left right top bottom)
  (let ((xinc (round (- right left) 5))
        (yinc (round (- bottom top) 5)))
    (loop for x from left to right by (max 1 xinc)
          for other downfrom right to left by (max 1 xinc) do
      (draw-arrow medium x top other bottom :from-head filled :to-head filled))
    (loop for y from top to bottom by (max 1 yinc)
          for other downfrom bottom to top by (max 1 yinc) do
      (draw-arrow medium left y right other :from-head filled :to-head filled))))

(defmethod draw-graphic ((graphic-type (eql :polygon)) medium filled left right top bottom)
  (let ((xcen (+ left (round (- right left) 2)))
        (ycen (+ top (round (- bottom top) 2))))
    (let ((x3 (+ xcen (round (- right xcen) 2))))
      (draw-polygon medium (list xcen bottom left ycen xcen top x3 ycen)
                    :closed filled :filled filled))))

(defmethod draw-graphic ((graphic-type (eql :regular-polygon)) medium filled left right top bottom)
  (declare (ignore bottom))
  (let* ((xcen (floor (+ left right) 2))
         (line-size (floor (- right left) 3))
         (x3 (- xcen (floor line-size 2)))
         (x4 (+ xcen (floor line-size 2))))
    (draw-regular-polygon medium x3 top x4 top 8 :closed filled :filled filled)))

(defmethod draw-graphic ((graphic-type (eql :triangle)) medium filled left right top bottom)
  (draw-triangle medium (floor (+ left right) 2) top left bottom right bottom :filled filled))

(defmethod draw-graphic ((graphic-type (eql :circle)) medium filled left right top bottom)
  (let ((xcen (+ left (round (- right left) 2)))
        (ycen (+ top (round (- bottom top) 2))))
    (draw-circle medium xcen ycen (- ycen top) :filled filled)))

(defmethod draw-graphic ((graphic-type (eql :ellipse)) medium filled left right top bottom)
  (let ((xcen (+ left (round (- right left) 2)))
        (ycen (+ top (round (- bottom top) 2))))
    (let ((xrad (round (- xcen left) 2))
          (yrad (- ycen top)))
      (draw-ellipse medium xcen ycen xrad 0 0 yrad :filled filled))))

(defmethod draw-graphic ((graphic-type (eql :oval)) medium filled left right top bottom)
  (let ((xcen (+ left (round (- right left) 2)))
        (ycen (+ top (round (- bottom top) 2))))
    (let ((yrad (round (- ycen top) 2)))
      (draw-oval medium xcen ycen (- xcen left) yrad :filled filled))))

(defmethod draw-graphic ((graphic-type (eql :bezier-curve)) medium filled left right top bottom)
  (let ((xcen (+ left (round (- right left) 2)))
        (ycen (+ top (round (- bottom top) 2))))
    (draw-bezier-curve medium (list left ycen xcen top right bottom right ycen) :filled filled)))

(defmethod draw-graphic ((graphic-type (eql :image)) medium filled left right top bottom)
  (declare (ignore filled))
  (draw-image medium +recording-pixmap-to-test+
              (+ left (round (- right left) 2))
              (+ top (round (- bottom top) 2))))


(defclass graphics-test-pane (recording-pane)
  ((graphics :initarg :graphics :reader graphics-to-test)
   (color :initform +blue+ :accessor graphics-test-color)
   (thickness :initform 1 :accessor graphics-test-thickness)
   (highlight-point :initform nil :accessor graphics-highlight-point)))

(defmethod do-compose-space ((pane graphics-test-pane) &key width height)
  (declare (ignore width height))
  (let ((width (+ (* 2 (+ +default-graphic-border+ +default-graphic-width+))
                  +default-graphic-spacing+))
        (height (+ 16 (* 2 +default-graphic-border+)
                   (* (length (graphics-to-test pane))
                      (+ +default-graphic-height+ +default-graphic-spacing+)))))
    (make-space-requirement :width width :height height)))

(defmethod handle-event ((pane graphics-test-pane) (event pointer-motion-event))
  (let* ((old (graphics-highlight-point pane))
         (history (sheet-output-history pane))
         (x (event-x event)) (y (event-y event))
         (old-record (and old (hit-test-output-record history (car old) (cdr old)
                                                      :medium (sheet-medium pane))))
         (new-record (hit-test-output-record history x y :medium (sheet-medium pane))))
    (setf (graphics-highlight-point pane) (and new-record (cons x y)))
    (unless (eq old-record new-record) (repaint pane)))
  t)

(defmethod handle-event ((pane graphics-test-pane) (event pointer-exit-event))
  (when (graphics-highlight-point pane)
    (setf (graphics-highlight-point pane) nil)
    (repaint pane))
  t)

(defmethod paint-sheet ((pane graphics-test-pane) (medium medium) region)
  (declare (ignore region))
  (with-output-recording-options (pane :draw nil :record t)
    (with-drawing-options (pane :brush (graphics-test-color pane)
                                :pen (make-pen :width (graphics-test-thickness pane)))
      (draw-test-graphics pane (graphics-to-test pane))))
  (replay-output-record (sheet-output-history pane) medium)
  (let ((position (graphics-highlight-point pane)))
    (when position
      (let ((record (hit-test-output-record (sheet-output-history pane)
                                            (car position) (cdr position) :medium medium)))
        (when record (highlight-output-record record pane :highlight))))))

(defparameter +graphics-test-colors+ (list :blue :red :black))
(defparameter +graphics-test-thicknesses+ (list 1 2 3))

(define-command-table *graphics-test-file-commands*
    (*global-command-table*)
  (:menu-item "E&xit" #'exit-frame :documentation "Exit"))

(define-command-table *graphics-test-commands* ()
  (:menu-item "File" *graphics-test-file-commands*))

(defclass graphics-test-frame (simple-frame)
  ((left :initarg :left :reader graphics-test-left)
   (right :initarg :right :reader graphics-test-right)))

(defmethod initialize-instance :after ((frame graphics-test-frame) &key)
  (unless (frame-layout frame)
    (let* ((left (make-instance 'graphics-test-pane
                                :graphics '(:rectangle :circle :polygon :regular-polygon)))
           (right (make-instance 'graphics-test-pane
                                 :graphics '(:triangle :ellipse :oval :bezier-curve :image)))
           (colors (make-instance 'radio-box-pane :items +graphics-test-colors+
                                 :label-key #'string-capitalize
                                 :value-changed-callback
                                 (lambda (gadget)
                                   (setf (graphics-test-color left) (gadget-value gadget)
                                         (graphics-test-color right) (gadget-value gadget))
                                   (repaint-recording-example-panes frame))))
           (thickness (make-instance 'spin-box-pane :items +graphics-test-thicknesses+
                                    :label-key #'princ-to-string
                                    :value-changed-callback
                                    (lambda (gadget)
                                      (setf (graphics-test-thickness left) (gadget-value gadget)
                                            (graphics-test-thickness right) (gadget-value gadget))
                                      (repaint-recording-example-panes frame)))))
      (setf (slot-value frame 'left) left
            (slot-value frame 'right) right
            (frame-command-table frame) *graphics-test-commands*
            (frame-layout frame)
            (vertically (:spacing 5)
              (make-instance 'separator)
              (make-instance 'table-layout :columns 2 :x-spacing 10 :y-spacing 2
                             :x-alignment #(:right :left)
                             :children (list (make-instance 'label :label "Color:") colors
                                             (make-instance 'label :label "Thickness:") thickness))
              (make-instance 'separator)
              (horizontally (:spacing 10)
                (recording-example-graphics-wrapper frame left)
                (recording-example-graphics-wrapper frame right)))))))

(defgeneric recording-example-graphics-wrapper (frame pane))
(defmethod recording-example-graphics-wrapper ((frame graphics-test-frame) pane)
  (make-instance 'border-pane :type :sunken :child pane))

; Redraw methods for new color and thickness, etc
(defgeneric repaint-recording-example-panes (frame))
(defmethod repaint-recording-example-panes ((frame graphics-test-frame))
  (repaint (graphics-test-left frame))
  (repaint (graphics-test-right frame)))

(install-recording-example 'graphics-test-frame "Graphics")

;/ Simple drawing tests with scrolling

;; The same history can be replayed through a viewport clip.  Native scrolling
;; and redisplay remain in the GUI driver; the recording operation is portable.
(defun draw-scrolling-test-graphics (medium &optional (clip +everywhere+))
  (let ((history (draw-test-graphics
                  medium '(:rectangle :circle :polygon :regular-polygon
                           :triangle :ellipse :oval :bezier-curve :image))))
    (replay-output-record history (make-recording-medium :metrics medium) :clip clip)
    history))


(defclass scrolling-graphics-test-frame (graphics-test-frame) ())

(defmethod recording-example-graphics-wrapper ((frame scrolling-graphics-test-frame) pane)
  (make-instance 'border-pane :type :sunken
                 :child (make-instance 'scroller-pane :contents pane :width 190 :height 200
                                       :scroll-bars :both)))

; Redraw methods for new color and thickness, etc
(defmethod repaint-recording-example-panes ((frame scrolling-graphics-test-frame))
  (call-next-method))

(install-recording-example 'scrolling-graphics-test-frame "Scrolling graphics")


;/ Simple scribble application

;---*** This is all based on duim/examples/scribble/scribble.dylan

(defclass scribble-recording-pane (recording-pane)
  ((segment :initform nil :accessor scribble-recording-segment)))

(defmethod handle-event ((pane scribble-recording-pane) (event button-press-event))
  (when (gadget-left-click-p event)
    (setf (scribble-recording-segment pane) (make-array 0 :adjustable t :fill-pointer 0))
    (capture-pointer pane)
    (with-output-recording-options (pane :draw nil)
      (add-scribble-segment pane (scribble-recording-segment pane) (event-x event) (event-y event)))
    t))

(defmethod handle-event ((pane scribble-recording-pane) (event pointer-drag-event))
  (when (scribble-recording-segment pane)
    (with-output-recording-options (pane :draw nil)
      (add-scribble-segment pane (scribble-recording-segment pane) (event-x event) (event-y event)))
    (repaint pane)
    t))

(defmethod handle-event ((pane scribble-recording-pane) (event button-release-event))
  (cond ((and (gadget-left-click-p event) (scribble-recording-segment pane))
         (let ((segment (scribble-recording-segment pane)))
           (vector-push-extend (event-x event) segment)
           (vector-push-extend (event-y event) segment)
           (with-output-recording-options (pane :draw nil)
             (record-scribble-segment pane segment))
           (setf (scribble-recording-segment pane) nil)
           (release-pointer pane)
           (repaint pane))
         t)
        ((eql (button-mask :right) (button-mask (event-button event)))
         (popup-recording-scribble-menu (sheet-frame pane) (event-x event) (event-y event))
         t)))

(defun add-scribble-segment (medium segment x y)
  ; The app can generate drag and release events before it has ever
  ; seen a press event, so be careful
  (when segment
    (vector-push-extend x segment)
    (vector-push-extend y segment)
    (with-output-recording-options (medium :record nil)
      (draw-polygon medium segment :closed nil :filled nil)))
  segment)

(defun record-scribble-segment (medium coordinates)
  (with-output-recording-options (medium :record t)
    (draw-polygon medium coordinates :closed nil :filled nil)))


(defmethod paint-sheet ((pane scribble-recording-pane) (medium medium) region)
  (declare (ignore region))
  (replay-output-record (sheet-output-history pane) medium)
  (let ((segment (scribble-recording-segment pane)))
    (when (and segment (>= (length segment) 4))
      (draw-polygon medium segment :closed nil :filled nil))))

(defun recording-example-clear-button (surface)
  (make-menu-button :label "&Clear" :activate-callback
                    (lambda (button)
                      (declare (ignore button))
                      (clear-output-history surface)
                      (repaint surface))))

(defun recording-example-menu-bar (surface)
  (make-instance 'menu-bar
                 :children
                 (list (make-instance 'menu :label "File"
                                      :children
                                      (list (recording-example-clear-button surface)
                                            (make-menu-button :label "E&xit"
                                                              :activate-callback
                                                              (lambda (button)
                                                                (exit-frame (sheet-frame button)))))))))

(define-frame scribble-recording-frame (simple-frame)
  (:pane (scribble-recording-surface frame)
    (make-instance 'scribble-recording-pane :width 300 :height 200))
  (:pane (scribble-recording-menu frame)
    (let ((surface (scribble-recording-surface frame)))
      (make-instance 'menu :owner surface
                     :children (list (recording-example-clear-button surface)))))
  (:layout (frame) (scribble-recording-surface frame))
  (:menu-bar (frame) (recording-example-menu-bar (scribble-recording-surface frame))))

(defun popup-recording-scribble-menu (frame x y)
  (display-menu (scribble-recording-menu frame) :x x :y y))

(install-recording-example 'scribble-recording-frame "Scribble")


;/ 'with-room-for-graphics' test

(defun draw-room-for-graphics-example (medium x y)
  (with-drawing-options (medium :pen +dotted-pen+)
    (draw-line medium x y (+ x 20) (+ y 20)))
  (with-drawing-options (medium :pen +solid-pen+)
    (with-room-for-graphics (medium :x x :y y)
      (draw-line medium 0 0 20 20))))


(defclass room-for-graphics-pane (recording-pane) ())

(defmethod handle-event ((pane room-for-graphics-pane) (event button-press-event))
  (when (gadget-left-click-p event)
    (with-output-recording-options (pane :draw nil)
      (call-with-recording-sheet-medium
       pane (or (sheet-medium pane) (make-recording-medium))
       (lambda () (draw-room-for-graphics-example pane (event-x event) (event-y event)))))
    (repaint pane)
    t))

(defmethod paint-sheet ((pane room-for-graphics-pane) (medium medium) region)
  (declare (ignore region))
  (replay-output-record (sheet-output-history pane) medium))

(define-frame room-for-graphics-frame (simple-frame)
  (:pane (room-for-graphics-surface frame)
    (make-instance 'room-for-graphics-pane :width 300 :height 200))
  (:layout (frame) (room-for-graphics-surface frame))
  (:menu-bar (frame) (recording-example-menu-bar (room-for-graphics-surface frame))))

(install-recording-example 'room-for-graphics-frame "Room...")


;/ Initialization

(defun run-recording-examples
    (&optional (medium (make-recording-medium
                        :metrics (make-instance 'recording-example-metrics))))
  "Run the portable recording examples without starting a window or event loop."
  (draw-test-graphics medium '(:rectangle :circle :polygon :regular-polygon
                               :triangle :ellipse :oval :bezier-curve :image))
  (draw-room-for-graphics-example medium 10 10)
  (medium-output-history medium))

; end
