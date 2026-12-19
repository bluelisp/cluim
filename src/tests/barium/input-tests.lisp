(load (merge-pathnames "../../barium/bootstrap.lisp" *load-truename*))

(defpackage #:cluim.input-tests (:use #:cl #:cluim))
(in-package #:cluim.input-tests)

(defclass input-pane (drawing-pane)
  ((received :initform nil :accessor received)))

(defmethod handle-event ((pane input-pane) (event button-press-event))
  (assert (eq pane (frame-input-focus (sheet-frame pane))))
  (assert (= 1 (event-button event)))
  (assert (= 25 (event-x event)))
  (assert (= 35 (event-y event)))
  (push :press (received pane))
  (capture-pointer pane))

(defmethod handle-event ((pane input-pane) (event button-release-event))
  (assert (eq pane (pointer-capture (sheet-frame pane))))
  (push :release (received pane))
  (release-pointer pane))

(defmethod handle-event ((pane input-pane) (event key-press-event))
  (when (eql #\A (event-character event))
    (assert (logtest +shift-key+ (event-modifier-state event)))
    (push :text (received pane))
    (exit-frame (sheet-frame pane))))

(let* ((pane (make-instance 'input-pane))
       (view (make-instance 'viewport :child pane :width 120 :height 100))
       (other (make-instance 'drawing-pane :width 120 :height 100))
       (layout (make-instance 'stack-layout :children (list other view) :padding 5))
       (frame (make-instance 'simple-frame :layout layout :title "CLUIM Input")))
  (flet ((opened (port frame)
           (barium:add-event-source
            (barium-base:make-deferred-lambda (1/10)
              (setf (stack-layout-mapped-page layout) view)
              (set-scroll-position view 10 15)))
           (barium:add-event-source
            (barium-base:make-deferred-lambda (3/10)
              (let* ((widgets (cluim.barium::native-widgets port frame))
                     (canvas (gethash pane widgets))
                     (clip (gethash view widgets)))
                (assert (eq clip (barium:widget-parent canvas)))
                (assert (not (barium::widget-mapped (gethash other widgets))))
                (assert (= 120 (barium:get-width clip)))
                (assert (= -10 (barium:get-x canvas)))
                (assert (= -15 (barium:get-y canvas))))
              (uiop:run-program '("xdotool" "search" "--onlyvisible" "--name" "^CLUIM Input$"
                                  "windowfocus" "mousemove" "--window" "%1" "20" "25"
                                  "click" "1" "key" "shift+a"))))
           (barium:add-event-source
            (barium-base:make-deferred-lambda (5) (error "Input timeout: ~S" (received pane))))))
    (start-frame frame :port (make-instance 'cluim.barium:barium-port :on-open #'opened
                                             :focus-policy :click-to-select)))
  (assert (equal '(:text :release :press) (received pane)))
  (format t "~&Native input passed.~%"))

;; A queue-owning pane receives input without synchronously invoking its
;; handler. Grab on that pane, then move and click on a sibling X window.
(let* ((pane (make-instance 'input-pane :width 100 :height 70))
       (other (make-instance 'drawing-pane :width 100 :height 70))
       (layout (make-instance 'row-layout :children (list pane other)))
       (frame (make-instance 'simple-frame :layout layout :title "CLUIM Input Queue"))
       (queue (make-instance 'event-queue)))
  (setf (sheet-event-queue pane) queue)
  (flet ((opened (port frame)
           (barium:add-event-source
            (barium-base:make-deferred-lambda (1/10)
              (uiop:run-program '("xdotool" "search" "--onlyvisible" "--name" "^CLUIM Input Queue$"
                                  "windowfocus" "mousemove" "--window" "%1" "20" "20" "key" "b"))))
           (barium:add-event-source
            (barium-base:make-deferred-lambda (3/10)
              (let ((events (loop for event = (read-event-no-hang pane) while event collect event)))
                (let ((enter (find-if (lambda (event) (typep event 'pointer-enter-event)) events))
                      (key (find-if (lambda (event) (typep event 'key-press-event)) events)))
                  (assert (and enter (eq pane (event-sheet enter))))
                  (assert (and key (eql #\b (event-character key))))))
              (assert (eq pane (frame-input-focus frame)))
              ;; Verify that the public macro finds the port of an ungrafted
              ;; simple-frame sheet, and that unwinding releases the X grab.
              (with-pointer-grabbed (pane)
                (assert (eq pane (pointer-grabbed-p (port-pointer port)))))
              (assert (null (pointer-grabbed-p (port-pointer port))))
              (setf (pointer-grabbed-p (port-pointer port)) pane)
              (assert (eq pane (pointer-grabbed-p (port-pointer port))))
              (uiop:run-program '("xdotool" "search" "--onlyvisible" "--name" "^CLUIM Input Queue$"
                                  "mousemove" "--window" "%1" "125" "25" "click" "1"))))
           (barium:add-event-source
            (barium-base:make-deferred-lambda (3/5)
              (let* ((events (loop for event = (read-event-no-hang pane) while event collect event))
                     (press (find-if (lambda (event) (typep event 'button-press-event)) events)))
                (assert press)
                (assert (eq pane (event-sheet press)))
                (assert (= 125 (event-x press)))
                (assert (= 25 (event-y press)))
                (assert (notany (lambda (event) (typep event 'pointer-exit-event)) events)))
              (assert (null (received pane)))
              (setf (pointer-grabbed-p (port-pointer port)) nil)
              (uiop:run-program '("xdotool" "search" "--onlyvisible" "--name" "^CLUIM Input Queue$"
                                  "mousemove" "--window" "%1" "130" "30"))))
           (barium:add-event-source
            (barium-base:make-deferred-lambda (4/5)
              (let ((event (read-event-no-hang pane)))
                (assert (typep event 'input-focus-out-event))
                (setf event (read-event-no-hang pane))
                (assert (typep event 'pointer-exit-event))
                (assert (= 130 (event-x event)))
                (assert (= 30 (event-y event))))
              (assert (eq other (frame-input-focus frame)))
              (exit-frame frame)))))
    (start-frame frame :port (make-instance 'cluim.barium:barium-port :on-open #'opened)))
  (format t "~&Native queued input, crossings and grab passed.~%"))

(asdf:load-system "cluim/editor")

(let* ((frame (cluim.editor:make-editor-frame :title "CLUIM Editor"))
       (buffer (cluim.editor:editor-buffer (frame-layout frame)))
       (painted nil))
  (flet ((opened (port frame)
           (declare (ignore port))
           (barium:add-event-source
            (barium-base:make-deferred-lambda (1/5)
              (uiop:run-program '("xdotool" "search" "--onlyvisible" "--name" "^CLUIM Editor$"
                                  "windowfocus" "key" "a" "b" "ctrl+z" "c"))))
           (barium:add-event-source
            (barium-base:make-deferred-lambda (5) (error "Editor timeout: ~S" (cluim.deuce:buffer-text buffer))))
           (assert (frame-port frame)))
         (paint (pane)
           (when (string= "ac" (cluim.deuce:buffer-text buffer))
             (setf painted t)
             (exit-frame (sheet-frame pane)))))
    (start-frame frame :port (make-instance 'cluim.barium:barium-port :on-open #'opened :on-paint #'paint)))
  (assert painted)
  (format t "~&Native editor input and undo passed.~%"))
