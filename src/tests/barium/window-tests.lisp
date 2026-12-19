(load (merge-pathnames "../../barium/bootstrap.lisp" *load-truename*))

(in-package #:cluim.barium)

(defun send-wm-delete (window)
  ;; Send the same X11 ClientMessage as a window manager, rather than calling
  ;; Barium's close handler. Xvfb itself does not run a window manager.
  (let ((xid (barium:widget-xwin window)))
    (cffi:with-foreign-object (event '(:union barium.xlib::x-event))
      (cffi:with-foreign-slots ((type barium.xlib::display-ptr barium.xlib::win
                                 barium.xlib::message-type format)
                                event (:struct barium.xlib::x-client-message-event))
        (setf type (cffi:foreign-enum-value 'barium.xlib::x-event-name :client-message)
              barium.xlib::display-ptr barium::*dpy*
              barium.xlib::win xid
              barium.xlib::message-type (barium:intern-atom :wm_protocols)
              format 32))
      (let ((data (cffi:foreign-slot-pointer event '(:struct barium.xlib::x-client-message-event)
                                             'barium.xlib::data)))
        (dotimes (i 5) (setf (cffi:mem-aref data :long i) 0))
        (setf (cffi:mem-ref data :long) (barium:intern-atom :wm_delete_window)))
      (assert (plusp (barium.xlib:send-event barium::*dpy* xid nil 0 event)))
      (barium.xlib:flush barium::*dpy*))))

(define-condition setup-failure (error) ())

(defun test-windows ()
  (let* ((pane (make-instance 'drawing-pane :display-function
                              (lambda (sheet medium region)
                                (declare (ignore sheet region))
                                (draw-line medium 1 1 10 10 :color +red+))))
         (other-pane (make-instance 'drawing-pane))
         (first (make-instance 'simple-frame :title "First" :layout pane))
         (second (make-instance 'simple-frame :title "Second"
                                :layout (make-instance 'row-layout :children (list other-pane))))
         (bad (make-instance 'simple-frame :layout (make-instance 'label)))
         (phase :fail) (painted nil) (windows nil) (widgets nil) (tables nil))
    (labels ((open-window (port frame)
               (let ((window (native-window port frame))
                     (table (native-widgets port frame)))
                 (assert (eq frame (window-frame port window)))
                 (push window windows)
                 (push table tables)
                 (maphash (lambda (sheet widget)
                            (assert (eq frame (sheet-frame sheet)))
                            (push widget widgets)) table)
                 (cond
                   ((eq frame bad) (error 'setup-failure))
                   ((eq frame first)
                    (barium:add-event-source
                     (barium-base:make-deferred-lambda (5) (error "Window test timed out: ~S" phase)))
                    (case phase
                      (:relaunch (exit-frame first) (exit-frame first))
                      (otherwise
                       (start-frame second)
                       (assert (eq (frame-port second) port))
                       (capture-pointer other-pane)
                       (setf (frame-input-focus second) other-pane)
                       #+sb-thread
                       (assert (sb-thread:join-thread
                                (sb-thread:make-thread
                                 (lambda ()
                                   (handler-case (progn (exit-frame second) nil)
                                     (error () t))))))
                       (when (eq phase :fail) (error 'setup-failure))
                       (assert (handler-case (progn (start-frame bad) nil) (setup-failure () t)))
                       (assert (null (frame-port bad)))
                       (assert (= 2 (hash-table-count (window-frames port))))))))))
             (painted-sheet (sheet)
               (pushnew sheet painted)
               (case phase
                 (:paint-failure (error 'setup-failure))
                 (:both
                  (when (= 2 (length painted))
                    (setf phase :closing)
                    (let ((window (native-window *port* first)))
                      (barium:with-event (window barium:destroy-notify-event ())
                        ;; Queue the check after all other destruction listeners.
                        (barium:add-event-source
                         (barium-base:make-deferred-lambda (1/100)
                           (assert (null (frame-port first)))
                           (assert (eq (frame-port second) *port*))
                           (assert (= 1 (hash-table-count (window-frames *port*))))
                           (setf phase :survivor)
                           (barium:resize (native-window *port* second) 350 220)
                           (repaint (frame-layout second)))))
                      (send-wm-delete window)
                      (send-wm-delete window))))
                 (:survivor
                  (assert (eq sheet other-pane))
                  (when (= 350 (nth-value 2 (sheet-bounds sheet)))
                    (assert (= 350 (frame-width second)))
                    (assert (= 220 (frame-height second)))
                    (setf phase :done)
                    (exit-frame second)
                    (exit-frame second)))))
             (clean (port)
               (assert (null (port-session port)))
               (assert (zerop (hash-table-count (window-frames port))))
               (assert (zerop (hash-table-count (frame-states port))))
               (assert (notany #'frame-port (list first second bad)))
               (assert (null (pointer-capture second)))
               (assert (null (frame-input-focus second)))
               (assert (notany #'barium:widget-xwin windows))
               (assert (notany #'barium:widget-xwin widgets))
               (assert (every (lambda (table) (zerop (hash-table-count table))) tables))))
      (let ((port (make-instance 'barium-port :on-open #'open-window :on-paint #'painted-sheet)))
        (assert (handler-case (progn (start-frame first :port port) nil) (setup-failure () t)))
        (clean port)
        (setf phase :paint-failure)
        (assert (handler-case (progn (start-frame first :port port) nil) (setup-failure () t)))
        (clean port)
        (setf phase :both painted nil)
        (start-frame first :port port)
        (assert (eq phase :done))
        (clean port)
        (setf phase :relaunch)
        (start-frame first :port port)
        (clean port)))))

(defun test-live-widget-tree (observer)
  (let* ((pane (make-instance 'drawing-pane))
         (button (make-instance 'push-button :label "Live"))
         (branch (make-instance 'viewport :child (make-instance 'row-layout
                                                                :children (list pane button))))
         (other-view (make-instance 'viewport :child (make-instance 'row-layout)))
         (root (make-instance 'row-layout :children (list other-view)))
         (frame (make-instance 'simple-frame :layout root :width 320 :height 160))
         (phase :add) old-view old-canvas old-button new-canvas)
    (flet ((open-window (port owner)
             (declare (ignore owner))
             (let* ((window (native-window port frame))
                    (widgets (native-widgets port frame))
                    (retained (gethash other-view widgets)))
               (assert (= 1 (hash-table-count widgets)))
               (barium:add-event-source
                (barium-base:make-deferred-lambda (5) (error "Live widget test timed out: ~S" phase)))
               (barium:add-event-source
                (barium-base:make-deferred-lambda (1/100)
                  (add-child root branch)
                  (setf old-view (gethash branch widgets)
                        old-canvas (gethash pane widgets)
                        old-button (gethash button widgets))
                  (assert (eq retained (gethash other-view widgets)))
                  (assert (eq window (barium:widget-parent old-view)))
                  (assert (eq old-view (barium:widget-parent old-canvas)))
                  (assert (eq old-view (barium:widget-parent old-button)))))))
           (painted-sheet (sheet)
             (unless (eq pane sheet) (return-from painted-sheet))
             (let* ((port (frame-port frame))
                    (widgets (native-widgets port frame)))
               (case phase
                 (:add
                  ;; A queued draw can run before X has mapped the window.
                  (when (barium::widget-mapped (native-window port frame))
                    ;; Retire a subtree from inside its own buffered draw callback.
                    (setf phase :reparent)
                    (capture-pointer pane)
                    (setf (frame-input-focus frame) button)
                    (let ((pointer (port-pointer port))
                          ;; This layout grabs on the top-level window, which
                          ;; remains mapped when the grabbed sheet is removed.
                          (grab-target (sheet-child branch)))
                      (flet ((observer-grab ()
                               (barium.xlib:grab-pointer observer
                                                         (barium:widget-xwin (native-window port frame))
                                                         nil 0 :async :async 0 0 0)))
                        (setf (pointer-grabbed-p pointer) grab-target)
                        (assert (eq grab-target (pointer-grabbed-p pointer)))
                        (assert (eq :already-grabbed (observer-grab)))
                        (remove-child root branch)
                        (assert (null (pointer-grabbed-p pointer)))
                        (barium.xlib:sync barium::*dpy* nil)
                        (assert (eq :grab-success (observer-grab)))
                        (barium.xlib:ungrab-pointer observer 0)
                        (barium.xlib:sync observer nil)))
                    (assert (null (pointer-capture frame)))
                    (assert (null (frame-input-focus frame)))
                    (assert (= 1 (hash-table-count widgets)))
                    (assert (barium:widget-xwin old-canvas))
                    (add-child (sheet-child other-view) branch)
                    (let ((new-view (gethash branch widgets)))
                      (setf new-canvas (gethash pane widgets))
                      (assert (not (eq old-view new-view)))
                      (assert (not (eq old-canvas new-canvas)))
                      (assert (eq (gethash other-view widgets) (barium:widget-parent new-view)))
                      (assert (eq new-view (barium:widget-parent new-canvas)))
                      (relayout-frame frame))
                    (assert (eq new-canvas (gethash pane widgets)))))
                 (:reparent
                  (let ((width (nth-value 2 (sheet-bounds pane))))
                    (when (and (plusp width) (= width (barium:get-width new-canvas)))
                      (setf phase :done)
                      (exit-frame frame))))))))
      (start-frame frame :port (make-instance 'barium-port :on-open #'open-window
                                                           :on-paint #'painted-sheet)))
    (assert (eq phase :done))
    (assert (notany #'barium:widget-xwin (list old-view old-canvas old-button new-canvas)))))

(defun test-hidden-stack-widgets ()
  (let* ((first (make-instance 'label :label "First page"))
         (second (make-instance 'label :label "Hidden page"))
         (stack (make-instance 'stack-layout :children (list first)))
         (frame (make-instance 'simple-frame :layout stack :width 200 :height 40)))
    (start-frame
     frame :port
     (make-instance 'barium-port :on-open
                    (lambda (port owner)
                      (declare (ignore owner))
                      (add-child stack second)
                      (let* ((widgets (native-widgets port frame))
                             (hidden (gethash second widgets)))
                        (assert (barium:widget-xwin hidden))
                        (assert (eq first (stack-layout-mapped-page stack)))
                        (setf (stack-layout-mapped-page stack) second)
                        (assert (eq second (stack-layout-mapped-page stack)))
                        (assert (eq hidden (gethash second widgets))))
                      (exit-frame frame))))))

(defun click-native-widget (widget)
  (uiop:run-program (list "xdotool" "mousemove" "--window"
                          (write-to-string (barium:widget-xwin widget))
                          (write-to-string (floor (barium:get-width widget) 2))
                          (write-to-string (floor (barium:get-height widget) 2))
                          "click" "1")))

(defun visible-widget-pixel (widget x y)
  ;; Read the screen at the widget's coordinates, including any occlusion.
  (let* ((display barium::*dpy*)
         (root barium::*root-window*)
         (xid (barium:widget-xwin widget))
         (geometry (barium.xlib:get-geometry display xid)))
    (assert (and (<= 0 x) (< x (getf geometry :width))
                 (<= 0 y) (< y (getf geometry :height))))
    (let* ((point (barium.xlib:translate-coordinates display xid root x y))
           (image (cffi:foreign-funcall "XGetImage" :pointer display :unsigned-long root
                                       :int (getf point :x) :int (getf point :y)
                                       :unsigned-int 1 :unsigned-int 1
                                       :unsigned-long #xffffffff :int 2 :pointer))) ; ZPixmap
      (assert (not (cffi:null-pointer-p image)))
      (unwind-protect
           (cffi:foreign-funcall "XGetPixel" :pointer image :int 0 :int 0 :unsigned-long)
        (cffi:foreign-funcall "XDestroyImage" :pointer image :int)))))

(defclass large-recording-test-pane (presentation-pane)
  ((click-position :initform nil :accessor large-recording-click-position)))

(defmethod handle-event ((pane large-recording-test-pane) (event button-press-event))
  (setf (large-recording-click-position pane) (list (event-x event) (event-y event))))

(defun test-large-recording-viewport ()
  (let* ((pane (make-instance 'large-recording-test-pane :width 41000 :height 40500 :draw nil))
         (scroller (make-instance 'scroller-pane :contents pane))
         (view (scroller-sheet scroller))
         (frame (make-instance 'simple-frame :layout scroller :width 260 :height 190)))
    (draw-rectangle pane 36020 38020 36060 38060 :filled t :color #x2244cc)
    (labels ((check-visible (port)
               (let* ((widgets (native-widgets port frame))
                      (canvas (gethash pane widgets))
                      (viewport (gethash view widgets)))
                 (assert (equal (multiple-value-list (scroll-position view)) '(36000 38000)))
                 (assert (= (barium:get-width canvas) (barium:get-width viewport)))
                 (assert (= (barium:get-height canvas) (barium:get-height viewport)))
                 (assert (= #x2244cc (visible-widget-pixel canvas 28 32)))
                 canvas))
             (check-click ()
               (assert (equal (large-recording-click-position pane) '(36028 38032)))
               (exit-frame frame))
             (check-resized (port)
               (assert (= 210 (barium:get-width (native-window port frame))))
               (let ((canvas (check-visible port)))
                 (uiop:run-program (list "xdotool" "mousemove" "--window"
                                         (write-to-string (barium:widget-xwin canvas))
                                         "28" "32" "click" "1")))
               (call-after-port-delay port 1/10 #'check-click))
             (resize (port)
               (check-visible port)
               (barium:resize (native-window port frame) 210 135)
               (call-after-port-delay port 1/10 (lambda () (check-resized port))))
             (opened (port frame)
               (declare (ignore frame))
               (call-after-port-delay port 5 (lambda () (error "Large recording viewport timed out.")))
               (call-after-port-delay
                port 1/10
                (lambda ()
                  (set-scroll-position view 36000 38000)
                  (call-after-port-delay port 1/10 (lambda () (resize port)))))))
      (start-frame frame :port (make-instance 'barium-port :on-open #'opened)))))

(defun test-viewport-background (observer)
  (flet ((expected-pixel (rgb)
           (ecase (barium.xlib:default-depth observer 0)
             (24 rgb)
             (16 (logior (ash (round (* (ldb (byte 8 16) rgb) 31) 255) 11)
                         (ash (round (* (ldb (byte 8 8) rgb) 63) 255) 5)
                         (round (* (ldb (byte 8 0) rgb) 31) 255))))))
  (let* ((background #x284860)
         (contrast #xf020b0)
         (screen (barium.xlib:default-screen observer))
         (cover (barium.xlib:create-window
                 observer (barium.xlib:default-root-window observer) 0 0
                 (barium.xlib:display-width observer screen)
                 (barium.xlib:display-height observer screen)
                 (expected-pixel contrast) 0 0 (barium.xlib:default-depth observer screen)
                 (barium.xlib:default-visual observer screen)
                 (barium.xlib:default-colormap observer screen) t nil))
         (phase :initial-map)
         (button (make-instance 'push-button :label "Inside" :width 80 :height 30
                                :max-width 80 :max-height 30
                                :activate-callback (lambda (gadget)
                                                     (assert (eq phase :click))
                                                     (setf phase :done)
                                                     (exit-frame (sheet-frame gadget)))))
         (nested-clicks 0)
         (nested-button (make-instance 'push-button :label "Clipped" :width 100 :height 30
                                      :activate-callback (lambda (button)
                                                           (declare (ignore button))
                                                           (incf nested-clicks))))
         (nested (make-instance 'viewport :child nested-button :background #x507020))
         (contents (make-instance 'fixed-layout :width 300 :height 210
                                  :children (list button nested)))
         (view (make-instance 'viewport :child contents))
         (frame (make-instance 'simple-frame :layout (make-instance 'row-layout)
                                :width 180 :height 110)))
    (allocate-space nested 20 42 60 55)
    (flet ((open-window (port owner)
             (let* ((window (native-window port owner))
                    (widgets (native-widgets port owner)))
               (barium:set-background window contrast)
               (setf (default-background owner) background)
               (setf (frame-layout owner) view)
               (let ((viewport (gethash view widgets))
                     (control (gethash button widgets))
                     (nested-widget (gethash nested widgets))
                     (nested-control (gethash nested-button widgets)))
                 (assert (eq window (barium:widget-parent viewport)))
                 (assert (eq viewport (barium:widget-parent control)))
                 (assert (eq viewport (barium:widget-parent nested-widget)))
                 (assert (eq nested-widget (barium:widget-parent nested-control)))
                 (call-after-port-delay
                  port 5 (lambda () (error "Viewport background test timed out at ~S." phase)))
                 (flet ((check-background (x y)
                          (let ((pixel (visible-widget-pixel viewport x y)))
                            (assert (= pixel (expected-pixel background)) ()
                                    "Viewport pixel at (~D, ~D) during ~S was #x~6,'0X, expected #x~6,'0X."
                                    x y phase pixel background))))
                   (barium:with-event (window barium:map-notify-event ())
                     (when (eq phase :initial-map)
                       (check-background 100 80)
                       (assert (= (expected-pixel #x507020)
                                  (visible-widget-pixel nested-widget 10 40)))
                       (setf phase :re-exposure)
                       (barium.xlib:raise-window observer cover)
                       (barium.xlib:sync observer nil)
                       (assert (= (expected-pixel contrast) (visible-widget-pixel viewport 100 80)))
                       (barium.xlib:unmap-window observer cover)
                       (barium.xlib:sync observer nil)
                       (call-after-port-delay
                        port 1/10
                        (lambda ()
                          (check-background 100 80)
                          (setf background #x204060 (default-background owner) background)
                          (check-background 100 80)
                          (setf (default-background view) (make-rgb-color 0 0 0 :opacity 1/2)
                                background #x102030)
                          (check-background 100 80)
                          (assert (= (expected-pixel #x507020)
                                     (visible-widget-pixel nested-widget 10 40)))
                          (setf (default-background nested) #x405020)
                          (assert (= (expected-pixel #x405020)
                                     (visible-widget-pixel nested-widget 10 40)))
                          ;; The overwide child cannot cover its neighbor's pixels
                          ;; or receive a click outside the nested X window.
                          (check-background 85 60)
                          (flet ((click-at (x y)
                                   (uiop:run-program (list "xdotool" "mousemove" "--window"
                                                           (write-to-string (barium:widget-xwin viewport))
                                                           (write-to-string x) (write-to-string y)
                                                           "click" "1"))))
                            (click-at 85 60)
                            (click-at 35 60))
                          (set-scroll-position view 10 12)
                          (check-background 100 80)
                          (set-scroll-position view 0 0)
                          (setf (sheet-withdrawn-p nested) t)
                          (repaint view)
                          (check-background 30 82)
                          (setf (sheet-withdrawn-p nested) nil)
                          (repaint view)
                          (assert (< (barium:get-height viewport) 140))
                          (setf phase :resize)
                          (barium:resize window 260 170)))))
                   (barium:with-signal viewport :resized
                     (when (and (eq phase :resize) (= (barium:get-height viewport) 170))
                       (check-background 100 140)
                       (setf phase :shrink)
                       (barium:resize window 150 100))
                     (when (and (eq phase :shrink) (= (barium:get-height viewport) 100))
                       (check-background 100 80)
                       (setf phase :click)
                       (call-after-port-delay
                        port 1/10
                        (lambda ()
                          ;; The idle button paints a light face and a gray border.
                          (assert (= 1 nested-clicks))
                          ;; Cairo quantizes its source separately from the X
                          ;; backing pixel conversion exercised above.
                          (assert (member (visible-widget-pixel control 4 4)
                                          (if (= (barium.xlib:default-depth observer 0) 16)
                                              '(#xf79e #x8453)
                                              '(#xf0f3f7 #x808b99))))
                          (click-native-widget control))))))))))
      (unwind-protect
           (progn
             (barium.xlib:map-window observer cover)
             (barium.xlib:sync observer nil)
             (start-frame frame :port (make-instance 'barium-port :on-open #'open-window))
             (assert (eq phase :done)))
        (barium.xlib:destroy-window observer cover)
        (barium.xlib:sync observer nil))))))

(defun test-compact-button-pixels (icon-side)
  (let* ((icon (make-pattern (loop repeat icon-side
                                  collect (make-list icon-side :initial-element 0))
                             (vector #xffcc11)))
         (theme (make-gadget-theme :colors '(:surface #xeaeaea :hover-surface #x99ccff
                                            :pressed-surface #x7799aa :selected-surface #x66bbcc
                                            :disabled-surface #xbbbbbb :focus #xcc2244
                                            :disabled-foreground #x333333)))
         (changes 0)
         (button (make-instance 'radio-button :appearance :compact :icon icon
                                :documentation "Choose this item" :gadget-theme theme
                                :width 100 :height 40
                                :value-changed-callback
                                (lambda (button) (declare (ignore button)) (incf changes))))
         (frame (make-instance 'simple-frame :width 200 :height 60
                               :layout (make-instance 'row-layout :children (list button)))))
    (labels ((open-window (port frame)
               (let* ((window (native-window port frame))
                      (widget (gethash button (native-widgets port frame)))
                      (window-id (write-to-string (barium:widget-xwin window))))
                 (labels ((send (&rest args) (uiop:run-program (cons "xdotool" args)))
                          (move (x y)
                            (send "mousemove" "--window" window-id (write-to-string x) (write-to-string y)))
                          (later (function) (call-after-port-delay port 1/10 function))
                          (surface (expected)
                            (assert (= expected (visible-widget-pixel widget 85 20))))
                          (disabled ()
                            (surface #xbbbbbb)
                            (assert (< (ldb (byte 8 16) (visible-widget-pixel widget 58 20)) 100))
                            (exit-frame frame))
                          (selected ()
                            (surface #x66bbcc)
                            (assert (= #xcc2244 (visible-widget-pixel widget 2 20)))
                            (assert (= changes 1))
                            (setf (gadget-enabled-p button) nil)
                            (later #'disabled))
                          (committed ()
                            (assert (gadget-value button))
                            (move 150 20)
                            (later #'selected))
                          (pressed-inside-again ()
                            (surface #x7799aa)
                            (send "mouseup" "1")
                            (later #'committed))
                          (pressed-outside ()
                            (surface #xeaeaea)
                            (send "mouseup" "1")
                            (assert (zerop changes))
                            (move 50 20)
                            (send "mousedown" "1")
                            (move 150 20)
                            (move 50 20)
                            (later #'pressed-inside-again))
                          (pressed ()
                            (surface #x7799aa)
                            (move 150 20)
                            (later #'pressed-outside))
                          (hovered ()
                            (surface #x99ccff)
                            (send "mousedown" "1")
                            (later #'pressed))
                          (idle ()
                            (surface #xeaeaea)
                            (assert (= #xffcc11 (visible-widget-pixel widget 58 20)))
                            (move 50 20)
                            (later #'hovered)))
                   (move 150 20)
                   (later #'idle)
                   (call-after-port-delay port 5 (lambda () (error "Compact button pixel test timed out.")))))))
      (start-frame frame :port (make-instance 'barium-port :on-open #'open-window
                                              :focus-policy :click-to-select)))))

(defun test-file-choosers (directory)
  (let* ((input (merge-pathnames "readme.txt" directory))
         (output (merge-pathnames "new file.txt" directory))
         (subdirectory (ensure-directories-exist (merge-pathnames "sub/" directory)))
         (port nil)
         (owner nil)
         (dialog nil)
         (button nil)
         (completed-p nil))
    (dolist (name '("readme.txt" "ignored.log"))
      (with-open-file (stream (merge-pathnames name directory) :direction :output)
        (write-line "existing" stream)))
    (labels ((later-in-dialog (title function)
               (call-after-port-delay
                port 1/5
                (lambda ()
                  (setf dialog (first barium::*modal-stack*))
                  (assert (and dialog (equal (barium::window-title dialog) title)))
                  (assert (eq (barium::transient-for dialog) (native-window port owner)))
                  (assert (not (frame-enabled-p owner)))
                  (funcall function))))
             (press-button (caption)
               (click-native-widget
                (chooser-widget dialog 'barium:button
                                (lambda (item) (equal (barium:get-text item) caption)))))
             (run-pickers (gadget)
               (later-in-dialog
                "Filtered Open"
                (lambda ()
                  (let ((listbox (chooser-widget dialog 'barium:listbox)))
                    (assert (equal (barium:get-items listbox) '("readme.txt" "sub/")))
                    (barium:set-selected listbox 0))
                  (press-button "Open")))
               (assert (equal (multiple-value-list
                               (choose-file :owner gadget :title "Filtered Open" :default directory
                                            :filters #(#("Logs" "*.log") #("Text" "*.txt" "*.text"))
                                            :default-filter 1))
                              (list (namestring input) 1)))
               (assert (frame-enabled-p owner))
               (assert (null (barium:widget-xwin dialog)))
               (later-in-dialog
                "Save File"
                (lambda ()
                  (let ((entry (chooser-widget dialog 'barium:entry
                                               (lambda (candidate)
                                                 (not (typep (barium:widget-parent candidate)
                                                             'barium:combobox))))))
                    (click-native-widget entry)
                    (later-in-dialog
                     "Save File"
                     (lambda ()
                       (uiop:run-program '("xdotool" "type" "new file"))
                       (uiop:run-program '("xdotool" "key" "Return")))))))
               (assert (equal (choose-file :frame owner :direction :output :default directory
                                           :default-type "txt")
                              (namestring output)))
               (assert (null (probe-file output)))
               (later-in-dialog
                "Save File"
                (lambda ()
                  (press-button "Save")
                  (later-in-dialog "Replace File?" (lambda () (press-button "Cancel")))))
               (assert (null (choose-file :direction :output :default input)))
               (later-in-dialog
                "Save File"
                (lambda ()
                  (press-button "Save")
                  (later-in-dialog "Replace File?" (lambda () (press-button "Replace")))))
               (assert (equal (choose-file :direction :output :default input) (namestring input)))
               (later-in-dialog
                "Choose Directory"
                (lambda ()
                  (let ((listbox (chooser-widget dialog 'barium:listbox)))
                    (assert (equal (barium:get-items listbox) '("sub/")))
                    (barium:set-selected listbox 0)
                    (uiop:run-program (list "xdotool" "windowfocus"
                                            (write-to-string (barium:widget-xwin listbox)) "key" "Return")))
                  (later-in-dialog
                   "Choose Directory"
                   (lambda ()
                     (assert (null (barium:get-items (chooser-widget dialog 'barium:listbox))))
                     (press-button "Select")))))
               (assert (equal (choose-directory :owner owner :default directory)
                              (namestring subdirectory)))
               (later-in-dialog
                "Choose Directory"
                (lambda ()
                  (barium:set-selected (chooser-widget dialog 'barium:listbox) 0)
                  (press-button "Select")))
               (assert (equal (choose-directory :default directory) (namestring subdirectory)))
               (later-in-dialog "Open File" (lambda () (send-wm-delete dialog)))
               (assert (equal (multiple-value-list (choose-file :default input)) '(nil nil)))
               (assert (frame-enabled-p owner))
               (let ((window (native-window port owner)))
                 (assert (null (gethash 'barium:file-chooser-closed-event
                                        (slot-value window 'barium::listeners))))
                 (later-in-dialog "Choose Directory" (lambda () (send-wm-delete window))))
               (assert (null (choose-directory :default directory)))
               (assert (null (barium:widget-xwin dialog)))
               (assert (frame-enabled-p owner))
               (setf completed-p t)))
      (setf button (make-instance 'push-button :label "Pick files" :activate-callback #'run-pickers)
            owner (make-instance 'simple-frame :title "Picker owner" :layout button)
            port (make-instance 'barium-port :on-open
                                (lambda (port frame)
                                  (call-after-port-delay
                                   port 12 (lambda () (error "File chooser timed out at ~S." dialog)))
                                  (call-after-port-delay
                                   port 1/5
                                   (lambda ()
                                     (click-native-widget (gethash button (native-widgets port frame))))))))
      (start-frame owner :port port)
      (assert completed-p))))

(defun test-standalone-file-chooser (directory)
  ;; Escape closes on key press. Release it after the driver has returned,
  ;; since the window can be destroyed before Xdotool sends a full key pair.
  (let* ((arguments '("8" "xdotool" "search" "--sync" "--onlyvisible" "--name"
                      "^Standalone Picker$" "windowfocus" "keydown" "Escape"))
         (driver #+sbcl (sb-ext:run-program "timeout" arguments :search t :wait nil
                                          :output t :error t)
                 #+ccl (ccl:run-program "timeout" arguments :wait nil)))
    (unwind-protect
         (progn
           (assert (null (choose-directory :title "Standalone Picker" :default directory)))
           #+sbcl (assert (zerop (sb-ext:process-exit-code (sb-ext:process-wait driver))))
           #+ccl (progn (ccl::external-process-wait driver)
                        (assert (zerop (nth-value 1 (ccl:external-process-status driver))))))
      (uiop:run-program '("xdotool" "keyup" "Escape")))))

;; Keep Xvfb from resetting between independent display sessions.
(barium.xlib:with-current-display observer
  (if (uiop:getenv "CLUIM_VIEWPORT_TEST_ONLY")
      (progn (test-viewport-background observer)
             (format t "~&Barium viewport background tests passed.~%"))
      (progn
  (test-windows)
  (test-live-widget-tree observer)
  (test-hidden-stack-widgets)
  (test-viewport-background observer)
  (test-large-recording-viewport)
  (test-compact-button-pixels 10)
  (test-compact-button-pixels 20)
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:run-program '("mktemp" "-d" "-t" "cluim-picker.XXXXXXXX")
                                      :output '(:string :stripped t)))))
    (unwind-protect
         (progn
           (test-file-choosers directory)
           (test-standalone-file-chooser directory))
      (uiop:delete-directory-tree directory :validate t)))
  (format t "~&Barium window lifecycle, live tree, viewport background and file chooser tests passed.~%"))))
