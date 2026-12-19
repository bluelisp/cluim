(in-package #:cluim.barium)

(defmethod cluim::await-presentation-accept ((port barium-port) (sheet presentation-sheet))
  (check-session port)
  (let* ((frame (sheet-frame sheet))
         (window (and frame (native-window port frame))))
    (unless (and window (window-frame port window))
      (return-from cluim::await-presentation-accept (call-next-method)))
    (let ((focus (frame-input-focus frame)))
      (unwind-protect
           (progn
             (setf (frame-input-focus frame) sheet)
             (run-native-loop-until
              port (lambda ()
                     (or (cluim::presentation-accept-ready-p sheet)
                         (not (window-frame port window))
                         (not (eq frame (sheet-frame sheet)))))))
        (when (and (window-frame port window)
                   (eq (frame-input-focus frame) sheet))
          (setf (frame-input-focus frame)
                (and focus (eq (sheet-frame focus) frame) focus)))))))

(defun input-widget (port sheet)
  (check-session port)
  (let* ((frame (sheet-frame sheet))
         (widgets (and frame (native-widgets port frame))))
    (and widgets (gethash sheet widgets))))

(defun native-cursor (cursor)
  (case cursor
    ((:busy :starting) :xc-watch)
    ((:vertical-scroll :vertical-thumb) :xc-sb-v-double-arrow)
    ((:horizontal-scroll :horizontal-thumb) :xc-sb-h-double-arrow)
    (:scroll-up :xc-sb-up-arrow)
    (:scroll-down :xc-sb-down-arrow)
    (:scroll-left :xc-sb-left-arrow)
    (:scroll-right :xc-sb-right-arrow)
    (:upper-left :xc-top-left-corner)
    (:upper-right :xc-top-right-corner)
    (:lower-left :xc-bottom-left-corner)
    (:lower-right :xc-bottom-right-corner)
    ((:button :hand) :xc-hand2)
    (:prompt :xc-question-arrow)
    (:move :xc-fleur)
    (:position :xc-crosshair)
    (:i-beam :xc-xterm)
    (:cross :xc-cross)))

(defmethod do-set-sheet-cursor ((port barium-port) (sheet sheet) cursor)
  (let ((widget (input-widget port sheet))
        (shape (native-cursor (or (frame-cursor-override (sheet-frame sheet)) cursor))))
    (when widget
      (if shape (barium:set-cursor widget shape) (barium:unset-cursor widget)))))

(defmethod do-set-pointer-cursor ((port barium-port) (pointer pointer) cursor)
  (let ((sheet (pointer-sheet pointer)))
    (when sheet (do-set-sheet-cursor port sheet cursor))))

(defun pointer-window (port sheet)
  (check-session port)
  (let ((window (native-window port (sheet-frame sheet))))
    (unless (window-frame port window) (error "No live window for ~S" sheet))
    (barium:widget-xwin window)))

(defmethod do-pointer-position ((port barium-port) (pointer pointer) (sheet sheet))
  (let ((position (barium.xlib:query-pointer barium::*dpy* (pointer-window port sheet))))
    (window-to-sheet sheet (getf position :win-x) (getf position :win-y))))

;; Barium exposes XQueryPointer but has no corresponding warp binding.
(defmethod do-set-pointer-position ((port barium-port) (pointer pointer) (sheet sheet) x y)
  (multiple-value-bind (wx wy) (sheet-to-window sheet x y)
    (cffi:foreign-funcall "XWarpPointer" :pointer barium::*dpy*
                          :unsigned-long 0 :unsigned-long (pointer-window port sheet)
                          :int 0 :int 0 :unsigned-int 0 :unsigned-int 0 :int wx :int wy :int)))

(defmethod grab-pointer ((port barium-port) (pointer pointer) (sheet sheet))
  (check-session port)
  ;; Grab on the top-level X window so native child controls cannot consume
  ;; input before the portable dispatcher can route it to the grab owner.
  (let ((widget (native-window port (sheet-frame sheet)))
        (mask (cffi:foreign-bitfield-value 'barium.xlib::x-event-mask-flags
                                           '(:button-press-mask :button-release-mask :pointer-motion-mask))))
    (and widget (barium:widget-xwin widget)
         (eq :grab-success
             (barium.xlib:grab-pointer barium::*dpy* (barium:widget-xwin widget) nil mask
                                        :async :async 0 0 0)))))

(defmethod ungrab-pointer ((port barium-port) (pointer pointer))
  (check-session port)
  (when (port-session port) (barium.xlib:ungrab-pointer barium::*dpy* 0))
  t)

(defmethod ungrab-pointer :after ((port barium-port) (pointer pointer))
  (let* ((sheet (pointer-grabbed-p pointer))
         (frame (and sheet (sheet-frame sheet))))
    (when (and frame (eq sheet (pointer-capture frame)))
      (cancel-gadget-interaction sheet))))

(defun native-modifiers (state)
  (logior (modifier-state state)
          (if (member :mod4 state) +super-key+ 0)
          (if (member :mod5 state) +altgr-key+ 0)))

(defun native-buttons (state)
  (logior (if (member :button1 state) +left-button+ 0)
          (if (member :button2 state) +middle-button+ 0)
          (if (member :button3 state) +right-button+ 0)))

(defmethod do-distribute-event ((port barium-port) (event pointer-event))
  (let ((frame (sheet-frame (event-sheet event))))
    (when (and frame (frame-enabled-p frame))
      (let ((*current-frame* frame))
        (cluim::distribute-frame-pointer-event
         port frame event (lambda (owner) (window-frame port (native-window port owner))))))))

(defmethod do-distribute-event ((port barium-port) (event keyboard-event))
  (let ((frame (sheet-frame (event-sheet event))))
    (when (and (window-frame port (native-window port frame)) (frame-enabled-p frame))
      (let ((*current-frame* frame))
        (cluim::distribute-frame-keyboard-event frame event)))))

(defun deliver-pointer (port sheet type x y state &optional button kind)
  (let* ((pointer (port-pointer port))
         (buttons (native-buttons state))
         (mask (if (typep button '(integer 1 3)) (cluim::button-mask button) 0))
         (modifiers (native-modifiers state)))
    ;; X reports the state *before* a button transition.
    (setf (pointer-button-state pointer)
          (case type
            ((button-press-event double-click-event) (logior buttons mask))
            (button-release-event (logandc2 buttons mask))
            (otherwise buttons))
          (port-modifier-state port) modifiers)
    (when (and (eq type 'pointer-motion-event) (plusp buttons))
      (setf type 'pointer-drag-event button buttons))
    (multiple-value-bind (offset-x offset-y) (widget-origin-in-sheet sheet)
      (let ((args (when (member type '(pointer-enter-event pointer-exit-event))
                    (list :kind kind))))
        (distribute-event port (apply #'make-instance type :sheet sheet :pointer pointer
                                      :x (+ x offset-x) :y (+ y offset-y)
                                      :button button :modifier-state modifiers args))))))

(defun bind-pointer-crossings (port sheet widget live-p &key window-p)
  (barium:add-event-flags widget '(:enter-window-mask :leave-window-mask))
  (barium:with-event (widget barium:enter-notify-event (x y full-state mode))
    (when (and (eq mode :notify-normal) (funcall live-p))
      (deliver-pointer port sheet 'pointer-enter-event x y full-state)))
  (barium:with-event (widget barium:leave-notify-event (x y full-state mode))
    (when (and (eq mode :notify-normal) (funcall live-p))
      ;; Barium does not expose crossing detail. A window leave within its
      ;; bounds can be a transition to a native child, not a frame exit.
      (deliver-pointer port sheet 'pointer-exit-event x y full-state nil
                       (when (and window-p
                                  (not (and (<= 0 x) (< x (barium:get-width widget))
                                            (<= 0 y) (< y (barium:get-height widget)))))
                         :ancestor)))))

(defun bind-pointer-input (port sheet widget live-p &key window-p)
  (bind-pointer-crossings port sheet widget live-p :window-p window-p)
  (barium:add-event-flags widget '(:button-press-mask :button-release-mask :pointer-motion-mask))
  (barium:with-event (widget barium:button-press-event (x y full-state button double))
    (when (funcall live-p)
      (deliver-pointer port sheet (if double 'double-click-event 'button-press-event)
                       x y full-state button)))
  (barium:with-event (widget barium:button-release-event (x y full-state button))
    (when (funcall live-p) (deliver-pointer port sheet 'button-release-event x y full-state button)))
  (barium:with-event (widget barium:motion-notify-event (x y full-state))
    (when (funcall live-p) (deliver-pointer port sheet 'pointer-motion-event x y full-state))))

(defmethod realize-sheet :after ((port barium-port) (sheet drawing-pane) window)
  (let ((canvas (input-widget port sheet)))
    (bind-pointer-input port sheet canvas (lambda () (current-widget-p port sheet window canvas)))))

(defmethod realize-sheet :after ((port barium-port) (sheet portable-gadget) window)
  (unless (typep sheet 'drawing-pane)
    (let ((canvas (input-widget port sheet)))
      (when canvas
        (bind-pointer-input port sheet canvas (lambda () (current-widget-p port sheet window canvas)))))))

;; Barium names uppercase Latin keysyms :CAPITAL-A, etc. Keep the
;; logical key independent of the text produced by XIM (e.g. Control-A).
(defparameter *ascii-keysym-map*
  (loop for code from 32 to 126
        collect (cons (barium.xlib:charcode-keysym code) (standard-char->keysym (code-char code)))))

(defun reset-frame-pointer (port frame)
  (let* ((pointer (port-pointer port))
         (sheet (pointer-sheet pointer))
         (grabbed (pointer-grabbed-p pointer)))
    (when (and grabbed (eq frame (sheet-frame grabbed)))
      (setf (pointer-grabbed-p pointer) nil))
    (when (and sheet (eq frame (sheet-frame sheet)))
      (setf (pointer-sheet pointer) nil
            (pointer-button-state pointer) 0)
      (update-pointer-cursor pointer))))

(defmethod barium:on-event :around ((window frame-window) (event barium:key-press-event))
  ;; Barium's KBD-ARBITER around method consumes Tab before window handlers.
  ;; A CLUIM frame keeps focus in its sheet tree. Native popups and dialogs
  ;; still have their own window classes and arbiters.
  (let* ((port (window-port window))
         (frame (window-frame port window))
         (key (barium::key-press-event-keysym event))
         (state (native-modifiers (barium::key-press-event-full-state event)))
         (owned (and frame (frame-enabled-p frame) (not (barium::resolve-modal window))
                     (null barium::*grabstack*))))
    (cond ((and owned (member key '(:tab :iso-left-tab)) (member state (list 0 +shift-key+)))
           (setf (port-modifier-state port) state)
           (distribute-event port (make-instance 'key-press-event
                                                :sheet (top-level-sheet frame)
                                                :key-name key :modifier-state state))
           t)
          ((and owned *detectable-key-repeat-p* (zerop state)
                (member (or (cdr (assoc key *ascii-keysym-map*)) key) '(:return :space :kp-enter))
                (or (typep (frame-input-focus frame) 'button)
                    (and (member key '(:return :kp-enter)) (frame-default-button frame))))
           (let ((code (barium::key-press-event-keycode event))
                 (held (held-activation-keys window)))
             (unless (gethash code held)
               (setf (gethash code held) t)
               (call-next-method))))
          (t (call-next-method)))))

(defmethod barium:on-event :around ((window frame-window) (event barium:key-release-event))
  (remhash (barium::key-release-event-keycode event) (held-activation-keys window))
  (call-next-method))

(defmethod realize-sheet :after ((port barium-port) (sheet sheet) window)
  (let ((frame (sheet-frame sheet)))
    (when (or (frame-cursor-override frame) (not (eq (sheet-cursor sheet) :default)))
      (do-set-sheet-cursor port sheet (sheet-cursor sheet)))
    (when (eq sheet (top-level-sheet frame))
      (bind-pointer-input port sheet window (lambda () (window-frame port window)) :window-p t)
      (flet ((deliver (type keysym text state)
               (when (window-frame port window)
                 (setf (port-modifier-state port) (native-modifiers state))
                 (distribute-event port (make-instance type :sheet sheet :key-name (or (cdr (assoc keysym *ascii-keysym-map*)) keysym)
                                                      :text text :modifier-state (port-modifier-state port))))))
        (barium:with-event (window barium:key-press-event (keysym text full-state))
          (deliver 'key-press-event keysym text full-state))
        (barium:with-event (window barium:key-release-event (keysym text full-state))
          (deliver 'key-release-event keysym text full-state))
        (barium:with-event (window barium:destroy-notify-event ())
          (reset-frame-pointer port frame))
        (barium:with-event (window barium:focus-out-event (mode detail))
          (when (and (window-frame port window)
                     (member mode '(:notify-normal :notify-while-grabbed))
                     (not (eq detail :notify-inferior)))
            (reset-frame-pointer port frame)
            (clrhash (held-activation-keys window))
            (setf (port-modifier-state port) 0
                  (pointer-capture frame) nil)))))))
