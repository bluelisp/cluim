(defpackage #:cluim.barium
  (:use #:cl #:cluim)
  (:export #:barium-port))

(in-package #:cluim.barium)

(defclass barium-port (port)
  ((on-open :initarg :on-open :initform nil :reader on-open)
   (on-paint :initarg :on-paint :initform nil :reader on-paint)
   (session :initform nil :accessor port-session)
   (frames :initform (make-hash-table :test #'eq) :reader frame-states)
   (windows :initform (make-hash-table :test #'eq) :reader window-frames)))

(defclass frame-window (barium:window)
  ((port :initarg :port :reader window-port)
   (held-activation-keys :initform (make-hash-table) :reader held-activation-keys)))

(defstruct window-state
  window closing-p
  menu-input-bound-p
  (widgets (make-hash-table :test #'eq))
  (realized-sheets (make-hash-table :test #'eq)))

;; The display, event loop and all native resources belong to the dynamic
;; extent of the outermost run-frame, on its calling thread only.
(defvar *session* nil)
(defvar *detectable-key-repeat-p* nil)

(defun enable-detectable-key-repeat ()
  ;; Text input still receives repeated presses. Buttons distinguish them
  ;; from separate activations by the absence of synthetic key releases.
  (cffi:with-foreign-object (supported :int)
    (and (plusp (cffi:foreign-funcall "XkbSetDetectableAutoRepeat"
                                    :pointer barium::*dpy* :int 1 :pointer supported :int))
         (plusp (cffi:mem-ref supported :int)))))

(defun check-session (port)
  (unless (eq *session* (port-session port))
    (error "Barium operations must run on the owning event-loop thread.")))

(defmethod call-after-port-delay ((port barium-port) seconds function)
  (check-session port)
  (let* ((loop-source barium::*event-loop*)
         (timer (make-instance 'barium-base:deferred-lambda :interval seconds :lambda function)))
    (barium-base:add-source loop-source timer)
    (lambda () (barium-base:remove-source loop-source timer))))

(defun native-window (port frame)
  (let ((state (gethash frame (frame-states port))))
    (when state (window-state-window state))))

(defun native-widgets (port frame)
  (let ((state (gethash frame (frame-states port))))
    (when state (window-state-widgets state))))

(defun window-frame (port window)
  (let ((frame (gethash window (window-frames port))))
    (when (and frame (not (window-state-closing-p (gethash frame (frame-states port)))))
      frame)))

(defun current-widget-p (port sheet window widget)
  (let ((frame (window-frame port window)))
    (and widget frame (eq frame (sheet-frame sheet))
         (eq widget (gethash sheet (native-widgets port frame))))))

(defmethod frame-running-p ((port barium-port) frame)
  (not (null (native-window port frame))))

(defclass barium-medium (basic-medium)
  ((context :initarg :context :accessor cairo-context)
   (clip-stack :initform nil :accessor cairo-clip-stack)
   (path-clip :initform nil :accessor cairo-path-clip)
   (local-coordinates-p :initarg :local-coordinates-p :initform nil
                        :reader cairo-local-coordinates-p)))

(declaim (ftype function sheet-opaque-background-rgb))

(defun widget-bounds (sheet)
  (cond ((typep sheet 'viewport) (cluim::inner-bounds sheet))
        (t
         (multiple-value-bind (left top width height) (sheet-bounds sheet)
           (let ((view (and (typep sheet 'drawing-pane) (sheet-viewport sheet))))
             (if view
                 ;; Drawing panes can exceed the range of X11 window positions
                 ;; and Cairo backing surface sizes, including live children
                 ;; embedded in a scrolled recording pane.
                 (multiple-value-bind (view-x view-y view-width view-height)
                     (cluim::inner-bounds view)
                   (let* ((view-right (+ view-x view-width))
                          (view-bottom (+ view-y view-height))
                          (x (min view-right (max left view-x)))
                          (y (min view-bottom (max top view-y))))
                     (values x y
                             (max 0 (- (min (+ left width) view-right) x))
                             (max 0 (- (min (+ top height) view-bottom) y))
                             (- x left) (- y top))))
                 (values left top width height)))))))

(defun widget-origin-in-sheet (sheet)
  (multiple-value-bind (left top width height x y) (widget-bounds sheet)
    (declare (ignore left top width height))
    (values (or x 0) (or y 0))))

;; Paint in canvas-local coordinates, not in frame or viewport coordinates.
;; Barium coalesces exposure and REDRAW requests by native widget; exposure
;; rectangles are not carried through its :DRAW signal. Repaint the full
;; current backing surface, including after Barium recreates it on resize.
(defun paint-canvas (port sheet window canvas)
  (when (current-widget-p port sheet window canvas)
    (let ((width (barium:get-width canvas))
          (height (barium:get-height canvas)))
      (multiple-value-bind (x y) (widget-origin-in-sheet sheet)
        (barium:with-cairo (cr canvas)
          (barium:set-source-rgb cr (sheet-opaque-background-rgb port sheet))
          (barium.cairo:paint cr)
          (unless (and (zerop x) (zerop y))
            (barium.cairo:translate cr (float (- x) 1d0) (float (- y) 1d0)))
          (paint-sheet sheet
                       (make-instance 'barium-medium :context cr :port port :sheet sheet
                                      :drawable (barium:get-surface canvas) :local-coordinates-p t
                                      :foreground (get-default-foreground port sheet)
                                      :background (get-default-background port sheet)
                                      :default-text-style (get-default-text-style port sheet))
                       (make-rectangle x y (+ x width) (+ y height)))))
      (when (and (on-paint port) (current-widget-p port sheet window canvas))
        (funcall (on-paint port) sheet)))))

(defgeneric realize-sheet (port sheet window))

(defmethod realize-sheet ((port barium-port) (sheet sheet) window)
  (declare (ignore window)))

(defun widget-parent (port sheet window)
  (let ((view (sheet-viewport sheet)))
    (if view (gethash view (native-widgets port (sheet-frame sheet))) window)))

(defun solid-background-components (ink)
  (cond ((typep ink 'color) (color-rgb ink))
        ((typep ink '(unsigned-byte 24))
         (values (/ (ldb (byte 8 16) ink) 255)
                 (/ (ldb (byte 8 8) ink) 255)
                 (/ (ldb (byte 8 0) ink) 255) 1))
        ((eq ink +foreground+) (solid-background-components +default-foreground+))
        ((eq ink +background+) (solid-background-components +default-background+))
        ((and (typep ink 'brush) (= (brush-mode ink) +boole-1+)
              (not (or (brush-tile ink) (brush-stipple ink) (brush-fill-style ink))))
         (solid-background-components (brush-foreground ink)))))

(defun sheet-opaque-background-rgb (port sheet)
  (multiple-value-bind (red green blue) (color-rgb +default-background+)
    (flet ((layer (ink)
             ;; X cannot represent a pattern, so keep the resolved solid below it.
             (multiple-value-bind (r g b alpha) (solid-background-components ink)
               (when alpha
                 (let ((under (- 1 alpha)))
                   (setf red (+ (* r alpha) (* red under))
                         green (+ (* g alpha) (* green under))
                         blue (+ (* b alpha) (* blue under))))))))
      (layer (port-default-background port sheet))
      (let ((frame (sheet-frame sheet)))
        (when frame (layer (default-background frame))))
      (dolist (ancestor (reverse (loop for node = sheet then (sheet-parent node)
                                       while node collect node)))
        (layer (default-background ancestor))))
    (color-pixel (make-rgb-color red green blue))))

(defun x-background-pixel (display rgb)
  ;; Barium widgets use the default visual of screen zero. Packed RGB is a
  ;; toolkit color, and only matches the X pixel on some TrueColor visuals.
  (let ((visual (barium.xlib:default-visual display 0)))
    (cffi:with-foreign-slots ((barium.xlib::class barium.xlib::red-mask
                               barium.xlib::green-mask barium.xlib::blue-mask)
                              visual (:struct barium.xlib::visual))
      (if (= barium.xlib::class 4) ; X11 TrueColor
          (flet ((component (mask shift)
                   (let ((low-bit (logand mask (- mask))))
                     (* low-bit (round (* (truncate mask low-bit)
                                         (/ (ldb (byte 8 shift) rgb) 255)))))))
            (logior (component barium.xlib::red-mask 16)
                    (component barium.xlib::green-mask 8)
                    (component barium.xlib::blue-mask 0)))
          (cffi:foreign-funcall "XBlackPixel" :pointer display :int 0 :unsigned-long)))))

(defmethod realize-sheet ((port barium-port) (view viewport) window)
  (let* ((parent (widget-parent port view window))
         (background (sheet-opaque-background-rgb port view)))
    ;; The viewport has no draw method of its own. Let X fill uncovered areas.
    (setf (gethash view (native-widgets port (sheet-frame view)))
          (make-instance 'barium:widget :parent parent
                         :background background
                         :backing-pixel (x-background-pixel barium::*dpy* background)))))

(defun update-viewport-background (port view widget)
  (let ((background (sheet-opaque-background-rgb port view)))
    (unless (eql background (barium:get-background widget))
      (let ((display barium::*dpy*)
            (window (barium:widget-xwin widget)))
        (barium:set-background widget background)
        (barium.xlib:set-window-background display window
                                          (x-background-pixel display background))
        ;; XClearWindow clips against native children and leaves mapping and
        ;; input focus alone.
        (cffi:foreign-funcall "XClearWindow" :pointer display :unsigned-long window :int)))))

(defun realize-gadget-canvas (port sheet window)
  (multiple-value-bind (left top width height) (widget-bounds sheet)
    (let ((view (sheet-viewport sheet)))
      (when view
        (multiple-value-bind (x y) (cluim::inner-bounds view)
          (decf left x)
          (decf top y)))
      (let ((canvas (make-instance 'barium:canvas :parent (widget-parent port sheet window) :buffered t
                                   :x left :y top :width (max 1 width) :height (max 1 height))))
        (setf (gethash sheet (native-widgets port (sheet-frame sheet))) canvas)
        (barium:with-signal canvas :draw (paint-canvas port sheet window canvas))
        (barium:with-signal canvas :resized
          (when (current-widget-p port sheet window canvas) (barium:redraw canvas)))))))

(defmethod realize-sheet ((port barium-port) (sheet drawing-pane) window)
  (realize-gadget-canvas port sheet window))

(defmethod realize-sheet ((port barium-port) (sheet portable-gadget) window)
  (realize-gadget-canvas port sheet window))

(defmethod realize-sheet ((port barium-port) (sheet cluim::button-box-pane-mixin) window)
  (declare (ignore window))
  ;; The box lays out portable button children, each with its own canvas.
  nil)

(defmethod realize-sheet ((port barium-port) (sheet spin-box-pane) window)
  (declare (ignore window))
  nil)

(defmethod realize-sheet ((port barium-port) (sheet label) window)
  (setf (gethash sheet (native-widgets port (sheet-frame sheet)))
        (make-instance 'barium:label :parent (widget-parent port sheet window) :text (gadget-label sheet)
                                 :x-align :left :padding 0)))

(defgeneric widget-representation-current-p (sheet widget))
(defmethod widget-representation-current-p (sheet widget)
  (declare (ignore sheet widget))
  t)

(defgeneric retire-widget (widget window))
(defmethod retire-widget (widget window)
  (declare (ignore widget window)))

(defun reconcile-widget-tree (port frame window)
  (let ((widgets (native-widgets port frame))
        (realized (window-state-realized-sheets (gethash frame (frame-states port))))
        (visited (make-hash-table :test #'eq))
        (retired (make-hash-table :test #'eq)))
    (labels ((retire (sheet widget)
               (retire-widget widget window)
               (remhash sheet widgets)
               (remhash sheet realized)
               (setf (gethash widget retired) t))
             (visit (sheet)
               ;; Bulk replacement publishes the child list before grafting the
               ;; new sheets. Only realize children that are already attached.
               (when (eq (sheet-frame sheet) frame)
                 (setf (gethash sheet visited) t)
                 (let ((widget (gethash sheet widgets)))
                   (when (and widget
                              (or (not (eq (barium:widget-parent widget)
                                           (widget-parent port sheet window)))
                                  (not (widget-representation-current-p sheet widget))))
                     (retire sheet widget))
                   (unless (gethash sheet realized)
                     (realize-sheet port sheet window)
                     (setf (gethash sheet realized) t)))
                 (unless (typep sheet 'menu-bar)
                   (map nil #'visit (sheet-children sheet))))))
      (visit (top-level-sheet frame))
      (maphash (lambda (sheet widget)
                 (unless (gethash sheet visited) (retire sheet widget)))
               widgets)
      (maphash (lambda (sheet ignored)
                 (declare (ignore ignored))
                 (unless (gethash sheet visited) (remhash sheet realized)))
               realized))
    ;; Queue only the roots: Barium destroys their native descendants too.
    ;; Hide immediately, but leave Cairo surfaces alive until dispatch returns.
    (maphash (lambda (widget ignored)
               (declare (ignore ignored))
               (unless (gethash (barium:widget-parent widget) retired)
                 (barium:hide widget)
                 (barium:destroy-widget widget)))
             retired)))

(defun sync-widget-tree (port frame)
  (let ((widgets (native-widgets port frame)))
    (labels ((visit (sheet visible origin-x origin-y)
               (multiple-value-bind (left top width height) (widget-bounds sheet)
                 (let* ((widget (gethash sheet widgets))
                        (children (layout-visible-children sheet))
                        (view (typep sheet 'viewport))
                        (visible (and visible (or (not widget)
                                                  (and (plusp width) (plusp height))))))
                   (when widget
                     (barium:move widget (- left origin-x) (- top origin-y))
                     (barium:resize widget (max 1 width) (max 1 height))
                     (barium::set-geometry widget)
                     (if visible
                         ;; SHOW also maps all X children, including retired
                         ;; children waiting for deferred destruction.
                         (barium.xlib:map-window barium::*dpy* (barium:widget-xwin widget))
                         (barium:hide widget)))
                   (unless (typep sheet 'menu-bar)
                     (map nil (lambda (child)
                                (visit child (and visible (find child children))
                                       (if view left origin-x) (if view top origin-y)))
                          (sheet-children sheet)))))))
      (visit (top-level-sheet frame) t 0 0))))

(defgeneric place-sheets (port frame width height))

(defmethod place-sheets ((port barium-port) frame width height)
  (reconcile-widget-tree port frame (native-window port frame))
  (allocate-space (top-level-sheet frame) 0 0 width height)
  (setf (slot-value frame 'cluim::width) width
        (slot-value frame 'cluim::height) height)
  (when (frame-input-focus frame)
    (ensure-sheet-visible (frame-input-focus frame)))
  (sync-widget-tree port frame)
  (redraw-widget-tree port frame (top-level-sheet frame)))

(declaim (ftype function redraw-widget-tree))

(defun live-tree-changed (parent)
  (let* ((frame (unless (typep parent 'output-record) (sheet-frame parent)))
         (port (and frame (frame-port frame))))
    (when (and (not cluim::*updating-frame-wrapper*)
               (typep port 'barium-port)
               (window-frame port (native-window port frame)))
      (check-session port)
      (relayout-frame frame))))

(defmethod cluim::note-child-added :around ((parent sheet) (child sheet))
  ;; Run after layout-specific :after methods (e.g. withdrawing stack pages).
  (multiple-value-prog1 (call-next-method) (live-tree-changed parent)))

(defmethod cluim::note-child-removed :around ((parent sheet) (child sheet))
  (let* ((frame (unless (typep parent 'output-record) (sheet-frame parent)))
         (port (and frame (frame-port frame)))
         (live (and (typep port 'barium-port)
                    (window-frame port (native-window port frame)))))
    (when live (check-session port))
    (multiple-value-prog1 (call-next-method)
      (when live
        (flet ((removed-p (sheet) (and sheet (sheet-ancestor-p sheet child))))
          (let ((pointer (port-pointer port)))
            (when (removed-p (pointer-grabbed-p pointer))
              (setf (pointer-grabbed-p pointer) nil))
            (when (removed-p (pointer-sheet pointer))
              (setf (pointer-sheet pointer) nil
                    (pointer-button-state pointer) 0)
              (update-pointer-cursor pointer)))
          (when (removed-p (pointer-capture frame))
            (setf (pointer-capture frame) nil))
          (when (removed-p (frame-input-focus frame))
            (setf (frame-input-focus frame) nil))))
      (live-tree-changed parent))))

(defmethod make-event-queue :around ((framem frame-manager) frame)
  ;; Barium's loop dispatches device events on the calling thread.
  (unless (typep (port framem) 'barium-port)
    (call-next-method)))

(defmethod cluim::attach-frame-layout ((port barium-port) framem frame layout)
  (make-instance 'top-level-sheet :frame frame :frame-manager framem :child layout))

(defun detach-native-frame (frame)
  (let ((root (cluim::%top-level-sheet frame)))
    (when (and root (typep frame 'dialog-frame))
      (dolist (sheet (append (list (frame-layout frame) (frame-menu-bar frame)
                                   (frame-tool-bar frame) (frame-status-bar frame))
                             (when (typep frame 'dialog-frame)
                               (list (dialog-exit-button frame) (dialog-cancel-button frame)
                                     (dialog-help-button frame)))
                             (when (typep frame 'property-frame)
                               (list (dialog-apply-button frame)))
                             (when (typep frame 'wizard-frame)
                               (list (dialog-back-button frame) (dialog-next-button frame)))))
        (when (and sheet (sheet-parent sheet) (sheet-ancestor-p sheet root))
          (remove-child (sheet-parent sheet) sheet)))))
  (unless (eq (frame-state frame) :detached)
    (detach-frame (frame-manager frame) frame)))

(defvar *waiting-dialog* nil)

(defun run-native-loop-until (port finished-p)
  (let* ((loop-source barium::*event-loop*)
         (had-frames (plusp (hash-table-count (window-frames port))))
         (completion (make-instance 'barium-base:periodic-lambda
                                    :interval 1/60
                                    :lambda (lambda ()
                                              ;; A nested wait can start inside
                                              ;; Barium's own frame timer.
                                              (barium::process-pending)
                                              (barium::do-redraw)
                                              (when (funcall finished-p)
                                                (barium-base:exit-loop loop-source)
                                                t)))))
    (unless (funcall finished-p)
      (unwind-protect
           (progn
             (barium-base:add-source loop-source completion)
             (barium-base:run-loop loop-source))
        (barium-base:remove-source loop-source completion)))
    ;; RUN-LOOP consumes its exit flag even when a closing window set it.
    (when (and had-frames (zerop (hash-table-count (window-frames port))))
      (barium-base:exit-loop loop-source))))

(defun forget-window (port window)
  (let ((frame (gethash window (window-frames port))))
    (when frame
      (clrhash (native-widgets port frame))
      (remhash window (window-frames port))
      (remhash frame (frame-states port))
      (detach-native-frame frame)
      ;; A nested START-FRAME has already returned; its cleanup cannot
      ;; release these references when the native window finally closes.
      (setf (slot-value frame 'cluim::port) nil
            (pointer-capture frame) nil
            (slot-value frame 'cluim::input-focus) nil)
      (when (or (eq frame *waiting-dialog*)
                (zerop (hash-table-count (window-frames port))))
        (barium:exit-loop)))))

(defun dispose-window (port window)
  ;; Also used when setup or an event callback unwinds past the event loop.
  (unwind-protect
       (when (barium:widget-xwin window) (barium:destroy window))
    (forget-window port window)))

(defun open-frame-window (port frame)
  (let* ((layout (top-level-sheet frame))
         (geometry (cluim::frame-geometry frame))
         (width (or (aref geometry 2) (max 1 (nth-value 0 (compose-space layout)))))
         (height (or (aref geometry 3) (max 1 (nth-value 1 (compose-space layout)))))
         (window (make-instance 'frame-window :port port :title (or (frame-title frame) "")
                                :width width :height height
                                :transient-for (native-window port (frame-owner frame))
                                :modal-p (member (frame-mode frame) '(:modal :system-modal))
                                :destroy-on-close-p nil :exit-on-close-p nil))
         (state (make-window-state :window window))
         (opened nil))
    (unwind-protect
         (progn
           (setf (gethash frame (frame-states port)) state
                 (gethash window (window-frames port)) frame)
           ;; WM_DELETE_WINDOW and exit-frame both arrive here. Defer native
           ;; destruction until Barium has finished dispatching/drawing.
           (barium:with-event (window barium:close-event ())
             (when (and (window-frame port window) (frame-can-exit-p frame))
               (setf (window-state-closing-p state) t)
               (barium:destroy-widget window)))
           (barium:with-event (window barium:destroy-notify-event ())
             (forget-window port window))
           (barium:with-event (window barium:map-notify-event ())
             (when (window-frame port window) (sync-widget-tree port frame)))
           ;; Barium has already adopted the ConfigureNotify dimensions when
           ;; it emits :RESIZED. Child canvases repaint again on their own
           ;; resize notification, after their backing surfaces are updated.
           (barium:with-signal window :resized
             (when (window-frame port window)
               (place-sheets port frame (barium:get-width window) (barium:get-height window))
               (redraw-widget-tree port frame (top-level-sheet frame))))
           (barium:set-base-size window 1 1)
           (place-sheets port frame width height)
           (setf (frame-mapped-p frame) t)
           (barium:show window)
           (when (on-open port) (funcall (on-open port) port frame))
           (setf opened t)
           window)
      (unless opened (dispose-window port window)))))

(defun make-frame-window (port frame)
  (let ((opened nil))
    (unwind-protect
         (progn
           (when (eq (frame-state frame) :detached)
             (attach-frame (frame-manager frame) frame))
           (prog1 (open-frame-window port frame)
             (setf opened t)))
      (unless opened (detach-native-frame frame)))))

(defun call-with-native-session (port function)
  (check-session port)
  (if (port-session port)
      (funcall function)
      (let ((*session* (gensym "BARIUM-SESSION")))
        (setf (port-session port) *session*)
        (unwind-protect
             (barium:with-barium ()
               ;; Barium 0.4.3 leaves the loop and X atom caches global.
               (let ((*detectable-key-repeat-p* (enable-detectable-key-repeat))
                     (barium::*event-loop* (make-instance 'barium-base:event-loop))
                     (barium::*atom-code-to-symbol-cache* (make-hash-table))
                     (barium::*atom-symbol-to-code-cache* (make-hash-table :test #'eq)))
                 (unwind-protect
                      (funcall function)
                   ;; MAPHASH permits removing its current entry.
                   (maphash (lambda (window owner)
                              (declare (ignore owner))
                              (dispose-window port window))
                            (window-frames port)))))
          (setf (port-session port) nil)))))

(defmethod run-frame ((port barium-port) frame)
  (check-session port)
  (if (port-session port)
      (if (member (frame-mode frame) '(:modal :system-modal))
          (let ((*waiting-dialog* frame))
            (make-frame-window port frame)
            ;; Reuse the X event sources, timers and display of the current session.
            (run-native-loop-until port (lambda () (null (native-window port frame))))
            (values-list (cons (frame-exit-status frame) (frame-exit-values frame))))
          (progn (make-frame-window port frame) nil))
      (call-with-native-session
       port (lambda ()
              (make-frame-window port frame)
              (barium:event-loop)
              (values-list (cons (frame-exit-status frame) (frame-exit-values frame)))))))

(defmethod close-frame ((port barium-port) frame)
  (check-session port)
  (let ((window (native-window port frame)))
    (when (window-frame port window) (barium:close-window window))))

(defun redraw-widget-tree (port frame root)
  (let ((widgets (native-widgets port frame)))
    (labels ((visit (sheet)
               (let ((widget (gethash sheet widgets)))
                 (when widget
                   (when (typep sheet 'viewport)
                     (update-viewport-background port sheet widget))
                   (when (typep widget 'barium:label)
                     (unless (equal (barium:get-text widget) (gadget-label sheet))
                       (barium:set-text widget (gadget-label sheet))))
                   (when (typep widget 'barium:button)
                     (barium:set-active widget (gadget-enabled-p sheet)))
                   (barium:redraw widget)))
               (map nil #'visit (sheet-children sheet))))
      (visit root))))

(defun repaint-background-subtree (frame root)
  (let ((port (and frame (frame-port frame))))
    (when (and root (typep port 'barium-port)
               (window-frame port (native-window port frame)))
      (check-session port)
      (redraw-widget-tree port frame root))))

(defmethod (setf default-background) :after (ink (sheet sheet))
  (declare (ignore ink))
  (repaint-background-subtree (sheet-frame sheet) sheet))

(defmethod (setf default-background) :after (ink (frame cluim::basic-frame))
  (declare (ignore ink))
  (repaint-background-subtree frame (top-level-sheet frame)))

(defmethod repaint-sheet ((port barium-port) sheet)
  (check-session port)
  (let* ((frame (sheet-frame sheet))
         (window (native-window port frame)))
    (when (window-frame port window)
      (reconcile-widget-tree port frame window)
      (sync-widget-tree port frame)
      (redraw-widget-tree port frame sheet))))

(setf cluim:*default-port-class* 'barium-port)
