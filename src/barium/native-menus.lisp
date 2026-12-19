(in-package #:cluim.barium)

(defmethod show-message-dialog ((port barium-port) (owner simple-frame) title text)
  (check-session port)
  (let ((window (native-window port owner)))
    (when (window-frame port window)
      (barium:message-dialog window :title title :text text :padding 12 :wrap :none :modal-p t))))

(defun menu-key-spec (accelerator)
  ;; Barium takes a list of modifiers followed by an X keysym keyword.
  (mapcar (lambda (key)
            (etypecase key
              (keyword key)
              (character (intern (string-upcase key) :keyword))))
          (if (listp accelerator) accelerator (list accelerator))))

(defun native-menu-contents (group activate)
  ;; Menus and buttons are popup descriptors, not fixed-layout child widgets.
  (labels ((contents (group)
             (loop for child in (sheet-children group)
                   append (if (typep child 'menu-box)
                              (contents child)
                              (list (descriptor child)))))
           (descriptor (item)
             (etypecase item
               (menu-separator :separator)
               (menu (list :text (gadget-label item)
                           :menu (lambda ()
                                   (update-gadget item)
                                   (contents item))))
               (menu-button
                (let ((key (menu-key-spec (menu-button-accelerator item))))
                  (flet ((dispatch () (funcall activate item))
                         (selected () (gadget-value item)))
                    (list* :text (gadget-label item) :lambda #'dispatch :hotkey key
                           :active-fn (lambda () (gadget-enabled-p item))
                           (ecase (gadget-selection-mode item)
                             (:none nil)
                             (:single (list :radio-fn #'selected :radio-value t))
                             (:multiple (list :tick-fn #'selected))))))))))
    (contents group)))

(defclass native-menu-bar (barium:menubar)
  ((signature :initarg :signature :reader menu-bar-signature)
   (key-bindings :initform nil :accessor menu-bar-key-bindings)
   (signal-bindings :initform nil :accessor menu-bar-signal-bindings)))

(defun menu-bar-top-level-signature (bar)
  (loop for child in (sheet-children bar)
        collect (cons child (when (typep child 'menu) (copy-seq (gadget-label child))))))

(defmethod widget-representation-current-p ((bar menu-bar) (widget native-menu-bar))
  (equal (menu-bar-signature widget) (menu-bar-top-level-signature bar)))

(defmethod retire-widget ((widget native-menu-bar) window)
  (let ((open (slot-value widget 'barium::opened))
        (keys (slot-value window 'barium::kbd-registered-keys)))
    (when open (barium::collapse-down open))
    (dolist (binding (menu-bar-key-bindings widget))
      (destructuring-bind (key . handler) binding
        (setf (gethash key keys) (remove handler (gethash key keys) :test #'eq))))
    (dolist (ref (menu-bar-signal-bindings widget))
      (barium:unbind window ref))))

(defun bind-menu-input (port window)
  ;; A canvas is not a Barium keyboard receiver. Forward window-level
  ;; gestures to the native menu arbiter unless the frame will already
  ;; handle the accelerator via the portable event bridge.
  (flet ((forward-key (source event)
           (let* ((frame (window-frame port source))
                  (table (and frame (frame-command-table frame)))
                  (key (append (slot-value event 'barium::state)
                               (list (slot-value event 'barium::keysym)))))
             (when (and frame (not (and table (find-command-by-accelerator table key))))
               (barium::dispatch-key source event)))))
    (barium:bind window 'barium:key-press-event #'forward-key)
    (barium:bind window 'barium:key-release-event #'forward-key)))

(defmethod realize-sheet ((port barium-port) (bar menu-bar) window)
  (let* ((frame (sheet-frame bar))
         (state (gethash frame (frame-states port)))
         (keys (slot-value window 'barium::kbd-registered-keys))
         (signals (slot-value window 'barium::listeners))
         (previous-keys (loop for key being the hash-keys of keys using (hash-value handlers)
                              append (loop for handler in handlers collect (cons key handler))))
         (menu-signals '(:show-menu-accelerators :hide-menu-accelerators))
         (previous-refs (loop for signal in menu-signals
                              append (mapcar #'first (gethash signal signals)))))
    (unless (window-state-menu-input-bound-p state)
      (bind-menu-input port window)
      (setf (window-state-menu-input-bound-p state) t))
    (flet ((dispatch (item)
             ;; Barium defers popup callbacks until after ungrabbing X.
             (when (and (window-frame port window) (frame-enabled-p frame)
                        (sheet-ancestor-p item bar) (gadget-enabled-p item))
               (let ((*current-frame* frame))
                 (activate-gadget item)))))
      (let ((widget (make-instance 'native-menu-bar :parent window
                                   :signature (menu-bar-top-level-signature bar)
                                   :menu (native-menu-contents bar #'dispatch))))
        (do-sheet-tree
         (lambda (item)
           (when (typep item 'menu-button)
             (let ((key (menu-key-spec (menu-button-accelerator item))))
               (when key
                 (barium:with-registered-key window key spec (dispatch item))))))
         bar)
        (setf (menu-bar-key-bindings widget)
              (loop for key being the hash-keys of keys using (hash-value handlers)
                    append (loop for handler in handlers
                                 unless (find handler previous-keys :key #'cdr :test #'eq)
                                   collect (cons key handler)))
              (menu-bar-signal-bindings widget)
              (loop for signal in menu-signals
                    append (loop for (ref) in (gethash signal signals)
                                 unless (member ref previous-refs) collect ref))
              (gethash bar (native-widgets port frame)) widget)))))

(defun open-native-popup (port menu owner activate x y)
  (let* ((frame (if (typep owner 'frame) owner (sheet-frame owner)))
         (window (and frame (native-window port frame))))
    (when (and window (window-frame port window))
      (let ((sheet (if (typep owner 'frame) (top-level-sheet owner) owner)))
        (multiple-value-bind (x y)
            (if (and x y)
                (values x y)
                (pointer-position (port-pointer port) :sheet sheet))
          (update-gadget menu)
          (let ((items (native-menu-contents menu activate)))
            (when items
              (multiple-value-bind (wx wy) (sheet-to-window sheet x y)
                (values (barium:popup-menu window (round wx) (round wy) items) window)))))))))

(defmethod cluim::port-display-menu ((port barium-port) menu owner x y)
  (open-native-popup port menu owner
                     (lambda (item)
                       (let ((*current-frame* (if (typep owner 'frame) owner (sheet-frame owner))))
                         (activate-gadget item)))
                     x y))

(defmethod cluim::port-choose-from-menu ((port barium-port) owner menu value)
  (let ((selected-p nil)
        (selection nil)
        (closed-at nil))
    (multiple-value-bind (popup window)
        (open-native-popup port menu owner
                           (lambda (item)
                             (setf selection (gadget-value item) selected-p t))
                           nil nil)
      (when popup
        (when value
          (let ((index (position value (slot-value popup 'barium::widgets)
                                 :test #'equal
                                 :key (lambda (item) (slot-value item 'barium::text)))))
            (when index (setf (barium::menu-sel-idx popup) index))))
        (unwind-protect
             (run-native-loop-until
              port (lambda ()
                     (or selected-p
                         (not (window-frame port window))
                         (and (not (barium:widget-xwin popup))
                              ;; Barium dispatches selection via a timer after
                              ;; it closes the popup and releases the X grab.
                              (>= (- (get-internal-real-time)
                                     (or closed-at (setf closed-at (get-internal-real-time))))
                                  (/ internal-time-units-per-second 10))))))
          (when (barium:widget-xwin popup) (barium::close-window popup)))))
    (values selection selected-p)))
