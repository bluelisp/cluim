(in-package #:cluim.barium)

(defclass barium-clipboard (cluim::portable-clipboard)
  ((port :initarg :port :reader clipboard-port)))

(export 'request-system-clipboard-text)

;; Barium's selection mixin must precede WINDOW in the precedence list.
;; The unmapped window belongs to the X connection, not to the frame that
;; supplied the text. Closing one of several frames must not lose the copy.
(defclass clipboard-selection (barium::selection-handler barium:window)
  ((read-timer :initform nil :accessor clipboard-read-timer)))

(defmethod barium:on-event :before ((widget clipboard-selection)
                                   (event barium:destroy-notify-event))
  (declare (ignore event))
  (when (clipboard-read-timer widget)
    (barium:remove-event-source (clipboard-read-timer widget))
    (setf (clipboard-read-timer widget) nil))
  (barium::cancel-incr-timeout widget :clipboard)
  (barium::abort-outbound-incr widget :clipboard))

(defvar *clipboard-selection* nil)

(defmethod run-frame :around ((port barium-port) frame)
  (declare (ignore frame))
  (if (port-session port)
      (call-next-method)
      ;; WITH-BARIUM closes the display on unwind and X releases ownership.
      (let ((*clipboard-selection* nil))
        (call-next-method))))

(defmethod open-clipboard ((port barium-port) (sheet sheet))
  (check-session port)
  (if (port-session port)
      (cluim::open-portable-clipboard port sheet 'barium-clipboard :port port)
      (call-next-method)))

(defun destroy-clipboard-selection (widget)
  (when widget
    (barium:destroy widget)))

(defun make-clipboard-selection ()
  ;; Barium's exit cleanup also destroys unmapped WINDOW instances.
  (make-instance 'clipboard-selection :width 1 :height 1 :exit-on-close-p nil))

(defun publish-clipboard-text (text)
  (let ((previous *clipboard-selection*)
        (widget nil))
    (unwind-protect
         (when text
           (setf widget (make-clipboard-selection))
           ;; The last input timestamp may precede a foreign client's copy.
           ;; This waits only for a server PropertyNotify on a fresh window;
           ;; it neither runs the event loop nor waits for another client.
           (let ((barium::*last-event-time* 0))
             (when (barium::set-selection widget :clipboard text)
               (setf *clipboard-selection* widget
                     widget nil))))
      (destroy-clipboard-selection widget)
      (when (or (null text) (not (eq previous *clipboard-selection*)))
        ;; Destroying our window cannot clear a selection another client owns.
        (when (null text) (setf *clipboard-selection* nil))
        (destroy-clipboard-selection previous)))))

(defmethod close-clipboard :around ((port barium-port) (clipboard barium-clipboard))
  (check-session port)
  (let* ((store (cluim::clipboard-storage clipboard))
         (publish-p (and (port-session port)
                         (eq clipboard (cluim::clipboard-store-active store))
                         (cluim::clipboard-writing-p clipboard)))
         (text (and publish-p (cluim::clipboard-store-text store))))
    (multiple-value-prog1 (call-next-method)
      (when publish-p (publish-clipboard-text text)))))

(defun readable-clipboard-text-p (clipboard)
  (check-session (clipboard-port clipboard))
  (cluim::active-store clipboard)
  (or (cluim::clipboard-writing-p clipboard)
      (and *clipboard-selection*
           (= (barium:widget-xwin *clipboard-selection*)
              (barium.xlib:get-selection-owner barium::*dpy*
                                              (barium:intern-atom :clipboard))))))

;; GET-SELECTION transfers foreign text via Barium's event loop. Neither
;; blocking that loop nor reentering it from this synchronous API is safe.
;; While running, only locally written text is readable; the object format
;; remains process-local regardless of native selection ownership.
(defmethod clipboard-data-available-p ((type (eql 'string)) (clipboard barium-clipboard))
  (and (readable-clipboard-text-p clipboard) (call-next-method)))

(defmethod get-clipboard-data-as ((type (eql 'string)) (clipboard barium-clipboard))
  (and (readable-clipboard-text-p clipboard) (call-next-method)))

(defun request-system-clipboard-text (sheet callback &key (timeout 5))
  "Request X11 CLIPBOARD text from a sheet on the running Barium event thread.
Return T if scheduled. CALLBACK receives (success-p text) asynchronously on
that thread; text is NIL on failure or timeout. Requests still pending when
the session ends are discarded. No portable clipboard handle is required."
  (check-type timeout (real (0)))
  (let ((port (cluim::clipboard-sheet-port sheet)))
    (unless (and (typep port 'barium-port) (port-session port))
      (return-from request-system-clipboard-text nil))
    (check-session port)
    (let ((widget (make-clipboard-selection))
          (finished-p nil))
      (labels ((deliver (success-p text)
                 (setf (clipboard-read-timer widget) nil)
                 (destroy-clipboard-selection widget)
                 (unless (zerop (hash-table-count (window-frames port)))
                   (funcall callback success-p (and success-p text))))
               (finish (success-p text)
                 (unless finished-p
                   (setf finished-p t)
                   (when (clipboard-read-timer widget)
                     (barium:remove-event-source (clipboard-read-timer widget)))
                   ;; Barium may call back inline for in-process owners, or
                   ;; continue updating its transfer state after calling us.
                   (setf (clipboard-read-timer widget)
                         (barium-base:make-deferred-lambda (0)
                           (deliver success-p text)))
                   (barium:add-event-source (clipboard-read-timer widget)))))
        (setf (clipboard-read-timer widget)
              (barium-base:make-deferred-lambda (timeout)
                (setf finished-p t)
                (deliver nil nil)))
        (barium:add-event-source (clipboard-read-timer widget))
        (let* ((x-owner (barium.xlib:get-selection-owner barium::*dpy*
                                                        (barium:intern-atom :clipboard)))
               (cached (gethash :clipboard barium::*selections-acquired*)))
          (cond
            ((zerop x-owner) (finish nil nil))
            (t
             ;; An X SelectionClear may be queued but not yet dispatched.
             ;; Do not let GET-SELECTION shortcut to a stale local owner.
             (let ((barium::*selections-acquired*
                     (if (and cached (eql x-owner (barium:widget-xwin cached)))
                         barium::*selections-acquired*
                         (make-hash-table)))
                   ;; A stale input timestamp may predate the new owner.
                   (barium::*last-event-time* 0))
               (barium::get-selection widget :clipboard #'finish)
               (barium.xlib:flush barium::*dpy*)))))))
    t))

(defmethod request-clipboard-text :around ((sheet sheet) callback)
  (or (request-system-clipboard-text sheet callback)
      (call-next-method)))
