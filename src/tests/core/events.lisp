;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-event-tests)

;/ Event testing

;; Keep the more specific EQL factories in classes.lisp for events with
;; additional required arguments.
(defmethod make-test-instance ((class symbol))
  (cond ((subtypep class 'sheet-event)
         (make-instance class :sheet *dummy-sheet*))
        ((subtypep class 'frame-event)
         (make-instance class :frame *dummy-frame*))
        (t
         (call-next-method))))


;/ event tests

(defmethod handle-all-events ((sheet top-level-sheet))
  (loop while (event-pending-p sheet) do
    (let ((event (read-event-no-hang sheet)))
      (handle-event (event-handler (event-client event)) event))))

(defmethod ensure-handled-events ((sheet sheet))
  (handle-all-events (top-level-sheet sheet))
  (handled-events sheet))

#+cluim-later-event-tests
(defmethod ensure-handled-events ((frame frame))
  (handle-all-events (top-level-sheet frame))
  (handled-events frame))

(defun check-event (name number class client)
  (let* ((events (ensure-handled-events client))
         (event (and (< number (length events)) (aref events number))))
    (check-true name
                (and event
                     (typep event class)
                     (eq (event-client event) client)))))


;;; Portable sheet hierarchy used by the window, pointer and keyboard cases.
;;; The original column layout and event targets are retained, but no frame or
;;; gadget behavior is needed for these protocols.
(defun make-event-sheet-hierarchy (&key two-sheets)
  (let* ((port (find-test-port))
         (display (find-display :port port))
         (sheet1 (make-instance 'test-event-sheet :width 40 :height 15))
         (sheet2 (and two-sheets
                      (make-instance 'test-event-sheet :width 40 :height 15)))
         (layout (make-instance 'column-layout
                                :children (if sheet2
                                              (vector sheet1 sheet2)
                                              (vector sheet1))))
         (height (if sheet2 100 50))
         (top (make-instance 'test-top-level-sheet
                             :display display :frame nil
                             :child layout
                             :event-queue (make-instance 'event-queue)
                             :width 100 :height height)))
    (add-child display top)
    (allocate-space top 0 0 100 height)
    (setf (sheet-mapped-p top :do-repaint nil) t)
    (values port top layout sheet1 sheet2)))

(defun cleanup-event-sheet-hierarchy (port top)
  (when (port-input-focus port)
    (setf (port-input-focus port) nil))
  (setf (pointer-sheet (port-pointer port)) nil
        (fill-pointer (cluim::%trace-stack port)) 0)
  (when top
    (setf (sheet-mapped-p top :do-repaint nil) nil)
    (let ((queue (sheet-event-queue top)))
      (when queue (event-queue-clear queue)))
    (when (sheet-parent top)
      (remove-child (sheet-parent top) top)))
  (values))

(defmacro with-event-sheet-hierarchy
    ((port top layout sheet1 &optional sheet2) &body body)
  `(multiple-value-bind (,port ,top ,layout ,sheet1 ,@(when sheet2 (list sheet2)))
       (make-event-sheet-hierarchy :two-sheets ,(not (null sheet2)))
     (declare (ignorable ,port ,top ,layout ,sheet1 ,@(when sheet2 (list sheet2))))
     (unwind-protect
          (progn ,@body)
       (cleanup-event-sheet-hierarchy ,port ,top))))


;; Milestone III/IV boundary: this factory needs LIST-BOX, TEST-FRAME and
;; MAKE-TEST-FRAME. The timer and frame lifecycle cases below additionally
;; need their frame event classes. Their assertions are preserved verbatim in
;; substance and remain conditional rather than being replaced by sheet stubs.
#+cluim-later-event-tests
(progn

(defun make-event-frame
    (&rest args
     &key (gadget-class 'list-box) gadget-class-2
     &allow-other-keys)
  (remf args :gadget-class)
  (remf args :gadget-class-2)
  (let* ((gadget1 (apply #'make-test-pane gadget-class args))
         (gadget2 (and gadget-class-2 (make-test-pane gadget-class-2)))
         (layout (make-test-pane 'column-layout
                                 :children (if gadget2
                                               (vector gadget1 gadget2)
                                               (vector gadget1))))
         (frame (make-test-frame 'test-frame :layout layout)))
    (values frame layout gadget1 gadget2)))

(defmethod handle-event
    ((sheet test-gadget-mixin) (event timer-event))
  (record-event sheet event))

(defun timer-events-test ()
  (multiple-value-bind (frame layout) (make-event-frame)
    (declare (ignore layout))
    (distribute-event (find-test-port) (make-instance 'timer-event :frame frame))
    frame))


(defmethod handle-event
    ((frame test-frame) (event frame-exit-event))
  (record-event frame event))

(defmethod handle-event
    ((frame test-frame) (event frame-exited-event))
  (record-event frame event))

(defmethod handle-event
    ((frame test-frame) (event application-exited-event))
  (record-event frame event))

(defmethod handle-event
    ((frame test-frame) (event frame-created-event))
  (record-event frame event))

(defmethod handle-event
    ((frame test-frame) (event frame-mapped-event))
  (record-event frame event))

(defmethod handle-event
    ((frame test-frame) (event frame-unmapped-event))
  (record-event frame event))

(defmethod handle-event
    ((frame test-frame) (event frame-destroyed-event))
  (record-event frame event))

(defmethod handle-event
    ((frame test-frame) (event port-terminated-event))
  (record-event frame event))

(defun frame-events-test ()
  ;; Upstream :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (let ((port (find-test-port)))
    (multiple-value-bind (frame layout) (make-event-frame)
      (declare (ignore layout))
      (let ((events (ensure-handled-events frame)))
        (check-true "Initial frame creation event received"
                    (and (= (length events) 1)
                         (typep (aref events 0) 'frame-created-event))))
      (setf (fill-pointer (handled-events frame)) 0)
      (let ((event (make-instance 'frame-created-event :frame frame)))
        (distribute-event port event)
        (let ((events (ensure-handled-events frame)))
          (check-true "Frame created event handled"
                      (and (= (length events) 1) (eq (aref events 0) event)))))
      (setf (fill-pointer (handled-events frame)) 0)
      (let ((event (make-instance 'frame-exit-event :frame frame)))
        (distribute-event port event)
        (let ((events (ensure-handled-events frame)))
          (check-true "Frame exit event handled"
                      (and (= (length events) 1) (eq (aref events 0) event)))))
      (setf (fill-pointer (handled-events frame)) 0)
      (let ((event (make-instance 'frame-exited-event :frame frame :status-code 0)))
        (distribute-event port event)
        (let ((events (ensure-handled-events frame)))
          (check-true "Frame exited event handled"
                      (and (= (length events) 1) (eq (aref events 0) event)))))
      (setf (fill-pointer (handled-events frame)) 0)
      (let ((event (make-instance 'frame-destroyed-event :frame frame)))
        (distribute-event port event)
        (let ((events (ensure-handled-events frame)))
          (check-true "Frame destroyed event handled"
                      (and (= (length events) 1) (eq (aref events 0) event)))))
      (setf (fill-pointer (handled-events frame)) 0)
      (let ((event (make-instance 'port-terminated-event :condition t :frame frame)))
        (distribute-event port event)
        (let ((events (ensure-handled-events frame)))
          (check-true "Port terminated event handled"
                      (and (= (length events) 1) (eq (aref events 0) event)))))
      (setf (fill-pointer (handled-events frame)) 0)
      (exit-frame frame)
      (let ((events (ensure-handled-events frame)))
        (check-true "Final frame exit event received"
                    (and (= (length events) 1)
                         (typep (aref events 0) 'frame-exit-event))))
      (setf (fill-pointer (handled-events frame)) 0)
      frame)))

)                                       ; #+cluim-later-event-tests


(defmethod handle-event
    ((sheet test-gadget-mixin) (event window-repaint-event))
  (record-event sheet event))

(defun window-events-test ()
  (with-event-sheet-hierarchy (port top layout sheet)
    (let ((event (make-instance 'window-repaint-event
                                ;---- needs region and native region
                                :sheet sheet
                                :region (make-bounding-box 10 10 30 40))))
      (distribute-event port event)
      (let ((events (ensure-handled-events sheet)))
        (check-true "Repaint event handled"
                    (and (= (length events) 1) (eq (aref events 0) event)))))
    top))


(defmethod handle-event
    ((sheet test-gadget-mixin) (event pointer-motion-event))
  (record-event sheet event))

(defmethod handle-event
    ((sheet test-gadget-mixin) (event pointer-enter-event))
  (record-event sheet event))

(defmethod handle-event
    ((sheet test-gadget-mixin) (event pointer-exit-event))
  (record-event sheet event))

(defun pointer-events-test ()
  ;; These are sheet crossing tests, not gadget callback tests. The variable
  ;; names retain the upstream targets while using two recording sheets.
  (with-event-sheet-hierarchy (port top layout list-box push-button)
    ; Should generate enter/motion on the list box
    (distribute-event port (make-instance 'pointer-motion-event
                                          :sheet list-box
                                          :pointer (port-pointer port)
                                          :x 10 :y 10))
    ; Should generate exit on the list box, then enter/motion on the push button
    (distribute-event port (make-instance 'pointer-motion-event
                                          :sheet push-button
                                          :pointer (port-pointer port)
                                          :x 10 :y 10))
    ; Should generate exit on the push button, then enter/motion on the list box
    (distribute-event port (make-instance 'pointer-motion-event
                                          :sheet list-box
                                          :pointer (port-pointer port)
                                          :x 10 :y 10))
    ;---*** Screws up Vm-tether... put it back in at some point
    ; check-equal("event queues shared",
    ;             sheet-event-queue(list-box), sheet-event-queue(push-button));
    (let ((events (ensure-handled-events list-box)))
      (check-equal "list box expected number of events"
                   (length events) 5))
    (check-event "pointer enters list box" 0 'pointer-enter-event list-box)
    (check-event "pointer list box motion" 1 'pointer-motion-event list-box)
    (check-event "pointer exits list box" 2 'pointer-exit-event list-box)
    (check-event "pointer enters list box again" 0 'pointer-enter-event list-box)
    (check-event "pointer list box motion again" 1 'pointer-motion-event list-box)
    (let ((events (ensure-handled-events push-button)))
      (check-equal "push button expected number of events"
                   (length events) 3))
    (check-event "pointer enters push button" 0 'pointer-enter-event push-button)
    (check-event "pointer push button motion" 1 'pointer-motion-event push-button)
    (check-event "pointer exits push button" 2 'pointer-exit-event push-button)
    top))


(defmethod handle-event
    ((sheet test-gadget-mixin) (event key-press-event))
  (record-event sheet event))

(defun keyboard-events-test ()
  (with-event-sheet-hierarchy (port top layout sheet)
    (setf (port-input-focus port) sheet)        ;--- kludge!
    ;; The upstream FRAME-INPUT-FOCUS assignment was frame-only;
    ;; port focus is sufficient for this sheet-only fixture.
    ;--- kludge!
    (let ((event (make-instance 'key-press-event
                                :key-name :a :text "a"
                                :sheet sheet)))
      (distribute-event port event)
      (let ((events (ensure-handled-events sheet)))
        (check-true "Keyboard event handled"
                    (and (= (length events) 1) (eq (aref events 0) event)))))
    top))


;; Milestone III/IV boundary: BUTTON event handling needs a frame for pointer
;; capture, MAKE-EVENT-FRAME needs its frame/list fixtures, and the button-box
;; cases need PUSH-BOX, RADIO-BOX and CHECK-BOX. Keep the complete callback and
;; selection assertions here until those implementations are available.
#+cluim-later-event-tests
(progn

(defmethod handle-event
    ((sheet test-gadget-mixin) (event button-press-event))
  (record-event sheet event))

(defmethod handle-event
    ((sheet test-gadget-mixin) (event button-release-event))
  (record-event sheet event))

(defun sheet-press-button (sheet)
  (let* ((port (port sheet))
         (event (make-instance 'button-press-event
                               :sheet sheet
                               :pointer (port-pointer port)
                               :button +left-button+
                               :x 10 :y 10)))
    (distribute-event port event)
    (let ((release-event (make-instance 'button-release-event
                                        :sheet sheet
                                        :pointer (port-pointer port)
                                        :button +left-button+
                                        :x 10 :y 10)))
      (distribute-event port release-event)
      (handle-all-events (top-level-sheet sheet)))))

(defparameter *called-callback?* nil)

(defun test-callback (&rest args)
  (declare (ignore args))
  (setf *called-callback?* t))

(defun prepare-for-test-callback ()
  (setf *called-callback?* nil))

(defun test-callback-invoked? ()
  *called-callback?*)

(defmethod test-button-callbacks ((button push-button) name)
  (sheet-press-button button)
  (check-true (concatenate 'string "Activate callback called for " name)
              (test-callback-invoked?)))

(defmethod test-button-callbacks ((button button) name)
  (let ((button-value (gadget-value button)))
    (sheet-press-button button)
    (check-true (concatenate 'string "Value changed callback called for " name)
                (test-callback-invoked?))
    (check-true (concatenate 'string "Mouse release toggles " name)
                (equal (gadget-value button) (not button-value)))
    (sheet-press-button button)
    (check-true (concatenate 'string "Mouse release toggles back " name)
                (equal (gadget-value button) button-value))))

(defun test-button-clicking (button-class)
  (multiple-value-bind (frame layout button)
      (make-event-frame :gadget-class button-class
                        :activate-callback #'test-callback
                        :value-changed-callback #'test-callback)
    (declare (ignore layout))
    (prepare-for-test-callback)
    (test-button-callbacks button (gadget-class-name button-class))
    frame))

(defmethod test-button-box-callbacks ((box push-box) name)
  (let ((button (aref (gadget-box-buttons box) 0)))
    (sheet-press-button button)
    (check-true (concatenate 'string "Activate callback called for " name)
                *called-callback?*)))

(defmethod test-button-box-callbacks ((box button-box) name)
  (let* ((layout (sheet-child box))
         (buttons (sheet-children layout)))
    (sheet-press-button (elt buttons 1))
    (check-true (concatenate 'string "Value changed callback called for " name)
                *called-callback?*)
    (check-equal (concatenate 'string name " selection updated on activating button 2")
                 (gadget-selection box)
                 (list 1))
    (sheet-press-button (elt buttons 2))
    (check-true (concatenate 'string name " selection updated on activating button 3")
                (let ((selection (gadget-selection box)))
                  (typecase box
                    (radio-box (equal selection (list 2)))
                    (check-box (and (= (length selection) 2)
                                    (every (lambda (index) (member index '(1 2))) selection))))))))

(defun test-button-box-clicking
    (button-box-class &key (items (list "red" "green" "blue")))
  (multiple-value-bind (frame layout button)
      (make-event-frame :gadget-class button-box-class
                        :activate-callback #'test-callback
                        :value-changed-callback #'test-callback
                        :items items)
    (declare (ignore layout))
    (prepare-for-test-callback)
    (test-button-box-callbacks button (gadget-class-name button-box-class))
    frame))

(defun mouse-button-events-test ()
  (test-button-clicking 'push-button)
  (test-button-clicking 'radio-button)
  (test-button-clicking 'check-button)
  (test-button-box-clicking 'push-box)
  (test-button-box-clicking 'radio-box)
  (test-button-box-clicking 'check-box))

)                                       ; #+cluim-later-event-tests


;/ Define the events test suite

(defun duim-events-suite ()
  #+cluim-later-event-tests (timer-events-test)
  #+cluim-later-event-tests (frame-events-test)
  (window-events-test)
  (pointer-events-test)
  (keyboard-events-test)
  #+cluim-later-event-tests (mouse-button-events-test))

(defun run-event-tests ()
  (duim-events-suite)
  t)
