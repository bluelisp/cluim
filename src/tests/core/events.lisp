;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Event testing

(defmethod make-test-instance
    ((class (subclass <sheet-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (event <sheet-event>)))
  (make class :sheet $dummy-sheet))

(defmethod make-test-instance
    ((class (subclass <gadget-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (event <gadget-event>)))
  (make class :gadget $dummy-gadget))

(defmethod make-test-instance
    ((class (subclass <frame-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (event <frame-event>)))
  (make class :frame $dummy-frame))


;/ event tests

(defmethod handle-all-events
    ((sheet <top-level-sheet>)) (declare (dylan-results))
  (loop while (event-pending? sheet) do
    (let ((event (read-event-no-hang sheet))))
    (handle-event (event-handler (event-client event)) event)))

(defmethod ensure-handled-events
    ((sheet <sheet>)) (declare (dylan-results (events <sequence>)))
  (handle-all-events (top-level-sheet sheet))
  (handled-events sheet))

(defmethod ensure-handled-events
    ((frame <frame>)) (declare (dylan-results (events <sequence>)))
  (handle-all-events (top-level-sheet frame))
  (handled-events frame))

(defmethod check-event (name number class client)
  (let ((events (ensure-handled-events client))))
  (let ((event (and (< number (size events)) (aref events number)))))
  (check-true name
             (and (and event
               (instance? event class))
               (equal (event-client event) client))))

(defmethod make-event-frame
    (&rest args
     &key (gadget-class <list-box>)
          gadget-class-2
     &allow-other-keys)
  (let ((gadget1 (apply make-test-pane gadget-class args))))
  (let ((gadget2 (and gadget-class-2 (make-test-pane gadget-class-2)))))
  (let ((layout (make-test-pane <column-layout>
                     :children (cond (gadget2
                                 (vector gadget1 gadget2))
                               (t
                                 (vector gadget1)))))))
  (let ((frame (make-test-frame <test-frame> :layout layout))))
  (values frame layout gadget1 gadget2))

(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <timer-event>)) (declare (dylan-results))
  (record-event sheet event))

(define-test timer-events-test
  (multiple-value-bind (frame layout) (make-event-frame))
  (ignore layout)
  (distribute-event (find-test-port) (make <timer-event> :frame frame))
  frame)


(defmethod handle-event
    ((frame <test-frame>) (event <frame-exit-event>)) (declare (dylan-results))
  (record-event frame event))

(defmethod handle-event
    ((frame <test-frame>) (event <frame-exited-event>)) (declare (dylan-results))
  (record-event frame event))

(defmethod handle-event
    ((frame <test-frame>) (event <application-exited-event>)) (declare (dylan-results))
  (record-event frame event))

(defmethod handle-event
    ((frame <test-frame>) (event <frame-created-event>)) (declare (dylan-results))
  (record-event frame event))

(defmethod handle-event
    ((frame <test-frame>) (event <frame-mapped-event>)) (declare (dylan-results))
  (record-event frame event))

(defmethod handle-event
    ((frame <test-frame>) (event <frame-unmapped-event>)) (declare (dylan-results))
  (record-event frame event))

(defmethod handle-event
    ((frame <test-frame>) (event <frame-destroyed-event>)) (declare (dylan-results))
  (record-event frame event))

(defmethod handle-event
    ((frame <test-frame>) (event <port-terminated-event>)) (declare (dylan-results))
  (record-event frame event))

(define-test frame-events-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (let ((port (find-test-port))))
  (multiple-value-bind (frame layout) (make-event-frame))
  (ignore layout)
  (let ((events (ensure-handled-events frame))))
  (check-true "Initial frame creation event received"
             (and (equal (size events) 1) (instance? (aref events 0) <frame-created-event>)))
  (setf (size (handled-events frame)) 0)
  (let ((event (make <frame-created-event> :frame frame))))
  (distribute-event port event)
  (let ((events (ensure-handled-events frame))))
  (check-true "Frame created event handled"
             (and (equal (size events) 1) (equal (aref events 0) event)))
  (setf (size (handled-events frame)) 0)
  (let ((event (make <frame-exit-event> :frame frame))))
  (distribute-event port event)
  (let ((events (ensure-handled-events frame))))
  (check-true "Frame exit event handled"
             (and (equal (size events) 1) (equal (aref events 0) event)))
  (setf (size (handled-events frame)) 0)
  (let ((event (make <frame-exited-event> :frame frame :status-code 0))))
  (distribute-event port event)
  (let ((events (ensure-handled-events frame))))
  (check-true "Frame exited event handled"
             (and (equal (size events) 1) (equal (aref events 0) event)))
  (setf (size (handled-events frame)) 0)
  (let ((event (make <frame-destroyed-event> :frame frame))))
  (distribute-event port event)
  (let ((events (ensure-handled-events frame))))
  (check-true "Frame destroyed event handled"
             (and (equal (size events) 1) (equal (aref events 0) event)))
  (setf (size (handled-events frame)) 0)
  (let ((event (make <port-terminated-event> :condition t :frame frame))))
  (distribute-event port event)
  (let ((events (ensure-handled-events frame))))
  (check-true "Port terminated event handled"
             (and (equal (size events) 1) (equal (aref events 0) event)))
  (setf (size (handled-events frame)) 0)
  (exit-frame frame)
  (let ((events (ensure-handled-events frame))))
  (check-true "Final frame exit event received"
             (and (equal (size events) 1) (instance? (aref events 0) <frame-exit-event>)))
  (setf (size (handled-events frame)) 0)
  frame)


(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <window-repaint-event>)) (declare (dylan-results))
  (record-event sheet event))

(define-test window-events-test
  (let ((port (find-test-port))))
  (multiple-value-bind (frame layout sheet) (make-event-frame))
  (ignore layout)
  (let ((event (make <window-repaint-event>
                   ;---- needs region and native region
                   :sheet sheet
                   :region (make-bounding-box 10 10 30 40)))))
  (distribute-event port event)
  (let ((events (ensure-handled-events sheet))))
  (check-true "Repaint event handled" (and (equal (size events) 1) (equal (aref events 0) event)))
  frame)


(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <pointer-motion-event>)) (declare (dylan-results))
  (record-event sheet event))

(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <pointer-enter-event>)) (declare (dylan-results))
  (record-event sheet event))

(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <pointer-exit-event>)) (declare (dylan-results))
  (record-event sheet event))

(define-test pointer-events-test
  (let ((port (find-test-port))))
  (multiple-value-bind (frame layout list-box push-button) (make-event-frame :gadget-class-2 <push-button>))
  (ignore layout)
  (funcall ; Should generate enter/motion on the list box
  distribute-event port (make <pointer-motion-event>
                              :sheet list-box
                              :pointer (port-pointer port)
                              :x 10 :y 10))
  (funcall ; Should generate exit on the list box, then enter/motion on the push button
  distribute-event port (make <pointer-motion-event>
                              :sheet push-button
                              :pointer (port-pointer port)
                              :x 10 :y 10))
  (funcall ; Should generate exit on the push button, then enter/motion on the list box
  distribute-event port (make <pointer-motion-event>
                              :sheet list-box
                              :pointer (port-pointer port)
                              :x 10 :y 10))
  ;---*** Screws up Vm-tether... put it back in at some point
  ; check-equal("event queues shared",
  ;             sheet-event-queue(list-box), sheet-event-queue(push-button));
  (let ((events (ensure-handled-events list-box))))
  (check-equal "list box expected number of events"
              (size events) 5)
  (check-event "pointer enters list box" 0 <pointer-enter-event> list-box)
  (check-event "pointer list box motion" 1 <pointer-motion-event> list-box)
  (check-event "pointer exits list box" 2 <pointer-exit-event> list-box)
  (check-event "pointer enters list box again" 0 <pointer-enter-event> list-box)
  (check-event "pointer list box motion again" 1 <pointer-motion-event> list-box)
  (let ((events (ensure-handled-events push-button))))
  (check-equal "push button expected number of events"
              (size events) 3)
  (check-event "pointer enters push button" 0 <pointer-enter-event> push-button)
  (check-event "pointer push button motion" 1 <pointer-motion-event> push-button)
  (check-event "pointer exits push button" 2 <pointer-exit-event> push-button)
  frame)


(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <key-press-event>)) (declare (dylan-results))
  (record-event sheet event))

(define-test keyboard-events-test
  (let ((port (find-test-port))))
  (multiple-value-bind (frame layout sheet) (make-event-frame))
  (ignore layout)
  (setf (port-input-focus port) sheet)        (setf (funcall ;--- kludge!
  frame-input-focus frame) sheet)        ;--- kludge!
  (let ((event (make <key-press-event>
                   :keysym :|a|
                   :sheet sheet))))
  (distribute-event port event)
  (let ((events (ensure-handled-events sheet))))
  (check-true "Keyboard event handled"
             (and (equal (size events) 1) (equal (aref events 0) event)))
  frame)


(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <button-press-event>)) (declare (dylan-results))
  (record-event sheet event))

(defmethod handle-event
    ((sheet <test-gadget-mixin>) (event <button-release-event>)) (declare (dylan-results))
  (record-event sheet event))

(defmethod sheet-press-button (sheet)
  (let ((port (port sheet))))
  (let ((event (make <button-press-event>
                   :sheet sheet
                   :pointer (port-pointer port)
                   :button $left-button
                   :x 10 :y 10))))
  (distribute-event port event)
  (let ((release-event (make <button-release-event>
                           :sheet sheet
                           :pointer (port-pointer port)
                           :button $left-button
                           :x 10 :y 10))))
  (distribute-event port release-event)
  (handle-all-events (top-level-sheet sheet)))

(defparameter *called-callback?* nil)

(defmethod test-callback (&rest args)
  (setf *called-callback?* t))

(defmethod prepare-for-test-callback ()
  (setf *called-callback?* nil))

(defmethod test-callback-invoked? ()
  *called-callback?*)

(defmethod test-button-callbacks ((button <push-button>) name)
  (sheet-press-button button)
  (check-true (concatenate "Activate callback called for " name)
             (test-callback-invoked?)))

(defmethod test-button-callbacks ((button <button>) name)
  (let ((button-value (gadget-value button))))
  (sheet-press-button button)
  (check-true (concatenate "Value changed callback called for " name)
             (test-callback-invoked?))
  (check-true (concatenate "Mouse release toggles " name)
             (equal (gadget-value button) (not button-value)))
  (sheet-press-button button)
  (check-true (concatenate "Mouse release toggles back " name)
             (equal (gadget-value button) button-value)))

(defmethod test-button-clicking (button-class)
  (let ((done-activate-callback? nil)))
  (let ((done-value-changed-callback? nil)))
  (multiple-value-bind (frame layout button) (make-event-frame
        :gadget-class button-class
         :activate-callback test-callback
         :value-changed-callback test-callback))
  (ignore layout)
  (prepare-for-test-callback)
  (test-button-callbacks button (gadget-class-name button-class))
  frame)

(defmethod test-button-box-callbacks ((box <push-box>) name)
  (let ((button (aref (gadget-box-buttons box) 0))))
  (sheet-press-button button)
  (check-true (concatenate "Activate callback called for " name)
             *called-callback?*))

(defmethod test-button-box-callbacks ((box <button-box>) name)
  (let ((layout (sheet-child box))))
  (let ((buttons (sheet-children layout))))
  (sheet-press-button (aref buttons 1))
  (check-true (concatenate "Value changed callback called for " name)
             *called-callback?*)
  (check-equal (concatenate name " selection updated on activating button 2")
              (gadget-selection box)
              (list 1))
  (sheet-press-button (aref buttons 2))
  (check-true (concatenate name " selection updated on activating button 3")
             (progn
               (let ((selection (gadget-selection box))))
               (dylan-select box by instance?
                 <radio-box> => (equal selection (list 2))
                 <check-box> => (and (equal (size selection) 2)
                                  (every? (rcurry member? (list 1 2)) selection))))))

(defmethod test-button-box-clicking
    (button-box-class &key (items (list "red" "green" "blue")))
  (let ((done-activate-callback? nil)))
  (let ((done-value-changed-callback? nil)))
  (multiple-value-bind (frame layout button) (make-event-frame
        :gadget-class button-box-class
         :activate-callback test-callback
         :value-changed-callback test-callback
         :items items))
  (ignore layout)
  (prepare-for-test-callback)
  (test-button-box-callbacks button (gadget-class-name button-box-class))
  frame)

(define-test mouse-button-events-test
  (test-button-clicking <push-button>)
  (test-button-clicking <radio-button>)
  (test-button-clicking <check-button>)
  (test-button-box-clicking <push-box>)
  (test-button-box-clicking <radio-box>)
  (test-button-box-clicking <check-box>))


;/ Define the events test suite

(define-suite duim-events-suite
  test timer-events-test
  test frame-events-test
  test window-events-test
  test pointer-events-test
  test keyboard-events-test
  test mouse-button-events-test)
