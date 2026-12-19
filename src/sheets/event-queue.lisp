;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Event queues

; Event queues encapsulate both a queue and a notification that serves to
; synchronize multiple threads
(defclass <event-queue> (<object>) ((dylan-slot
  sealed constant slot %deque :: <object-deque> = make (<object-deque>)) (dylan-slot
  sealed constant slot %non-empty :: <notification> = make (<notification> , :lock make (<lock>)))) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<event-queue>))
(define-domain initialize sealed <event-queue>)


(defmethod event-queue-push
    ((queue <event-queue>) (event <event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-lock (associated-lock (%non-empty queue))
    (when (empty? (%deque queue))
      (funcall ; If there are any threads waiting for something to go into
      ; the event queue, wake them up now
      release-all (%non-empty queue)))
    (push (%deque queue) event)))

(defmethod event-queue-push-last
    ((queue <event-queue>) (event <event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-lock (associated-lock (%non-empty queue))
    (when (empty? (%deque queue))
      (release-all (%non-empty queue)))
    (push-last (%deque queue) event)))

(defmethod event-queue-pop
    ((queue <event-queue>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (event <event>)))
  (with-lock (associated-lock (%non-empty queue))
    ; Block until there's something to pop
    (loop while (empty? (%deque queue)) do
      (wait-for (%non-empty queue)))
    (pop (%deque queue))))

(defmethod event-queue-top
    ((queue <event-queue>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (event <event>)))
  (with-lock (associated-lock (%non-empty queue))
    (loop while (empty? (%deque queue)) do
      (wait-for (%non-empty queue)))
    (aref (%deque queue) 0)))

(defmethod event-queue-wait
    ((queue <event-queue>) &key timeout) (declare (dylan-modifiers sealed)) (declare (dylan-results (timed-out? <boolean>)))
  (with-lock (associated-lock (%non-empty queue))
    (loop while (empty? (%deque queue)) do
      (wait-for (%non-empty queue) :timeout timeout))
    (funcall ; If the queue is empty, we must have timed out
    empty? (%deque queue))))

(defmethod event-queue-empty?
    ((queue <event-queue>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (funcall ; Don't bother locking
  empty? (%deque queue)))

(defmethod event-queue-clear ((queue <event-queue>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-lock (associated-lock (%non-empty queue))
    (setf (size (%deque queue)) 0)))

