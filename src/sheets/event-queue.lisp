;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Event queues

; Event queues encapsulate both a queue and a notification that serves to
; synchronize multiple threads

(defclass event-queue ()
  ((head :initform nil) (tail :initform nil) (waiters :initform nil)
   (lock :reader event-queue-lock :initform
         #+sb-thread (sb-thread:make-mutex :name "Event queue")
         #+ccl (ccl:make-lock "Event queue")
         #-(or sb-thread ccl) nil)))

(export (quote (event-queue event-queue-push event-queue-push-last event-queue-pop
                event-queue-pop-no-hang event-queue-top event-queue-wait event-queue-empty-p
                event-queue-clear)))

(defmacro with-event-queue-locked ((queue) &body body)
  #+sb-thread `(sb-thread:with-mutex ((event-queue-lock ,queue)) ,@body)
  #+ccl `(ccl:with-lock-grabbed ((event-queue-lock ,queue)) ,@body)
  #-(or sb-thread ccl) `(progn ,@body))

(defun insert-queue-event (queue event last-p)
  (with-event-queue-locked (queue)
    (with-slots (head tail waiters) queue
      (cond ((null head)
             (setf head (list event) tail head)
             ; If there are any threads waiting for something to go into
             ; the event queue, wake them up now
             (dolist (waiter waiters)
               #+sb-thread (sb-thread:signal-semaphore waiter)
               #+ccl (ccl:signal-semaphore waiter))
             (setf waiters nil))
            (last-p (setf (cdr tail) (list event) tail (cdr tail)))
            (t (push event head)))))
  (values))

(defmethod event-queue-push ((queue event-queue) event)
  (insert-queue-event queue event nil))

(defmethod event-queue-push-last ((queue event-queue) event)
  (insert-queue-event queue event t))

(defun event-deadline (timeout)
  (when timeout
    (check-type timeout (real 0 *))
    (+ (get-internal-real-time) (ceiling (* timeout internal-time-units-per-second)))))

(defun event-time-remaining (deadline)
  (when deadline
    (/ (max 0 (- deadline (get-internal-real-time))) internal-time-units-per-second)))

(defun first-queue-event (queue remove-p timeout)
  ;; Register under the same lock as the empty check. A private semaphore
  ;; retains a wakeup even if the producer runs before we start waiting.
  (let ((deadline (event-deadline timeout)))
    (with-slots (head tail waiters) queue
      (loop
        (let (waiter remaining)
          (unwind-protect
               (progn
                 (with-event-queue-locked (queue)
                   (when head
                     (return (values (if remove-p
                                         (prog1 (pop head) (unless head (setf tail nil)))
                                         (car head))
                                     nil)))
                   (setf remaining (event-time-remaining deadline))
                   (when (eql remaining 0) (return (values nil t)))
                   (setf waiter #+sb-thread (sb-thread:make-semaphore)
                                #+ccl (ccl:make-semaphore)
                                #-(or sb-thread ccl) (error "No event producer available."))
                   (push waiter waiters))
                 #+sb-thread (sb-thread:wait-on-semaphore waiter :timeout remaining)
                 #+ccl (if remaining (ccl:timed-wait-on-semaphore waiter remaining)
                           (ccl:wait-on-semaphore waiter)))
            (when waiter
              (with-event-queue-locked (queue)
                (setf waiters (delete waiter waiters))))))))))

(defmethod event-queue-pop ((queue event-queue))
  ; Block until there's something to pop
  (values (first-queue-event queue t nil)))

(defmethod event-queue-pop-no-hang ((queue event-queue))
  (values (first-queue-event queue t 0)))

(defmethod event-queue-top ((queue event-queue))
  (values (first-queue-event queue nil nil)))

(defmethod event-queue-wait ((queue event-queue) &key timeout)
  ; If the queue is empty, we must have timed out
  (nth-value 1 (first-queue-event queue nil timeout)))

(defmethod event-queue-empty-p ((queue event-queue))
  ; Don't bother locking
  ;; CL locks anyway for cross-thread visibility.
  (with-event-queue-locked (queue) (with-slots (head) queue (null head))))

(defmethod event-queue-clear ((queue event-queue))
  (with-event-queue-locked (queue)
    (with-slots (head tail) queue (setf head nil tail nil)))
  (values))
