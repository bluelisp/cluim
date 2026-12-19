;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Pointers (aka, the mouse)

(in-package #:cluim)

(export '(standard-pointer make-pointer pointer-sheet pointer-button-state
          pointer-position do-pointer-position set-pointer-position do-set-pointer-position
          pointer-cursor do-set-pointer-cursor do-set-sheet-cursor update-pointer-cursor
          pointer-state-changed-p pointer-grabbed-p grab-pointer ungrab-pointer
          do-with-pointer-grabbed with-pointer-grabbed frame-cursor-override
          do-with-busy-cursor with-busy-cursor))

(defgeneric pointer-sheet (pointer))
(defgeneric pointer-button-state (pointer))
(defgeneric pointer-position (pointer &key sheet))
(defgeneric do-pointer-position (port pointer sheet))
(defgeneric set-pointer-position (pointer x y &key sheet))
(defgeneric do-set-pointer-position (port pointer sheet x y))
(defgeneric pointer-cursor (pointer))
(defgeneric (setf pointer-cursor) (cursor pointer))
(defgeneric do-set-pointer-cursor (port pointer cursor))
(defgeneric do-set-sheet-cursor (port sheet cursor))
(defgeneric pointer-grabbed-p (pointer))
(defgeneric (setf pointer-grabbed-p) (sheet pointer))
(defgeneric grab-pointer (port pointer sheet))
(defgeneric ungrab-pointer (port pointer))
(defgeneric do-with-pointer-grabbed (port sheet continuation))


(defclass standard-pointer (pointer)
  ((port :initarg :port :initform nil :reader port :writer (setf %port))
   (sheet :initform nil :accessor pointer-sheet)
   ; The pointer button state gets maintained by each back-end
   (button-state :type integer :initform 0 :accessor pointer-button-state)
   (x :type integer :initform 0)
   (y :type integer :initform 0)
   (position-changed-p :initform nil)
   (cursor :initform :default :reader pointer-cursor)
   (grabbed :initform nil :reader pointer-grabbed-p)))

(defun make-pointer (&key port display)
  (declare (ignore display))
  (make-instance 'standard-pointer :port port))

(defmethod display ((pointer standard-pointer))
  (let ((sheet (pointer-sheet pointer)))
    (and sheet (display sheet))))


(defmethod (setf pointer-cursor) (cursor (pointer standard-pointer))
  (unless (eq (pointer-cursor pointer) cursor)
    (do-set-pointer-cursor (port pointer) pointer cursor)
    (setf (slot-value pointer 'cursor) cursor))
  cursor)

(defmethod do-set-pointer-cursor (port (pointer pointer) cursor)
  (declare (ignore port cursor))
  (values))

(defmethod do-set-sheet-cursor ((port port) (sheet sheet) cursor)
  (declare (ignore cursor))
  (values))

(defgeneric update-pointer-cursor (pointer &key sheet frame))
(defmethod update-pointer-cursor ((pointer pointer)
                                  &key (sheet (pointer-sheet pointer))
                                       (frame (and sheet (sheet-frame sheet))))
  (setf (pointer-cursor pointer)
        (or (and frame (frame-cursor-override frame))
            (and sheet (sheet-cursor sheet))
            :default))
  (values))

(defmethod (setf sheet-cursor) :after (cursor (sheet sheet))
  (declare (ignore cursor))
  (let ((port (port sheet)))
    (when (and port (eq sheet (pointer-sheet (port-pointer port))))
      (update-pointer-cursor (port-pointer port)))))

(defgeneric (setf frame-cursor-override) (cursor frame))
(defmethod (setf frame-cursor-override) (cursor (frame basic-frame))
  (unless (eq cursor (frame-cursor-override frame))
    (setf (slot-value frame 'cursor-override) cursor)
    (let* ((port (frame-port frame))
           (pointer (and port (port-pointer port)))
           (sheet (and pointer (pointer-sheet pointer))))
      (when (and pointer (or (null sheet) (eq frame (sheet-frame sheet))))
        (update-pointer-cursor pointer :frame frame))))
  cursor)


; This is robust against ungrafted sheets and umapped frames,
; because 'with-busy-cursor' often gets used in initialization code...
(defmacro with-busy-cursor ((frame &optional (cursor :busy)) &body body)
  `(do-with-busy-cursor ,frame ,cursor (lambda () ,@body)))

(defgeneric do-with-busy-cursor (object cursor continuation))
(defmethod do-with-busy-cursor ((sheet sheet) cursor (continuation function))
  (let ((frame (sheet-frame sheet)))
    (if frame
        (do-with-busy-cursor frame cursor continuation)
        (funcall continuation))))                ; sheet is not grafted

(defmethod do-with-busy-cursor ((frame frame) cursor (continuation function))
  (let ((old-cursor (frame-cursor-override frame)))
    (unwind-protect
         (progn
           (setf (frame-cursor-override frame) cursor)
           (funcall continuation))
      (setf (frame-cursor-override frame) old-cursor))))


; Returns X and Y in sheet's coordinate system
(defmethod pointer-position ((pointer standard-pointer) &key sheet)
  (cond ((and sheet (not (eq sheet (pointer-sheet pointer))))
         ; He's asking for the position w.r.t. another sheet,
         ; so we have to consult the port directly
         (do-pointer-position (port pointer) pointer sheet))
        (t
         (with-slots (x y) pointer (values x y)))))

; X and Y are in the sheet's coordinate system
(defmethod set-pointer-position ((pointer standard-pointer) (x integer) (y integer) &key sheet)
  (setf (slot-value pointer 'x) x
        (slot-value pointer 'y) y
        (slot-value pointer 'position-changed-p) t)
  (when (and sheet (not (eq sheet (pointer-sheet pointer))))
    (do-set-pointer-position (port pointer) pointer sheet x y))
  (values))

(defgeneric pointer-state-changed-p (pointer old-sheet old-x old-y))
(defmethod pointer-state-changed-p ((pointer standard-pointer) old-sheet old-x old-y)
  (let ((sheet (pointer-sheet pointer)))
    (multiple-value-bind (x-position y-position) (pointer-position pointer :sheet sheet)
      (values (or (not (eq sheet old-sheet))
                  ; Compare coordinates with eql, not =, because null values can be passed in
                  (not (eql old-x x-position))
                  (not (eql old-y y-position)))
              sheet x-position y-position))))


;/ Pointer grabbing

;---*** What should we do if one thread tries to grab the pointer
;---*** when another thread already has the grab?
(defmethod (setf pointer-grabbed-p) (sheet (pointer standard-pointer))
  (let ((port (port pointer)))
    (unless (eq (pointer-grabbed-p pointer) sheet)
      (cond (sheet
             (let ((old-focus (port-input-focus port)))
               (when (grab-pointer port pointer sheet)
                 (setf (slot-value pointer 'grabbed) sheet)
                 (when (and (not (eq sheet old-focus))
                            (eq (port-focus-policy port) :sheet-under-pointer)
                            (sheet-handles-keyboard-p sheet))
                   (setf (port-input-focus port) sheet)))))
            ((ungrab-pointer port pointer)
             (setf (slot-value pointer 'grabbed) nil)))))
  sheet)

(defmethod grab-pointer ((port port) (pointer pointer) (sheet sheet))
  t)

(defmethod ungrab-pointer ((port port) (pointer pointer))
  t)

(defmacro with-pointer-grabbed ((sheet) &body body)
  (let ((target (gensym)))
    `(let ((,target ,sheet))
       (do-with-pointer-grabbed (or (port ,target)
                                    (let ((frame (sheet-frame ,target)))
                                      (and frame (frame-port frame))))
                                ,target (lambda () ,@body)))))

(defmethod do-with-pointer-grabbed ((port port) (sheet sheet) (continuation function))
  (let* ((pointer (port-pointer port))
         (old (pointer-grabbed-p pointer)))
    (unwind-protect
         (progn
           (setf (pointer-grabbed-p pointer) sheet)
           (funcall continuation))
      (setf (pointer-grabbed-p pointer) old))))
