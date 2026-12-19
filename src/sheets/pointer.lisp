;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Pointers (aka, the mouse)

(define-protocol <<pointer-protocol>>
  getter (pointer-sheet
    pointer :: <pointer>) (=> sheet :: (false-or <abstract-sheet>))
  getter (pointer-button-state
    pointer :: <pointer>) (=> state :: <integer>)
  function (pointer-position
    pointer :: <pointer> &key sheet) (=> x :: <integer> y :: <integer>)
  function (do-pointer-position
    port :: <abstract-port> pointer :: <pointer> sheet :: <abstract-sheet>)
 (=> x :: <integer> y :: <integer>)
  function (set-pointer-position
    pointer :: <pointer> x :: <integer> y :: <integer> &key sheet) (=>)
  function (do-set-pointer-position
    port :: <abstract-port> pointer :: <pointer> sheet :: <abstract-sheet>
     x :: <integer> y :: <integer>) (=>)
  getter (pointer-cursor
    pointer :: <pointer>) (=> cursor :: <cursor>)
  setter (pointer-cursor-setter
    cursor :: <cursor> pointer :: <pointer>) (=> cursor :: <cursor>)
  function (do-set-pointer-cursor
    port :: <abstract-port> pointer :: <pointer> cursor :: <cursor>) (=>)
  function (do-set-sheet-cursor
    port :: <abstract-port> sheet :: <sheet> cursor :: <cursor>) (=>)
  getter (pointer-grabbed?
    pointer :: <pointer>)
 (=> sheet :: (false-or <abstract-sheet>))
  getter (pointer-grabbed?-setter
    sheet :: (false-or <abstract-sheet>) pointer :: <pointer>)
 (=> sheet :: (false-or <abstract-sheet>))
  function (grab-pointer
    port :: <abstract-port> pointer :: <pointer> sheet :: <abstract-sheet>)
 (=> success? :: <boolean>)
  function (ungrab-pointer
    port :: <abstract-port> pointer :: <pointer>)
 (=> success? :: <boolean>)
  function (do-with-pointer-grabbed
    port :: <abstract-port> sheet :: <sheet> continuation :: <function>)
 (=> &rest values))


(defclass <standard-pointer> (<pointer>) ((dylan-slot
  sealed slot port :: false-or (<port>) = nil ,
    :init-keyword :port ,
    :setter %port-setter) (dylan-slot
  sealed slot pointer-sheet :: false-or (<sheet>) = nil) (dylan-slot
  ; The pointer button state gets maintained by each back-end
  sealed slot pointer-button-state :: <integer> = 0) (dylan-slot
  sealed slot %x-position :: <integer> = 0) (dylan-slot
  sealed slot %y-position :: <integer> = 0) (dylan-slot
  sealed slot %position-changed? :: <boolean> = nil) (dylan-slot
  sealed slot pointer-cursor :: <cursor> = :|default| ,
    :setter %cursor-setter) (dylan-slot
  sealed slot pointer-grabbed? :: false-or (<sheet>) = nil ,
    :setter %grabbed?-setter)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-pointer>))
(define-domain initialize sealed <standard-pointer>)

(defmethod make
    ((class (eql <pointer>)) &key port display) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pointer <standard-pointer>)))
  (ignore display)
  (make <standard-pointer> :port port))

(defmethod display
    ((pointer <standard-pointer>)) (declare (dylan-results (display (false-or <display>))))
  (let ((sheet (pointer-sheet pointer))))
  (and sheet (display sheet)))


(defmethod pointer-cursor-setter
    ((cursor <cursor>) (pointer <standard-pointer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (cursor <cursor>)))
  (unless (eq (pointer-cursor pointer) cursor)
    (do-set-pointer-cursor (port pointer) pointer cursor)
    (setf (%cursor pointer) cursor))
  cursor)

(defmethod do-set-sheet-cursor
    ((_port <port>) (sheet <sheet>) (cursor <cursor>)) (declare (dylan-results))
  (ignore sheet cursor)
  nil)

(defmethod update-pointer-cursor
    ((pointer <pointer>)
     &key (sheet (pointer-sheet pointer))
          (frame (and sheet (sheet-frame sheet))))
 (declare (dylan-results))
  (setf (pointer-cursor pointer)
    (or (or (and frame (frame-cursor-override frame))
         (and sheet (sheet-cursor sheet)))
         :|default|)))


; This is robust against ungrafted sheets and umapped frames,
; because 'with-busy-cursor' often gets used in initialization code...
(define-macro with-busy-cursor
  (dylan-brace (with-busy-cursor ? frame:expression ? cursor:expression ? : body))
    => (dylan-brace (progn
           (let ((with-busy-cursor-body (lambda () ? body))))
           (do-with-busy-cursor ? frame ? cursor with-busy-cursor-body)))
  (dylan-brace (with-busy-cursor ? frame:expression ? : body))
    => (dylan-brace (progn
           (let ((with-busy-cursor-body (lambda () ? body))))
           (do-with-busy-cursor ? frame :|busy| with-busy-cursor-body))))

(defmethod do-with-busy-cursor
    ((sheet <sheet>) cursor (continuation <function>)) (declare (dylan-results &rest values))
  (let ((frame (sheet-frame sheet))))
  (cond (frame
    (do-with-busy-cursor frame cursor continuation))
  (t
    (continuation))                ; sheet is not grafted
  ))

(defmethod do-with-busy-cursor
    ((frame <frame>) cursor (continuation <function>)) (declare (dylan-results &rest values))
  (let ((old-cursor (frame-cursor-override frame))))
  (block
    (setf (frame-cursor-override frame) cursor)
    (continuation)
  (dylan-cleanup
    (setf (frame-cursor-override frame) old-cursor))))


; Returns X and Y in sheet's coordinate system
(defmethod pointer-position
    ((pointer <standard-pointer>) &key sheet) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (x <integer>)))
  (cond ((and sheet (not (eq sheet (pointer-sheet pointer))))
    (funcall ; He's asking for the position w.r.t. another sheet,
    ; so we have to consult the port directly
    do-pointer-position (port pointer) pointer sheet))
  (t
    (values (%x-position pointer) (%y-position pointer)))))

; X and Y are in the sheet's coordinate system
(defmethod set-pointer-position
    ((pointer <standard-pointer>) (x <integer>) (y <integer>) &key sheet) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%x-position pointer) x)
  (setf (%y-position pointer) y)
  (setf (%position-changed? pointer) t)
  (when (and sheet (not (eq sheet (pointer-sheet pointer))))
    (do-set-pointer-position (port pointer) pointer sheet x y)))

(defmethod pointer-state-changed?
    ((pointer <standard-pointer>) old-sheet old-x old-y)
 (declare (dylan-results (changed? <boolean>) (sheet <sheet>) (x <integer>) (x <integer>)))
  (let ((sheet (pointer-sheet pointer))))
  (multiple-value-bind (x-position y-position) (pointer-position pointer :sheet sheet))
  (values (or (or (not (eq sheet old-sheet))
         ; Compare coordinates with eql, not =, because null values can be passed in
         (not (eq old-x x-position)))
         (not (eq old-y y-position)))
         sheet x-position y-position))


;/ Pointer grabbing

;---*** What should we do if one thread tries to grab the pointer
;---*** when another thread already has the grab?
(defmethod pointer-grabbed?-setter
    ((sheet (false-or <sheet>)) (pointer <standard-pointer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (sheet (false-or <sheet>))))
  (let ((_port (port pointer))))
  (unless (eq (pointer-grabbed? pointer) sheet)
    (cond (sheet
      (let ((new-focus sheet)))
      (let ((old-focus (port-input-focus _port))))
      (when (grab-pointer _port pointer sheet)
        (when (and (and (not (eq new-focus old-focus))
              (eq (port-focus-policy _port) :|sheet-under-pointer|))
              (sheet-handles-keyboard? new-focus))
          (setf (port-input-focus _port) new-focus))
        (setf (%grabbed? pointer) sheet)))
    (t
      (when (ungrab-pointer _port pointer)
        (setf (%grabbed? pointer) nil)))))
  sheet)

(defmethod grab-pointer
    ((_port <port>) (pointer <pointer>) (sheet <sheet>))
 (declare (dylan-results (success? <boolean>)))
  t)

(defmethod ungrab-pointer
    ((_port <port>) (pointer <pointer>))
 (declare (dylan-results (success? <boolean>)))
  t)

(define-macro with-pointer-grabbed
  (dylan-brace (with-pointer-grabbed ? sheet:name ? : body))
    => (dylan-brace (progn
           (let ((with-pointer-grabbed-body (lambda () ? body))))
           (let ((_port (port ? sheet))))
           (do-with-pointer-grabbed _port ? sheet with-pointer-grabbed-body))))

(defmethod do-with-pointer-grabbed
    ((_port <port>) (sheet <sheet>) (continuation <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (let ((pointer (port-pointer _port))))
  (block
    (setf (pointer-grabbed? pointer) sheet)
    (continuation)
  (dylan-cleanup
    (setf (pointer-grabbed? pointer) nil))))
