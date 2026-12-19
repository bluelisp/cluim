;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generally useful macros

(define-macro inc!
  (dylan-brace (inc! ? place:expression ? dx:expression))
    => (dylan-brace ? (setf place ?) (+ place ?) dx)
  (dylan-brace (inc! ? place:expression))
    => (dylan-brace ? (setf place ?) (+ place 1)))

(define-macro dec!
  (dylan-brace (dec! ? place:expression ? dx:expression))
    => (dylan-brace ? (setf place ?) (- place ?) dx)
  (dylan-brace (dec! ? place:expression))
    => (dylan-brace ? (setf place ?) (- place 1)))


(define-macro max!
  (dylan-brace (max! ? place:expression ? others:*))
    => (dylan-brace ? (setf place (max ? place ? others))))

(define-macro min!
  (dylan-brace (min! ? place:expression ? others:*))
    => (dylan-brace ? (setf place (min ? place ? others))))


(define-macro swap!
  (dylan-brace (swap! ? place1:expression ? place2:expression))
    => (dylan-brace (progn
           (let ((_value ?))) place1
           ? (setf place1 ?) place2
           ? (setf place2 _value))))


; 'push!' and 'pop!' are intended to be called only on lists
(define-macro push!
  (dylan-brace (push! ? list:expression ? item:expression))
    => (dylan-brace ? (setf list (add! ? list ? item))))

; NB: this returns #() -- not #f -- when the list is empty!
(define-macro pop!
  (dylan-brace (pop! ? list:expression))
    => (dylan-brace (progn
           (let ((_result (head ? list))))
           ? (setf list (tail ? list))
           _result)))


;/ Protocols

(define-macro protocol-definer
  ;--- We don't use the name or supers yet...
  (dylan-brace define protocol ? : (name ? supers:*) ? slots-and-generics:* end)
    => (dylan-brace ? slots-and-generics)
 :slots-and-generics
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? slot-or-generic:* ...)
    => (dylan-brace ? slot-or-generic ...)
 :slot-or-generic
  (dylan-brace getter ? getter-name:name ? (=> getter-arglist:* ?) values:*)
    => (dylan-brace define open generic ? getter-name ? (=> getter-arglist ?) values)
  (dylan-brace getter ? getter-name:name ? getter-arglist:*)
    => (dylan-brace define open generic ? getter-name ? getter-arglist)
  (dylan-brace setter ? setter-name:name ? (=> setter-arglist:* ?) values:*)
    => (dylan-brace define open generic ? setter-name ? (=> setter-arglist ?) values)
  (dylan-brace setter ? setter-name:name ? setter-arglist:*)
    => (dylan-brace define open generic ? setter-name ? setter-arglist)
  (dylan-brace function ? function-name:name ? (=> function-arglist:* ?) values:*)
    => (dylan-brace define open generic ? function-name ? (=> function-arglist ?) values)
  (dylan-brace function ? function-name:name ? function-arglist:*)
    => (dylan-brace define open generic ? function-name ? function-arglist))


;/ Node locking

(define-macro with-node-locked
  (dylan-brace (with-node-locked ? node:expression ? : body))
    => (dylan-brace (with-thing-locked ? node node-lock ? body)))

(define-macro with-buffer-locked
  (dylan-brace (with-buffer-locked ? buffer:expression ? : body))
    => (dylan-brace (with-thing-locked ? buffer buffer-lock ? body)))

(define-macro with-editor-locked
  (dylan-brace (with-editor-locked ? editor:expression ? : body))
    => (dylan-brace (with-thing-locked ? editor editor-lock ? body)))

(define-macro with-window-locked
  (dylan-brace (with-window-locked ? window:expression ? : body))
    => (dylan-brace (with-thing-locked ? window window-lock ? body)))

(define-macro with-thing-locked
  (dylan-brace (with-thing-locked ? thing:expression ? accessor:name ? : body))
    => (dylan-brace (progn
           (let ((_thing ?))) thing
           (let ((_lock (and _thing ?)))) (accessor _thing)
           (block
             (when _lock (wait-for _lock))
             ? body
           (dylan-cleanup
             (when _lock (release _lock)))))))


;/ Editor state binding

(define-macro with-editor-state-bound
  (dylan-brace (with-editor-state-bound ? (equal buffer:variable ?) window:expression ? : body))
    => (dylan-brace (progn
           (let ((_frame (window-frame ? window))))
           (let ((? nil))) (equal buffer (frame-buffer _frame))
           (dynamic-bind (equal *editor-frame* _frame)
                         (equal *buffer* ?) buffer
             ? body)))
  (dylan-brace (with-editor-state-bound ? window:expression ? : body))
    => (dylan-brace (progn
           (let ((_frame (window-frame ? window))))
           (let ((_buffer (frame-buffer _frame))))
           (dynamic-bind (equal *editor-frame* _frame)
                         (equal *buffer* _buffer)
             ? body))))


; Iterate over the windows associated with the given frame's editor.
; If the frame is #f, this does nothing.
(define-macro do-associated-windows
  (dylan-brace (do-associated-windows ? (equal window:variable ?) frame:expression) ? : body end)
    => (dylan-brace (progn
           (let ((_frame ?))) frame
           (when _frame
             (loop for ? window in editor-windows (frame-editor (_frame)) do
               ? body)))))

; Iterate over the buffers associated with the given frame's editor.
; If the frame is #f, this does nothing.
(define-macro do-associated-buffers
  (dylan-brace (do-associated-buffers ? (equal buffer:variable ?) frame:expression) ? : body end)
    => (dylan-brace (progn
           (let ((_frame ?))) frame
           (when _frame
             (loop for ? buffer in editor-buffers (frame-editor (_frame)) do
               ? body)))))
