;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ First some generally useful macros...

(define-macro swap!
  (dylan-brace (swap! ? place1:expression ? place2:expression))
    => (dylan-brace (progn
           (let ((_value ?))) place1
           ? (setf place1 ?) place2
           ? (setf place2 _value))))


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


(define-macro min!
  (dylan-brace (min! ? place:expression ? others:*))
    => (dylan-brace ? (setf place (min ? place ? others))))

(define-macro max!
  (dylan-brace (max! ? place:expression ? others:*))
    => (dylan-brace ? (setf place (max ? place ? others))))


(define-macro destructuring-let
  (dylan-brace (destructuring-let (equal (values ? pattern:*) ?) value:expression ? : body))
    => (dylan-brace (progn
           (let ((_destructuring-let-body (lambda (? pattern) ? body))))
           (apply _destructuring-let-body ? value))))


; 'push!' and 'pop!' are intended to be called only on lists
(define-macro push!
  (dylan-brace (push! ? list:expression ? item:expression))
    => (dylan-brace ? (setf list (add! ? list ? item))))

(define-macro pop!
  (dylan-brace (pop! ? list:expression))
    => (dylan-brace (progn
           (let ((_result (head ? list))))
           ? (setf list (tail ? list))
           _result)))


;/ Conditions and restarts

(define-macro with-restart
  (dylan-brace (with-restart ? condition:expression &rest ? initargs:*
      ? : body))
    => (dylan-brace (block
           ? body
         (dylan-exception ? condition , :init-arguments vector (? initargs)
           (values nil t)))))

(define-macro with-simple-restart
  (dylan-brace (with-simple-restart ? format-string:expression ? format-args:*
      ? : body))
    => (dylan-brace (with-restart <simple-restart>
                       :format-string ? format-string
                       :format-arguments (vector ? format-args)
           ? body)))

(define-macro simple-restart-loop
  (dylan-brace (simple-restart-loop ? format-string:expression ? format-args:*
      ? : body))
    => (dylan-brace (with-simple-restart ? format-string ? format-args
           (loop while t do
             ? body))))

(define-macro with-abort-restart
  (dylan-brace (with-abort-restart
      ? : body))
  =>
  (dylan-brace (block
      ? body
    (dylan-exception <abort>
      (values nil t)))))

(define-macro with-abort-restart-loop
  (dylan-brace (with-abort-restart-loop ? format-string:expression ? format-args:*
      ? : body))
  =>
  (dylan-brace (with-simple-restart ? format-string ? format-args
      (loop while t do
        (with-abort-restart
          ? body)))))


;/--- Declarations :-(

(defun dynamic-extent (&rest args) (declare (dylan-modifiers inline)) (declare (dylan-results))
  args
  nil)


;/--- Stack allocation

(define-macro with-stack-list
  (dylan-brace (with-stack-list ? : (equal name ?) elements:* ? : body))
    => (dylan-brace (progn
           (let ((? nil))) name :: (equal <list> (list ? elements))
           ? body))
 :elements
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? : expression ...) => (dylan-brace ? expression ...))

(defun evacuate-list (_list) (declare (dylan-modifiers inline)) (declare (dylan-results _list))
  _list)


(define-macro with-stack-vector
  (dylan-brace (with-stack-vector ? : (equal name ?) elements:* ? : body))
    => (dylan-brace (progn
           (let ((? nil))) name :: (equal <simple-object-vector> (vector ? elements))
           ? body))
 :elements
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? : expression ...) => (dylan-brace ? expression ...))

(defun evacuate-vector (_vector) (declare (dylan-modifiers inline)) (declare (dylan-results _vector))
  _vector)


(define-macro with-stack-object
  (dylan-brace (with-stack-object ? : name :: ? type:expression &rest ? initargs:* ? : body))
    => (dylan-brace (progn
           (let ((? nil))) name :: ? (equal type (make ? type ? initargs))
           ? body)))

(defun evacuate-object (_object) (declare (dylan-modifiers inline)) (declare (dylan-results _object))
  _object)


;/ Additional thread support

; Per-thread (i.e., dynamically bindable) slots
;--- It would be nice if Threads did this natively...
;---*** WEBSTER 9000 BUG: Defining the method as inline kills the compiler!
(define-macro thread-slot-definer
  (dylan-brace define thread-slot ? : name :: ? type:expression of ? class:expression)
    => (dylan-brace define #| inline |# (local-method ? (name) ## (funcall "-dynamic-binder"
             new :: ? type continuation :: <function> object :: ? class) (=> &rest values)
           (let ((old (? object)))) name
           (block
             (? object) (setf name new)
             (continuation)
           (dylan-cleanup
             (? object) (setf name old)))))
  (dylan-brace define thread-slot ? : name :: ? type:expression)
    => (dylan-brace define thread-slot ? name :: ? type of <object>)
  (dylan-brace define thread-slot ? : name of ? class:expression)
    => (dylan-brace define thread-slot ? name :: <object> of ? class)
  (dylan-brace define thread-slot ? : name)
    => (dylan-brace define thread-slot ? name :: <object> of <object>))

;--- Why Tony won't provide this is beyond me...
(defmethod destroy-thread (thread)
  nil)
