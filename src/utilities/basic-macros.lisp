;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ First some generally useful macros...

(in-package #:cluim)

(export '(swap! inc! dec! min! max! destructuring-let push! pop!
          with-restart simple-restart-loop
          with-abort-restart with-abort-restart-loop
          with-stack-list evacuate-list with-stack-vector evacuate-vector
          with-stack-object evacuate-object define-thread-slot destroy-thread))

(defmacro swap! (place1 place2 &environment environment)
  "Exchange two single-valued places once, returning the old first value."
  (multiple-value-bind (vars1 forms1 stores1 write1 read1)
      (get-setf-expansion place1 environment)
    (multiple-value-bind (vars2 forms2 stores2 write2 read2)
        (get-setf-expansion place2 environment)
      (destructuring-bind (first) stores1
        (destructuring-bind (second) stores2
          `(let* (,@(mapcar #'list vars1 forms1) (,second ,read1)
                  ,@(mapcar #'list vars2 forms2) (,first ,read2))
             ,write1
             ,write2
             ,second))))))


(defmacro inc! (place &optional (dx 1))
  `(incf ,place ,dx))

(defmacro dec! (place &optional (dx 1))
  `(decf ,place ,dx))


(define-modify-macro min! (&rest others) min)

(define-modify-macro max! (&rest others) max)


(defmacro destructuring-let ((pattern value) &body body)
  `(destructuring-bind ,pattern (coerce ,value 'list)
     ,@body))


; 'push!' and 'pop!' are intended to be called only on lists
(defun prepend-item (list item)
  (check-type list list)
  (cons item list))

(define-modify-macro push! (item) prepend-item)

(defmacro pop! (list)
  `(pop ,list))


;/ Conditions and restarts

(defmacro with-restart ((name &rest options) &body body)
  "Establish a zero-argument restart with RESTART-CASE options."
  `(restart-case (progn ,@body)
     (,name () ,@options (values nil t))))

; CL:WITH-SIMPLE-RESTART supplies the formatted report and the same two
; exit values. Give each loop a name so nested loops can be left separately.
(defmacro simple-restart-loop ((name format-string &rest format-args) &body body)
  `(with-simple-restart (,name ,format-string ,@format-args)
     (loop do (progn ,@body))))

(defmacro with-abort-restart (&body body)
  `(with-restart (abort :report "Abort the current operation.")
     ,@body))

(defmacro with-abort-restart-loop ((name format-string &rest format-args) &body body)
  `(simple-restart-loop (,name ,format-string ,@format-args)
     (with-abort-restart
       ,@body)))


;/--- Declarations :-(

; Use CL:DYNAMIC-EXTENT in a declaration, not a call after the binding.


;/--- Stack allocation

(defmacro with-stack-list ((name &rest elements) &body body)
  "Bind a temporary list. Evacuate its spine before retaining it."
  `(let ((,name (list ,@elements)))
     (declare (dynamic-extent ,name))
     ,@body))

(defun evacuate-list (list)
  (copy-list list))


(defmacro with-stack-vector ((name &rest elements) &body body)
  "Bind a temporary vector. Evacuate it before retaining it."
  `(let ((,name (vector ,@elements)))
     (declare (dynamic-extent ,name))
     ,@body))

(defun evacuate-vector (vector)
  (check-type vector vector)
  (copy-seq vector))


; Arbitrary CLOS instances cannot be copied portably. As in DUIM, give
; them indefinite extent so evacuation preserves their identity.
(defmacro with-stack-object ((name class &rest initargs) &body body)
  `(let ((,name (make-instance ,class ,@initargs)))
     ,@body))

(defun evacuate-object (object)
  (check-type object standard-object)
  object)


;/ Additional thread support

; Per-thread (i.e., dynamically bindable) slots
;--- It would be nice if Threads did this natively...
;---*** WEBSTER 9000 BUG: Defining the method as inline kills the compiler!
(defmacro define-thread-slot (name &key (type t) (class t))
  "Define NAME-DYNAMIC-BINDER (new continuation object) for an accessor.
As in DUIM, a shared object requires external synchronization."
  (let ((binder (intern (format nil "~A-DYNAMIC-BINDER" name) *package*)))
    `(defmethod #| inline |# ,binder (new continuation (object ,class))
       (check-type new ,type)
       (let ((old (,name object)))
         (unwind-protect
              (progn
                (setf (,name object) new)
                (funcall continuation))
           (setf (,name object) old))))))

;--- Why Tony won't provide this is beyond me...
(defgeneric destroy-thread (thread)
  (:documentation "Request termination of a native worker thread."))

#+sb-thread
(defmethod destroy-thread ((thread sb-thread:thread))
  (sb-thread:terminate-thread thread))

#+ccl
(defmethod destroy-thread ((thread ccl:process))
  (ccl:process-kill thread))
