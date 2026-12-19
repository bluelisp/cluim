;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Protocols

(in-package #:cluim)

(export '(define-protocol-class define-protocol-predicate define-protocol
          protocol-operations))

; Given a name, defines an abstract class (no slots, but may have methods
; that are implemented purely by calling functions in the advertised protocol),
; and the predicates.  For example, 'define protocol-class sheet (<object>) end'
; creates the class <sheet>, the generic function 'sheet?', and two methods for
; 'sheet?', one on <sheet> and one on <object>.
(defmacro define-protocol-class (name supers &body virtual-slots)
  "Define a slotless base class and NAME-P. Virtual slots are (:reader name)
or (:accessor name); the latter declares a new-value-first SETF generic."
  `(progn
     (defclass ,name ,supers ())
     (defmethod initialize-instance :before ((object ,name) &key)
       (when (eq (class-of object) (find-class ',name))
         (error "Cannot instantiate abstract protocol class ~S." ',name)))
     ,@(loop for (kind accessor) in virtual-slots
             collect `(defgeneric ,accessor (object))
             when (ecase kind (:reader nil) (:accessor t))
               collect `(defgeneric (setf ,accessor) (new-value object)))
     (define-protocol-predicate ,name)))

(defmacro define-protocol-predicate (class &optional predicate)
  "Define an extensible predicate whose default is ordinary CLOS membership."
  (let ((name (or predicate (intern (format nil "~A-P" class) *package*))))
    `(progn
       (defgeneric ,name (object))
       (defmethod ,name (object) (typep object ',class)))))

(defmacro define-protocol (name supers &body declarations)
  ;--- We don't use the name or supers yet...
  "Group native DEFGENERIC declarations without introducing a class.
Supers now record inherited operations, not method inheritance."
  (let ((operations
          (loop for declaration in declarations
                unless (and (consp declaration) (eq (first declaration) 'defgeneric))
                  do (error "Expected a DEFGENERIC in protocol ~S: ~S" name declaration)
                collect (second declaration))))
    `(progn
       ,@declarations
       (setf (get ',name 'protocol-description) '(,supers ,operations))
       ',name)))

(defun protocol-operations (name)
  "Return the generic function names required by NAME, supers first."
  (let ((operations nil) (visited nil))
    (labels ((visit (protocol ancestors)
               (when (member protocol ancestors)
                 (error "Circular protocol inheritance at ~S." protocol))
               (unless (member protocol visited)
                 (destructuring-bind (supers direct)
                     (or (get protocol 'protocol-description)
                         (error "Unknown protocol ~S." protocol))
                   (dolist (super supers)
                     (visit super (cons protocol ancestors)))
                   (dolist (operation direct)
                     (pushnew operation operations :test #'equal))
                   (push protocol visited)))))
      (visit name nil)
      (nreverse operations))))
