;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

(defparameter *gadget-classes* (make-hash-table))
(defparameter *layout-classes* (make-hash-table))

(defclass sheet-info ()
  ((name :initarg :name :reader info-name)
   (class :initarg :class :reader info-class)
   (title :initarg :title :reader info-title)))

(defclass gadget-info (sheet-info) ())

(defclass menu-gadget-info (gadget-info) ())

(defclass layout-info (sheet-info) ())

(defgeneric class-has-children-p (info))

(defmethod class-has-children-p ((info sheet-info))
  (not (null (sheet-potential-child-classes info))))

(defun sheet-classes ()
  (flet ((registered (table)
           (sort (loop for info being each hash-value of table
                       when (find-class (info-class info) nil) collect info) #'string< :key #'info-title)))
    (append (registered *layout-classes*) (registered *gadget-classes*))))

(defparameter *frame-gadget-children* '(menu-bar tool-bar status-bar))

(defparameter *gadgets-with-children* '(tool-bar status-bar tab-control tab-control-page))

(defgeneric sheet-potential-child-classes (object))

(defmethod sheet-potential-child-classes ((info layout-info))
  (remove-if (lambda (item)
               (or (typep item 'menu-gadget-info)
                   (eq (info-class item) 'tab-control-page)
                   (member (info-class item) *frame-gadget-children*)))
             (sheet-classes)))

(defmethod sheet-potential-child-classes ((info gadget-info))
  (case (info-class info)
    (tab-control (list (gethash 'tab-control-page *gadget-classes*)))
    ((tool-bar status-bar tab-control-page)
     (remove-if (lambda (item)
                  (or (typep item 'menu-gadget-info)
                      (eq (info-class item) 'tab-control-page)
                      (member (info-class item) *frame-gadget-children*)))
                (sheet-classes)))))

(defmethod sheet-potential-child-classes ((info menu-gadget-info))
  (let ((class (info-class info)))
    (unless (member class '(push-menu-button radio-menu-button check-menu-button))
      (remove-if-not (lambda (item)
                       (let ((child (info-class item)))
                         (and (typep item 'menu-gadget-info)
                              (case class
                                (menu-bar (eq child 'menu))
                                (menu (not (eq child 'menu-bar)))
                                (push-menu-box (eq child 'push-menu-button))
                                (radio-menu-box (eq child 'radio-menu-button))
                                (check-menu-box (eq child 'check-menu-button))))))
                     (sheet-classes)))))

(defmacro define-gadget (class title)
  `(setf (gethash ',class *gadget-classes*)
         (make-instance 'gadget-info :class ',class :name ,(string-downcase class) :title ,title)))

(defmacro define-menu-gadget (class title)
  `(setf (gethash ',class *gadget-classes*)
         (make-instance 'menu-gadget-info :class ',class :name ,(string-downcase class) :title ,title)))

(defmacro define-layout (class title)
  `(setf (gethash ',class *layout-classes*)
         (make-instance 'layout-info :class ',class :name ,(string-downcase class) :title ,title)))

(define-menu-gadget menu-bar "Menu Bar")
(define-menu-gadget menu "Menu")
(define-menu-gadget push-menu-box "Push Menu Box")
(define-menu-gadget radio-menu-box "Radio Menu Box")
(define-menu-gadget check-menu-box "Check Menu Box")
(define-menu-gadget push-menu-button "Push Menu Button")
(define-menu-gadget radio-menu-button "Radio Menu Button")
(define-menu-gadget check-menu-button "Check Menu Button")

(define-gadget tool-bar "Tool Bar")
(define-gadget status-bar "Status Bar")

(define-gadget label "Label")
(define-gadget push-button "Push Button")
(define-gadget radio-button "Radio Button")
(define-gadget check-button "Check Button")
(define-gadget password-field "Password Field")
(define-gadget text-field "Text Field")
(define-gadget text-editor "Text Editor")

(define-gadget push-box "Push Box")
(define-gadget radio-box "Radio Box")
(define-gadget check-box "Check Box")
(define-gadget list-box "List Box")
(define-gadget option-box "Option Box")
(define-gadget spin-box "Spin Box")
(define-gadget list-control "List Control")
(define-gadget table-control "Table Control")
(define-gadget tree-control "Tree Control")

(define-gadget scroll-bar "Scroll Bar")
(define-gadget slider "Slider")
(define-gadget progress-bar "Progress Bar")

(define-gadget tab-control "Tab Control")
(define-gadget tab-control-page "Tab Control Page")

(define-layout column-layout "Column Layout")
(define-layout row-layout "Row Layout")
(define-layout table-layout "Table Layout")
(define-layout pinboard-layout "Pinboard Layout")
(define-layout stack-layout "Stack Layout")
