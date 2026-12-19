;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $gadget-classes (make <table>))
(defconstant $layout-classes (make <table>))

(defclass <sheet-info> (<object>) ((dylan-slot
  slot info-class :: <class> ,
    :required-init-keyword :class) (dylan-slot
  slot info-name :: <string> ,
    :required-init-keyword :name) (dylan-slot
  slot info-title :: <string> ,
    :required-init-keyword :title)))

(defclass <gadget-info> (<sheet-info>) ())

(defclass <menu-gadget-info> (<gadget-info>) ())

(defclass <layout-info> (<sheet-info>) ())

(defun class-name
    ((class <class>)) (declare (dylan-results (name <string>)))
  (let ((info (or (element $gadget-classes class :default nil)
        (element $layout-classes class :default nil)))))
  (assert info "Class info not found for %=" class)
  (info-name info))

(defmethod class-has-children?
    ((class <layout-info>)) (declare (dylan-results (children? <boolean>)))
  t)

(defmethod class-has-children?
    ((class <gadget-info>)) (declare (dylan-results (children? <boolean>)))
  t)

(defun sheet-classes
    () (declare (dylan-results (classes <sequence>)))
  (local (local-method info<
            ((info1 <sheet-info>) (info2 <sheet-info>))
          (< (info-title info1) (info-title info2))))
  (let ((layout-classes (sort (as <vector> $layout-classes) :test info<))))
  (let ((gadget-classes (sort (as <vector> $gadget-classes) :test info<))))
  (concatenate-as <vector> layout-classes gadget-classes))

(defconstant $frame-gadget-children (vector <menu-bar> <tool-bar> <status-bar>))

(defconstant $gadgets-with-children (vector <tool-bar> <status-bar> <tab-control>))

(defmethod sheet-potential-child-classes
    ((model <model-frame>)) (declare (dylan-results (classes <sequence>)))
  (let ((classes (make <stretchy-vector>))))
  (loop for info in sheet-classes () do
    (let ((class (info-class info))))
    (unless (and (instance? info <gadget-info>)
              (not (member? class $frame-gadget-children)))
      (add! classes info)))
  classes)

(defmethod sheet-potential-child-classes
    ((model <model-sheet>)) (declare (dylan-results (classes <sequence>)))
  (let ((parent-info (model-class model))))
  (sheet-potential-child-classes parent-info))

(defmethod sheet-potential-child-classes
    ((info <layout-info>)) (declare (dylan-results (classes <sequence>)))
  (let ((classes (make <stretchy-vector>))))
  (loop for info in sheet-classes () do
    (let ((class (info-class info))))
    (unless (instance? info <menu-gadget-info>)
      (add! classes info)))
  classes)

(defmethod sheet-potential-child-classes
    ((info <gadget-info>)) (declare (dylan-results (classes <sequence>)))
  (cond ((member? (info-class info) $gadgets-with-children)
    (let ((classes (make <stretchy-vector>))))
    (loop for info in sheet-classes () do
      (let ((class (info-class info))))
      (unless (instance? info <menu-gadget-info>)
        (add! classes info)))
    classes)
  (t
    (vector))))

(defmethod sheet-potential-child-classes
    ((info <menu-gadget-info>)) (declare (dylan-results (classes <sequence>)))
  (cond ((subtype? (info-class info) <menu-button>)
    (vector))
  (t
    (let ((classes (make <stretchy-vector>))))
    (loop for info in sheet-classes () do
      (let ((class (info-class info))))
      (cond ((instance? info <menu-gadget-info>)
        (add! classes info))))
    classes)))

(define-macro gadget-definer
  (dylan-brace define gadget ? (equal name:name ?) title:expression)
 => (dylan-brace (progn
        (let ((class "<"))) ## ? name ## ">"
        (let ((info (make <gadget-info>
                 :class class
                 :name ? "name"
                 :title ? title))))
        (setf (aref $gadget-classes class) info))))

(define-macro menu-gadget-definer
  (dylan-brace define menu-gadget ? (equal name:name ?) title:expression)
 => (dylan-brace (progn
        (let ((class "<"))) ## ? name ## ">"
        (let ((info (make <menu-gadget-info>
                 :class class
                 :name ? "name"
                 :title ? title))))
        (setf (aref $gadget-classes class) info))))

(define-macro layout-definer
  (dylan-brace define layout ? (equal name:name ?) title:expression)
 => (dylan-brace (progn
        (let ((class "<"))) ## ? name ## ">"
        (let ((info (make <layout-info>
                 :class class
                 :name ? "name"
                 :title ? title))))
        (setf (aref $layout-classes class) info))))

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
