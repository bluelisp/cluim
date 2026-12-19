;;; Module:       helpmate
;;; Author:       Jason Trenouth
;;; Synopsis:     Example DUIM Help code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ COMMAND TABLES

(define-command-table *help-command-table*
  menu-item (equal "&Context..." (values <help-on-context> :pane :|by-focus|))
  menu-item (equal "&Keyword..." (values <help-on-keyword> :pane :|by-focus|))
  menu-item (equal "&Topics..." <help-on-topics>)
  menu-item (equal "&Help on Help" <help-on-help>)
  separator
  menu-item (equal "&About HelpMate" <help-on-version>))

(define-command-table *helpmate-command-table* *global-command-table*
  menu-item (equal "Help" *help-command-table*)) *project-browser-command-table*

;/ <HELPMATE>

(define-frame <helpmate> <simple-frame>
  pane (helpmate-locator frame)
    (make <text-field> :text "c:\\hqbin\\win32\\msoffice\\winword\\winword.hlp")
  pane (helpmate-context frame)
    (make <text-field> :text "0")
  pane (helpmate-keyword frame)
    (make <text-field> :text "wizard")
  (layout frame)
    (vertically
      (horizontally
        (make <label> :label "Locator:")
        (helpmate-locator frame)
        (make <push-button> :label "Browse .." :activate-callback helpmate-update-locator))
      (horizontally
        (make <label> :label "Context:")
        (helpmate-context frame))
      (horizontally
        (make <label> :label "Keyword:")
        (helpmate-keyword frame)))
  (command-table frame)
    *helpmate-command-table*)

(defmethod start-helpmate ()
  (start-frame (make <helpmate> :title "HelpMate")))

;/ CONTEXT, KEYWORD, AND TOPICS

(define-help-source helpmate nil)

(defmethod frame-help-topic-id ((frame <helpmate>) (command <help-on-context>))
  (declare (dylan-results result))
  (gadget-value (helpmate-context frame)))

(defmethod frame-help-source-locator ((frame <helpmate>) (source <help-source>))
  (declare (dylan-results locator))
  (gadget-value (helpmate-locator frame)))

(defmethod frame-help-source ((frame <helpmate>) (command <help-on-topics>))
  (declare (dylan-results (locator <symbol>)))
  :|helpmate|)

(defmethod frame-help-source ((frame <helpmate>) (command <help-on-context>))
  (declare (dylan-results (locator <symbol>)))
  :|helpmate|)

(defmethod frame-help-source ((frame <helpmate>) (command <help-on-keyword>))
  (declare (dylan-results (locator <symbol>)))
  :|helpmate|)

(defmethod frame-help-context ((frame <helpmate>) (command <help-on-context>))
  (declare (dylan-results (context <symbol>)))
  (as <symbol> (gadget-value (helpmate-context frame))))

(defmethod frame-help-keyword ((frame <helpmate>) (command <help-on-keyword>))
  (declare (dylan-results (keyword <string>)))
  (gadget-value (helpmate-keyword frame)))

;/ ABOUT BOX

(defparameter *application-name* "HelpMate")
(defparameter *application-version* "1.0.0 (internal Functional Developer test app)")
(defparameter *application-copyright* "Copyright (c) 1997-2000 Functional Objects, Inc. All rights reserved.")
(defparameter *application-credits* (list "jason"))

(defmethod do-execute-command
    ((frame <helpmate>) (command <help-on-version>)) (declare (dylan-results))
  (with-frame-manager (frame-manager frame)
    (let ((about-layout
      (vertically
        (make <label> :label (format-to-string "%s %s" *application-name* *application-version*))
        (make <label> :label *application-copyright*)))))
    (let ((credits-button
      (make <push-button> :label "Credits" :activate-callback about-box-credits))))
    (start-frame
      (make <dialog-frame>
        :owner frame
        :title "About DylanWorks"
        :layout (with-border :type :|groove| about-layout)
        :cancel-button credits-button))))

(defmethod about-box-credits ((pane <object>)) (declare (dylan-results))
  (local (local-method labelize (x) (make <label> :label x)))
  (with-frame-manager (frame-manager pane)
    (let ((credits-layout
      (with-border :type :|groove|
        (make <table-layout>
          :rows 10
          :x-spacing 10
          :children (map labelize (sort *application-credits*)))))))
    (start-frame
      (make <dialog-frame>
        :owner (sheet-frame pane)
        :title "HelpMate Credits"
        :layout credits-layout
        :cancel-callback nil))))

; UPDATE-LOCATOR

(defmethod helpmate-update-locator ((pane <object>))
  (let ((locator (choose-file :title "Help Locator: " :direction :|input|))))
  (cond (locator
    (setf (gadget-value (helpmate-locator (sheet-frame pane))) locator))))
