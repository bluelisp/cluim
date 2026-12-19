;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Containers

(define-protocol <<contain-protocol>>
  function (contain
    object &key &allow-other-keys) (=> object frame :: <frame>)
  function (make-container
    object &key &allow-other-keys) (=> frame :: <frame>))

(defparameter *contain-uses-own-thread?* nil (declare (dylan-type *contain-uses-own-thread?* <boolean>)))

(defmethod contain
    (pane &rest initargs &key (own-thread? *contain-uses-own-thread?*) &allow-other-keys)
 (declare (dylan-results (pane <sheet>) (frame <frame>)))
  (dynamic-extent initargs)
  (with-keywords-removed (equal initargs initargs) (vector :owner)
    (let ((container (apply make-container pane initargs))))
    (local (local-method start-container-frame () (declare (dylan-results))
            (with-abort-restart
              (start-frame container))))
    (cond (own-thread?
      (make <thread>
           :name (frame-title container)
           :function start-container-frame))
    (t
      (start-container-frame)))
    (values pane container)))

(defmethod contain
    ((class <class>) &rest initargs &key)
 (declare (dylan-results (pane <sheet>) (frame <frame>)))
  (dynamic-extent initargs)
  (apply contain (make class) initargs))

(defmethod make-container
    ((frame <frame>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (ignore initargs)
  frame)


;/ Container frames

(defclass <container-frame> (<simple-frame>) ((dylan-slot
  sealed constant slot container-uses-own-thread? :: <boolean> = *contain-uses-own-thread?* ,
    :init-keyword :own-thread?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<container-frame>))
(define-domain initialize sealed <container-frame>)

; Wraps an object into a container frame
(defmethod make-container-frame
    (object &rest initargs
     &key (own-thread? *contain-uses-own-thread?*) &allow-other-keys) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make <container-frame> :title "Container" initargs))


;/ General containers

(defmethod make-container
    ((layout <layout-pane>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container-frame layout :layout layout initargs))

(defmethod make-container
    ((sheet <sheet>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container
        (make <column-layout> :children (vector sheet))
        initargs))


;/ Menu containers

(defmethod make-container
    ((menu-bar <menu-bar>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container-frame menu-bar :menu-bar menu-bar initargs))

(defmethod make-container
    ((menu <menu>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container (make <menu-bar> :children (vector menu)) initargs))

(defmethod make-container
    ((component <menu-box>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container
        (make <menu> :label "Menu" :children (vector component)) initargs))

(defmethod make-container
    ((button <menu-button>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container
        (make <menu> :label "Menu" :children (vector button)) initargs))


;/ Command table containers

(defmethod make-container
    ((command-table <command-table>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container-frame command-table
        :command-table command-table
        initargs))


;/ Status bar and tool bar containers

(defmethod make-container
    ((status-bar <status-bar>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container-frame status-bar :status-bar status-bar initargs))

(defmethod make-container
    ((tool-bar <tool-bar>) &rest initargs &key) (declare (dylan-results (frame <frame>)))
  (dynamic-extent initargs)
  (apply make-container-frame tool-bar :tool-bar tool-bar initargs))
