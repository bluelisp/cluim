;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(contain make-container make-container-frame container-frame
          container-uses-own-thread-p *contain-uses-own-thread-p*))

;/ Containers

(defvar *contain-uses-own-thread-p* nil)

(defgeneric contain (object &key &allow-other-keys))
(defgeneric make-container (object &key &allow-other-keys))

(defmethod contain
    (pane &rest initargs &key (own-thread-p *contain-uses-own-thread-p*) &allow-other-keys)
  (let* ((container-arguments (%remove-plist-keys initargs '(:owner :own-thread-p)))
         (container (apply #'make-container pane container-arguments)))
    (flet ((start-container-frame ()
             (with-simple-restart (abort "Exit frame ~A"
                                         (or (frame-title container) "Unnamed frame"))
               (start-frame container))))
      (cond (own-thread-p
             #+sb-thread (sb-thread:make-thread #'start-container-frame
                                                :name (frame-title container))
             #+ccl (ccl:process-run-function (or (frame-title container) "Container")
                                             #'start-container-frame)
             #-(or sb-thread ccl) (start-container-frame))
            (t (start-container-frame))))
    (values pane container)))

(defmethod contain ((class class) &rest initargs &key &allow-other-keys)
  (apply #'contain (make-instance class) initargs))

(defmethod make-container ((frame frame) &rest initargs &key &allow-other-keys)
  (declare (ignore initargs))
  frame)


;/ Container frames

(defclass container-frame (simple-frame)
  ((own-thread-p :initarg :own-thread-p :initform *contain-uses-own-thread-p*
                 :reader container-uses-own-thread-p)))

; Wraps an object into a container frame
(defun make-container-frame
    (object &rest initargs &key (own-thread-p *contain-uses-own-thread-p*) &allow-other-keys)
  (declare (ignore object own-thread-p))
  (apply #'make-instance 'container-frame :title "Container" initargs))


;/ General containers

(defmethod make-container ((layout layout-pane) &rest initargs &key &allow-other-keys)
  (apply #'make-container-frame layout :layout layout initargs))

(defmethod make-container ((sheet sheet) &rest initargs &key &allow-other-keys)
  (apply #'make-container (make-instance 'column-layout :children (list sheet)) initargs))


;/ Menu containers

(defmethod make-container ((menu-bar menu-bar) &rest initargs &key &allow-other-keys)
  (apply #'make-container-frame menu-bar :menu-bar menu-bar initargs))

(defmethod make-container ((menu menu) &rest initargs &key &allow-other-keys)
  (apply #'make-container (make-instance 'menu-bar :children (list menu)) initargs))

(defmethod make-container ((component menu-box) &rest initargs &key &allow-other-keys)
  (apply #'make-container
         (make-instance 'menu :label "Menu" :children (list component)) initargs))

(defmethod make-container ((button menu-button) &rest initargs &key &allow-other-keys)
  (apply #'make-container
         (make-instance 'menu :label "Menu" :children (list button)) initargs))


;/ Command table containers

(defmethod make-container ((command-table command-table) &rest initargs &key &allow-other-keys)
  (apply #'make-container-frame command-table :command-table command-table initargs))


;/ Status bar and tool bar containers

(defmethod make-container ((status-bar status-bar) &rest initargs &key &allow-other-keys)
  (apply #'make-container-frame status-bar :status-bar status-bar initargs))

(defmethod make-container ((tool-bar tool-bar) &rest initargs &key &allow-other-keys)
  (apply #'make-container-frame tool-bar :tool-bar tool-bar initargs))
