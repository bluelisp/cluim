;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Tab controls

(defclass <tab-control>
    (<oriented-gadget-mixin>
     <key-press-gadget-mixin>
     <value-gadget-mixin>
     <basic-gadget>) ((dylan-slot
  ; Are the tabs at the top or the bottom (tab-control or workspace?)
  sealed constant slot tab-control-tabs-position :: <vertical-position> = :|top| ,
    :init-keyword :tabs-position) (dylan-slot
  ; The single visible sheet corresponding to the selected "tab"
  sealed slot tab-control-current-page :: false-or (<sheet>) = nil ,
    :init-keyword :current-page ,
    :setter %current-page-setter) (dylan-slot
  ; All of sheets that we can select between
  sealed slot tab-control-pages :: <sequence> = #[] ,
    :init-keyword :pages ,
    :setter %pages-setter) (dylan-slot
  sealed slot gadget-label-key :: <function> = gadget-label ,
    :init-keyword :label-key) (dylan-slot
  sealed slot gadget-value-key :: <function> = tab-control-default-value-key ,
    :init-keyword :value-key)) (declare (dylan-modifiers open abstract)))

(defclass <tab-control-page>
    (<basic-page> <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod initialize ((pane <tab-control>) &key value) (declare (dylan-results))
  (next-method)
  (unless (tab-control-current-page pane)
    (unless (empty? (tab-control-pages pane))
      (setf (%current-page pane) (aref (tab-control-pages pane) 0)))))

(define-domain make sealed singleton (<tab-control-page>))
(define-domain initialize sealed <tab-control-page>)


(defmethod tab-control-current-page-setter
    ((child (false-or <sheet>)) (pane <tab-control>))
 (declare (dylan-results (child (false-or <sheet>))))
  (setf (%current-page pane) child)
  (when child
    (let ((frame (sheet-frame pane))))
    (when (and frame (page-initial-focus child))
      (setf (frame-input-focus frame) (page-initial-focus child))))
  child)

(defmethod tab-control-current-page-setter
    ((name <string>) (pane <tab-control>))
 (declare (dylan-results (name <string>)))
  (let ((child (tab-control-named-child pane name))))
  (cond (child
    (setf (tab-control-current-page pane) child))
  (t
    (error "No child named %s in tab control %=" name pane))))

(defmethod tab-control-pages-setter
    ((pages <sequence>) (pane <tab-control>) &key page)
 (declare (dylan-results (pages <sequence>)))
  (let ((old-pages (tab-control-pages pane))))
  (let ((old-page (tab-control-current-page pane))))
  (let ((page (or (dylan-select page by instance?
        <sheet> => page
        otherwise => (find-tab-control-page pane page))
      old-page))))        ; Keep old page current if none specified
  (let ((new-page (cond ((member? page pages)
        page)
      (t
        (unless (empty? pages) (aref pages 0)))))))
  (dylan-case
    (not (equal old-pages pages)) =>
      (setf (%pages pane) pages)
      (setf (%current-page pane) new-page)
      (note-pages-changed pane)
    (not (equal old-page new-page)) =>
      (setf (tab-control-current-page pane) new-page))
  pages)

(defgeneric note-pages-changed ((pane <tab-control>)) (declare (dylan-modifiers open))) (=>)

(defconstant $tab-control-default-label "{no-label}" (declare (dylan-type $tab-control-default-label <string>)))

(defmethod tab-control-labels
    ((pane <tab-control>)) (declare (dylan-results (labels <sequence>)))
  (let ((label-key (gadget-label-key pane))))
  (map-as <simple-vector>
         (lambda (gadget) (or (label-key gadget) $tab-control-default-label))
         (tab-control-pages pane)))

(defmethod tab-control-named-child
    ((pane <tab-control>) (name <string>))
 (declare (dylan-results (child (false-or <sheet>))))
  (let ((key (position (tab-control-labels pane) name :test =))))
  (when key
    (aref (tab-control-pages pane) key)))


;/ Gadget value handling

(defmethod tab-control-default-value-key
    ((page <sheet>)) (declare (dylan-results value))
  nil)

(defmethod tab-control-default-value-key
    ((page <labelled-gadget-mixin>)) (declare (dylan-results value))
  (or (gadget-id page) (gadget-label page)))

(defmethod gadget-value
    ((pane <tab-control>)) (declare (dylan-results value))
  (let ((page (tab-control-current-page pane))))
  (when page
    (funcall (gadget-value-key pane) page)))

(defmethod find-tab-control-page
    ((pane <tab-control>) value) (declare (dylan-results (page (false-or <sheet>))))
  (let ((value-key (gadget-value-key pane))))
  (block return
    (loop for page in tab-control-pages (pane) do
      (when (equal (value-key page) value)
        (return page)))))

(defmethod do-gadget-value-setter
    ((pane <tab-control>) value) (declare (dylan-results))
  (let ((page (find-tab-control-page pane value))))
  (setf (tab-control-current-page pane) page))
