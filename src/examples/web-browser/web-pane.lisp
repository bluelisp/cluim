;;; Module:       web-browser
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM web browser
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Web pane

(defclass <web-pane> (<object>) ((dylan-slot
  slot %web-page :: <web-page> = nil , :init-keyword :page)) (declare (dylan-modifiers abstract)))

(defmethod make ((class (eql <web-pane>)) &rest args)
  (apply make <text-web-pane> args))

(defmethod web-page ((pane <web-pane>))
  (%web-page pane))

(defmethod web-page-setter ((page <web-page>) (pane <web-pane>))
  (block
    (setf (%web-page pane) page)
  (dylan-afterwards
    (note-web-page-changed pane page))))


;/ text web pane

(defclass <text-web-pane> (<web-pane> <single-child-wrapping-pane>) ((dylan-slot
  slot pane-text-type = :|text| , :init-keyword :text-type)))

(defmethod initialize ((pane <text-web-pane>) &key frame-manager)
  (next-method)
  (with-frame-manager frame-manager
    (add-child pane (make <text-editor>))))

(defmethod note-web-page-changed
    ((pane <text-web-pane>) (page <web-page>))
  (let ((child (sheet-child pane))))
  (cond (child
    (let ((new-text (print-html-as-string page :type (pane-text-type pane)))))
    (setf (gadget-value child) new-text))))


;/ Useful sheets

(defclass <web-sheet-mixin> (<standard-input-mixin>) ((dylan-slot
  slot web-link = nil ,
    :init-keyword :link)))

(defmethod handle-event
    ((sheet <web-sheet-mixin>) (event <button-release-event>))
  (let ((link (web-link sheet))))
  (cond (link
    (web-sheet-follow-link sheet :link link))))

(defmethod web-sheet-follow-link
    ((sheet <web-sheet-mixin>) &key (link (web-link sheet)))
  (cond (link
    (notify-user (format-to-string "Follow link to %=" link)
                :owner sheet))))

(defclass <web-text-pane> (<web-sheet-mixin> <label-pane>) ())

(defclass <web-image-pane> (<web-sheet-mixin> <single-child-wrapping-pane>) ())

(defmethod initialize ((pane <web-image-pane>) &key)
  (next-method)
  (setf (sheet-child pane)
    (make <push-button>
            :label "[Image]"
            :activate-callback (lambda (button)
                                 (web-sheet-follow-link pane)))))

(defmethod make-default-image ()
  (make-pattern (list (list 1 1 1 1 1 1 1 1)
                 (list 1 0 0 0 0 0 0 1)
                 (list 1 0 0 0 0 0 0 1)
                 (list 1 0 0 0 0 0 0 1)
                 (list 1 0 0 0 0 0 0 1)
                 (list 1 0 0 0 0 0 0 1)
                 (list 1 0 0 0 0 0 0 1)
                 (list 1 1 1 1 1 1 1 1))
               (vector $red $black)))

(defclass <web-bullet-pane> (<simple-pane>) ())

(defparameter *bullet-diameter* 14)

(defmethod handle-repaint
    ((sheet <web-bullet-pane>) (medium <medium>) (region <region>))
  (multiple-value-bind (width height) (box-size sheet))
  (let ((radius (floor/ (- (min width height) 1) 2))))
  (with-sheet-medium (equal medium sheet)
    (draw-circle medium radius radius radius :filled? t)))

(defmethod do-compose-space
    ((pane <web-bullet-pane>) &key width height)
  (make <space-requirement>
       :width *bullet-diameter* :height *bullet-diameter*))


;/ graphic web pane

(defclass <graphic-web-pane> (<web-pane> <single-child-wrapping-pane>) ())

(defmethod do-allocate-space ((pane <graphic-web-pane>) width height)
  (let ((page (web-page pane))))
  (funcall ; layout-web-page(pane, page, width, height);
  next-method))

(defmethod layout-web-page
    ((pane <graphic-web-pane>) (page <web-page>) width height)
  (let ((framem (or (frame-manager pane) (port-default-frame-manager (default-port))))))
  (with-frame-manager framem
    (let ((tokens (page-tokens page))))
    (let ((spacing (make <spacing-pane>
                            :parent pane
                            :thickness 8))))
    (let ((column (make <column-layout> :parent spacing :max-width $fill))))
    (let ((parent column)))
    (let ((link nil)))
    (let ((in-list? nil)))
    (loop for token in tokens do
      (dylan-select token by instance?
        <html-tag> =>
          (dylan-select token-name (token) by =
            "a" =>
              (setf link (html-tag-link token))
            "/a" =>
              (setf link nil)
            "img" =>
              (make <web-image-pane>
                        :parent parent
                        :link link)
            "ul" =>
              (let ((spacing-pane (make <spacing-pane>
                                           :parent parent
                                           :thickness 10))))
              (setf parent (make <column-layout>
                                  :parent spacing-pane
                                  :spacing 2))
            "/ul" =>
              (cond (in-list?
                (setf parent (sheet-parent parent))))
              (setf parent (sheet-parent (sheet-parent parent)))
              (setf in-list? nil)
            "li" =>
              (cond (in-list?
                (setf parent (sheet-parent parent))))
              (setf parent (make <row-pane>
                                  :parent parent
                                  :spacing 8))
              (make <null-pane>
                        :parent parent
                        :min-width 20 :max-width 20
                        :min-height 1 :max-height 1)
              (make <web-bullet-pane> :parent parent)
              (setf in-list? t)
            "hr" =>
              (make <separator> :parent parent)
            otherwise =>)
        <html-text> =>
          (make <web-text-pane>
                    :parent parent
                    :label (html-text token)
                    :link link
                    :foreground (cond (link $red)))))))

(defmethod display-web-page ((page <web-page>))
  (let ((pane (make <graphic-web-pane> :page page))))
  (layout-web-page pane page 400 600)
  (contain (scrolling :scroll-bars :|vertical|
                     :viewport-width 500
                     :viewport-height 600
            pane)
          :width 500
          :height 700))

(defmethod display-web-page ((location <string>))
  (let ((page (read-web-page location))))
  (display-web-page page))
