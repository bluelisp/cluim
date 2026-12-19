;;; Module:       web-browser
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM web browser
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Web Browser

(define-frame <web-browser> <simple-frame>
  slot %web-page :: (equal <web-page> nil)
  slot web-pages :: (equal <collection> (make <stretchy-vector>))
  slot (equal browser-view :|page|)
  pane (back-button frame)
    (make <push-button> :label "Back"
         :activate-callback web-browser-back)
  pane (link-button frame)
    (make <push-button> :label "Follow Link..."
         :activate-callback web-browser-follow-link)
  pane (reload-button frame)
    (make <push-button> :label "Reload"
         :activate-callback web-browser-reload-page)
  pane (location-title frame)
    (make <label> :label "Location:")
  pane (location-pane frame)
    (make <text-field>
         :value-changed-callback (lambda (tf)
                                   (open-web-location (sheet-frame tf) (gadget-value tf))))
  pane (web-pane frame)
    (make <web-pane> :width 500 :height 500)
  pane (text-web-pane frame)
    (make <text-web-pane> :width 500 :height 500)
  pane (status frame)
    (make <status-bar>)
  pane (tool-bar frame)
    (make <tool-bar>
         :child (horizontally :spacing 2
                  (back-button frame)
                  (reload-button frame)
                  (link-button frame)))
  pane (main-layout frame)
    (vertically :spacing 2
      (horizontally :spacing 2 :y-alignment :|centre|
        (location-title frame)
        (location-pane frame))
      (web-pane frame))
  pane (file-menu frame)
    (make <menu> :label "File"
         :children (vector (make <menu-button> :label "Open Location...")
                          (make <menu-button>
                               :label "Open File..."
                               :activate-callback open-web-file)
                          (make <menu-button> :label "Save as...")))
  pane (view-menu frame)
    (make <menu> :label "View"
         :children (vector (make <radio-menu-box>
                               :items (list (list "View Page" :|page|)
                                        (list "View as HTML" :|html|)
                                        (list "View as Text" :|text|))
                               :label-key first
                               :value-key second
                               :value-changed-callback
                                 (lambda (rb)
                                   (set-web-browser-view rb (gadget-value rb))))))
  pane (help-menu frame)
    (make <menu> :label "Help"
         :children (vector (make <menu-button>
                               :label "About Function Developer Web Browser..."
                               :activate-callback about-web-browser)))
  (layout frame) (main-layout frame)
  (status-bar frame) (status frame)
  (tool-bar frame) (tool-bar frame)
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame)
                          (view-menu frame)
                          (help-menu frame))))

(defmethod web-page ((browser <web-browser>))
  (%web-page browser))

(defmethod web-page-setter ((page <web-page>) (browser <web-browser>))
  (block
    (setf (%web-page browser) page)
  (dylan-afterwards
    (let ((pages (web-pages browser))))
    (setf (web-page (web-pane browser)) page)
    (unless (and (not (empty? pages)) (equal page (last pages)))
      (setf (web-pages browser) (add! pages page)))
    (setf (frame-title browser) (format-to-string "Function Developer Web Browser - [%s]"
                                             (page-title page)))
    (setf (gadget-value (location-pane browser)) (page-location page)))))

(defmethod initialize
    ((browser <web-browser>) &key (home-page <string>))
  (next-method)
  (cond (home-page
    (open-web-location browser home-page))))

(defmethod open-web-file ((sheet <sheet>))
  (let ((browser (sheet-frame sheet))))
  (open-web-location browser "/usr/users/andrewa/test-html/movies.html"))

(defmethod open-web-location ((browser <frame>) (location <string>))
  (let ((page (web-page browser))))
  (let ((location (cond (page
                   (web-relative-location location page))
                 (t
                   location)))))
  (block
    (setf (web-page browser) (read-web-page location))
  (dylan-exception <error>
    (notify-user (format-to-string "Failed to open location %s" location)
                :frame browser))))

(defmethod web-browser-back ((sheet <sheet>))
  (let ((browser (sheet-frame sheet))))
  (let ((pages (web-pages browser))))
  (cond ((> (size pages) 1)
    (setf (size pages) (- (size pages) 1))
    (setf (web-page browser) (last pages)))
  (t
    (with-sheet-medium (equal medium sheet)
      (beep medium)))))

(defmethod web-browser-follow-link ((sheet <sheet>))
  (let ((frame (sheet-frame sheet))))
  (let ((link (choose-from-dialog (find-html-links (web-page frame))
                                :frame frame))))
  (cond (link
    (open-web-location frame link))))

(defmethod web-browser-reload-page ((sheet <sheet>))
  (let ((browser (sheet-frame sheet))))
  (let ((page (web-page browser))))
  (block
    (read-web-page page)
    (setf (web-page (web-pane browser)) page)
  (dylan-exception <error>
    (notify-user (format-to-string "Failed to reload page %s"
                                 (page-location page))
                :frame browser))))

(defmethod set-web-browser-view ((sheet <sheet>) view)
  (let ((browser (sheet-frame sheet))))
  (setf (browser-view browser) view)
  (let ((pane (web-pane browser))))
  (setf (pane-text-type pane) (dylan-select view
                            :|page| , :|text| => :|text|
                            :|html| => :|html|))
  (setf (web-page pane) (web-page pane)))

(defparameter *browser-title* "Function Developer Web Browser")
(defparameter *version-number* 1)
(defparameter *copyright-message* "(c) Functional Objects, Inc. 1995")

(defmethod about-web-browser ((sheet <sheet>))
  (multiple-value-bind (major-version minor-version) (floor/ *version-number* 100))
  (let ((message (format-to-string "%s %d.%d %s"
                                 *browser-title*
                                 major-version
                                 minor-version
                                 *copyright-message*))))
  (notify-user message :frame (sheet-frame sheet)))


;/ browse-web

(defparameter *home-page* "http://www.functionalobjects.com/")

(defmethod browse-web (&key home-page)
  (make <web-browser>
       :home-page (or home-page *home-page*)
       :mapped? t))
