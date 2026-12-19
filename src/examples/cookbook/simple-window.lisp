;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ DUIM version of windows-ffi-example

(defconstant $message "Dylan lives!")
(defconstant $title "Simple Example")
(defconstant $long-dash-pen (make <pen> :dashes (vector 18 6)))

(defmethod draw-graphics
    ((pane <drawing-pane>) (medium <medium>) (region <region>))
 (declare (dylan-results))
  (draw-text medium $message 100 50)
  (with-drawing-options medium :brush $green
    (draw-rectangle medium 20 20 70 70))
  (draw-rectangle medium 20 20 70 70 :filled? nil)
  (with-drawing-options medium :pen $long-dash-pen
    (draw-line medium 100 100 250 100)))

(define-frame <simple-window> <simple-frame>
  pane (drawing-surface frame)
    (make <drawing-pane>
              :display-function draw-graphics)
  pane (file-component frame)
    (make <menu-box>
              :children (vector (make <menu-button>
                                         :label "&New"
                                         :enabled? nil)
                               (make <menu-button>
                                         :label "&Open..."
                                         :enabled? nil)
                               (make <menu-button>
                                         :label "&Save"
                                         :enabled? nil)
                               (make <menu-button>
                                         :label "Save &As..."
                                         :enabled? nil)))
  pane (print-component frame)
    (make <menu-box>
              :children (vector (make <menu-button>
                                         :label "&Print..."
                                         :enabled? nil)
                               (make <menu-button>
                                         :label "P&rint Setup..."
                                         :enabled? nil)))
  pane (exit-button frame)
    (make <menu-button>
              :label "E&xit"
              :activate-callback (lambda (sheet)
                                   (exit-frame (sheet-frame sheet))))
  pane (file-menu frame)
    (make <menu>
              :label "&File"
              :children (vector (file-component frame)
                               (print-component frame)
                               (exit-button frame)))
  pane (undo-button frame)
    (make <menu-button>
              :label "&Undo"
              :enabled? nil)
  pane (clipboard-component frame)
    (make <menu-box>
              :children (vector (make <menu-button>
                                         :label "Cu&t"
                                         :enabled? nil)
                               (make <menu-button>
                                         :label "&Copy"
                                         :enabled? nil)
                               (make <menu-button>
                                         :label "&Paste"
                                         :enabled? nil)
                               (make <menu-button>
                                         :label "Paste &Link"
                                         :enabled? nil)))
  pane (links-button frame)
    (make <menu-button>
              :label "Lin&ks..."
              :enabled? nil)
  pane (edit-menu frame)
    (make <menu>
              :label "&Edit"
              :children (vector (undo-button frame)
                               (clipboard-component frame)
                               (links-button frame)))
  pane (help-component frame)
    (make <menu-box>
              :children (vector (make <menu-button>
                                         :label "&Contents")
                               (make <menu-button>
                                         :label "&Search for Help On...")
                               (make <menu-button>
                                         :label "&How to Use Help")))
  pane (about-button frame)
    (make <menu-button>
              :label "&About Example..."
              :activate-callback (lambda (sheet)
                                   (about-example (sheet-frame sheet))))
  pane (help-menu frame)
    (make <menu>
              :label "&Help"
              :children (vector (help-component frame)
                               (about-button frame)))
  (layout frame) (drawing-surface frame)
  (menu-bar frame)
    (make <menu-bar>
              :children (vector (file-menu frame)
                               (edit-menu frame)
                               (help-menu frame))))

(defmethod about-example ((frame <simple-window>)) (declare (dylan-results))
  (with-frame-manager (frame-manager frame)
    (let ((text-layout (make <column-layout>
                  :x-alignment :|center|
                  :children (vector (make <label>
                                             :label "Functional Objects, Inc.")
                                   (make <label>
                                             :label "Dylan example program")
                                   (make <label>
                                             :label "Version 0.0"))))))
    (make <dialog-frame>
         :layout text-layout
         :title "About Example"
         :owner frame
         :cancel-function nil
         :mapped? t)))

(install-example <simple-window> $title)
