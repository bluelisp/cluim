;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of tab control panes

(defclass <tab-control-pane> (<column-layout> <tab-control>) ((dylan-slot
  slot %button-box :: false-or (<button-box>) = nil) (dylan-slot
  keyword :y-spacing = 2)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<tab-control-pane>))
(define-domain initialize sealed <tab-control-pane>)

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <tab-control>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <tab-control-pane> nil))

(defmethod initialize
    ((pane <tab-control-pane>) &key :frame-manager framem) (declare (dylan-modifiers sealed))
  (next-method)
  (let ((pages (tab-control-pages pane))))
  (let ((layout (make <stack-layout> :children pages))))
  (let ((tabs-at-top? (eq (tab-control-tabs-position pane) :|top|))))
  (let ((button-class (cond (tabs-at-top? <top-tab-button>) (t <bottom-tab-button>)))))
  (let ((button-box (with-frame-manager framem
        (make <radio-box>
             :items pages
             :label-key (lambda (page)
                          (let ((label (funcall (gadget-label-key pane) page))))
                          (compute-mnemonic-from-label
                            page label :remove-ampersand? t))
             :spacing 0
             :value (tab-control-current-page pane)
             :button-class button-class
             :value-changed-callback
               (lambda (radio-box)
                 (tab-control-map-page pane (gadget-value radio-box))))))))
  (setf (%button-box pane) button-box)
  (let ((children (dylan-case
        (not layout) => (vector button-box)
        tabs-at-top? => (vector button-box layout)
        otherwise => (vector layout button-box)))))
  (setf (sheet-children pane) children))

(defmethod tab-control-stack-layout
    ((pane <tab-control-pane>)) (declare (dylan-results (layout <stack-layout>)))
  (let ((children (sheet-children pane))))
  (cond ((equal (size children) 2) (aref children 1)) (t (aref children 0))))

(defmethod note-pages-changed
    ((pane <tab-control-pane>)) (declare (dylan-results))
  (let ((pages (tab-control-pages pane))))
  (let ((old-page (tab-control-mapped-page pane))))
  (let ((new-page (tab-control-current-page pane))))
  (let ((swap-page? (not (eq old-page new-page)))))
  (when (and swap-page? old-page)
    (setf (sheet-withdrawn? old-page) t)
    (setf (sheet-withdrawn? new-page) nil))
  (let ((stack (tab-control-stack-layout pane))) (declare (dylan-type stack <stack-layout>)))
  (setf (sheet-children stack) pages)
  (funcall ;--- This is surely too aggressive, but seems to be needed
  ;--- to get things layed out right
  invalidate-space-requirements stack)
  (when (sheet-attached? stack)
    (relayout-parent stack)
    (funcall ;---*** Can this be removed if we fix 'set-sheet-edges'?
    update-all-mirror-positions stack))
  (let ((buttons (%button-box pane))))
  (when buttons
    (setf (gadget-items buttons) pages)
    (setf (gadget-value buttons) new-page)
    (when (sheet-mapped? buttons)
      (repaint-sheet buttons (sheet-region buttons))))
  (and swap-page? (tab-control-map-page pane new-page)))

(defmethod tab-control-mapped-page
    ((pane <tab-control-pane>)) (declare (dylan-results (child (false-or <sheet>))))
  (let ((stack (tab-control-stack-layout pane))) (declare (dylan-type stack <stack-layout>)))
  (stack-layout-mapped-page stack))

(defmethod tab-control-map-page
    ((pane <tab-control-pane>) (new-page <sheet>)) (declare (dylan-results))
  (let ((stack (tab-control-stack-layout pane))) (declare (dylan-type stack <stack-layout>)))
  (setf (stack-layout-mapped-page stack) new-page))

(defmethod note-gadget-value-changed
    ((pane <tab-control-pane>)) (declare (dylan-results))
  (when (sheet-mapped? pane)
    (tab-control-map-page pane (tab-control-current-page pane))))


;/ Tab buttons

(defclass <tab-button> (<radio-button> <simple-pane>) ((dylan-slot
  sealed constant slot %position :: <vertical-position> = :|top| ,
    :init-keyword :position)) (declare (dylan-modifiers sealed)))

(define-domain make sealed subclass (<tab-button>))
(define-domain initialize sealed <tab-button>)

(defclass <top-tab-button> (<tab-button>) ((dylan-slot
  keyword :position = :|top|)) (declare (dylan-modifiers sealed)))

(defclass <bottom-tab-button> (<tab-button>) ((dylan-slot
  keyword :position = :|bottom|)) (declare (dylan-modifiers sealed)))

(defmethod do-compose-space
    ((pane <tab-button>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (multiple-value-bind (width height) (gadget-label-size pane))
  (make <space-requirement>
       :width (+ width 12) :height (+ height 8)))

(defmethod handle-repaint
    ((pane <tab-button>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges pane))
  (let ((bottom (- bottom 1))))
  (let ((indentation 4)))
  (let ((selected? (gadget-value pane))))
  (let ((position (%position pane))))
  (with-brush medium
              :foreground (cond (selected? $background) (t $foreground))
    (with-pen medium :width 2
      (draw-line medium left bottom right bottom)))
  (inc! left)
  (dec! right)
  (inc! top)
  (with-pen medium
            :width (cond (selected? 2) (t 1))
    (multiple-value-bind (y1 y2 y3) (dylan-select position
          :|top| => (values bottom (+ top indentation) top)
          :|bottom| => (values top (- bottom indentation) bottom)))
    (draw-polygon medium
                 (vector left y1
                        left y2
                        (+ left indentation) y3
                        (- right indentation) y3
                        right y2
                        right y1)
                 :filled? nil
                 :closed? nil))
  (draw-gadget-label pane medium 6 6))

(defmethod handle-event
    ((pane <tab-button>) (event <button-press-event>)) (declare (dylan-results))
  (when (and (and (gadget-enabled? pane)
        (eq (event-button event) $left-button))
        (not (gadget-value pane)))
    (setf (gadget-value pane :do-callback? t) t)))

(defmethod note-gadget-value-changed
    ((pane <tab-button>)) (declare (dylan-results))
  (when (sheet-mapped? pane)
    (clear-box* pane (sheet-region pane))
    (repaint-sheet pane $everywhere)))
