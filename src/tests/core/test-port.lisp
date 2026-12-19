;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

;/ Test Port

(defclass <test-port> (<basic-port>) ())

(defmethod class-for-make-port
    ((type (eql :|test|)) &rest initargs &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (initargs (false-or <sequence>))))
  (ignore initargs)
  (values <test-port> nil))

(defmethod port-type ((port <test-port>)) (declare (dylan-results (type <symbol>)))
  :|test|)

(defmethod port-name ((port <test-port>)) (declare (dylan-results (name (false-or <string>))))
  nil)

(defparameter *test-port* nil)

(defmethod find-test-port ()
  (or *test-port* (setf *test-port* (find-port :server-path (vector :|test|)))))

(defmethod find-test-pointer ()
  (port-pointer (find-test-port)))

(defmethod find-test-frame-manager ()
  (find-frame-manager :port (find-test-port)))

(defclass <test-palette> (<basic-palette>) ())

(defmethod make-palette
    ((port <test-port>) &key color? dynamic?) (declare (dylan-results (palette <palette>)))
  (make <test-palette> :port port :color? color? :dynamic? dynamic?))

(defmethod do-pointer-position
    ((port <test-port>) (pointer <pointer>) (sheet <sheet>))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind (px py) (pointer-position pointer))
  (values px py))

(defmethod do-set-pointer-position
    ((port <test-port>) (pointer <pointer>) (sheet <sheet>)
     (x <integer>) (y <integer>)) (declare (dylan-results)))

(defmethod do-set-pointer-cursor
    ((port <test-port>) (pointer <pointer>) (cursor <cursor>)) (declare (dylan-results))
  cursor)


(defmethod do-set-sheet-cursor
    ((port <test-port>) (sheet <sheet>) (cursor <cursor>)) (declare (dylan-results))
  cursor)


;/ Test Display

(defmethod initialize-display
    ((port <test-port>) (_display <display>)) (declare (dylan-results))
  (let ((region (make-bounding-box 0 0 1000 800))))
  (setf (sheet-region _display) region)
  (setf (sheet-direct-mirror _display) (make <test-mirror>
                                        :sheet _display
                                        :region region)))


;/ Test Medium

(defclass <test-medium> (<basic-medium>) ((dylan-slot
  constant slot graphic-operations = make (<stretchy-vector>))))

(defmethod make-medium
    ((_port <test-port>) (sheet <sheet>)) (declare (dylan-results (medium <test-medium>)))
  (make <test-medium>
       :port _port :sheet sheet))

(defmethod destroy-medium ((medium <test-medium>)) (declare (dylan-results))
  (funcall ;--- deallocate all window system resources
  next-method))

(defmethod clear-graphic-operations ((medium <test-medium>))
  (setf (size (graphic-operations medium)) 0))


;/ Pixmaps

(defclass <test-pixmap> (<pixmap>) ())

(defmethod do-make-pixmap
    ((port <test-port>) (medium <test-medium>) width height)
 (declare (dylan-results (pixmap <test-pixmap>)))
  (make <test-pixmap> :width width :height height))

(defmethod glyph-for-character
    ((_port <test-port>) (char <character>) (text-style <text-style>)
     &key font)
 (declare (dylan-results (index <integer>) font
     (escapement-x <real>) (escapement-y <real>)
     (origin-x <real>) (origin-y <real>) (bb-x <real>) (bb-y <real>)))
  (ignore font)
  (let ((index (as <integer> char))))
  (values index text-style
         8 0 0 10 8 12))

(defmethod font-width
    ((text-style <text-style>) (_port <test-port>) &key character-set)
 (declare (dylan-results (width <integer>)))
  (ignore character-set)
  10)

(defmethod font-height
    ((text-style <text-style>) (_port <test-port>) &key character-set)
 (declare (dylan-results (height <integer>)))
  (ignore character-set)
  14)

(defmethod font-ascent
    ((text-style <text-style>) (_port <test-port>) &key character-set)
 (declare (dylan-results (ascent <integer>)))
  (ignore character-set)
 12)

(defmethod font-descent
    ((text-style <text-style>) (_port <test-port>) &key character-set)
 (declare (dylan-results (descent <integer>)))
  (ignore character-set)
  2)

(defmethod text-size
    ((port <test-port>) (string <string>)
     &key (text-style <text-style> $default-text-style)
          :start (_start 0) :end (_end (size string)) do-newlines? do-tabs?)
 (declare (dylan-results (largest-x <real>) (largest-y <real>)
     (cursor-x <real>) (cursor-y <real>) (baseline <real>)))
  (ignore text-style do-newlines? do-tabs?)
  (let ((length (- _end _start))))
  (values (* length 8) 12 (* length 8) 0 10))

(defmethod text-size
    ((port <test-port>) (string <character>)
     &key (text-style <text-style> $default-text-style)
          :start (_start 0) :end (_end (size string)) do-newlines? do-tabs?)
 (declare (dylan-results (largest-x <real>) (largest-y <real>)
     (cursor-x <real>) (cursor-y <real>) (baseline <real>)))
  (ignore text-style _start _end do-newlines?)
  (values 8 12 8 0 10))


(defmethod beep ((medium <test-port>)) (declare (dylan-results))
  (format-out "
Beep!"))


;/ Test Mirrors

(defclass <test-mirror> (<mirror>) ((dylan-slot
  ;---*** slot mirror-sheet, init-keyword: sheet:;
  slot %region , :init-keyword :region)))

(defmethod do-make-mirror
    ((_port <test-port>) (sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (mirror <test-mirror>)))
  ; We're not using a real window system to back this up, so
  ; just jiggle the coordinates so that it looks like we are
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (let ((parent (cond ((sheet-direct-mirror sheet) sheet) (t (sheet-device-parent sheet))))))
  (let ((transform (sheet-delta-transform sheet parent))))
  (multiple-value-bind (left top right bottom) (transform-box transform left top right bottom))
  (let ((mirror (make <test-mirror>
           :sheet sheet
           :region (make-bounding-box left top right bottom)))))
  mirror)

(defmethod destroy-mirror
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>)) (declare (dylan-results))
  (setf (sheet-direct-mirror sheet) nil))

(defmethod map-mirror
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>)) (declare (dylan-results))
  t)

(defmethod unmap-mirror
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>)) (declare (dylan-results))
  nil)

(defmethod raise-mirror
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>)
     &key (activate? t)) (declare (dylan-results))
  (ignore activate?)
  t)

(defmethod lower-mirror
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>)) (declare (dylan-results))
  t)

(defmethod mirror-visible?
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>))
 (declare (dylan-results (visible? <boolean>)))
  t)

(defmethod mirror-edges
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges (%region mirror)))

(defmethod set-mirror-edges
    ((_port <test-port>) (sheet <sheet>) (mirror <mirror>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-results))
  (setf (%region mirror) (set-box-edges (%region mirror) left top right bottom)))


;/ Test Frame Manager

(defclass <test-frame-manager> (<basic-frame-manager>) ())

(defmethod frame-wrapper
    ((framem <test-frame-manager>) (frame <simple-frame>)
     (layout (false-or <sheet>)))
 (declare (dylan-results (sheet (false-or <column-layout>))))
  (let ((menu-bar (frame-menu-bar frame))))
  (let ((tool-bar (frame-tool-bar frame))))
  (let ((status-bar (frame-status-bar frame))))
  (let ((children (make <stretchy-vector>))))
  (when menu-bar (add! children menu-bar))
  (when tool-bar (add! children tool-bar))
  (when layout (add! children layout))
  (when status-bar (add! children status-bar))
  (unless (empty? children)
    (make-test-pane <column-layout> :children children)))

(defmethod make-frame-manager
    ((_port <test-port>)
     &key palette (class <test-frame-manager>) &allow-other-keys)
 (declare (dylan-results (framem <test-frame-manager>)))
  (make class :port _port :palette palette))


;/ Test panes

(defclass <test-pane-mixin>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <mirrored-sheet-mixin>) ())

; The test port uses phony mirrors, so we need to repaint them ourself
(defmethod port-handles-repaint?
    ((_port <test-port>) (sheet <test-pane-mixin>)) (declare (dylan-results (true? <boolean>)))
  nil)

; The test port uses phony mirrors, so we need to repaint them ourself
(defmethod port-handles-repaint?
    ((_port <test-port>) (sheet <drawing-pane>)) (declare (dylan-results (true? <boolean>)))
  nil)


(defclass <test-gadget-mixin>
    (<sheet-with-medium-mixin>                ; here to support kludge 'handle-repaint' methods
     <test-pane-mixin>) ((dylan-slot
  constant slot handled-events :: <stretchy-vector> = make (<stretchy-vector>))))

(defmethod record-event
    ((sheet <test-gadget-mixin>) (event <event>)) (declare (dylan-results))
  (add! (handled-events sheet) event))


(defclass <test-top-level-sheet>
    (<permanent-medium-mixin>
     <test-pane-mixin>
     <top-level-sheet>) ((dylan-slot
  slot top-level-sheet-region = nil)))

(defmethod mirror-edges
    ((port <test-port>) (sheet <test-top-level-sheet>) (mirror <mirror>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((region (top-level-sheet-region sheet))))
  (cond (region
    (box-edges region))
  (t
    (next-method))))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <top-level-sheet>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-top-level-sheet> nil))

(defmethod record-event
    ((sheet <test-top-level-sheet>) (event <event>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (add! (handled-events frame) event))


(defclass <test-viewport>
    (<test-pane-mixin>
     <viewport>
     <single-child-composite-pane>) ((dylan-slot
  constant slot horizontal-scroll-bar = nil ,
    :init-keyword :horizontal-scroll-bar) (dylan-slot
  constant slot vertical-scroll-bar = nil ,
    :init-keyword :vertical-scroll-bar)))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <viewport>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-viewport> nil))


(defclass <test-scroll-bar>
  (<test-gadget-mixin>
   <scroll-bar>
   <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <scroll-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-scroll-bar> nil))

(defmethod do-compose-space
    ((pane <test-scroll-bar>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (dylan-select gadget-orientation (pane)
    :|horizontal| =>
      (make <space-requirement>
           :width (or width 50) :min-width 50 :max-width $fill
           :height 10)
    :|vertical| =>
      (make <space-requirement>
           :width 10
           :height (or height 50) :min-height 50 :max-height $fill)))


(defclass <test-slider-pane>
  (<test-gadget-mixin>
   <slider>
   <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <slider>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-slider-pane> nil))


(defclass <basic-test-button>
    (<test-gadget-mixin>
     <leaf-pane>) ())

(defmethod do-compose-space
    ((pane <basic-test-button>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (make <space-requirement>
       :width 40
       :height 15))

(defmethod allocate-space
    ((pane <basic-test-button>) (width <integer>) (height <integer>)) (declare (dylan-results)))


(defclass <test-push-button-pane>
    (<push-button>
     <basic-test-button>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <push-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-push-button-pane> nil))

(defmethod do-compose-space
    ((pane <test-push-button-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  ;---*** Shouldn't be calling medium functions until we have a port
  (cond (nil ; (gadget-label(pane) & port(pane))
    (multiple-value-bind (lw lh) (gadget-label-size pane))
    (let ((x-margin 2)))
    (let ((y-margin 2)))
    (make <space-requirement>
         :width (+ (+ x-margin lw) x-margin)
         :height (+ (+ y-margin lh) y-margin)))
  (t
    (make <space-requirement>
         :width 40 :height 15))))

(defmethod handle-event
    ((pane <test-push-button-pane>) (event <button-release-event>)) (declare (dylan-results))
  (execute-activate-callback pane (gadget-client pane) (gadget-id pane)))

(defmethod handle-repaint
    ((pane <test-push-button-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges (sheet-device-region pane)))
  (draw-rectangle medium left top right bottom :filled? nil)
  ;--- This isn't drawing at the right place
  (when (gadget-label pane)
    (let ((x-margin 2)))
    (let ((y-margin 2)))
    (let ((x (- right left))))
    (let ((y (+ bottom y-margin))))
    (draw-gadget-label pane medium x y
                      :align-x :|center| :align-y :|baseline|))
  (draw-rectangle medium left top right bottom :filled? nil))


(defclass <test-radio-button-pane>
    (<radio-button>
     <basic-test-button>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <radio-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-radio-button-pane> nil))

(defmethod handle-event
    ((pane <test-radio-button-pane>) (event <button-release-event>)) (declare (dylan-results))
  (setf (gadget-value pane :do-callback? t) (not (gadget-value pane))))

;--- Use drawing code from CLIM's db-button.lisp
(defmethod handle-repaint
    ((pane <test-radio-button-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges (sheet-device-region pane)))
  (funcall ;--- square, selected/deselected
  draw-rectangle medium left top right bottom
                 :filled? (gadget-value pane)))


(defclass <test-check-button-pane>
    (<check-button>
     <basic-test-button>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <check-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-check-button-pane> nil))

(defmethod handle-event
    ((pane <test-check-button-pane>) (event <button-release-event>)) (declare (dylan-results))
  (setf (gadget-value pane :do-callback? t) (not (gadget-value pane))))

;--- Use drawing code from CLIM's db-button.lisp
(defmethod handle-repaint
    ((pane <test-check-button-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges (sheet-device-region pane)))
  (funcall ;--- diamond, selected/deselected
  draw-rectangle medium left top right bottom
                 :filled? (gadget-value pane)))


(defclass <test-list-box>
    (<test-gadget-mixin>
     <list-box>
     <leaf-pane>) ())

(defmethod do-compose-space
    ((pane <test-list-box>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (make <space-requirement>
       :width (or width 30)
       :height (or height 50)
       :min-width 30
       :min-height 50
       :max-width $fill
       :max-height $fill))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <list-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-list-box> nil))

(defmethod handle-repaint
    ((pane <test-list-box>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges (sheet-device-region pane)))
  (funcall ;--- square, selected/deselected
  draw-rectangle medium left top right bottom :filled? nil))


(defclass <test-option-box>
    (<test-gadget-mixin>
     <option-box>
     <leaf-pane>) ())

(defmethod do-compose-space
    ((pane <test-option-box>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (make <space-requirement>
       :width (or width 30)
       :height (or height 50)
       :min-width 30
       :min-height 50
       :max-width $fill
       :max-height $fill))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <option-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-option-box> nil))


(defclass <test-combo-box>
    (<test-gadget-mixin>
     <combo-box>
     <leaf-pane>) ())

(defmethod do-compose-space
    ((pane <test-combo-box>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (make <space-requirement>
       :width (or width 30)
       :height (or height 50)
       :min-width 30
       :min-height 50
       :max-width $fill
       :max-height $fill))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <combo-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-combo-box> nil))


(defclass <test-spin-box>
    (<test-gadget-mixin>
     <spin-box>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <spin-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-spin-box> nil))


(defclass <test-menu-bar-pane>
    (<test-gadget-mixin>
     <multiple-child-composite-pane>
     <menu-bar>) ())

(defmethod do-compose-space
    ((menu <test-menu-bar-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (let ((children (sheet-children menu))))
  (make <space-requirement>
       :width (or width (+ 20 (* 40 (size children))))
       :height 15))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <menu-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-menu-bar-pane> nil))

(defclass <test-menu-pane>
    (<test-gadget-mixin>
     <multiple-child-composite-pane>
     <menu>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <menu>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-menu-pane> nil))

;--- Relaying-out a menu doesn't make any sense.
(defmethod relayout-parent
    ((sheet <test-menu-pane>) &key width height)
 (declare (dylan-results (did-layout? <boolean>)))
  (ignore width height)
  nil)


(defclass <test-push-menu-button-pane>
    (<push-menu-button>
     <basic-test-button>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <push-menu-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-push-menu-button-pane> nil))


(defclass <test-radio-menu-button-pane>
    (<radio-menu-button>
     <basic-test-button>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <radio-menu-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-radio-menu-button-pane> nil))


(defclass <test-check-menu-button-pane>
    (<check-menu-button>
     <basic-test-button>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <check-menu-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-check-menu-button-pane> nil))


(defclass <test-text-field-pane>
    (<test-gadget-mixin>
     <text-field>
     <leaf-pane>) ())

(defmethod do-compose-space
    ((pane <test-text-field-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (make <space-requirement>
       :width (or width 100)
       :height (or height 16)
       :min-width 40
       :min-height 12
       :max-width $fill
       :max-height $fill))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <text-field>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-text-field-pane> nil))


(defclass <test-password-field-pane>
    (<test-gadget-mixin>
     <password-field>
     <leaf-pane>) ())

(defmethod do-compose-space
    ((pane <test-password-field-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (make <space-requirement>
       :width (or width 100)
       :height (or height 16)
       :min-width 40
       :min-height 12
       :max-width $fill
       :max-height $fill))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <password-field>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-password-field-pane> nil))


(defclass <test-text-editor-pane>
    (<test-gadget-mixin>
     <text-editor>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <text-editor>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-text-editor-pane> nil))


(defclass <test-splitter-pane>
    (<test-gadget-mixin>
     <splitter>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <splitter>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-splitter-pane> nil))


(defclass <test-progress-bar>
    (<test-gadget-mixin>
     <progress-bar>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <progress-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-progress-bar> nil))


(defclass <test-status-bar>
    (<test-gadget-mixin>
     <status-bar>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <status-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-status-bar> nil))


(defclass <test-list-control>
    (<test-gadget-mixin>
     <list-control>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <list-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-list-control> nil))


(defclass <test-table-control>
    (<test-gadget-mixin>
     <table-control>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <table-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-table-control> nil))


(defclass <test-tree-control>
    (<test-gadget-mixin>
     <tree-control>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <tree-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-tree-control> nil))


(defclass <test-tab-control>
    (<test-gadget-mixin>
     <tab-control>
     <leaf-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <tab-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-tab-control> nil))




;/ Make functions

(defmethod make-test-pane
    ((class <class>) &rest initargs)
  (with-frame-manager (find-test-frame-manager)
    (apply make class initargs)))

(defclass <test-frame> (<simple-frame>) ((dylan-slot
  constant slot handled-events :: <stretchy-vector> = make (<stretchy-vector>))))

(defmethod record-event
    ((frame <test-frame>) (event <event>)) (declare (dylan-results))
  (add! (handled-events frame) event))

(defmethod make-test-frame
    ((class (subclass <frame>))
     &rest args
     &key :frame-manager framem &allow-other-keys)
 (declare (dylan-results (frame <frame>)))
  (let ((framem (or framem (find-test-frame-manager)))))
  (with-frame-manager framem
    (let ((frame (apply make class
              :title "Test Frame"
              args))))
    (setf (frame-mapped? frame) t)
    frame))


;/ Debugging support

(define-table $gadget-class-names :: (equal <object-table>
  (dylan-brace (=> <push-button> "push button")
      (=> <radio-button> "radio button")
      (=> <check-button> "check button")

      (=> <button-box> "button box")
      (=> <push-box> "push box")
      (=> <radio-box> "radio box")
      (=> <check-box> "check box")
      (=> <push-box-pane> "push box pane")
      (=> <radio-box-pane> "radio box pane")
      (=> <check-box-pane> "check box pane")

      (=> <list-box> "list box")
      (=> <option-box> "option box")
      (=> <combo-box> "combo box")
      (=> <spin-box> "spin box")
      (=> <slider> "slider")
      (=> <separator> "separator")
      (=> <text-field> "text field")
      (=> <password-field> "password field")
      (=> <text-editor> "text editor")

      (=> <scroll-bar> "scroll-bar")
      (=> <viewport> "viewport")
      (=> <scroller> "scroller")

      (=> <splitter> "splitter")
      (=> <progress-bar> "progress control")
      (=> <list-control> "list control")
      (=> <status-bar> "status bar")
      (=> <table-control> "table control")
      (=> <tool-bar> "tool bar")
      (=> <tree-control> "tree control")

      (=> <menu-bar> "menu bar")
      (=> <menu> "menu")
      (=> <menu-box> "menu box")
      (=> <push-menu-box> "push menu component")
      (=> <radio-menu-box> "radio menu component")
      (=> <check-menu-box> "check menu component")
      (=> <push-menu-box-pane> "push menu component pane")
      (=> <radio-menu-box-pane> "radio menu component pane")
      (=> <check-menu-box-pane> "check menu component pane")
      (=> <push-menu-button> "push menu button")
      (=> <radio-menu-button> "radio menu button")
      (=> <check-menu-button> "check menu button")

      (=> <row-layout> "row layout")
      (=> <row-layout-pane> "row layout pane")
      (=> <column-layout> "column layout")
      (=> <column-layout-pane> "column layout pane")
      (=> <stack-layout> "stack layout")
      (=> <stack-layout-pane> "stack layout pane")
      (=> <table-layout> "table layout")
      (=> <table-layout-pane> "table layout pane")
      (=> <grid-layout> "grid layout")
      (=> <grid-layout-pane> "grid layout pane")
      (=> <border> "border")
      (=> <border-pane> "border pane")
      (=> <group-box> "group box")
      (=> <spacing> "spacing")
      (=> <spacing-pane> "spacing pane")
      (=> <single-child-wrapping-pane> "single child wrapping layout pane")
      (=> <multiple-child-wrapping-pane> "multiple child wrapping layout pane")
      (=> <pinboard-layout> "pinboard layout")
      (=> <pinboard-layout-pane> "pinboard layout pane")

      (=> <test-list-box> "test list box")

      (=> <top-level-sheet> "top level sheet")
      (=> <test-top-level-sheet> "test top level sheet")

      (=> <simple-frame> "simple frame")
      (=> <frame> "frame")

      #|---*** Removed
      <spin-box-pane>        => "spin box pane",
      <list-control-pane>    => "list control pane",
      <table-control-pane>   => "table control pane",
      <tree-control-pane>    => "tree control pane"
      |#
      ))


; gadget class name
(defmethod gadget-class-name
    ((class <class>)) (declare (dylan-results (name <string>)))
  (or (element $gadget-class-names class :default nil)
    (format-to-string "unknown gadget %=" class)))

(defmethod gadget-class-name
    (class) (declare (dylan-results (name <string>)))
  (gadget-class-name (object-class class))))
