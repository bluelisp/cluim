;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong, Shri Amit
;;; Synopsis:     An interactive test-suite for DUIM objects
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Gadget tests

(defconstant $simple-gadgets-to-test (list (list <label> "label")
         (list <push-button> "push button")
         (list <radio-button> "radio button")
         (list <check-button> "check button")
         (list <push-box> "push box")
         (list <radio-box> "radio box")
         (list <check-box> "check box")
         (list <text-field> "text field")
         (list <password-field> "password field")
         (list <text-editor> "text editor")
         (list <scroll-bar> "scroll bar")
         (list <list-box> "list box")
         (list <option-box> "option box")
         (list <combo-box> "combo box")))

(defconstant $new-gadgets-to-test (list (list <list-control> "list control")
         (list <list-control> "list control"
              :label-key (lambda (x) (format-to-string "This is the long label for %s" x)))
         (list <progress-bar> "progress bar")
         (list <slider> "slider")
         (list <spin-box> "spin box")
         (list <tab-control> "tab control")
         (list <table-control> "table control")
         (list <tree-control> "tree control")))

(defconstant $vertical-gadgets-to-test (list (list <push-box> "push box")
         (list <radio-box> "radio box")
         (list <check-box> "check box")
         (list <scroll-bar> "scroll bar")
         (list <slider> "slider")))

(defconstant $multiple-selection-gadgets-to-test (list (list <check-box> "check box")
         (list <list-box> "list box")
         (list <list-control> "list control")
         (list <table-control> "table control")))

(defconstant $test-gadget-items (list "One" "Two" "Three"))
(defconstant $test-gadget-default-value (aref $test-gadget-items 1))


;/ Gadget Test Frame

(defparameter *gadget-test-foreground* nil)
(defparameter *gadget-test-background* nil)
(defparameter *gadget-test-text-style* nil)

(define-frame <gadget-test-frame> <simple-frame>
  constant slot (equal %enabled? t) ,
    :init-keyword :enabled?
  constant slot (equal %value (aref $test-gadget-items 1)) ,
    :init-keyword :value
  constant slot (equal gadget-foreground *gadget-test-foreground*) ,
    :init-keyword :gadget-foreground
  constant slot (equal gadget-background *gadget-test-background*) ,
    :init-keyword :gadget-background
  constant slot (equal gadget-text-style *gadget-test-text-style*) ,
    :init-keyword :gadget-text-style
  pane (enabling-button frame)
    (make <check-button>
         :label "Enabled?"
         :documentation "Switch this button to enable or disable the gadgets"
         :value (gadgets-enabled? frame)
         :value-changed-callback update-gadget-enabling)
  pane (value-button frame)
    (make <radio-box>
         :items $test-gadget-items
         :documentation "Switch this button to change all the gadgets values"
         :value (gadgets-value frame)
         :value-changed-callback update-gadgets-value)
  pane (gadget-layout frame)
    (make-gadget-table frame)
  pane (main-layout frame)
    (vertically :spacing 5
      (horizontally :x-alignment :|center| :spacing 10
        (enabling-button frame)
        (horizontally :x-alignment :|center|
          (make <label> :label "Value:")
          (value-button frame)))
      (make <separator>)
      (gadget-layout frame))
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>))

(defmethod gadget-test-value-changed-callback
    ((gadget <gadget>)) (declare (dylan-results))
  (setf (frame-status-message (sheet-frame gadget))
    (format-to-string "Value changed to %=" (gadget-value gadget))))

(defmethod gadget-test-value-changing-callback
    ((gadget <gadget>)) (declare (dylan-results))
  (setf (frame-status-message (sheet-frame gadget))
    (format-to-string "Value changing to %=" (gadget-value gadget))))

(defmethod gadget-test-activate-callback
    ((gadget <gadget>)) (declare (dylan-results))
  (setf (frame-status-message (sheet-frame gadget))
    (format-to-string "Activated %=" (gadget-value gadget))))

(defmethod compute-test-gadget-value
    ((gadget <gadget>) value) (declare (dylan-results value))
  value)

(defmethod compute-test-gadget-value
    ((gadget <collection-gadget>) value) (declare (dylan-results value))
  (dylan-select gadget-selection-mode (gadget)
    :|none| => nil
    :|single| => value
    :|multiple| => (vector value)))

(defmethod compute-test-gadget-value
    ((gadget <value-range-gadget>) value) (declare (dylan-results value))
  (let ((position (position $test-gadget-items value :test =))))
  (cond (position
    (* position 50))))

(defgeneric make-test-gadget
    (label (class <class>) &rest keys &key &allow-other-keys))
 (=> gadget :: <abstract-gadget>)

(defmethod make-test-gadget
    ((label <string>) (class <class>) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :label label
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <text-field>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :text label
        :value-changed-callback gadget-test-value-changed-callback
        :value-changing-callback gadget-test-value-changing-callback
        :activate-callback gadget-test-activate-callback
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <collection-gadget>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :items $test-gadget-items
        :value-changed-callback gadget-test-value-changed-callback
        :activate-callback gadget-test-activate-callback
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <combo-box>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :text label
        :items $test-gadget-items
        :value-changed-callback gadget-test-value-changed-callback
        :value-changing-callback gadget-test-value-changing-callback
        :activate-callback gadget-test-activate-callback
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <list-control>)) &rest args &key label-key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :items $test-gadget-items
        :scroll-bars :|none|
        :value-changed-callback gadget-test-value-changed-callback
        :activate-callback gadget-test-activate-callback
        ;--- This gets in the way of testing the other callbacks
        ; key-press-callback:     gadget-test-key-press-callback,
        :label-key (or label-key collection-gadget-default-label-key)
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <table-control>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :items (range :from 1 :to 5)
        :headings (list "Squared" "Doubled" "Identity")
        :generators (vector (lambda (x) (* x x))
                           (lambda (x) (+ x x))
                           identity)
        :scroll-bars :|none|
        :value-changed-callback gadget-test-value-changed-callback
        :activate-callback gadget-test-activate-callback
        ;--- This gets in the way of testing the other callbacks
        ; key-press-callback:     gadget-test-key-press-callback,
        :popup-menu-callback select-table-control-view
        args))

(defmethod select-table-control-view
    ((table <table-control>) target &key x y) (declare (dylan-results))
  (local (local-method change-view (box)
          (let ((view (gadget-value box))))
          (setf (table-control-view table) view)))
  (let ((menu (cond (target
        (make <menu>
             :owner (top-level-sheet table)
             :children (vector (make <push-menu-button>
                                   :label (format-to-string "You clicked on %d" target)))))
      (t
        (make <menu>
             :owner (top-level-sheet table)
             :children (vector (make <radio-menu-box>
                                   :items (list :|table| :|list| :|small-icon| :|large-icon|)
                                   :value (table-control-view table)
                                   :label-key (lambda (x)
                                                (dylan-select x
                                                  :|table| => "Details"
                                                  :|list| => "List"
                                                  :|small-icon| => "Small Icon"
                                                  :|large-icon| => "Large Icon"))
                                   :documentation "Changes the view"
                                   :value-changed-callback change-view))))))))
  (display-menu menu))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <tree-control>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :roots (list 1)
        :children-generator (lambda (x) (list (* x 2) (+ 1 (* x 2))))
        :value-changed-callback gadget-test-value-changed-callback
        :activate-callback gadget-test-activate-callback
        ;--- This gets in the way of seeing the other callbacks
        ; key-press-callback:     gadget-test-key-press-callback,
        :popup-menu-callback tree-control-popup-menu
        args))

(defmethod tree-control-popup-menu
    ((tree <tree-control>) target &key x y) (declare (dylan-results))
  (let ((menu (cond (target
        (make <menu>
             :owner (top-level-sheet tree)
             :children (vector (make <push-menu-button>
                                   :label (format-to-string "You clicked on %d" target)))))
      (t
        (make <menu>
             :owner (top-level-sheet tree)
             :children (vector (make <push-menu-button>
                                   :label "You clicked on background"))))))))
  (display-menu menu))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <value-range-gadget>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :value-range (range :from 0 :to 100)
        :value-changed-callback gadget-test-value-changed-callback
        :value-changing-callback gadget-test-value-changing-callback
        :activate-callback gadget-test-activate-callback
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <scroll-bar>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :value-range (range :from 0 :to 100)
        :slug-size 20
        :value-changed-callback gadget-test-value-changed-callback
        :value-changing-callback gadget-test-value-changing-callback
        :activate-callback gadget-test-activate-callback
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <slider>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :value-range (range :from 0 :to 100)
        :tick-marks 10
        :value-changed-callback gadget-test-value-changed-callback
        :value-changing-callback gadget-test-value-changing-callback
        :activate-callback gadget-test-activate-callback
        args))

(defmethod make-test-gadget
    ((label <string>) (class (subclass <tab-control>)) &rest args &key)
 (declare (dylan-results (gadget <gadget>)))
  (apply make class
        :labels $test-gadget-items
        :pages (vector (make <label> :label "One")
                      (make <button> :label "Two")
                      (make <radio-button> :label "Three"))
        :value-changed-callback gadget-test-value-changed-callback
        args))

(defmethod make-test-gadgets
    ((frame <gadget-test-frame>)
     &key (gadget-classes (gadget-classes-to-test frame))
          (enabled? t))
 (declare (dylan-results (gadgets <sequence>)))
  (let ((no-of-children (* (size gadget-classes) 2))))
  (let ((children (make <vector> :size no-of-children))))
  (let ((foreground (gadget-foreground frame))))
  (let ((background (gadget-background frame))))
  (let ((text-style (gadget-text-style frame))))
  (let ((orientation (frame-gadgets-orientation frame))))
  (let ((selection-mode (frame-gadgets-selection-mode frame))))
  (let ((value $test-gadget-default-value)))
  (with-frame-manager (frame-manager frame)
    (loop for gadget-class in gadget-classes ,
         index from 0 by 2 do
      (let ((class (aref gadget-class 0))))
      (let ((label (aref gadget-class 1))))
      (let ((args (tail (tail gadget-class)))))
      (setf (aref children index) (make <label> :label (concatenate label ":")))
      (let ((documentation (format-to-string "A test %s" label))))
      (let ((gadget (apply make-test-gadget label class
                :documentation documentation
                :enabled? enabled?
                :foreground foreground
                :background background
                :text-style text-style
                :orientation orientation
                :selection-mode selection-mode
                args))))
      (update-gadget-value gadget value)
      (setf (aref children (+ index 1)) gadget)))
  (cond ((eq orientation :|vertical|)
    (let ((new-children (make <vector> :size no-of-children))))
    (loop for i from 0 below no-of-children by 2 ,
         j from 0 do
      (setf (aref new-children j) (aref children i)))
    (loop for i from 1 below no-of-children by 2 ,
         j from floor/ (no-of-children , 2) do
      (setf (aref new-children j) (aref children i)))
    new-children)
  (t
    children)))

(defmethod make-gadget-table
    ((frame <gadget-test-frame>)) (declare (dylan-results (table <table-layout>)))
  (let ((orientation (frame-gadgets-orientation frame))))
  (with-frame-manager (frame-manager frame)
    (let ((children (make-test-gadgets frame :enabled? (gadgets-enabled? frame)))))
    (dylan-select orientation
      :|horizontal| =>
        (make <table-layout>
             :columns 2
             :x-spacing 2 :y-spacing 5
             :x-alignment (list :|right| :|left|) :y-alignment :|center|
             :children children)
      :|vertical| =>
        (make <table-layout>
             :rows 2
             :x-spacing 10 :y-spacing 2
             :x-alignment :|center|
             :children children))))

(defmethod gadgets-enabled?
    ((frame <gadget-test-frame>)) (declare (dylan-results (enabled? <boolean>)))
  (%enabled? frame))

(defmethod update-gadget-enabling
    ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((enabled? (gadget-value gadget))))
  (loop for gadget in sheet-children (gadget-layout (frame)) do
    (setf (gadget-enabled? gadget) enabled?)))

(defmethod gadgets-value
    ((frame <gadget-test-frame>)) (declare (dylan-results (value <string>)))
  (%value frame))

(defmethod update-gadget-value
    ((gadget <gadget>) value) (declare (dylan-results))
  ;--- We can't update the value of arbitrary gadgets
  nil)

(defmethod update-gadget-value
    ((gadget <value-gadget>) value) (declare (dylan-results))
  (setf (gadget-value gadget) (compute-test-gadget-value gadget value)))

(defmethod update-gadgets-value
    ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((value (gadget-value gadget))))
  (loop for gadget in sheet-children (gadget-layout (frame)) do
    (update-gadget-value gadget value)))

(defmethod frame-gadgets-orientation
    ((frame <gadget-test-frame>)) (declare (dylan-results orientation))
  :|horizontal|)

(defmethod frame-gadgets-selection-mode
    ((frame <gadget-test-frame>)) (declare (dylan-results selection-mode))
  :|single|)


;/ Simple gadgets test

(defclass <simple-gadget-test-frame> (<gadget-test-frame>) ())

(defmethod gadget-classes-to-test
    ((frame <simple-gadget-test-frame>)) (declare (dylan-results (gadgets <sequence>)))
  $simple-gadgets-to-test)


;/ New gadgets test

(defclass <new-gadget-test-frame> (<gadget-test-frame>) ())

(defmethod gadget-classes-to-test
    ((frame <new-gadget-test-frame>)) (declare (dylan-results (gadgets <sequence>)))
  $new-gadgets-to-test)


;/ Vertical gadgets test

(defclass <vertical-gadget-test-frame> (<gadget-test-frame>) ())

(defmethod gadget-classes-to-test
    ((frame <vertical-gadget-test-frame>)) (declare (dylan-results (gadgets <sequence>)))
  $vertical-gadgets-to-test)

(defmethod frame-gadgets-orientation
    ((frame <vertical-gadget-test-frame>)) (declare (dylan-results orientation))
  :|vertical|)


;/ Multiple selection gadgets test

(defclass <multiple-selection-gadget-test-frame> (<gadget-test-frame>) ())

(defmethod gadget-classes-to-test
    ((frame <multiple-selection-gadget-test-frame>)) (declare (dylan-results (gadgets <sequence>)))
  $multiple-selection-gadgets-to-test)

(defmethod frame-gadgets-selection-mode
    ((frame <multiple-selection-gadget-test-frame>)) (declare (dylan-results selection-mode))
  :|multiple|)


;/ Advanced gadgets test

(defclass <advanced-gadget-test-frame> (<gadget-test-frame>) ())

(defmethod make-test-gadgets
    ((frame <advanced-gadget-test-frame>)
     &key gadget-classes
          (enabled? t))
 (declare (dylan-results (gadgets <sequence>)))
  (ignore gadget-classes)
  (with-frame-manager (frame-manager frame)
    (let ((push-radio-box (make-test-gadget "push-style radio box" <radio-box>
                         :button-style :|push-button|))))
    (let ((push-check-box (make-test-gadget "push-style check box" <check-box>
                         :button-style :|push-button|))))
    (let ((item1 (aref $test-gadget-items 0))) (declare (dylan-type item1 <string>)))
    (let ((item2 (aref $test-gadget-items 1))) (declare (dylan-type item2 <string>)))
    (let ((item3 (aref $test-gadget-items 2))) (declare (dylan-type item3 <string>)))
    (let ((radio-box (make <radio-box>
             :enabled? enabled?
             :child (make <column-layout>
                         :children
                           (vector (grouping "First group" :max-width $fill)
                                    (make <radio-button> :label item1 :id item1)
                                  end
                                  (grouping "Second group" :max-width $fill)
                                    (vertically :spacing 4
                                      (make <radio-button> :label item2 :id item2)
                                      (make <radio-button> :label item3 :id item3))
                                  end))))))
    (let ((tab-control (make <tab-control>
             :tabs-position :|bottom|
             :enabled? enabled?
             :pages (vector (make <tab-control-page>
                                :label item1
                                :child (make <button> :label "One"))
                           (make <tab-control-page>
                                :label item2
                                :child (make <list-box> :items $test-gadget-items))
                           (make <tab-control-page>
                                :label item3
                                :child (make <ellipse-pane>)))))))

    (vector (make <label> :label "push-style radio box") push-radio-box
           (make <label> :label "push-style check box") push-check-box
           (make <label> :label "complex radio box") radio-box
           (make <label> :label "workspace") tab-control)))


;/ Gadgets frame

(defparameter $gadget-test-frame-tests (vector (vector "Simple gadgets" <simple-gadget-test-frame>)
           (vector "Vertical gadgets" <vertical-gadget-test-frame>)
           (vector "Multiple selection gadgets" <multiple-selection-gadget-test-frame>)
           (vector "New gadgets" <new-gadget-test-frame>)
           (vector "Advanced gadgets" <advanced-gadget-test-frame>)))

(define-frame <gadgets-test-frame> <simple-frame>
  pane (examples frame)
    (make <list-control>
         :scroll-bars :|none|
         :documentation "Double-click on a test name to run it"
         :items $gadget-test-frame-tests
         :lines (size $gadget-test-frame-tests)
         :label-key first
         :activate-callback (lambda ((gadget <gadget>))
                              (let ((frame (sheet-frame gadget))))
                              (let ((value (gadget-value gadget))))
                              (let ((title (first value))))
                              (let ((class (second value))))
                              (let ((test-frame (make class :title title :owner frame))))
                              (start-frame test-frame)))
  pane (main-layout frame)
    (examples frame)
  (layout frame) (main-layout frame))

(install-test <gadgets-test-frame> "Gadgets")

