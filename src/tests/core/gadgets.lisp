;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Gadget class tests

(defmethod make-test-instance
    ((class (subclass <abstract-gadget>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <gadget>)))
  (make-test-pane class))

(defmethod make-test-instance
    ((class (eql <table-control>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <table-control>)))
  (make-test-pane <table-control>
                 :headings (vector "Heading")
                 :generators (vector identity)))

(defmethod make-test-instance
    ((class (eql <tree-control>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <tree-control>)))
  (make-test-pane <tree-control>
                 :children-generator (always (vector))))

(define-test test-<gadget>
  ;---*** Fill this in...
)

(define-test test-<action-gadget>
  ;---*** Fill this in...
)

(define-test test-<value-gadget>
  ;---*** Fill this in...
)

(define-test test-<value-range-gadget>
  ;---*** Fill this in...
)

(define-test test-<collection-gadget>
  ;---*** Fill this in...
)

(define-test test-<text-gadget>
  ;---*** Fill this in...
)

(define-test test-<label>
  (test-gadget-label <label>))

(define-test test-<password-field>
  (test-text-gadget-text <password-field>)
  (test-text-field-values <password-field>))

(define-test test-<slider>
  (test-range-pane-values <slider>))

(define-test test-<text-editor>
  (test-text-gadget-text <text-editor>)
  (test-text-field-values <text-editor>))

(define-test test-<text-field>
  (test-text-gadget-text <text-field>)
  (test-text-field-values <text-field>))

(define-test test-<button-box>
  (test-collection-gadget-value <button-box>))

(define-test test-<button>
  ;---*** Fill this in...
)

(define-test test-<check-box>
  (test-gadget-box-pane-buttons <check-box>)
  (let ((cbp (make-collection-gadget <check-box> :selection (list 0 2)))))
  (verify-gadget-box-pane-button-selection cbp)
  (let ((button1 (make-test-pane <check-button> :id :|one|))))
  (let ((button2 (make-test-pane <check-button> :id :|two|))))
  (let ((button3 (make-test-pane <check-button> :id :|three|))))
  (let ((sub-layout (make-test-pane <row-layout> :children (vector button2 button3)))))
  (let ((layout (make-test-pane <column-layout> :children (vector button1 sub-layout)))))
  (let ((cbp (make-test-pane <check-box> :child layout))))
  (check-equal "arbitrary layout <check-box> items"
              (gadget-items cbp)
              (vector :|one| :|two| :|three|))
  (check-equal "arbitrary layout <check-box> initial value"
              (gadget-value cbp)
              (vector))
  (check-equal "arbitrary layout <check-box> set value"
              (progn
                (setf (gadget-value cbp) (vector :|two| :|three|))
                (gadget-value cbp))
              (vector :|two| :|three|)))

(define-test test-<check-button>
  (test-gadget-label <check-button>)
  (test-button-values <check-button>))

(define-test test-<check-menu-button>
  (test-gadget-label <check-menu-button>)
  (test-button-values <check-menu-button>))

(define-test test-<check-menu-box>
  (test-gadget-box-pane-buttons <check-menu-box>)
  (let ((cbp (make-collection-gadget <check-menu-box> :selection (list 0 2)))))
  (verify-gadget-box-pane-button-selection cbp))

(define-test test-<list-box>
  (test-collection-gadget-value <list-box>))

(define-test test-<menu-bar>
  ;---*** Fill this in...
)

(define-test test-<menu-button>
  ;---*** Fill this in...
)

(define-test test-<menu-box>
  (test-collection-gadget-value <menu-box>))

(define-test test-<menu>
  (test-gadget-label <menu>)
  (test-no-value-gadget-values <menu>))

(define-test test-<option-box>
  (test-single-selection-collection-gadget-values <option-box>))

(define-test test-<combo-box>
  (test-text-gadget-text <combo-box>)
  (test-text-field-values <combo-box>))

(define-test test-<push-box>
  (test-gadget-box-pane-buttons <push-box>))

(define-test test-<push-button>
  (test-gadget-label <push-button>)
  (test-button-values <push-button>))

(define-test test-<push-menu-button>
  (test-gadget-label <push-menu-button>)
  (test-button-values <push-menu-button>))

(define-test test-<push-menu-box>
  (test-gadget-box-pane-buttons <push-menu-box>))

(define-test test-<radio-box>
  (let ((rbp (make-collection-gadget <radio-box>))))
  (verify-gadget-box-pane-button-selection rbp)
  (test-gadget-box-pane-buttons <radio-box>)
  (let ((button1 (make-test-pane <radio-button> :id :|one|))))
  (let ((button2 (make-test-pane <radio-button> :id :|two|))))
  (let ((button3 (make-test-pane <radio-button> :id :|three|))))
  (let ((sub-layout (make-test-pane <row-layout> :children (vector button2 button3)))))
  (let ((layout (make-test-pane <column-layout> :children (vector button1 sub-layout)))))
  (let ((rbp (make-test-pane <radio-box> :child layout))))
  (check-equal "arbitrary layout <radio-box> items"
              (gadget-items rbp)
              (vector :|one| :|two| :|three|))
  (check-equal "arbitrary layout <radio-box> initial value"
              (gadget-value rbp)
              :|one|)
  (check-equal "arbitrary layout <radio-box> set value"
              (progn
                (setf (gadget-value rbp) :|two|)
                (gadget-value rbp))
              :|two|))

(define-test test-<radio-button>
  (test-gadget-label <radio-button>)
  (test-button-values <radio-button>))

(define-test test-<radio-menu-button>
  (test-gadget-label <radio-menu-button>)
  (test-button-values <radio-menu-button>))

(define-test test-<radio-menu-box>
  (let ((rbp (make-collection-gadget <radio-menu-box>))))
  (verify-gadget-box-pane-button-selection rbp)
  (test-gadget-box-pane-buttons <radio-menu-box>))

(define-test test-<spin-box>
  (test-single-selection-collection-gadget-values <spin-box>))

(define-test test-<status-bar>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-gadget-label <status-bar>)
  (test-range-pane-values <status-bar>
                         :make-function (lambda (class &rest args)
                                          (apply make-test-pane class
                                                :progress-bar? t
                                                args))
                         :default nil))

(define-test test-<tool-bar>
  (test-no-value-gadget-values <tool-bar>))

(define-test test-<scroll-bar>
  (test-slug-gadget-values <scroll-bar>))

(define-test test-<border>
  (test-border-pane-layout <border>))

(define-test test-<group-box>
  ;---*** We don't really want to test its layout as such, since we
  ;---*** don't want to assume a particular look. More, we want to
  ;---*** make sure that the child is okay.
  ; test-border-pane-layout(<group-box>);
)

(define-test test-<separator>
  (test-no-value-gadget-values <separator>))

(define-test test-<spacing>
  (test-border-pane-layout <spacing>))

(define-test test-<splitter>
  ;---*** Fill this in...
)

(define-test test-<tab-control>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (let ((button-1 (make-test-pane <button> :label "One"))))
  (let ((button-2 (make-test-pane <button> :label "Two"))))
  (let ((tab-control (make-test-pane <tab-control> :pages (vector button-1 button-2)))))
  (let ((frame (make-test-frame <test-frame> :layout tab-control))))
  (ignore frame)
  (check-equal "Tab control default visible child"
              (tab-control-current-page tab-control)
              button-1)
  (check-equal "Tab control default value"
              (gadget-value tab-control) "One")
  (setf (tab-control-current-page tab-control) button-2)
  (check-equal "Tab control new visible child"
              (tab-control-current-page tab-control)
              button-2)
  (setf (gadget-value tab-control) (gadget-label button-1))
  (check-equal "Tab control new value"
              (gadget-value tab-control) (gadget-label button-1))
  (let ((button-3 (make-test-pane <button> :label "Three"))))
  (setf (tab-control-pages tab-control) (vector button-1 button-2 button-3))
  (check-equal "Tab control keeps visible child after contents change"
              (tab-control-current-page tab-control)
              button-1)
  (setf (tab-control-current-page tab-control) button-3)
  (check-equal "Tab control additional visible child"
              (tab-control-current-page tab-control)
              button-3)
  (setf (tab-control-pages tab-control) (vector))
  (check-equal "Empty tab control"
              (tab-control-pages tab-control) (vector))
  (check-equal "Empty tab control has no visible child"
              (tab-control-current-page tab-control) nil))

(define-test test-<page>
  ;---*** Fill this in...
)

(define-test test-<tab-control-page>
  ;---*** Fill this in...
)

(define-test test-<list-control>
  (test-collection-gadget-value <list-control>))

(define-test test-<list-item>
  ;---*** Fill this in...
)

(define-test test-<tree-control>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-tree-control-values))

(define-test test-<tree-node>
  ;---*** Fill this in...
)

(define-test test-<table-control>
  (test-collection-gadget-value <table-control>)
  (test-table-control-values))

(define-test test-<table-item>
  ;---*** Fill this in...
)

(define-test test-<progress-bar>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-range-pane-values <progress-bar> :default nil))



;/ parent tests

(defmethod subchild?
    ((sheet <object>) (child <sheet>)) (declare (dylan-results (subchild? <boolean>)))
  (let ((parent (sheet-parent child))))
  (cond (parent
    (cond ((eq parent sheet)
      t)
    (t
      (subchild? sheet parent))))))

(define-test parents-test
  (let ((button (make-test-pane <push-button>))))
  (let ((layout (make-test-pane <column-layout> :children (vector button)))))
  (check-equal "Initial gadget parent" layout (sheet-parent button))
  (let ((frame (make-test-frame <test-frame> :layout layout))))
  (check-true "Parent after initializing frame layout"
              (subchild? (top-level-sheet frame) layout))
  (remove-child layout button)
  (let ((check-button (make-test-pane <check-button>))))
  (setf (sheet-children layout) (vector button check-button))
  (check-equal "Parent after setting sheet children 1"
              layout (sheet-parent button))
  (check-equal "Parent after setting sheet children 2"
              layout (sheet-parent check-button)))


;/ Gadget tests

(defmethod verify-gadget-box-pane-button-selection
    ((box <gadget>)) (declare (dylan-results))
  (let ((buttons (gadget-box-buttons box))))
  (let ((items (gadget-items box))))
  (let ((selection (gadget-selection box))))
  (let ((failed nil)))
  (cond ((and buttons items)
    (loop for index from 0 to size (items) ,
         button in buttons do
      (cond ((not (equal (gadget-value button) (member? index selection)))
        (setf failed t)))))
  (t
    (setf failed items)))
  (check-equal (concatenate (gadget-class-name box) " button selection")
              failed nil))

(defconstant $default-collection-items (list (list "Red" :|red|)
      (list "Green" :|green|)
      (list "Blue" :|blue|)))

(defmethod make-collection-gadget
    ((class (subclass <collection-gadget>)) &rest args
     &key (items $default-collection-items)
          (label-key first)
          (value-key second)
     &allow-other-keys)
 (declare (dylan-results (gadget <collection-gadget>)))
  (apply make-test-pane class
        :items items
        :label-key label-key
        :value-key value-key
        args))

(defmethod make-collection-gadget
    ((class (subclass <table-control>)) &rest args
     &key (items $default-collection-items)
          (label-key first)
          (value-key second)
     &allow-other-keys)
 (declare (dylan-results (gadget <collection-gadget>)))
  (apply make-test-pane class
        :items items
        :label-key label-key
        :value-key value-key
        :headings (list "One" "Two")
        :generators (vector identity identity)
        args))

(defmethod verify-gadget-box-pane-buttons
    ((test <string>) (box <gadget>)) (declare (dylan-results))
  (let ((buttons (gadget-box-buttons box))))
  (let ((items (gadget-items box))))
  (check-equal test (and buttons (size buttons)) (and items (size items))))

(defmethod test-gadget-box-pane-buttons
    ((class (subclass <gadget>))) (declare (dylan-results))
  (let ((box-pane (make-collection-gadget class))))
  (let ((name (gadget-class-name class))))
  (verify-gadget-box-pane-buttons (concatenate name " pane buttons")
                                 box-pane)
  (setf (gadget-items box-pane)
    (list (list "Four" 4)
         (list "Five" 5)
         (list "Six" 6)
         (list "Seven" 7)))
  (verify-gadget-box-pane-buttons (concatenate name " pane change buttons")
                                 box-pane))

(defmethod check-value
    ((name <string>) (gadget <value-gadget>) expected-value) (declare (dylan-results))
  (check-equal (concatenate name " value")
              (gadget-value gadget) expected-value))

(defmethod test-collection-gadget-value
    ((gadget-class (subclass <collection-gadget>))) (declare (dylan-results))
  (let ((class-name (gadget-class-name gadget-class))))
  (let ((pane (make-collection-gadget gadget-class :selection-mode :|none|))))
  (let ((name (concatenate "single selection " class-name))))
  (check-value name pane nil)
  (test-single-selection-collection-gadget-values gadget-class :name name)

  (let ((pane (make-collection-gadget gadget-class :selection-mode :|multiple|))))
  (let ((name (concatenate "multiple selection " class-name))))
  (check-value (concatenate name " default") pane (list))
  (let ((pane (make-collection-gadget gadget-class
                             :selection-mode :|multiple|
                             :value (list :|red| :|green|)))))
  (check-value (concatenate name " initial") pane (list :|red| :|green|))
  (setf (gadget-value pane) (list :|red| :|blue|))
  (check-value (concatenate name " new") pane (list :|red| :|blue|))
  (setf (gadget-selection pane) (list))
  (check-value (concatenate name " after selection cleared") pane (list))
  (setf (gadget-selection pane) (list 0 1))
  (check-value (concatenate name " after selection changed")
              pane (list :|red| :|green|))
  (setf (gadget-items pane) (reverse $default-collection-items))
  (check-value (concatenate name " after items reordered")
              pane (list :|red| :|green|))
  (setf (gadget-items pane) (list (list "One" 1) (list "Two" 2) (list "Three" 3)))
  (check-value (concatenate name " after items changed") pane (list)))

(defmethod test-single-selection-collection-gadget-values
    ((gadget-class <class>)
     &key (name (gadget-class-name gadget-class))
          (value :|green|)) (declare (dylan-results))
  (let ((pane (make-collection-gadget gadget-class :selection-mode :|single|))))
  (check-value (concatenate name " default") pane :|red|)
  (let ((pane (make-collection-gadget gadget-class
                             :selection-mode :|single|
                             :value value))))
  (check-value (concatenate name " initial") pane :|green|)
  (setf (gadget-value pane) :|blue|)
  (check-value (concatenate name " new") pane :|blue|)
  (setf (gadget-items pane) (reverse $default-collection-items))
  (check-value (concatenate name " after items reordered") pane :|blue|)
  (setf (gadget-items pane) (list (list "One" 1) (list "Two" 2) (list "Three" 3)))
  (check-value (concatenate name " after items changed") pane nil))

(defmethod test-range-pane-values
    ((class <class>) &key (default 10) (make-function make-test-pane)) (declare (dylan-results))
  (let ((name (gadget-class-name class))))
  (let ((gadget (make-function class :value-range (range :from 10 :to 100)))))
  (check-value (concatenate name " default") gadget default)
  (let ((gadget (make-function class :value-range (range :from 10 :to 100) :value 20))))
  (check-value (concatenate name " initial") gadget 20)
  (setf (gadget-value gadget) 120)
  (check-value (concatenate name " maximized") gadget 100)
  (setf (gadget-value gadget) 0)
  (check-value (concatenate name " minimized") gadget 10)
  (let ((new-range (range :from 200 :to 300))))
  (setf (gadget-value-range gadget) new-range)
  (check-equal (concatenate name " new range")
              (gadget-value-range gadget) new-range)
  (check-value (concatenate name " after range change")
              gadget 200))

(defmethod test-slug-gadget-values
    ((class <class>)
     &key (default 10)
          (slug-size 20)
          (make-function make-test-pane)) (declare (dylan-results))
  (let ((name (gadget-class-name class))))
  (let ((gadget (make-function class :slug-size slug-size :value-range (range :from 10 :to 100)))))
  (check-value (concatenate name " default") gadget default)
  (let ((gadget (make-function class
                    :slug-size slug-size
                    :value-range (range :from 10 :to 100) :value 20))))
  (check-value (concatenate name " initial") gadget 20)
  (setf (gadget-value gadget) 120)
  (check-value (concatenate name " maximized") gadget (+ (- 100 slug-size) 1))
  (setf (gadget-value gadget) 0)
  (check-value (concatenate name " minimized") gadget 10)
  (let ((new-range (range :from 200 :to 300))))
  (setf (gadget-value-range gadget) new-range)
  (check-equal (concatenate name " new range")
              (gadget-value-range gadget) new-range)
  (check-value (concatenate name " after range change")
              gadget 200))

(defmethod test-button-values
    ((class <class>)) (declare (dylan-results))
  (let ((button (make-test-pane class))))
  (let ((name (gadget-class-name class))))
  (check-value (concatenate name " default") button nil)
  (setf (gadget-value button) t)
  (check-value (concatenate name " new") button t)
  (check-value (concatenate name " initial") (make-test-pane class :value t) t))

(defmethod test-text-field-values
    ((class <class>)) (declare (dylan-results))
  (let ((name (gadget-class-name class))))
  (let ((text-field (make-test-pane class))))
  (check-value (concatenate name " default") text-field "")
  (setf (gadget-value text-field) "Hello")
  (check-value (concatenate name " changed") text-field "Hello")
  (check-value (concatenate name " initial")
              (make-test-pane class :value "Initial") "Initial")
  (let ((text-field (make-test-pane class :value 0 :value-type <integer>))))
  (check-equal (concatenate name " integer initial value")
              (gadget-value text-field) 0)
  (check-equal (concatenate name " integer initial text")
              (gadget-text text-field) "0")
  (setf (gadget-value text-field) 10)
  (check-equal (concatenate name " changed value value")
              (gadget-value text-field) 10)
  (check-equal (concatenate name " changed value text")
              (gadget-text text-field) "10")
  (setf (gadget-text text-field) "100")
  (check-equal (concatenate name " changed text value")
              (gadget-value text-field) 100)
  (check-equal (concatenate name " changed text text")
              (gadget-text text-field) "100"))

(defmethod test-no-value-gadget-values
    ((class <class>)) (declare (dylan-results))
  (let ((name (gadget-class-name class))))
  (check-value (concatenate name " default") (make-test-pane class) nil)
  (check-value (concatenate name " initial") (make-test-pane class :value 10) nil))

(defmethod test-tree-control-children-generator
    ((x <integer>)) (declare (dylan-results (children <vector>)))
  (let ((children (cond ((< x 8)
        (vector (* x 2) (+ (* x 2) 1)))
      (t
        (vector))))))
  children)

(defmethod make-test-tree-control
    (&rest args &key (depth 2) &allow-other-keys)
 (declare (dylan-results (tree-control <tree-control>)))
  (apply make-test-pane <tree-control>
        :roots (list 1)
        :children-generator test-tree-control-children-generator
        :depth depth
        args))

(defmethod test-tree-control-values () (declare (dylan-results))
  (let ((name (gadget-class-name <tree-control>))))

  (let ((pane-name (concatenate "no selection " name))))
  (let ((pane (make-test-tree-control :selection-mode :|none|))))
  (check-value pane-name pane nil)

  (let ((pane-name (concatenate "multiple selection " name))))
  (let ((pane (make-test-tree-control :selection-mode :|multiple|))))
  (check-value (concatenate pane-name " default") pane (list))
  (let ((pane (make-test-tree-control :selection-mode :|multiple| :value (list 2 4)))))
  (check-value (concatenate name " initial") pane (list 2 4))
  (setf (gadget-value pane) (list 3 5))
  (check-value (concatenate name " new") pane (list 3 5))
  (setf (gadget-selection pane) (list))
  (check-value (concatenate name " after selection cleared") pane (list))
  (setf (gadget-selection pane) (list 0 1))
  (check-value (concatenate name " after selection changed")
              pane (list 1 2)))

(defmethod make-test-table-control
    (&rest args &key &allow-other-keys)
 (declare (dylan-results (table-control <table-control>)))
  (apply make-test-pane <table-control>
        :headings (list "Identity" "+1" "+2")
        :generators (vector identity (curry + 1) (curry + 2))
        args))

(defmethod test-table-control-values () (declare (dylan-results))
  (let ((name (gadget-class-name <table-control>))))
  (let ((pane (make-test-table-control :items (range :from 0 :to 10)))))
  (check-value (concatenate name " default") pane 0)
  (setf (gadget-value pane) 4)
  (check-value (concatenate name " new") pane 4)
  (let ((pane (make-test-table-control :items (range :from 0 :to 10) :value 5))))
  (check-value (concatenate name " initial") pane 5))


;/ Gadget labels

(defmethod test-gadget-label ((class <class>) &rest args) (declare (dylan-results))
  (let ((name (gadget-class-name class))))
  (let ((pane (apply make-test-pane class args))))
  (check-equal (concatenate name " default label")
              (gadget-label pane) "")
  (let ((pane (apply make-test-pane class :label "Hello" args))))
  (check-equal (concatenate name " initial label")
              (gadget-label pane) "Hello")
  (setf (gadget-label pane) "New label")
  (check-equal (concatenate name " new label")
              (gadget-label pane) "New label"))


;/ Gadget text testing

(defmethod test-text-gadget-text
    ((class (subclass <text-gadget>))) (declare (dylan-results))
  (let ((name (gadget-class-name class))))
  (let ((text-field (make-test-pane class))))
  (check-equal (concatenate name " default text") (gadget-text text-field) "")
  (setf (gadget-text text-field) "Hello")
  (check-equal (concatenate name " changed text") (gadget-text text-field) "Hello")
  (check-equal (concatenate name " specified text")
              (gadget-text (make-test-pane class :text "Initial")) "Initial"))


;/ border-pane tests

(defmethod expected-named-border-size
    (pane name &key width height (thickness 1) &allow-other-keys)
 (declare (dylan-results (size <integer>)))
  (let ((child (sheet-child pane))))
  (let ((double-thickness (* thickness 2))))
  (cond (child
    (let ((size-function (expected-size-function name))))
    (+ (size-function child
                  :width (and width (- width double-thickness))
                  :height (and height (- height double-thickness)))
      double-thickness))
  (t
    (expected-default-size name :width width :height height))))

(defmethod expected-border-space-allocation
    (pane &key (thickness 1) width height &allow-other-keys)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (cond ((sheet-child pane)
    (vector (vector thickness thickness
                  (- width (* thickness 2))
                  (- height (* thickness 2)))))))

(defmethod expected-named-size
    ((pane <border>) name &rest args &key width height)
 (declare (dylan-results (size <integer>)))
  (ignore width height)
  (apply expected-named-border-size pane name args))

(defmethod expected-space-allocation
    ((pane <border>) &rest args &key)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (apply expected-border-space-allocation pane args))

(defmethod expected-named-size
    ((pane <spacing>) name &rest args &key width height)
 (declare (dylan-results (size <integer>)))
  (ignore width height)
  (apply expected-named-border-size pane name args))

(defmethod expected-space-allocation
    ((pane <spacing>) &rest args &key)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (apply expected-border-space-allocation pane args))

(defmethod test-border-pane
    ((class <class>) name child &rest args
     &key (thickness 1) &allow-other-keys) (declare (dylan-results))
  (let ((border-pane (make-test-pane class :child child :thickness thickness))))
  (let ((frame (make-test-frame <test-frame> :layout border-pane))))
  (let ((name (concatenate name " " (gadget-class-name class)))))
  (apply check-layout-pane-layout
        border-pane name
        :thickness thickness
        args))

(defmethod test-border-pane-layout ((class <class>)) (declare (dylan-results))
  (test-border-pane class "empty" nil :thickness 0)
  (test-border-pane class "thickness 0" (make-test-pane <test-push-button-pane>)
                   :thickness 0)
  (test-border-pane class "thickness 10" (make-test-pane <test-push-button-pane>)
                   :thickness 10)
  (test-border-pane class "non-fixed thickness 10"
                   (make-test-pane <test-list-box>)
                   :thickness 10)
  (test-border-pane class "nested"
                   (make-test-pane <border-pane>
                                  :child (make-test-pane <test-push-button-pane>)))
  (test-border-pane class "non-fixed nested"
                   (make-test-pane <border-pane>
                                  :child (make-test-pane <test-list-box>))))


;/ Define gadgets test suite

(define-suite duim-gadgets-suite
  test parents-test)
