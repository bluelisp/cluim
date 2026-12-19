;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-gadget-tests)

;/ Gadget class tests

(defmethod make-test-instance
    ((class (eql 'table-control)))
  (make-instance class
                 :headings (vector "Heading")
                 :generators (vector #'identity)))

(defmethod make-test-instance
    ((class (eql 'tree-control)))
  (make-instance class :children-generator (constantly (vector))))

(defun test-<gadget> ()
  ;---*** Fill this in...
  (check-true "gadget is a sheet" (subtypep 'gadget 'sheet)))

(defun test-<action-gadget> ()
  ;---*** Fill this in...
  (check-true "action gadget is a gadget" (subtypep 'action-gadget 'gadget)))

(defun test-<value-gadget> ()
  ;---*** Fill this in...
  (check-true "value gadget is a gadget" (subtypep 'value-gadget 'gadget)))

(defun test-<value-range-gadget> ()
  ;---*** Fill this in...
  (check-true "value range gadget is a value gadget"
              (subtypep 'value-range-gadget 'value-gadget)))

(defun test-<collection-gadget> ()
  ;---*** Fill this in...
  (check-true "collection gadget is a value gadget"
              (subtypep 'collection-gadget 'value-gadget)))

(defun test-<text-gadget> ()
  ;---*** Fill this in...
  (check-true "text gadget is a value gadget" (subtypep 'text-gadget 'value-gadget)))

(defun test-<label> ()
  (test-gadget-label 'label))

(defun test-<slider> ()
  (test-range-pane-values 'slider))

(defun test-<text-field> ()
  (test-text-gadget-text 'text-field)
  (test-text-field-values 'text-field)
  (test-text-field-keyboard))

(defun test-<password-field> ()
  (test-text-gadget-text 'password-field)
  (test-text-field-values 'password-field)
  (let* ((port (make-instance 'test-port))
         (field (make-instance 'password-field :port port :text "abc"))
         (medium (make-recording-medium :metrics (make-medium port field))))
    (allocate-space field 0 0 180 24)
    (paint-sheet field medium +everywhere+)
    (let ((text-records (remove-if-not (lambda (record) (typep record 'text-record))
                                       (output-record-children (medium-output-history medium)))))
      (check-equal "Password field paints only mask characters"
                   (map 'list (lambda (record) (first (record-arguments record))) text-records)
                   '("***")))
    (setf (text-selection field) t)
    (with-clipboard (clipboard field)
      (add-clipboard-data-as 'string clipboard "existing clipboard text")
      (dolist (key '(:c :x))
        (handle-event field (make-instance 'key-press-event :key-name key :modifier-state +control-key+))
        (check-equal "Password field leaves clipboard alone"
                     (get-clipboard-data-as 'string clipboard) "existing clipboard text"))
      (check-equal "Password field leaves the selection intact" (selected-text field) "abc"))))

(defun test-text-gadget-state ()
  (let* ((field (make-instance 'text-field :value-type 'integer :text "007"))
         (state (gadget-state field)))
    (setf (gadget-value field) 123)
    (setf (gadget-state field) state)
    (check-true "Text state preserves the exact entered text" (string= (gadget-text field) "007"))
    (check-value "Restored text still parses" field 7)))

(defun test-<combo-box> ()
  (test-text-gadget-text 'combo-box)
  (test-text-field-values 'combo-box))

(defun test-button-box-layout (class button-class initial selection)
  (let* ((first (make-instance button-class :id :one))
         (second (make-instance button-class :id :two))
         (third (make-instance button-class :id :three))
         (row (make-instance 'row-layout :children (list second third)))
         (layout (make-instance 'column-layout :children (list first row)))
         (box (make-test-port-pane class :child layout)))
    (check-equal class (gadget-items box) #(:one :two :three))
    (check-value (gadget-class-name class) box initial)
    (setf (gadget-value box) selection)
    (check-value (gadget-class-name class) box selection)
    (verify-gadget-box-pane-button-selection box)))

(defun test-button-boxes ()
  (dolist (class '(push-box-pane radio-box-pane check-box-pane))
    (test-gadget-box-pane-buttons class))
  (test-button-box-layout 'radio-box 'radio-button :one :two)
  (test-button-box-layout 'check-box 'check-button #() #(:two :three)))

(defun test-<button> ()
  ;---*** Fill this in...
  (check-true "button is an action gadget" (subtypep 'button 'action-gadget)))

(defun test-<check-button> ()
  (test-gadget-label 'check-button)
  (test-button-values 'check-button)
  (test-button-keyboard 'check-button))

(defun test-<list-box> ()
  (test-collection-gadget-value 'list-box))

(defun test-<push-button> ()
  (test-gadget-label 'push-button)
  (test-button-values 'push-button)
  (test-button-keyboard 'push-button))

(defun test-<radio-button> ()
  (test-gadget-label 'radio-button)
  (test-button-values 'radio-button)
  (test-button-keyboard 'radio-button))

(defun test-<scroll-bar> ()
  (test-slug-gadget-values 'scroll-bar))

(defun test-<border> ()
  (test-border-pane-layout 'border))

(defun test-<group-box> ()
  ;---*** We don't really want to test its layout as such, since we
  ;---*** don't want to assume a particular look. More, we want to
  ;---*** make sure that the child is okay.
  ; test-border-pane-layout(<group-box>);
  (let* ((child (make-instance 'test-push-button-pane))
         (group (make-instance 'group-box :child child)))
    (check-equal "group-box child" (sheet-child group) child)))

(defun test-<separator> ()
  (test-no-value-gadget-values 'separator))

(defun test-<spacing> ()
  (test-border-pane-layout 'spacing))

(defun test-<tab-control> ()
  (let* ((button-1 (make-instance 'button :label "One"))
         (button-2 (make-instance 'button :label "Two"))
         (tab-control (make-instance 'tab-control :pages (vector button-1 button-2))))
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
    (let ((button-3 (make-instance 'button :label "Three")))
      (setf (tab-control-pages tab-control) (vector button-1 button-2 button-3))
      (check-equal "Tab control keeps visible child after contents change"
                   (tab-control-current-page tab-control)
                   button-1)
      (setf (tab-control-current-page tab-control) button-3)
      (check-equal "Tab control additional visible child"
                   (tab-control-current-page tab-control)
                   button-3))
    (setf (tab-control-pages tab-control) (vector))
    (check-true "Empty tab control" (null (tab-control-pages tab-control)))
    (check-equal "Empty tab control has no visible child"
                 (tab-control-current-page tab-control) nil)))

(defun test-<page> ()
  ;---*** Fill this in...
  (check-true "page is a gadget" (subtypep 'page 'gadget)))

(defun test-<tab-control-page> ()
  ;---*** Fill this in...
  (check-true "tab control page is a sheet" (subtypep 'tab-control-page 'sheet)))

(defun test-<list-control> ()
  (test-collection-gadget-value 'list-control))

(defun test-<list-item> ()
  ;---*** Fill this in...
  (check-true "list item instance" (typep (make-instance 'list-item) 'list-item)))

(defun test-<tree-control> ()
  (test-tree-control-values))

(defun test-<tree-node> ()
  ;---*** Fill this in...
  (check-true "tree node instance" (typep (make-instance 'tree-node) 'tree-node)))

(defun test-<table-control> ()
  (test-collection-gadget-value 'table-control)
  (test-table-control-values))

(defun test-<table-item> ()
  ;---*** Fill this in...
  (check-true "table item instance" (typep (make-instance 'table-item) 'table-item)))

(defun test-<progress-bar> ()
  (test-range-pane-values 'progress-bar))



;/ parent tests

(defun subchild? (sheet child)
  (let ((parent (sheet-parent child)))
    (when parent
      (if (eq parent sheet)
          t
          (subchild? sheet parent)))))

(defun parents-test ()
  (let* ((button (make-instance 'push-button))
         (layout (make-instance 'column-layout :children (vector button))))
    (check-equal "Initial gadget parent" layout (sheet-parent button))
    (let ((top-level (make-instance 'top-level-sheet :child layout)))
      (check-true "Parent after initializing frame layout"
                  (subchild? top-level layout)))
    (remove-child layout button)
    (let ((check-button (make-instance 'check-button)))
      (setf (sheet-children layout) (vector button check-button))
      (check-equal "Parent after setting sheet children 1"
                   layout (sheet-parent button))
      (check-equal "Parent after setting sheet children 2"
                   layout (sheet-parent check-button)))))


;/ Gadget tests

(defparameter +default-collection-items+
  (list (list "Red" :red)
        (list "Green" :green)
        (list "Blue" :blue)))

(defun make-collection-gadget
    (class &rest args
     &key (items +default-collection-items+)
          (label-key #'first)
          (value-key #'second)
     &allow-other-keys)
  (if (eq class 'table-control)
      (apply #'make-instance class
             :items items
             :label-key label-key
             :value-key value-key
             :headings (list "One" "Two")
             :generators (vector #'identity #'identity)
             args)
      (apply #'make-instance class
             :items items
             :label-key label-key
             :value-key value-key
             args)))

(defun check-value (name gadget expected-value)
  (check-equal (concatenate 'string name " value")
               (gadget-value gadget) expected-value))

(defun verify-gadget-box-pane-button-selection (box)
  (let ((buttons (cluim::gadget-box-buttons box))
        (items (gadget-items box))
        (selection (gadget-selection box)))
    (check-equal "Button selection count" (length buttons) (length items))
    (loop for index from 0
          for button across buttons do
      (check-equal "Button selection" (gadget-value button)
                   (not (null (find index selection)))))))

(defun verify-gadget-box-pane-buttons (name box)
  (let ((buttons (cluim::gadget-box-buttons box))
        (items (gadget-items box)))
    (check-equal name (length buttons) (length items))))

(defun test-gadget-box-pane-buttons (class)
  (let ((box (make-collection-gadget class))
        (name (gadget-class-name class)))
    (verify-gadget-box-pane-buttons (concatenate 'string name " pane buttons") box)
    (setf (gadget-items box)
          '(("Four" 4) ("Five" 5) ("Six" 6) ("Seven" 7)))
    (verify-gadget-box-pane-buttons (concatenate 'string name " pane change buttons") box)))

(defun test-collection-gadget-value (gadget-class)
  (let ((class-name (gadget-class-name gadget-class)))
    (let ((pane (make-collection-gadget gadget-class :selection-mode :none))
          (name (concatenate 'string "single selection " class-name)))
      (check-value name pane nil)
      (test-single-selection-collection-gadget-values gadget-class :name name))

    (let ((name (concatenate 'string "multiple selection " class-name)))
      (let ((pane (make-collection-gadget gadget-class :selection-mode :multiple)))
        (check-value (concatenate 'string name " default") pane #()))
      (let ((pane (make-collection-gadget gadget-class
                                          :selection-mode :multiple
                                          :value (list :red :green))))
        (check-value (concatenate 'string name " initial") pane #(:red :green))
        (setf (gadget-value pane) (list :red :blue))
        (check-value (concatenate 'string name " new") pane #(:red :blue))
        (setf (gadget-selection pane) (list))
        (check-value (concatenate 'string name " after selection cleared") pane #())
        (setf (gadget-selection pane) (list 0 1))
        (check-value (concatenate 'string name " after selection changed")
                     pane #(:red :green))
        (setf (gadget-items pane) (reverse +default-collection-items+))
        (check-value (concatenate 'string name " after items reordered")
                     pane #(:red :green))
        (setf (gadget-items pane) (list (list "One" 1) (list "Two" 2) (list "Three" 3)))
        (check-value (concatenate 'string name " after items changed") pane #())))))

(defun test-single-selection-collection-gadget-values
    (gadget-class &key (name (gadget-class-name gadget-class)) (value :green))
  (let ((pane (make-collection-gadget gadget-class :selection-mode :single)))
    (check-value (concatenate 'string name " default") pane :red))
  (let ((pane (make-collection-gadget gadget-class
                                      :selection-mode :single
                                      :value value)))
    (check-value (concatenate 'string name " initial") pane value)
    (setf (gadget-value pane) :blue)
    (check-value (concatenate 'string name " new") pane :blue)
    (setf (gadget-items pane) (reverse +default-collection-items+))
    (check-value (concatenate 'string name " after items reordered") pane :blue)
    (setf (gadget-items pane) (list (list "One" 1) (list "Two" 2) (list "Three" 3)))
    (check-value (concatenate 'string name " after items changed") pane nil)))

(defun test-range-pane-values
    (class &key (default 10) (make-function #'make-instance))
  (let ((name (gadget-class-name class)))
    (let ((gadget (funcall make-function class :value-range '(10 100))))
      (check-value (concatenate 'string name " default") gadget default))
    (let ((gadget (funcall make-function class :value-range '(10 100) :value 20)))
      (check-value (concatenate 'string name " initial") gadget 20)
      (setf (gadget-value gadget) 120)
      (check-value (concatenate 'string name " maximized") gadget 100)
      (setf (gadget-value gadget) 0)
      (check-value (concatenate 'string name " minimized") gadget 10)
      (let ((new-range '(200 300)))
        (setf (gadget-value-range gadget) new-range)
        (check-equal (concatenate 'string name " new range")
                     (gadget-value-range gadget) new-range)
        (check-value (concatenate 'string name " after range change")
                     gadget 200)))))

(defun test-slug-gadget-values
    (class &key (default 10) (slug-size 20) (make-function #'make-instance))
  (let ((name (gadget-class-name class)))
    (let ((gadget (funcall make-function class
                           :slug-size slug-size :value-range '(10 100))))
      (check-value (concatenate 'string name " default") gadget default))
    (let ((gadget (funcall make-function class
                           :slug-size slug-size
                           :value-range '(10 100) :value 20)))
      (check-value (concatenate 'string name " initial") gadget 20)
      (setf (gadget-value gadget) 120)
      (check-value (concatenate 'string name " maximized") gadget (+ (- 100 slug-size) 1))
      (setf (gadget-value gadget) 0)
      (check-value (concatenate 'string name " minimized") gadget 10)
      (let ((new-range '(200 300)))
        (setf (gadget-value-range gadget) new-range)
        (check-equal (concatenate 'string name " new range")
                     (gadget-value-range gadget) new-range)
        (check-value (concatenate 'string name " after range change")
                     gadget 200)))))

(defun test-button-values (class)
  (let ((button (make-instance class))
        (name (gadget-class-name class)))
    (check-value (concatenate 'string name " default") button nil)
    (setf (gadget-value button) t)
    (check-value (concatenate 'string name " new") button t)
    (check-value (concatenate 'string name " initial") (make-instance class :value t) t)))

(defun test-button-keyboard (class)
  (let* ((changes 0)
         (activations 0)
         (button (make-instance
                  class
                  :value-changed-callback
                  (lambda (gadget)
                    (declare (ignore gadget))
                    (incf changes))
                  :activate-callback
                  (lambda (gadget)
                    (declare (ignore gadget))
                    (incf activations))))
         (name (gadget-class-name class)))
    (check-true (concatenate 'string name " keyboard event")
                (handle-event button (make-instance 'key-press-event
                                                    :key-name :space :modifier-state 0)))
    (ecase class
      (push-button
       (check-equal "push-button keyboard activation" activations 1)
       (check-equal "push-button keyboard value changes" changes 0))
      (radio-button
       (check-value "radio-button keyboard selection" button t)
       (check-equal "radio-button keyboard value changes" changes 1)
       (check-equal "radio-button keyboard activations" activations 0))
      (check-button
       (check-value "check-button keyboard selection" button t)
       (check-equal "check-button keyboard value changes" changes 1)
       (check-equal "check-button keyboard activations" activations 0)))))

(defun test-text-field-values (class)
  (let ((name (gadget-class-name class)))
    (let ((text-field (make-instance class)))
      (check-value (concatenate 'string name " default") text-field "")
      (setf (gadget-value text-field) "Hello")
      (check-value (concatenate 'string name " changed") text-field "Hello"))
    (check-value (concatenate 'string name " initial")
                 (make-instance class :value "Initial") "Initial")
    (let ((text-field (make-instance class :value 0 :value-type 'integer)))
      (check-equal (concatenate 'string name " integer initial value")
                   (gadget-value text-field) 0)
      (check-equal (concatenate 'string name " integer initial text")
                   (gadget-text text-field) "0")
      (setf (gadget-value text-field) 10)
      (check-equal (concatenate 'string name " changed value value")
                   (gadget-value text-field) 10)
      (check-equal (concatenate 'string name " changed value text")
                   (gadget-text text-field) "10")
      (setf (gadget-text text-field) "100")
      (check-equal (concatenate 'string name " changed text value")
                   (gadget-value text-field) 100)
      (check-equal (concatenate 'string name " changed text text")
                   (gadget-text text-field) "100"))))

(defun test-text-field-keyboard ()
  (let* ((changing 0)
         (changed 0)
         (activated 0)
         (field (make-instance
                 'text-field :value-type 'integer
                 :value-changing-callback
                 (lambda (gadget)
                   (declare (ignore gadget))
                   (incf changing))
                 :value-changed-callback
                 (lambda (gadget)
                   (declare (ignore gadget))
                   (incf changed))
                 :activate-callback
                 (lambda (gadget)
                   (declare (ignore gadget))
                   (incf activated)))))
    (handle-event field (make-instance 'key-press-event
                                       :key-name :1 :text "1" :modifier-state 0))
    (check-equal "typed integer text" (gadget-text field) "1")
    (check-equal "typed integer value" (gadget-value field) 1)
    (check-equal "typing value-changing callback" changing 1)
    (check-equal "typing does not commit" changed 0)
    (handle-event field (make-instance 'key-press-event
                                       :key-name :return :modifier-state 0))
    (check-equal "return commits typed value" changed 1)
    (check-equal "return activates text field" activated 1)))

(defun test-no-value-gadget-values (class)
  (let ((name (gadget-class-name class)))
    (check-value (concatenate 'string name " default") (make-instance class) nil)
    (check-value (concatenate 'string name " initial") (make-instance class :value 10) nil)))

(defun test-tree-control-children-generator (x)
  (if (< x 8)
      (vector (* x 2) (+ (* x 2) 1))
      (vector)))

(defun make-test-tree-control
    (&rest args &key (depth 2) &allow-other-keys)
  (apply #'make-instance 'tree-control
         :roots (list 1)
         :children-generator #'test-tree-control-children-generator
         :depth depth
         args))

(defun test-tree-control-values ()
  (let ((name (gadget-class-name 'tree-control)))
    (let ((pane-name (concatenate 'string "no selection " name))
          (pane (make-test-tree-control :selection-mode :none)))
      (check-value pane-name pane nil))

    (let ((pane-name (concatenate 'string "multiple selection " name)))
      (let ((pane (make-test-tree-control :selection-mode :multiple)))
        (check-value (concatenate 'string pane-name " default") pane #()))
      (let ((pane (make-test-tree-control :selection-mode :multiple :value (list 2 4))))
        (check-value (concatenate 'string name " initial") pane #(2 4))
        (setf (gadget-value pane) (list 3 5))
        (check-value (concatenate 'string name " new") pane #(3 5))
        (setf (gadget-selection pane) (list))
        (check-value (concatenate 'string name " after selection cleared") pane #())
        (setf (gadget-selection pane) (list 0 1))
        (check-value (concatenate 'string name " after selection changed")
                     pane #(1 2))))))

(defun make-test-table-control (&rest args &key &allow-other-keys)
  (apply #'make-instance 'table-control
         :headings (list "Identity" "+1" "+2")
         :generators (vector #'identity
                             (lambda (x) (+ 1 x))
                             (lambda (x) (+ 2 x)))
         args))

(defun test-table-control-values ()
  (let ((name (gadget-class-name 'table-control)))
    (let ((pane (make-test-table-control :items (loop for i from 0 to 10 collect i))))
      (check-value (concatenate 'string name " default") pane 0)
      (setf (gadget-value pane) 4)
      (check-value (concatenate 'string name " new") pane 4))
    (let ((pane (make-test-table-control :items (loop for i from 0 to 10 collect i) :value 5)))
      (check-value (concatenate 'string name " initial") pane 5))))


;/ Gadget labels

(defun test-gadget-label (class &rest args)
  (let ((name (gadget-class-name class)))
    (let ((pane (apply #'make-instance class args)))
      (check-equal (concatenate 'string name " default label")
                   (gadget-label pane) ""))
    (let ((pane (apply #'make-instance class :label "Hello" args)))
      (check-equal (concatenate 'string name " initial label")
                   (gadget-label pane) "Hello")
      (setf (gadget-label pane) "New label")
      (check-equal (concatenate 'string name " new label")
                   (gadget-label pane) "New label"))))


;/ Gadget text testing

(defun test-text-gadget-text (class)
  (let ((name (gadget-class-name class)))
    (let ((text-field (make-instance class)))
      (check-equal (concatenate 'string name " default text") (gadget-text text-field) "")
      (setf (gadget-text text-field) "Hello")
      (check-equal (concatenate 'string name " changed text") (gadget-text text-field) "Hello"))
    (check-equal (concatenate 'string name " specified text")
                 (gadget-text (make-instance class :text "Initial")) "Initial")))


;/ border-pane tests

(defun expected-named-border-size
    (pane name &key width height (thickness (border-thickness pane)) &allow-other-keys)
  (let ((child (sheet-child pane))
        (double-thickness (* thickness 2)))
    (if child
        (+ (funcall (expected-size-function name) child
                    :width (and width (- width double-thickness))
                    :height (and height (- height double-thickness)))
           double-thickness)
        (expected-default-size name :width width :height height))))

(defun expected-border-space-allocation
    (pane &key (thickness 1) width height &allow-other-keys)
  (if (sheet-child pane)
      (vector (vector thickness thickness
                      (- width (* thickness 2))
                      (- height (* thickness 2))))
      #()))

(defmethod expected-named-size
    ((pane border) name &rest args &key width height)
  (declare (ignore width height))
  (apply #'expected-named-border-size pane name args))

(defmethod expected-space-allocation
    ((pane border) &rest args &key)
  (apply #'expected-border-space-allocation pane args))

(defmethod expected-named-size
    ((pane spacing) name &rest args &key width height)
  (declare (ignore width height))
  (apply #'expected-named-border-size pane name args))

(defmethod expected-space-allocation
    ((pane spacing) &rest args &key)
  (apply #'expected-border-space-allocation pane args))

(defun test-border-pane
    (class name child &rest args &key (thickness 1) &allow-other-keys)
  (let ((border-pane (make-instance class :child child :thickness thickness))
        (name (concatenate 'string name " " (gadget-class-name class))))
    (apply #'check-layout-pane-layout
           border-pane name
           :thickness thickness
           args)))

(defun test-border-pane-layout (class)
  (test-border-pane class "empty" nil :thickness 0)
  (test-border-pane class "thickness 0" (make-instance 'test-push-button-pane)
                    :thickness 0)
  (test-border-pane class "thickness 10" (make-instance 'test-push-button-pane)
                    :thickness 10)
  (test-border-pane class "non-fixed thickness 10"
                    (make-instance 'test-list-box)
                    :thickness 10)
  (test-border-pane class "nested"
                    (make-instance 'border
                                   :child (make-instance 'test-push-button-pane)))
  (test-border-pane class "non-fixed nested"
                    (make-instance 'border
                                   :child (make-instance 'test-list-box))))


;/ Define gadgets test suite

(defun duim-gadgets-suite ()
  (test-<gadget>)
  (test-<action-gadget>)
  (test-<value-gadget>)
  (test-<value-range-gadget>)
  (test-<collection-gadget>)
  (test-<text-gadget>)
  (test-<label>)
  (test-<slider>)
  (test-<text-field>)
  (test-<password-field>)
  (test-text-gadget-state)
  (test-<combo-box>)
  (test-button-boxes)
  (test-single-selection-collection-gadget-values 'option-box)
  (test-single-selection-collection-gadget-values 'spin-box)
  (test-no-value-gadget-values 'tool-bar)
  (test-<button>)
  (test-<check-button>)
  (test-<list-box>)
  (test-<push-button>)
  (test-<radio-button>)
  (test-<scroll-bar>)
  (test-<border>)
  (test-<group-box>)
  (test-<separator>)
  (test-<spacing>)
  (test-<tab-control>)
  (test-<page>)
  (test-<tab-control-page>)
  (test-<list-control>)
  (test-<list-item>)
  (test-<tree-control>)
  (test-<tree-node>)
  (test-<table-control>)
  (test-<table-item>)
  (test-<progress-bar>)
  (parents-test)
  t)

(defun run-gadget-tests ()
  (duim-gadgets-suite)
  t)
