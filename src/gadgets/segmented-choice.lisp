(in-package #:cluim)

(export '(segmented-choice +gadget-mixed-value+ +gadget-no-selection+
          segmented-choice-icon-key segmented-choice-documentation-key
          segmented-choice-item-enabled-p))

(defconstant +gadget-mixed-value+ '%mixed-gadget-value
  "A display value indicating that the objects being edited disagree.")
(defconstant +gadget-no-selection+ '%no-gadget-selection
  "A display value indicating that no item is selected.")

(defun no-choice-property (item)
  (declare (ignore item))
  nil)

(defun segmented-choice-default-label (item)
  (if (typep item 'image) item (collection-gadget-default-label-key item)))

(defclass segmented-choice (radio-box-pane)
  ((mixed-p :initform nil :accessor segmented-choice-mixed-p)
   (mixed-label :initform (make-instance 'label :label "Mixed" :width 54 :height 24 :withdrawn-p t)
                :reader segmented-choice-mixed-label)
   (icon-key :initarg :icon-key :initform #'no-choice-property
             :accessor segmented-choice-icon-key)
   (documentation-key :initarg :documentation-key :initform #'no-choice-property
                      :accessor segmented-choice-documentation-key))
  (:default-initargs :appearance :compact :button-style :push-button :spacing 0
                     :value +gadget-no-selection+ :label-key #'segmented-choice-default-label))

(defmethod class-for-make-pane ((manager frame-manager) (class (eql 'segmented-choice))
                               &rest options &key &allow-other-keys)
  (declare (ignore options))
  (values 'segmented-choice nil))

(defun validate-choice-items (choice items)
  (let ((values nil))
    (map nil (lambda (item)
               (let ((value (gadget-item-value choice item)))
                 (when (or (member value (list +gadget-no-selection+ +gadget-mixed-value+))
                           (member value values :test (gadget-test choice)))
                   (error "Invalid or duplicate segmented choice value ~S." value))
                 (push value values)))
         items)))

(defmethod initialize-instance :around ((choice segmented-choice) &rest options
                                        &key (value +gadget-no-selection+))
  (declare (ignore options))
  (call-next-method)
  (check-type (gadget-orientation choice) (member :horizontal :vertical))
  (validate-choice-items choice (gadget-items choice))
  (add-child (gadget-box-buttons-parent choice) (segmented-choice-mixed-label choice))
  (setf (gadget-value choice) value)
  choice)

(defmethod make-button-for-gadget-box ((choice segmented-choice) item button-class)
  (declare (ignore button-class))
  (let ((button (call-next-method)))
    (setf (gadget-enabled-p button) t
          (button-icon button) (funcall (segmented-choice-icon-key choice) item)
          (gadget-documentation button) (or (funcall (segmented-choice-documentation-key choice) item)
                                            (gadget-documentation choice)))
    button))

(defmethod gadget-selection-for-value ((choice segmented-choice) value)
  (if (member value (list +gadget-mixed-value+ +gadget-no-selection+))
      #()
      (let ((index (gadget-value-index choice value)))
        (unless index (error "No segmented choice item has value ~S." value))
        (vector index))))

(defun compact-radio-box-p (box)
  (and (typep box 'radio-box-pane) (push-button-like-p box)
       (eq (gadget-appearance box) :compact)))

(defmethod button-segment-position ((button radio-button))
  (let ((choice (button-gadget-box button)))
    (when (compact-radio-box-p choice)
      (let* ((buttons (gadget-box-buttons choice))
             (index (position button buttons)))
        (when index
          (values (gadget-orientation choice) (zerop index)
                  (= index (1- (length buttons)))))))))

(defmethod gadget-value ((choice segmented-choice))
  (cond ((plusp (length (gadget-selection choice))) (call-next-method))
        ((segmented-choice-mixed-p choice) +gadget-mixed-value+)
        (t +gadget-no-selection+)))

(defun present-mixed-choice (choice mixed)
  (unless (eq mixed (segmented-choice-mixed-p choice))
    (setf (segmented-choice-mixed-p choice) mixed
          (sheet-withdrawn-p (segmented-choice-mixed-label choice)) (not mixed))
    (invalidate-space-requirements choice)))

(defmethod gadget-selection-setter :around (selection (choice segmented-choice) &key do-callback-p)
  (when (> (length selection) 1)
    (error "A segmented choice accepts at most one selected item."))
  (let ((old (gadget-value choice)))
    (prog1 (call-next-method selection choice :do-callback-p nil)
      (when (plusp (length selection)) (present-mixed-choice choice nil))
      (when (and do-callback-p
                 (not (eql old (gadget-value choice)))
                 (plusp (length selection)))
        (notify-gadget-value-changed choice)))))

(defmethod gadget-value-setter (value (choice segmented-choice) &key do-callback-p)
  (let* ((selection (gadget-selection-for-value choice value))
         (changed (not (equalp selection (gadget-selection choice)))))
    (gadget-selection-setter selection choice)
    (present-mixed-choice choice (eq value +gadget-mixed-value+))
    (when (and changed do-callback-p (plusp (length selection)))
      (notify-gadget-value-changed choice))
    value))

(defmethod gadget-items-setter :around (items (choice segmented-choice))
  (let* ((new (coerce items 'vector))
         (old (gadget-value choice))
         (frame (sheet-frame choice))
         (focus (and frame (frame-input-focus frame)))
         (focus-index (position focus (gadget-box-buttons choice)))
         (focus-value (and focus-index (gadget-item-value choice (elt (gadget-items choice) focus-index))))
         (disabled (loop for item across (gadget-items choice)
                         for button across (gadget-box-buttons choice)
                         unless (gadget-enabled-p button) collect (gadget-item-value choice item))))
    (validate-choice-items choice new)
    (unless (and (= (length new) (length (gadget-items choice)))
                 (every #'eql new (gadget-items choice)))
      (setf (gadget-value choice) +gadget-no-selection+
            (%collection-items choice) (copy-seq new))
      (note-gadget-items-changed choice)
      (dolist (value disabled)
        (let ((index (gadget-value-index choice value)))
          (when index (setf (gadget-enabled-p (aref (gadget-box-buttons choice) index)) nil))))
      (setf (gadget-value choice)
            (if (or (eq old +gadget-mixed-value+)
                    (and (not (eq old +gadget-no-selection+)) (gadget-value-index choice old)))
                old +gadget-no-selection+))
      (when focus-index
        (let ((index (gadget-value-index choice focus-value)))
          (when index (focus-gadget (aref (gadget-box-buttons choice) index))))))
    items))

(defun segmented-choice-item-enabled-p (choice value)
  "Return the local enabled state of the item identified by VALUE."
  (let ((index (gadget-value-index choice value)))
    (unless index (error "No segmented choice item has value ~S." value))
    (gadget-enabled-p (aref (gadget-box-buttons choice) index))))

(defun (setf segmented-choice-item-enabled-p) (enabled choice value)
  "Enable or disable the item identified by VALUE without changing selection."
  (let ((index (gadget-value-index choice value)))
    (unless index (error "No segmented choice item has value ~S." value))
    (setf (gadget-enabled-p (aref (gadget-box-buttons choice) index)) enabled)))

(defmethod note-gadget-items-changed :after ((choice segmented-choice))
  (add-child (gadget-box-buttons-parent choice) (segmented-choice-mixed-label choice))
  (invalidate-space-requirements choice))

(defun refresh-segmented-properties (choice)
  (map nil (lambda (item button)
             (setf (gadget-label button) (gadget-item-label choice item)
                   (button-icon button) (funcall (segmented-choice-icon-key choice) item)
                   (gadget-documentation button) (or (funcall (segmented-choice-documentation-key choice) item)
                                                     (gadget-documentation choice))))
       (gadget-items choice) (gadget-box-buttons choice)))

(defmethod (setf segmented-choice-icon-key) :after (function (choice segmented-choice))
  (declare (ignore function))
  (refresh-segmented-properties choice))

(defmethod (setf segmented-choice-documentation-key) :after (function (choice segmented-choice))
  (declare (ignore function))
  (refresh-segmented-properties choice))

(defmethod (setf gadget-label-key) :after (function (choice segmented-choice))
  (declare (ignore function))
  (when (plusp (length (gadget-box-buttons choice)))
    (refresh-segmented-properties choice)))

(defun enabled-choice-buttons (choice)
  (when (gadget-effectively-enabled-p choice)
    (remove-if-not (lambda (button) (and (gadget-enabled-p button)
                                        (not (sheet-withdrawn-p button))))
                   (coerce (gadget-box-buttons choice) 'list))))

(defmethod focus-targets ((choice radio-box-pane))
  (if (or (typep choice 'segmented-choice) (compact-radio-box-p choice))
      (when (displayed-focus-sheet-p choice)
        (let* ((buttons (remove-if-not #'displayed-focus-sheet-p (enabled-choice-buttons choice)))
               (target (or (find-if #'gadget-value buttons) (first buttons))))
          (when target (list target))))
      (call-next-method)))

(defmethod focus-traversal-anchor ((button radio-button))
  (let ((box (button-gadget-box button)))
    (if (or (typep box 'segmented-choice) (compact-radio-box-p box))
        (first (focus-targets box))
        button)))

(defmethod update-button-enabled-states ((choice segmented-choice) enabled-p)
  (unless enabled-p
    (loop for button across (gadget-box-buttons choice)
          do (cancel-gadget-interaction button)
             (when (gadget-focused-p button)
               (setf (frame-input-focus (sheet-frame button)) nil)))))

(defmethod handle-button-gadget-click :around ((button radio-button) &key double-click-p)
  (declare (ignore double-click-p))
  (let ((choice (button-gadget-box button)))
    (unless (and (or (typep choice 'segmented-choice) (compact-radio-box-p choice))
                 (or (not (gadget-enabled-p choice)) (gadget-read-only-p choice)))
      (call-next-method))))

(defmethod handle-event ((button radio-button) (event key-press-event))
  (let* ((choice (button-gadget-box button))
         (key (event-key-name event))
         (group-p (or (typep choice 'segmented-choice) (compact-radio-box-p choice)))
         (horizontal (and group-p
                          (eq (gadget-orientation choice) :horizontal)))
         (previous (if horizontal :left :up))
         (next (if horizontal :right :down)))
    (if (and group-p (not (gadget-read-only-p choice))
             (zerop (event-modifier-state event))
             (member key (list previous next :home :end)))
        (let* ((buttons (enabled-choice-buttons choice))
               (position (position button buttons))
               (count (length buttons)))
          (when (plusp count)
            (let ((target (cond ((eq key :home) (first buttons))
                                ((eq key :end) (car (last buttons)))
                                ((eql key previous) (nth (mod (1- (or position 0)) count) buttons))
                                (t (nth (mod (1+ (or position -1)) count) buttons)))))
              (focus-gadget target)
              (handle-button-gadget-click target)
              t)))
        (call-next-method))))
