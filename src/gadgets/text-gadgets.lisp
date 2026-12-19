;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Text editing gadgets
(in-package #:cluim)

(export '(text-gadget text-field password-field gadget-text gadget-text-buffer gadget-text-parser
          gadget-value-printer note-gadget-text-changed text-field-maximum-size
          text-field-modified-p text-field-size text-field-text text-caret-position
          text-selection simple-text-range active-text-range text-range text-range-start
          text-range-end text-range-object character-position position-character selected-text))

;;; A text edit changes the buffer immediately; Return or focus loss commits it.

(defclass text-gadget (value-gadget)
  ((value-type :initarg :value-type :initform 'string :reader gadget-value-type)
   (parser :initarg :parser :initform nil :reader text-parser)
   (printer :initarg :printer :initform nil :reader value-printer)))

(defgeneric gadget-text-parser (type text))
(defgeneric gadget-value-printer (type value))
(defgeneric selected-text (gadget))

(defmethod gadget-text-parser ((type symbol) text)
  (case type
    ((string t) text)
    (integer (handler-case
                 (multiple-value-bind (value position) (parse-integer text :junk-allowed t)
                   (and (= position (length text)) value))
               (error () nil)))
    (symbol (and (plusp (length text)) (intern text *package*)))
    ((real float)
     (handler-case
         (let ((*read-eval* nil))
           (multiple-value-bind (value position) (read-from-string text)
             (and (= position (length text)) (realp value) value)))
       (error () nil)))
    (otherwise (error "Unsupported text value type ~S." type))))

(defmethod gadget-text-parser ((type class) text)
  (gadget-text-parser (class-name type) text))

(defmethod gadget-value-printer ((type symbol) value)
  (case type
    ((string t) (or value ""))
    (integer (if value (princ-to-string value) ""))
    (symbol (if value (symbol-name value) ""))
    ((real float) (if value (princ-to-string value) ""))
    (otherwise (error "Unsupported text value type ~S." type))))

(defmethod gadget-value-printer ((type class) value)
  (gadget-value-printer (class-name type) value))

(defgeneric note-gadget-text-changed (gadget))
(defmethod note-gadget-text-changed ((gadget text-gadget)) nil)

(defmethod do-gadget-value-setter ((gadget text-gadget) value)
  (let ((text (if (value-printer gadget)
                  (funcall (value-printer gadget) value)
                  (gadget-value-printer (gadget-value-type gadget) value))))
    (setf (gadget-text gadget) text)))

;/ Text gadget state

(defclass text-gadget-state (gadget-state)
  ((text :initarg :text :reader text-gadget-state-text)))

(defmethod gadget-state ((gadget text-gadget))
  (make-instance 'text-gadget-state :text (copy-seq (gadget-text gadget))))

(defmethod gadget-state-setter ((state text-gadget-state) (gadget text-gadget))
  (setf (gadget-text gadget) (copy-seq (text-gadget-state-text state)))
  state)

(defclass text-range () ())
(defclass simple-text-range (text-range)
  ((start :initarg :start :accessor text-range-start)
   (end :initarg :end :accessor text-range-end)))
(defclass active-text-range (simple-text-range)
  ((object :initarg :object :initform nil :accessor text-range-object)))

(defmethod make-instance ((class (eql (find-class 'text-range))) &rest initargs)
  (apply #'make-instance 'simple-text-range initargs))

(defmethod selected-text ((sheet sheet)) nil)
(defmethod (setf selected-text) (text (sheet sheet)) text)

(defclass text-field (text-gadget portable-gadget)
  ((text :initform "" :reader gadget-text)
   (committed-text :initform "")
   (caret :initform 0)
   (anchor :initform 0)
   (first-visible :initform 0)
   (text-edges :initform nil)
   (maximum-size :initarg :maximum-size :initform nil :reader text-field-maximum-size))
  (:default-initargs :width 180))

(defclass password-field (text-field) ())

(defgeneric displayed-field-text (field))
(defmethod displayed-field-text ((field text-field))
  (gadget-text field))
(defmethod displayed-field-text ((field password-field))
  (make-string (text-field-size field) :initial-element #\*))

(defmethod initialize-instance :after ((field text-field) &key (text "") (value nil value-p))
  (if value-p
      (do-gadget-value-setter field value)
      (setf (gadget-text field) text)))

(defun bounded-field-text (field text)
  (check-type text string)
  (let ((limit (text-field-maximum-size field)))
    (when limit (check-type limit (integer 0 *)))
    (subseq text 0 (min (or limit (length text)) (length text)))))

(defmethod (setf gadget-text) (text (field text-field))
  (with-slots ((buffer text) committed-text caret anchor first-visible) field
    (setf buffer (bounded-field-text field text)
          committed-text (copy-seq buffer)
          caret (length buffer) anchor caret first-visible 0))
  (repaint field)
  text)

(defmethod gadget-value ((field text-field))
  (if (text-parser field)
      (funcall (text-parser field) (gadget-text field))
      (gadget-text-parser (gadget-value-type field) (gadget-text field))))
(defmethod (setf gadget-value) (value (field text-field))
  (do-gadget-value-setter field value))
(defmethod gadget-text-buffer ((field text-field)) (gadget-text field))
(defmethod (setf gadget-text-buffer) (text (field text-field)) (setf (gadget-text field) text))
(defmethod text-field-modified-p ((field text-field))
  (with-slots (text committed-text) field (not (string= text committed-text))))
(defmethod (setf text-field-modified-p) (modified (field text-field))
  (with-slots (text committed-text) field
    (setf committed-text (if modified (make-string (length text) :initial-element #\Null)
                             (copy-seq text))))
  modified)
(defmethod text-field-size ((field text-field)) (length (gadget-text field)))

(defun text-selection-bounds (field)
  (with-slots (caret anchor) field
    (values (min caret anchor) (max caret anchor))))

(defmethod selected-text ((field text-field))
  (multiple-value-bind (start end) (text-selection-bounds field)
    (subseq (gadget-text field) start end)))

(defmethod (setf selected-text) (text (field text-field))
  (multiple-value-bind (start end) (text-selection-bounds field)
    (replace-field-text field start end (or text "")))
  text)

(defmethod text-selection ((field text-field))
  (multiple-value-bind (start end) (text-selection-bounds field)
    (unless (= start end)
      (make-instance 'simple-text-range :start start :end end))))

(defmethod (setf text-selection) (range (field text-field))
  (with-slots (caret anchor) field
    (cond ((null range) (setf anchor caret))
          ((eq range t) (setf anchor 0 caret (length (gadget-text field))))
          (t
           (check-type range simple-text-range)
           (let* ((start (max 0 (min (length (gadget-text field)) (text-range-start range))))
                  (end (max 0 (min (length (gadget-text field)) (text-range-end range)))))
             (setf anchor start caret end))))
    (repaint field))
  range)

(defmethod text-field-text ((field text-field) (range simple-text-range))
  (let* ((text (gadget-text field))
         (start (max 0 (min (length text) (text-range-start range))))
         (end (max start (min (length text) (text-range-end range)))))
    (subseq text start end)))

(defmethod text-caret-position ((field text-field)) (slot-value field 'caret))
(defmethod (setf text-caret-position) (position (field text-field))
  (let ((position (max 0 (min (length (gadget-text field)) (or position 0)))))
    (setf (slot-value field 'caret) position (slot-value field 'anchor) position)
    (repaint field)
    position))

(defmethod character-position ((field text-field) x y)
  (declare (ignore y))
  (field-pointer-index field x))
(defmethod position-character ((field text-field) index)
  (let ((start (slot-value field 'first-visible)))
    (values (+ 6 (field-text-width nil (displayed-field-text field) start index)) 0)))

(defun replace-field-text (field start end insertion)
  (with-slots (text caret anchor) field
    (let* ((limit (text-field-maximum-size field))
           (count (if limit (min (length insertion) (max 0 (- limit (- (length text) (- end start)))))
                      (length insertion)))
           (new (concatenate 'string (subseq text 0 start) (subseq insertion 0 count) (subseq text end)))
           (changed (not (string= new text))))
      (setf text new caret (+ start count) anchor caret)
      (repaint field)
      (when changed (notify-gadget-value-changing field)))))

(defun commit-field (field)
  (with-slots (text committed-text) field
    (unless (string= text committed-text)
      (setf committed-text (copy-seq text))
      (notify-gadget-value-changed field))))

(defmethod handle-event ((field text-field) (event input-focus-out-event))
  (commit-field field)
  (call-next-method))

(defun field-text-width (medium text start end)
  (if medium (text-size medium text :start start :end end) (* 8 (- end start))))

(defun field-pointer-index (field x)
  ;; Canvas media are available only inside painting. Cache the character
  ;; edges used for hit testing; use a fixed-width fallback before first paint.
  (let* ((text (displayed-field-text field))
         (start (slot-value field 'first-visible))
         (edges (slot-value field 'text-edges)))
    (if (and edges (string= text (first edges)) (= start (second edges)))
        (+ start (position-if (lambda (edge) (< x edge)) (third edges)))
        (min (length text) (+ start (max 0 (round (- x 6) 8)))))))

(defmethod handle-event ((field text-field) (event button-press-event))
  (when (and (gadget-enabled-p field) (gadget-left-click-p event) (gadget-hit-p field event))
    (focus-gadget field)
    (with-slots (caret anchor) field
      (setf caret (field-pointer-index field (event-x event)))
      (unless (logtest +shift-key+ (event-modifier-state event)) (setf anchor caret)))
    (when (sheet-frame field) (capture-pointer field))
    (repaint field)
    t))

(defmethod handle-event ((field text-field) (event pointer-drag-event))
  (when (and (sheet-frame field) (eq field (pointer-capture (sheet-frame field))))
    (setf (slot-value field 'caret) (field-pointer-index field (event-x event)))
    (repaint field)
    t))

(defmethod handle-event ((field text-field) (event button-release-event))
  (when (and (sheet-frame field) (eq field (pointer-capture (sheet-frame field))) (gadget-left-click-p event))
    (release-pointer field)
    t))

(defun field-input-text (text)
  (remove-if (lambda (ch) (or (< (char-code ch) 32) (= (char-code ch) 127))) text))

(defmethod handle-event ((field text-field) (event key-press-event))
  (when (gadget-enabled-p field)
    (with-slots (text caret anchor committed-text) field
      (let* ((key (event-key-name event)) (state (event-modifier-state event))
             (extend (logtest +shift-key+ state)) (control (logtest +control-key+ state)))
        (multiple-value-bind (start end) (text-selection-bounds field)
          (cond
            ((member key '(:tab :iso-left-tab)) nil)
            ((and control (member key '(:a :c :x :v)))
             (case key
               (:a (setf caret (length text) anchor 0) (repaint field))
               ((:c :x) (unless (or (= start end) (typep field 'password-field))
                          (with-clipboard (clipboard field)
                            (when clipboard
                              (add-clipboard-data-as 'string clipboard (selected-text field))
                              (when (eq key :x) (replace-field-text field start end ""))))))
               (:v (with-clipboard (clipboard field)
                     (when (and clipboard (clipboard-data-available-p 'string clipboard))
                       (let ((input (field-input-text (get-clipboard-data-as 'string clipboard))))
                         (when (plusp (length input)) (replace-field-text field start end input)))))))
             t)
            ((logtest (logior +control-key+ +alt-key+ +super-key+) state) nil)
            ((member key '(:return :kp-enter)) (commit-field field) (activate-gadget field) t)
            ((eq key :escape) (setf (gadget-text field) committed-text) t)
            ((member key '(:left :right :home :end))
             (setf caret (case key (:left (if (or extend (= start end)) (max 0 (1- caret)) start))
                                  (:right (if (or extend (= start end)) (min (length text) (1+ caret)) end))
                                  (:home 0) (:end (length text))))
             (unless extend (setf anchor caret))
             (repaint field) t)
            ((member key '(:backspace :back-space :delete))
             (when (= start end)
               (if (eq key :delete) (setf end (min (length text) (1+ end)))
                   (setf start (max 0 (1- start)))))
             (replace-field-text field start end "") t)
            (t (let* ((character (event-character event))
                      (input (field-input-text (or (event-text event) (and character (string character)) ""))))
                 (when (plusp (length input)) (replace-field-text field start end input) t)))))))))

(defmethod paint-sheet ((field text-field) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (width height) (paint-gadget-face field medium #xffffff)
    (when (and (> width 12) (> height 4))
      (with-slots (caret first-visible) field
        (let ((text (displayed-field-text field))
              (baseline (+ (floor height 2) 4))
              (available (- width 12)))
          (setf first-visible (min first-visible caret))
          (loop while (and (< first-visible caret)
                           (> (field-text-width medium text first-visible caret) available))
                do (incf first-visible))
          (flet ((x-of (index) (+ 6 (field-text-width medium text first-visible index))))
            (let* ((end (loop for i from first-visible below (length text)
                              when (> (x-of (1+ i)) width) return (1+ i)
                              finally (return (length text))))
                   (edges (loop for i from first-visible below end
                                collect (/ (+ (x-of i) (x-of (1+ i))) 2))))
              (setf (slot-value field 'text-edges)
                                  (list (copy-seq text) first-visible (append edges (list most-positive-fixnum))))
              (multiple-value-bind (start stop) (text-selection-bounds field)
                (when (and (gadget-focused-p field) (/= start stop) (> stop first-visible))
                  (draw-rectangle medium (min (- width 5) (x-of (max start first-visible))) 3
                                  (min (- width 5) (x-of stop)) (- height 3)
                                  :filled t :color #xbbd6fc)))
              (with-drawing-options (medium :clipping-region (make-bounding-box 5 2 (- width 4) (- height 2)))
                (draw-text medium (subseq text first-visible end) 6 baseline :color (gadget-ink field))
                (when (gadget-focused-p field)
                  (draw-line medium (x-of caret) 4 (x-of caret) (- height 4) :color #x18212e))))))))))
