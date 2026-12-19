;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Presentation sheets

(export '(presentation-event-handler presentation-sheet presentation-pane
          presentation-sheet-translators presentation-highlighted-record
          presentation-interaction-state presentation-documentation
          presentation-pointer-documentation cancel-presentation-menu
          presentation-menu-state presentation-menu-choice-function))

(defclass presentation-event-handler (event-handler) ()
  (:documentation "Portable pointer-to-presentation event protocol."))

(defclass presentation-sheet (presentation-event-handler abstract-sheet)
  ((translators :initarg :translators :initform nil
                :accessor presentation-sheet-translators)
   (highlighted-record :initform nil :accessor presentation-highlighted-record)
   (highlighted-translator :initform nil :accessor %highlighted-translator)
   (documentation :initform nil :reader presentation-documentation)
   (menu-choice-function :initarg :menu-choice-function :initform nil
                         :accessor presentation-menu-choice-function)
   (menu-state :initform nil :accessor presentation-menu-state)
   (interaction-state :initform nil :accessor presentation-interaction-state)
   (selection-transform :initarg :selection-transform :initform +identity-transform+
                        :reader presentation-selection-transform)
   (selection-clip :initarg :selection-clip :initform nil
                   :reader presentation-selection-clip))
  (:documentation "Mixin implementing selection on the public recording protocol."))

(defclass presentation-pane (presentation-sheet recording-pane) ()
  (:default-initargs :width 420 :height 220)
  (:documentation "A recording/drawing pane with portable presentation input.
Native backends only deliver their existing pointer and keyboard events."))

(defgeneric presentation-pointer-documentation (sheet documentation)
  (:documentation "Display DOCUMENTATION without requiring a native backend."))
(defmethod presentation-pointer-documentation
    ((sheet presentation-sheet) documentation)
  (setf (slot-value sheet 'documentation) documentation)
  (let* ((frame (sheet-frame sheet))
         (target (and frame (typep frame 'simple-frame)
                      (frame-pointer-documentation frame))))
    (when (typep target 'label)
      (setf (gadget-label target) (or documentation ""))))
  documentation)

(defun clear-presentation-highlight (sheet)
  (let ((record (presentation-highlighted-record sheet)))
    (when record
      (highlight-presentation record sheet :unhighlight)
      (setf (presentation-highlighted-record sheet) nil
            (%highlighted-translator sheet) nil))))

(defun highlight-presentation-candidate (sheet record translator)
  (unless (eq record (presentation-highlighted-record sheet))
    (clear-presentation-highlight sheet)
    (when record
      (highlight-presentation record sheet :highlight)
      (setf (presentation-highlighted-record sheet) record)))
  (setf (%highlighted-translator sheet) translator)
  (presentation-pointer-documentation
   sheet
   (when record
     (or (and translator (presentation-translator-documentation translator))
         (describe-presentation-type (presentation-type record) sheet))))
  record)

(defstruct (active-presentation-menu
            (:constructor make-active-presentation-menu
                (entries presentation frame context x y)))
  entries presentation frame context x y)

(defgeneric presentation-menu-choice (sheet entries &key presentation frame x y label))

(defmethod presentation-menu-choice
    ((sheet presentation-pane) entries &key presentation frame x y label)
  (declare (ignore label))
  (if (null entries)
      nil
      (progn
        (setf (presentation-menu-state sheet)
              (make-active-presentation-menu entries presentation frame
                                             *input-context* x y))
        (repaint sheet)
        :pending)))

(defun cancel-presentation-menu (sheet)
  "Cancel any pending menu and return true if one was active."
  (let ((active (presentation-menu-state sheet)))
    (when active
      (setf (presentation-menu-state sheet) nil)
      (presentation-pointer-documentation sheet nil)
      (repaint sheet)
      t)))

(defmethod do-note-sheet-detached :before ((sheet presentation-sheet))
  ;; Do not draw during teardown; media and mirrors may already be gone.
  (setf (presentation-highlighted-record sheet) nil
        (%highlighted-translator sheet) nil
        (presentation-menu-state sheet) nil
        (slot-value sheet 'documentation) nil
        (presentation-interaction-state sheet) nil))

(defun presentation-input-options (sheet)
  (let ((state (presentation-interaction-state sheet)))
    (values (sheet-frame sheet)
            (getf state :translators (presentation-sheet-translators sheet))
            (getf state :transform (presentation-selection-transform sheet))
            (getf state :clip (presentation-selection-clip sheet)))))

(defstruct (presentation-candidate
            (:constructor make-presentation-candidate (record translator context)))
  record translator context)

(defstruct (presentation-menu-entry
            (:constructor make-presentation-menu-entry
                (translator presentation context-type label documentation)))
  translator presentation context-type label documentation)

(defmacro with-presentation-event-context (&body body)
  `(if *input-context*
       (progn ,@body)
       (with-input-context (t :override t) ,@body)))

(defmethod handle-event ((sheet presentation-sheet) (event pointer-motion-event))
  (multiple-value-bind (frame translators transform clip) (presentation-input-options sheet)
    (if (presentation-menu-state sheet)
        t
        (with-presentation-event-context
          (let* ((candidates
                   (applicable-presentation-candidates
                    sheet (event-x event) (event-y event)
                    :translators translators :transform transform :clip clip :frame frame :sheet sheet
                    :event nil))
                 ;; The right-button menu action is not a motion preference.
                 (candidate
                   (find-if-not
                    (lambda (candidate)
                      (let ((translator (presentation-candidate-translator candidate)))
                        (and translator
                             (eq (presentation-translator-name translator)
                                 'presentation-menu-action))))
                    candidates)))
            (if candidate
                (highlight-presentation-candidate
                 sheet (presentation-candidate-record candidate)
                 (presentation-candidate-translator candidate))
                (progn
                  (clear-presentation-highlight sheet)
                  (presentation-pointer-documentation sheet nil)))
            t)))))

(defmethod handle-event ((sheet presentation-sheet) (event pointer-exit-event))
  (clear-presentation-highlight sheet)
  (presentation-pointer-documentation sheet nil)
  t)

(defun note-presentation-selection (sheet value type record &optional results)
  (let* ((state (presentation-interaction-state sheet))
         (generation (1+ (getf state :generation 0))))
    (setf (presentation-interaction-state sheet)
          (list* :value value :type type :record record :results results
                 :generation generation state))
    value))

(defun activate-presentation-candidate (sheet candidate event)
  (let* ((record (presentation-candidate-record candidate))
         (translator (presentation-candidate-translator candidate))
         (context (presentation-candidate-context candidate))
         (frame (sheet-frame sheet))
         (accepting (getf (presentation-interaction-state sheet) :accepting)))
    (if (and translator
             (eq (presentation-translator-name translator) 'presentation-menu-action))
        (progn
          (invoke-presentation-translator translator record (input-context-type context)
                                          :frame frame :sheet sheet :event event
                                          :x (event-x event) :y (event-y event))
          t)
        (multiple-value-bind (value type)
            (if translator
                (apply-presentation-translator
                 translator record (input-context-type context)
                 :frame frame :sheet sheet :event event
                 :x (event-x event) :y (event-y event))
                (identity-translator record))
          (when (input-context-tag context)
            (funcall (input-context-tag context) value type))
          (cond ((and translator (typep translator 'command-translator) (not accepting))
                 (let ((results (multiple-value-list
                                 (execute-presentation-command
                                  value :frame frame :sheet sheet :event event :record record))))
                   (note-presentation-selection sheet value type record results)))
                (t (note-presentation-selection sheet value type record)))
          t))))

(defun presentation-menu-width (menu)
  (+ 10 (* 8 (loop for entry in (active-presentation-menu-entries menu)
                   maximize (length (presentation-menu-entry-label entry))))))

(defun menu-entry-position (menu index)
  (let ((x (or (active-presentation-menu-x menu) 0))
        (y (or (active-presentation-menu-y menu) 0)))
    (values x (+ y (* 20 index))
            (+ x (presentation-menu-width menu)) (+ y (* 20 (1+ index))))))

(defun menu-entry-at (menu x y)
  (loop for entry in (active-presentation-menu-entries menu)
        for index from 0 do
        (multiple-value-bind (left top right bottom) (menu-entry-position menu index)
          (when (and (<= left x) (< x right) (<= top y) (< y bottom))
            (return entry)))))

(defun activate-menu-entry (sheet menu entry event)
  (let* ((record (active-presentation-menu-presentation menu))
         (translator (presentation-menu-entry-translator entry))
         (context (first (active-presentation-menu-context menu)))
         (context (or context (cons t nil)))
         (candidate (make-presentation-candidate record translator context)))
    (setf (presentation-menu-state sheet) nil)
    (repaint sheet)
    (activate-presentation-candidate sheet candidate event)))

(defmethod sheet-handles-keyboard-p ((sheet presentation-sheet)) t)

(defmethod handle-event ((sheet presentation-sheet) (event button-press-event))
  (when (and (getf (presentation-interaction-state sheet) :accepting)
             (presentation-accept-ready-p sheet))
    (return-from handle-event t))
  (let ((frame (sheet-frame sheet)))
    (when frame (setf (frame-input-focus frame) sheet)))
  (let ((menu (presentation-menu-state sheet)))
    (when menu
      (let ((entry (menu-entry-at menu (event-x event) (event-y event))))
        (if entry (activate-menu-entry sheet menu entry event)
            (cancel-presentation-menu sheet)))
      (return-from handle-event t)))
  (multiple-value-bind (frame translators transform clip) (presentation-input-options sheet)
    (with-presentation-event-context
      (let ((candidate
              (first (applicable-presentation-candidates
                      sheet (event-x event) (event-y event)
                      :translators translators :transform transform :clip clip :frame frame :sheet sheet
                      :event event))))
        (cond (candidate (activate-presentation-candidate sheet candidate event))
              ((getf (presentation-interaction-state sheet) :allow-default)
               (setf (getf (presentation-interaction-state sheet) :use-default) t)))))))

(defmethod handle-event ((sheet presentation-sheet) (event key-press-event))
  (let ((state (presentation-interaction-state sheet))
        (escape (or (eq (event-key-name event) :escape)
                    (eql (event-character event) (code-char 27)))))
    (cond ((and (getf state :accepting) (presentation-accept-ready-p sheet)) t)
          ((and escape (cancel-presentation-menu sheet)) t)
          (escape
           (when (getf state :accepting)
             (setf (getf (presentation-interaction-state sheet) :cancelled) t))
           (presentation-pointer-documentation sheet nil)
           (clear-presentation-highlight sheet)
           t)
          ((and (getf state :allow-default)
                (not (presentation-menu-state sheet))
                (or (member (event-key-name event) '(:return :enter))
                    (eql (event-character event) #\Return)))
           (setf (getf (presentation-interaction-state sheet) :use-default) t))
          (t (call-next-method)))))

;; Record display callbacks without double-drawing them, then replay the public
;; history.  This is portable recording-pane behavior; Barium only supplies the
;; medium and native events.
(defmethod paint-sheet ((sheet presentation-pane) (medium medium) region)
  (with-output-recording-options (sheet :draw nil :record t)
    (call-next-method))
  (unless (typep medium 'recording-medium)
    (replay-output-record (sheet-output-history sheet) medium :clip region))
  sheet)

;; Menus are ephemeral decoration, never output records.  Draw directly on the
;; supplied repaint medium so selection history and translator lookup are stable.
(defmethod paint-sheet :after ((sheet presentation-pane) (medium medium) region)
  (declare (ignore region))
  (let ((menu (presentation-menu-state sheet)))
    (when menu
      (let* ((entries (active-presentation-menu-entries menu))
             (x (or (active-presentation-menu-x menu) 0))
             (y (or (active-presentation-menu-y menu) 0))
             (width (presentation-menu-width menu))
             (height (* 20 (length entries))))
        (draw-rectangle medium x y (+ x width) (+ y height) :color +white+ :filled t)
        (draw-rectangle medium x y (+ x width) (+ y height) :color +black+ :filled nil)
        (loop for entry in entries for index from 0 do
          (draw-text medium (presentation-menu-entry-label entry)
                     (+ x 5) (+ y 15 (* 20 index)) :color +black+))))))
