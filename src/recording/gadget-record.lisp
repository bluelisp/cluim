;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(gadget-record output-record-gadget with-output-as-gadget
          do-with-output-as-gadget with-deferred-gadget-updates))

;;; Implementation of output-records that contain gadgets

(defclass gadget-record (basic-composite-record)
  ((gadget :initform nil :accessor output-record-gadget)
   (optional-values :initform nil :accessor gadget-record-optional-values)
   (cache-value :initarg :cache-value :initform nil :reader gadget-record-cache-value)))

(defmethod initialize-instance :after ((record gadget-record) &key cache-test)
  ; Accept 'cache-test:' as an initarg
  (declare (ignore cache-test)))

(defmethod do-recompute-region ((record gadget-record))
  (box-edges record))

(defun update-gadget-position (record)
  (let ((gadget (output-record-gadget record)))
    (when (and gadget (sheet-parent gadget))
      (multiple-value-bind (left top right bottom)
          (multiple-value-call #'transform-box
            (sheet-device-transform record) (box-edges record))
        (let ((x (floor left)) (y (floor top)))
          (unless (equal (list x y (ceiling right) (ceiling bottom))
                         (multiple-value-list (sheet-edges gadget)))
            (multiple-value-bind (wx wy) (sheet-to-window (sheet-parent gadget) x y)
              (allocate-space gadget wx wy (- (ceiling right) x) (- (ceiling bottom) y)))
            (when (sheet-mapped-p gadget) (repaint gadget)))))))
  record)

(defmethod invalidate-cached-transform :after ((record gadget-record))
  (update-gadget-position record))

(defmethod wrapping-layout-children ((pane recording-pane))
  (remove-if (lambda (child) (member child (recorded-gadgets pane))) (call-next-method)))

(defmethod handle-repaint ((record gadget-record) (medium medium) (region region))
  (declare (ignore region medium))
  (let ((gadget (output-record-gadget record)))
    (when (and gadget (sheet-mapped-p gadget))
      ;---*** Does this need to reset the medium state?
      ;---*** Does it need to look at 'port-handles-repaint?'?
      ; Use '$everywhere' to ensure the gadget really gets drawn
      (repaint-sheet gadget +everywhere+))))

(defmethod replay-output-record ((record gadget-record) medium &key transform clip)
  (declare (ignore medium transform clip))
  ;; The live child is drawn by its own pane/media and follows the record's
  ;; position in the history. Replaying a history does not create another child.
  record)

(defmethod hit-test-output-record
    ((record gadget-record) x y &key (transform +identity-transform+) clip medium)
  (declare (ignore medium))
  (when (and (or (null clip) (region-contains-position-p clip x y))
             (region-contains-position-p
              (transform-region (compose-transforms transform (sheet-transform record))
                                (sheet-region record))
              x y))
    record))

; Options can be X:, Y:, MOVE-CARET?:, and gadget initargs
(defmacro with-output-as-gadget ((sheet &rest options) &body body)
  (let ((manager (gensym "FRAME-MANAGER")))
    `(do-with-output-as-gadget
      ,sheet (lambda (,manager) (with-frame-manager (,manager) ,@body)) ,@options)))

(defgeneric do-with-output-as-gadget (sheet continuation &key &allow-other-keys))
(defmethod do-with-output-as-gadget
    ((sheet recording-pane) (continuation function)
     &key x y (move-caret t) (move-caret? move-caret) cache-test cache-value update-gadget
     &allow-other-keys)
  (let* ((manager (frame-manager sheet))
         (parent (or (sheet-output-record sheet) (sheet-output-history sheet)))
         (record (and cache-test
                      (find-if (lambda (child)
                                 (and (typep child 'gadget-record)
                                      (funcall cache-test cache-value
                                               (gadget-record-cache-value child))))
                               (sheet-children parent)))))
    (unless (and x y)
      (multiple-value-setq (x y) (sheet-caret-position sheet)))
    (if record
        (when update-gadget
          (apply update-gadget record (output-record-gadget record)
                 (gadget-record-optional-values record)))
        (destructuring-bind (gadget &rest optional-values)
            (multiple-value-list (funcall continuation manager))
          (setf record (make-instance 'gadget-record :cache-value cache-value)
                (gadget-record-optional-values record) optional-values)
          (attach-gadget-record record gadget parent x y)
          (add-output-record sheet record)))
    (when move-caret? (move-caret-beyond-output-record sheet record))
    (values (output-record-gadget record) record)))

;---*** Finish this
(defun attach-gadget-record (record gadget parent x y)
  (check-type gadget sheet)
  (assert (null (sheet-parent gadget)) () "Recorded gadget ~S already has a parent." gadget)
  ; Just in case
  (setf (sheet-mapped-p gadget :do-repaint nil) nil)
  ; In order to be able to determine the space the gadget has to be
  ; added to the parent and, hopefully, grafted
  ;; CL panes compose space without a native mirror.
  (setf (output-record-gadget record) gadget)
  (multiple-value-bind (width height) (compose-space gadget)
    (multiple-value-bind (local-x local-y)
        (untransform-position (sheet-device-transform parent) x y)
      (setf (sheet-region record)
            (make-bounding-box local-x local-y (+ local-x width) (+ local-y height)))))
  ;--- We could probably just use 'recompute-extent-for-changed-child'
  (when (sheet-parent record) (recompute-region record)))

;---*** Is this just 'note-child-added'?  Or is is 'note-sheet-grafted'?
(defgeneric note-output-record-attached (record sheet))
(defmethod note-output-record-attached (record sheet)
  (declare (ignore record sheet)))

(defmethod note-output-record-attached ((record gadget-record) sheet)
  (update-gadget-state record sheet))

(defmethod note-child-added :after ((parent output-record) (child output-record))
  (let ((sheet (top-level-sheet child)))
    (when (typep sheet 'recording-pane)
      (do-sheet-tree (lambda (record) (note-output-record-attached record sheet)) child))))

;---*** Is this just 'note-child-removed'?  Or is is 'note-sheet-degrafted'?
(defgeneric note-output-record-detached (record))
(defmethod note-output-record-detached (record)
  (declare (ignore record)))

(defmethod note-output-record-detached ((record gadget-record))
  (update-gadget-state record nil))

(defmethod note-child-removed :after ((parent output-record) (child output-record))
  (when (typep (top-level-sheet parent) 'recording-pane)
    (do-sheet-tree #'note-output-record-detached child)))

(defmethod (setf sheet-output-history) :around ((history output-record) (pane recording-pane))
  (let ((old-history (sheet-output-history pane)))
    (unless (eq old-history history)
      (when old-history (do-sheet-tree #'note-output-record-detached old-history)))
    (prog1 (call-next-method)
      (unless (eq old-history history)
        (do-sheet-tree (lambda (record) (note-output-record-attached record pane)) history)))))

(defvar *deferred-gadget-updates* nil)

(defmacro with-deferred-gadget-updates (&body body)
  `(do-with-deferred-gadget-updates (lambda () ,@body)))

(defun do-with-deferred-gadget-updates (continuation)
  (if *deferred-gadget-updates*
      (funcall continuation)
      (let ((updates (make-hash-table :test #'eq)))
        (unwind-protect
             (let ((*deferred-gadget-updates* updates))
               (funcall continuation))
          (maphash #'update-gadget-state updates)))))

(defun update-gadget-state (record sheet)
  (let* ((gadget (output-record-gadget record))
         (parent (and gadget (sheet-parent gadget))))
    (cond (*deferred-gadget-updates* (setf (gethash record *deferred-gadget-updates*) sheet))
          (gadget
           (when (and parent (not (eq parent sheet)))
             (setf (recorded-gadgets parent) (remove gadget (recorded-gadgets parent)))
             (remove-child parent gadget))
           (when sheet
             (unless (eq parent sheet)
               (push gadget (recorded-gadgets sheet))
               (add-child sheet gadget))
             (update-gadget-position record)
             (when (sheet-mapped-p sheet)
               (setf (sheet-mapped-p gadget :do-repaint nil) t)
               (repaint gadget)))))))
