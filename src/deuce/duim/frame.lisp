;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.editor)

(defclass editor-frame (simple-frame)
  ((editor :initarg :editor :reader frame-editor)
   (pane :initarg :editor-pane :initform nil :reader explicit-editor-pane)
   (saved-points :initform (make-hash-table :test #'eq) :reader frame-editor-points)
   (recent-buffers :initform nil :accessor frame-recent-buffers)
   (search-string :initform nil :accessor editor-search-string)))

(defun frame-editor-pane (frame)
  (or (and (typep frame 'editor-frame) (explicit-editor-pane frame)) (frame-layout frame)))

(defun frame-editor-buffer (frame)
  (editor-buffer (frame-editor-pane frame)))

;/ Command enabling and disabling

(defun editor-command-enabled-p (pane command)
  "Return whether COMMAND is enabled on PANE's frame."
  (let ((frame (sheet-frame pane)))
    (and frame (command-enabled-p command frame))))

(defun (setf editor-command-enabled-p) (enabled pane command)
  (let ((frame (sheet-frame pane)))
    (when frame (setf (command-enabled-p command frame) enabled))))

(defun revert-editor-buffer (pane)
  "Reload the pane's file and restore the point to its previous row and column."
  (let* ((buffer (editor-buffer pane)) (point (editor-point pane))
         (row (line-number (bp-line point))) (column (bp-index point)))
    (revert-buffer buffer)
    (clear-editor-selection pane)
    (let ((line (buffer-line buffer (min row (1- (count-lines buffer))))))
      (move-bp! point line (min column (line-length line))))
    (refresh-editor pane)))

(defmethod note-editor-state ((frame editor-frame) (pane editor-pane))
  (let* ((buffer (editor-buffer pane))
         (point (editor-point pane))
         (status (frame-status-bar frame)))
    (when status
      (setf (gadget-label status)
            (format nil "~A~A~A    ~A    Ln ~D, Col ~D"
                    (buffer-name buffer)
                    (if (buffer-modified-p buffer) " *" "")
                    (if (buffer-read-only-p buffer) " [Read only]" "")
                    (mode-name (buffer-major-mode buffer))
                    (1+ (line-number (bp-line point))) (1+ (visual-column point))))
      (show-editor-isearch pane))))

(defun editor-message (frame message)
  (let ((status (frame-status-bar frame)))
    (when status (setf (gadget-label status) message))))

(defmethod editor-feedback ((pane editor-pane) message)
  (let ((frame (sheet-frame pane)))
    (when (and (typep frame 'editor-frame) (frame-status-bar frame))
      (editor-message frame message))))

(defmethod editor-register-bank ((frame editor-frame) (pane editor-pane))
  (editor-registers (frame-editor frame)))

(defmethod visit-editor-register-point ((frame editor-frame) (pane editor-pane) point)
  (let ((buffer (bp-buffer point)))
    (unless (member buffer (editor-buffers (frame-editor frame)))
      (error "The register points to a closed buffer."))
    (switch-editor-buffer frame buffer)
    (call-next-method)))

(defun forget-editor-point (frame buffer)
  (let* ((points (frame-editor-points frame)) (point (gethash buffer points)))
    (when point
      (kill-bp! point)
      (remhash buffer points))))

(defgeneric switch-recent-editor-buffer (frame count))
(defmethod switch-recent-editor-buffer (frame count)
  (declare (ignore frame count))
  nil)

(defmethod switch-recent-editor-buffer ((frame editor-frame) count)
  (let* ((open (editor-buffers (frame-editor frame)))
         (recent (remove-if-not (lambda (buffer) (member buffer open)) (frame-recent-buffers frame))))
    (cond ((zerop count)
           (let ((buffer (choose-editor-buffer frame :buffers recent)))
             (when buffer (switch-editor-buffer frame buffer))))
          ((> count 1)
           (let ((buffer (nth (1- count) recent)))
             (unless buffer (error "This window has not shown that many buffers."))
             (switch-editor-buffer frame buffer))))))

(defun switch-editor-buffer (frame buffer)
  (let* ((pane (frame-editor-pane frame)) (old (editor-buffer pane))
         (points (frame-editor-points frame)))
    (unless (eq old buffer)
      (let ((open (editor-buffers (frame-editor frame))))
        (setf (frame-recent-buffers frame)
              (cons buffer (remove-if-not (lambda (candidate) (and (not (eq candidate buffer)) (member candidate open)))
                                          (adjoin old (frame-recent-buffers frame))))))
      (forget-editor-point frame old)
      (when (member old (editor-buffers (frame-editor frame)))
        (setf (gethash old points) (copy-bp (editor-point pane) :moving t)))
      (select-editor-buffer pane buffer (gethash buffer points))
      (forget-editor-point frame buffer))
    buffer))

(defmethod handle-event :after ((frame editor-frame) (event frame-destroyed-event))
  (let ((pane (frame-editor-pane frame)))
    (finish-editor-isearch pane)
    (clear-editor-mark-stack pane)
    (clear-editor-selection pane))
  (maphash (lambda (buffer point)
             (declare (ignore buffer))
             (kill-bp! point))
           (frame-editor-points frame))
  (clrhash (frame-editor-points frame))
  (setf (frame-recent-buffers frame) nil))

(defmethod handle-event ((frame editor-frame) (event key-press-event))
  (or (call-next-method)
      (when (null (frame-input-focus frame))
        (let ((pane (frame-editor-pane frame)))
          (setf (frame-input-focus frame) pane)
          (handle-event pane event)))))
