(in-package #:cluim.editor)

(defun make-editor-frame (&key (buffer (make-empty-buffer)) (title (buffer-name buffer)) (editor (make-editor)))
  (let* ((pane (make-instance 'editor-pane :buffer buffer))
         (frame (make-instance 'editor-frame :title title :layout pane :editor editor :editor-pane pane)))
    (add-buffer editor buffer)
    (setf (frame-input-focus frame) pane)
    frame))

(defun run-editor-demo (&key (port *port*) (text (format nil "Deuce~%Type here. Ctrl-Z undoes an edit; Ctrl-Y redoes it.")))
  (let ((frame (make-editor-frame :buffer (make-buffer :name "Deuce" :text text))))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))
