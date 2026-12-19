;;; Portable presentation selection, menus and command execution demo.
;;; Loading this file has no display or event-loop side effects.

(in-package #:cluim.examples)

(export '(run-presentation-demo make-presentation-demo))

;; The selected number is an ordinary command initarg rather than mutable UI state.
(defclass presentation-demo-command (basic-command)
  ((value :initarg :value :reader presentation-demo-command-value)
   (operation :initarg :operation :reader presentation-demo-command-operation)
   (status :initarg :status :reader presentation-demo-command-status)
   (prefix :initarg :prefix :reader presentation-demo-command-prefix)))

(defmethod do-execute-command (frame (command presentation-demo-command))
  (let* ((value (presentation-demo-command-value command))
         (result (funcall (presentation-demo-command-operation command) value)))
    (setf (gadget-label (presentation-demo-command-status command))
          (format nil "~A ~D to ~D" (presentation-demo-command-prefix command)
                  value result))
    (values result frame)))

(defun draw-presentation-demo (pane medium region)
  (declare (ignore medium region))
  ;; Rebuild a deterministic history on repaint. The presentation pane suppresses
  ;; direct callback drawing and replays this history exactly once.
  (clear-output-history pane)
  (draw-rectangle pane 0 0 520 240 :color +white+ :filled t)
  (draw-text pane "Left: increment   Right: menu (increment, square, identity)" 15 25)
  (with-output-as-presentation (pane 10 'integer)
    (draw-rectangle pane 20 55 215 155 :color #xccddff :filled t)
    (draw-text pane "Outer 10" 28 75)
    (present 11 'integer pane :x 40 :y 115 :text "Inner 11"))
  ;; This later sibling overlaps the outer presentation and is frontmost.
  (with-output-as-presentation (pane 20 'integer)
    (draw-rectangle pane 145 80 300 155 :color #xffddbb :filled t)
    (draw-text pane "Front 20" 175 115))
  (with-output-as-presentation (pane nil 'null)
    (draw-rectangle pane 340 55 475 125 :color #xddffdd :filled t)
    (draw-text pane "Selected NIL" 355 95))
  (draw-text pane "Escape cancels a menu or interactive accept." 15 205))

(defun make-presentation-demo ()
  "Return FRAME, STATUS-LABEL and a plist containing the presentation PANE.
No frame is started. Two command translators offer different commands on every
integer, and the inherited right-button action presents all applicable choices."
  (let* ((status (make-instance 'label :label "Move over a presentation" :width 520))
         (pane (make-instance 'presentation-pane :width 520 :height 240
                              :display-function #'draw-presentation-demo))
         (table (make-command-table
                 :name (gensym "PRESENTATION-DEMO-COMMANDS-")
                 :inherit-from (list *user-command-table*)))
         (increment
           (make-command-translator
            'integer
            (lambda (value)
              (list 'presentation-demo-command :value value :status status
                    :operation #'1+ :prefix "Incremented"))
            :name 'presentation-demo-increment :command-table table
            :priority 10 :documentation "Increment integer"))
         (square
           (make-command-translator
            'integer
            (lambda (value)
              (list 'presentation-demo-command :value value :status status
                    :operation (lambda (number) (* number number)) :prefix "Squared"))
            :name 'presentation-demo-square :command-table table
            :documentation "Square integer"))
         (frame (make-instance
                 'simple-frame :title "CLUIM Presentation Demo" :width 540 :height 280
                 :command-table table :pointer-documentation status
                 :layout (make-instance 'column-layout :children (list status pane)))))
    (values frame status (list :pane pane :command-table table
                               :increment increment :square square))))

(defun run-presentation-demo (&key port)
  "Open the interactive presentation demo only when explicitly invoked."
  (let ((frame (make-presentation-demo)))
    (if port (start-frame frame :port port) (start-frame frame))))

(cluim.presentation-examples:install-example #'make-presentation-demo "Presentation Selection")
