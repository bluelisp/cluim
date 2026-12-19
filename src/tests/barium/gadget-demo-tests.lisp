(load (merge-pathnames "../../barium/bootstrap.lisp" *load-truename*))
(asdf:load-system "cluim/examples")

(in-package #:cluim.examples)

(defvar *demo-frame*)
(defvar *demo-status*)
(defvar *demo-controls*)
(defvar *demo-completed*)

(defun demo-run-x (sheet x y commands)
  (multiple-value-bind (left top width height) (sheet-bounds sheet)
    (declare (ignore width height))
    (uiop:run-program
     (append (list "xdotool" "search" "--onlyvisible" "--name" "^CLUIM Gadget Demo$"
                   "windowfocus" "mousemove" "--window" "%1"
                   (write-to-string (+ left x)) (write-to-string (+ top y)) "click" "1")
             commands)
     :output t :error-output t)))

(defun demo-click (sheet &key x y)
  (multiple-value-bind (left top width height) (sheet-bounds sheet)
    (declare (ignore left top))
    (lambda () (demo-run-x sheet (or x (floor width 2)) (or y (floor height 2)) nil))))

(defun demo-keys (sheet &rest keys)
  (multiple-value-bind (left top width height) (sheet-bounds sheet)
    (declare (ignore left top))
    (lambda ()
      (demo-run-x sheet (floor width 2) (floor height 2)
                  (loop for key in keys append (list "key" "--window" "%1" key))))))

(defun demo-tab (index)
  (let ((tabs (getf *demo-controls* :tabs)))
    (multiple-value-bind (left top width height) (sheet-bounds tabs)
      (declare (ignore left top height))
      (lambda () (demo-run-x tabs (+ (floor (* width index) 3) (floor width 6)) 14 nil)))))

(defun demo-label-is (value)
  (lambda () (assert (string= (gadget-label *demo-status*) value))))

(defun demo-type-text ()
  (let ((field (getf *demo-controls* :text)))
    (multiple-value-bind (left top width height) (sheet-bounds field)
      (declare (ignore left top))
      (demo-run-x field (floor width 2) (floor height 2)
                  (list "key" "--window" "%1" "ctrl+a" "type" "--window" "%1" "Z"))
      (demo-run-x field (floor width 2) (floor height 2)
                  (list "key" "--window" "%1" "Return")))))

(defun demo-toggle-tree ()
  (demo-run-x (getf *demo-controls* :tree) 10 10 nil))

(defun demo-check-tree ()
  (assert (= 1 (length (gadget-items (getf *demo-controls* :tree))))))

(defun demo-check-independent-bar ()
  (let ((bar (getf *demo-controls* :scroll-bar)))
    (assert (> (gadget-value bar) 10))
    (assert (string= (gadget-label *demo-status*)
                     (format nil "Value: ~S" (gadget-value bar))))))

(defun demo-scroll-scroller ()
  (let* ((view (scroller-sheet (getf *demo-controls* :scroller)))
         (bar (sheet-horizontal-scroll-bar view)))
    (multiple-value-bind (left top width height) (sheet-bounds bar)
      (declare (ignore left top))
      (demo-run-x bar (floor width 2) (floor height 2) (list "key" "--window" "%1" "End")))))

(defun demo-check-scroller ()
  (let ((view (scroller-sheet (getf *demo-controls* :scroller))))
    (assert (plusp (nth-value 0 (scroll-position view))))))

(defun demo-finish ()
  (setf *demo-completed* t)
  (exit-frame *demo-frame*))

(defun demo-next (remaining)
  (when remaining
    (barium:add-event-source
     (barium-base:make-deferred-lambda (1/5)
       (funcall (first remaining))
       (demo-next (rest remaining))))))

(defun demo-opened (port frame)
  (declare (ignore port))
  (setf *demo-frame* frame)
  (demo-next
   (list (demo-click (getf *demo-controls* :push))
         (demo-label-is "Value: :PRESSED")
         (demo-click (getf *demo-controls* :check))
         (demo-label-is "Value: T")
         (demo-keys (getf *demo-controls* :slider) "End")
         (demo-label-is "Value: 100")
         #'demo-type-text
         (demo-label-is (format nil "Value: ~S" "Z"))
         (demo-tab 1)
         (demo-click (getf *demo-controls* :list) :x 10 :y 30)
         (demo-label-is "Value: \"Beta\"")
         (demo-click (getf *demo-controls* :table) :x 10 :y 50)
         (demo-label-is "Value: 2")
         #'demo-toggle-tree
         #'demo-check-tree
         (demo-tab 2)
         (demo-keys (getf *demo-controls* :scroll-bar) "End")
         #'demo-check-independent-bar
         #'demo-scroll-scroller
         #'demo-check-scroller
         #'demo-finish)))

(multiple-value-bind (frame status controls) (make-gadget-demo)
  (let ((*demo-frame* frame)
        (*demo-status* status)
        (*demo-controls* controls)
        (*demo-completed* nil))
    (start-frame frame :port (make-instance 'cluim.barium:barium-port :on-open #'demo-opened))
    (assert *demo-completed*))
  (format t "~&Gadget demo portable input checks passed.~%"))
