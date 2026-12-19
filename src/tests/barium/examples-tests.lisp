(load (merge-pathnames "../../barium/bootstrap.lisp" *load-truename*))

(asdf:load-system "cluim/examples")

(defpackage #:cluim.standalone-example-tests (:use #:cl #:cluim))
(in-package #:cluim.standalone-example-tests)

(defun native-sheet-input (sheet x y &rest commands)
  (let* ((frame (sheet-frame sheet))
         (window (cluim.barium::native-window (frame-port frame) frame))
         (id (write-to-string (barium:widget-xwin window))))
    (multiple-value-bind (window-x window-y) (sheet-to-window sheet x y)
      (uiop:run-program (append (list "xdotool" "windowraise" id "windowfocus" id
                                      "mousemove" "--window" id
                                      (write-to-string (round window-x))
                                      (write-to-string (round window-y)))
                                commands)))))

(defun click-sheet (sheet)
  (multiple-value-bind (width height) (sheet-size sheet)
    (native-sheet-input sheet (floor width 2) (floor height 2) "click" "1")))

(defun find-menu-button (frame label)
  (do-sheet-tree (lambda (sheet)
                   (when (and (typep sheet 'menu-button)
                              (string= label (gadget-label sheet)))
                     (return-from find-menu-button sheet)))
                 (frame-menu-bar frame))
  (error "Menu button ~S is missing." label))

(defun exercise-example (label steps &key on-dialog)
  (let ((harness (make-instance 'cluim.examples::examples-harness :title "Examples"))
        (main-frame nil)
        (painted nil)
        (finished nil))
    (labels ((launch ()
               (let* ((control (cluim.examples::examples harness))
                      (index (position label (gadget-items control) :test #'string=
                                       :key (lambda (item) (gadget-item-label control item)))))
                 (assert index)
                 (native-sheet-input control 20 (+ 10 (* index cluim::+collection-row-height+))
                                     "click" "--repeat" "2" "1")))
             (advance (port)
               (call-after-port-delay
                port 3/4
                (lambda ()
                  (if steps
                      (progn (funcall (pop steps) main-frame) (advance port))
                      (progn (assert painted)
                             (exit-frame main-frame)
                             (call-after-port-delay
                              port 1/4
                              (lambda ()
                                (assert (null (frame-port main-frame)))
                                (assert (frame-running-p port harness))
                                (setf finished t)
                                (exit-frame harness))))))))
             (opened (port frame)
               (cond ((eq frame harness)
                      (call-after-port-delay port 1/4 #'launch)
                      (call-after-port-delay port 12
                                             (lambda () (error "Example ~A did not finish" label))))
                     ((null main-frame)
                      (setf main-frame frame)
                      (advance port))
                     ((and on-dialog (typep frame 'dialog-frame))
                      (call-after-port-delay port 1/5 (lambda () (funcall on-dialog frame)))))))
      (start-frame harness :port (make-instance 'cluim.barium:barium-port :on-open #'opened
                                                :on-paint (lambda (sheet)
                                                            (when (eq (sheet-frame sheet) main-frame)
                                                              (setf painted t)))))
      (assert (and finished painted))
      (format t "~&~A workflow passed.~%" (frame-title main-frame)))))

(exercise-example
 "Bar Chart"
 (list (lambda (frame)
         (let* ((chart (first (sheet-children (frame-layout frame))))
                (bar (aref (gadget-items chart) 1)))
           (click-sheet bar)))
       (lambda (frame)
         (let ((chart (first (sheet-children (frame-layout frame)))))
           (assert (= 10 (gadget-value (gadget-value chart))))
           (assert (equalp #(1) (gadget-selection chart)))))))

(defun inspector-sheet (frame predicate)
  (do-sheet-tree (lambda (sheet)
                   (when (funcall predicate sheet)
                     (return-from inspector-sheet sheet)))
                 (frame-layout frame))
  (error "Inspector control is missing."))

(exercise-example
 "Inspector"
 (list (lambda (frame)
         (assert (string= "CLUIM Inspector" (frame-title frame)))
         (let ((choice (inspector-sheet frame (lambda (sheet) (typep sheet 'segmented-choice)))))
           (assert (string= "Two" (gadget-value choice))))
         (click-sheet (inspector-sheet frame (lambda (sheet)
                                              (and (typep sheet 'push-button)
                                                   (equal "Reset to Mixed" (gadget-documentation sheet)))))))
       (lambda (frame)
         (let ((choice (inspector-sheet frame (lambda (sheet) (typep sheet 'segmented-choice)))))
           (assert (eq +gadget-mixed-value+ (gadget-value choice)))))))

(let ((choice-names '("Column Layout" "Text Field")))
  (exercise-example
   "Interface Builder"
   (list (lambda (frame)
           (assert (not (gadget-enabled-p (find-menu-button frame "&Save"))))
           (assert (not (gadget-enabled-p (find-menu-button frame "Save &As..."))))
           (click-sheet (first (sheet-children (first (sheet-children (frame-layout frame)))))))
         (lambda (frame)
           (assert (cluim.interface-builder::frame-model-frame frame))
           (click-sheet (cluim.interface-builder::add-button frame)))
         (lambda (frame)
           (let ((model (cluim.interface-builder::frame-model-frame frame)))
             (assert (typep (cluim.interface-builder::model-layout model)
                            'cluim.interface-builder::model-layout)))
           (click-sheet (cluim.interface-builder::add-button frame)))
         (lambda (frame)
           (let* ((model (cluim.interface-builder::frame-model-frame frame))
                  (layout (cluim.interface-builder::model-layout model))
                  (preview (cluim.interface-builder::model-representation model)))
             (assert (typep (cluim.interface-builder::model-representation
                             (first (cluim.interface-builder::model-children layout))) 'text-field))
             (assert (frame-running-p (frame-port frame) preview))
             (assert (typep (first (sheet-children (frame-layout preview))) 'text-field))
             (let ((save (find-menu-button frame "&Save")))
               (assert (gadget-enabled-p save))
               (assert (gadget-enabled-p (find-menu-button frame "Save &As...")))
               (uiop:with-temporary-file (:pathname file :type "lisp")
                 (setf (cluim.interface-builder::model-filename model) file)
                 (activate-gadget save)
                 (assert (search "cluim:text-field" (uiop:read-file-string file))))))))
   :on-dialog (lambda (dialog)
                (let* ((view (scroller-sheet (frame-layout dialog)))
                       (control (cluim::sheet-child view))
                       (index (position (pop choice-names) (gadget-items control)
                                        :key #'cluim.interface-builder::info-title :test #'equal)))
                  (assert index)
                  (let ((y (+ 10 (* index cluim::+collection-row-height+))))
                    (set-scroll-position view 0 (max 0 (- y 100)))
                    (call-after-port-delay
                     (frame-port dialog) 1/8
                     (lambda ()
                       (native-sheet-input control 35 y "click" "--repeat" "2" "1"))))))))

(exercise-example
 "Life"
 (list (lambda (frame)
         (let ((sheet (cluim.life::display-sheet frame)))
           (native-sheet-input sheet 17 17 "click" "1")
           (native-sheet-input sheet 25 17 "click" "1")
           (native-sheet-input sheet 33 17 "click" "1")))
       (lambda (frame)
         (assert (= (cluim.life::live-cell-count frame) 3))
         (click-sheet (cluim.life::step-button frame)))
       (lambda (frame)
         (assert (= (cluim.life::current-generation frame) 1))
         (let ((board (cluim.life::current-board frame)))
           (assert (every (lambda (row) (cluim.life::alive-p (cluim.life::get-cell board row 3)))
                          '(1 2 3)))
           (assert (not (cluim.life::alive-p (cluim.life::get-cell board 2 2)))))
         (click-sheet (cluim.life::run-button frame)))
       (lambda (frame)
         (assert (> (cluim.life::current-generation frame) 1))
         (click-sheet (cluim.life::stop-button frame)))
       (lambda (frame)
         (assert (null (cluim.life::logic-timer frame))))))

(exercise-example
 "Pente"
 (list (lambda (frame)
         (click-sheet (aref (cluim.pente::pente-frame-squares frame) 40)))
       (lambda (frame)
         (assert (= 1 (cluim.pente::square-occupied
                       (aref (cluim.pente::pente-frame-squares frame) 40))))
         (assert (= 2 (cluim.pente::turn (cluim.pente::game frame)))))))

(exercise-example
 "Reversi"
 (list (lambda (frame)
         (let* ((game (cluim.reversi::reversi-frame-game frame))
                (board (cluim.reversi::reversi-game-board game))
                (index (first (first (cluim.reversi::all-possible-moves-for-player board :black)))))
           (cluim.reversi::reversi-frame-set-players frame :two-players)
           (click-sheet (elt (cluim.reversi::reversi-frame-squares frame) index))))
       (lambda (frame)
         (let ((game (cluim.reversi::reversi-frame-game frame)))
           (assert (= 4 (cluim.reversi::score-for-player game :black)))
           (assert (= 1 (cluim.reversi::score-for-player game :white)))
           (assert (eq :white (cluim.reversi::game-player game)))))))

(exercise-example
 "Scribble (Standalone)"
 (list (lambda (frame)
         (native-sheet-input (cluim.scribble::surface frame) 30 55
                             "mousedown" "1" "mousemove_relative" "--" "90" "50" "mouseup" "1"))
       (lambda (frame)
         (let ((surface (cluim.scribble::surface frame)))
           (assert (= 1 (length (cluim.scribble::scribble-segments surface))))
           (assert (>= (length (aref (cluim.scribble::scribble-segments surface) 0)) 4))
           (native-sheet-input surface 110 75 "click" "3")))
       (lambda (frame)
         (declare (ignore frame))
         (assert (typep (first barium::*grabstack*) 'barium::menu))
         (uiop:run-program '("xdotool" "key" "Down" "Return")))
       (lambda (frame)
         (assert (zerop (length (cluim.scribble::scribble-segments (cluim.scribble::surface frame))))))))

(exercise-example
 "Tetris"
 (list (lambda (frame)
         (native-sheet-input (cluim.tetris::game-pane frame) 20 20 "click" "1" "key" "Left" "space"))
       (lambda (frame)
         (let ((board (cluim.tetris::game frame)))
           (assert (plusp (cluim.tetris::game-time board)))
           (assert (= 4 (loop for index below (array-total-size (cluim.tetris::wall board))
                              count (row-major-aref (cluim.tetris::wall board) index))))))))

(exercise-example
 "Tic-Tac-Toe"
 (list (lambda (frame)
         (click-sheet (elt (sheet-children (cluim.tic-tac-toe::ttt-frame-table-pane frame)) 4)))
       (lambda (frame)
         (let ((game (cluim.tic-tac-toe::game frame)))
           (assert (eql 1 (aref (cluim.tic-tac-toe::ttt-board game) 1 1)))
           (assert (= 2 (cluim.tic-tac-toe::moves game)))))))
