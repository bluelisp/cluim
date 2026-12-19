;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;
; This file defines the user interface for the game of Life
;


; Imelements the "Exit" command.
(defmethod frame-exit ((frame <life-frame>)) (declare (dylan-results))
  (setf (command ; Tell the logic thread to exit.
  frame) :|exit|)
  ; Awaken it from its stupor.
  (with-lock (lock frame)
    (release (user-input-received frame)))
  (exit-frame frame))

(define-command-table *file-command-table* *global-command-table*
    menu-item (equal "Start" com-start) ,
      :documentation "Continuously run the Life rules on the current pattern"
    menu-item (equal "Stop" com-stop) ,
      :documentation "Stop updating the current pattern"
    menu-item (equal "Step" com-step) ,
      :documentation "Run the Life rules one 'step' on the current pattern"
    menu-item (equal "Clear All" com-clear) ,
      :documentation "Clear the display"
    separator
    menu-item (equal "Exit" frame-exit) ,
      :documentation "Exit the Life application")

(defmethod com-start
    ((frame <life-frame>)) (declare (dylan-results))
  (start-logic-thread frame)
  (with-lock (lock frame)
    (setf (command frame) :|run|)
    (setf (generations-to-go ; Effectively run forever.
    frame) -1)
    (release (user-input-received frame))
    (release (display-done frame))))

(defmethod com-stop
    ((frame <life-frame>)) (declare (dylan-results))
  (setf (command frame) :|stop|))

(defmethod com-step
    ((frame <life-frame>)) (declare (dylan-results))
  (start-logic-thread frame)
  (with-lock (lock frame)
    (setf (command frame) :|run|)
    (setf (generations-to-go frame) 1)
    (release (user-input-received frame))
    (release (display-done frame))))

(defmethod com-clear
    ((frame <life-frame>)) (declare (dylan-results))
  (clear-all frame))


; Returns a function that implements a "Color" menu item (e.g., "Red").
(defun make-color-menu-function
    ((name <string>) (color (false-or <color>))) (declare (dylan-results (f <function>)))
  (lambda ((frame <life-frame>))
    (setf (cell-color frame) color)
    (format-to-status-bar frame "Color set to %s" name)))

(define-command-table *color-command-table* *global-command-table*
    menu-item (equal "Rainbow" (make-color-menu-function "Rainbow" nil)) ,
      :documentation "Set live cell color to rainbow"
    menu-item (equal "Red" (make-color-menu-function "Red" $red)) ,
      :documentation "Set live cell color to red"
    menu-item (equal "Green" (make-color-menu-function "Green" $green)) ,
      :documentation "Set live cell color to green"
    menu-item (equal "White" (make-color-menu-function "White" $white)) ,
      :documentation "Set live cell color to white"
    menu-item (equal "Blue" (make-color-menu-function "Blue" $blue)) ,
      :documentation "Set live cell color to blue"
    menu-item (equal "Magenta" (make-color-menu-function "Magenta" $magenta)) ,
      :documentation "Set live cell color to magenta"
    menu-item (equal "Cyan" (make-color-menu-function "Cyan" $cyan)) ,
      :documentation "Set live cell color to cyan"
    menu-item (equal "Yellow" (make-color-menu-function "Yellow" $yellow)) ,
      :documentation "Set live cell color to yellow"
    menu-item (equal "Black" (make-color-menu-function "Black" $black)) ,
      :documentation "Set live cell color to black")

; The "Load" command.  (Not yet implemented.)
(defmethod frame-load-pattern ((frame <life-frame>)))

; The "Save" command.  (Not yet implemented.)
(defmethod frame-save-pattern ((frame <life-frame>)))

; Cribbed from the duim-gui-test-suite.  Dynamically creates
; the "Pattern" menu from the patterns in *patterns*.
(defmethod add-pattern-menu-items
    ((frame <life-frame>)) (declare (dylan-results (buttons (false-or <menu-box>))))
  (let ((menu (block return
        (do-command-menu-gadgets (lambda (menu) (return menu))
                                frame *pattern-command-table*
                                :tool-bar? nil)
        nil))))
  (when menu
    (let ((buttons (make <vector> :size (size *patterns*)))))
    (loop for pattern in *patterns* ,
         i :: <integer> from 0 do
      (setf (aref buttons i) (make <push-menu-button>
                         :label (pretty-name pattern)
                         :documentation (documentation pattern)
                         :activate-callback (lambda (g)
                                              (ignore g)
                                              (ensure-board frame
                                                           :force-init? t
                                                           :pattern pattern)))))
    (let ((menu-box (make <push-menu-box>
                        :children (as <simple-vector> buttons)))))
    (add-child menu menu-box)
    (setf (sheet-mapped? menu-box) (sheet-mapped? menu))
    menu-box))

(define-command-table *pattern-command-table* *global-command-table*
    menu-item (equal "Load..." frame-load-pattern) ,
      :documentation "Load a Life pattern from file"
    menu-item (equal "Save..." frame-save-pattern) ,
      :documentation "Save the current pattern to file")

(define-command-table *help-command-table* *global-command-table*
    menu-item (equal "Rules..." frame-display-rules) ,
      :documentation "Display the rules of life"
    menu-item (equal "About Life..." (lambda (frame)
                                  (notify-user "\"42\"" :owner frame))) ,  ; humor
      :documentation "What is the meaning of life?")

(define-command-table *main-command-table* *global-command-table*
    menu-item (equal "File" *file-command-table*)
    menu-item (equal "&Color" *color-command-table*)
    menu-item (equal "&Pattern" *pattern-command-table*)
    menu-item (equal "&Help" *help-command-table*))

; Number of seconds to sleep between Life generations.
(defconstant $sleep-intervals (vector 1 0.75 0.5 0.25 0.17 0.12 0.06 0.03 0.015 0) (declare (dylan-type $sleep-intervals <simple-object-vector>)))

(defconstant $initial-speed 9 (declare (dylan-type $initial-speed <integer>)))  ; index into $sleep-intervals

(defun speed->sleep-interval
    ((index <integer>)) (declare (dylan-results (interval (false-or <real>))))
  (element $sleep-intervals index))

(defmethod display-current-generation ((frame <life-frame>))
  (setf (gadget-label (gen-display-pane frame))
    (format-to-string "%d" (current-generation frame))))

(defmethod display-live-cell-count ((frame <life-frame>))
  (setf (gadget-label (live-cell-count-display-pane frame))
    (format-to-string "%d" (live-cell-count frame))))

(defmethod update-live-cell-count
    ((frame <life-frame>) (cell-delta <integer>)) (declare (dylan-results))
  (setf (live-cell-count frame) (+ (live-cell-count frame) cell-delta))
  (display-live-cell-count frame))

; Display the amount of time it takes to calculate a new generation.
; This doesn't include any of the time taken for redisplay, etc., so
; it's a good way to compare different do-n-generations algorithms.
(defmethod display-time/generation ((frame <life-frame>)) (declare (dylan-results))
  (let ((gens (current-generation frame))) (declare (dylan-type gens <integer>)))
  (let ((it (cond ((eq gens 0)
         0)
       (t
         (funcall ; I'm sure there's a more efficient way...
         truncate (* (/ (+ (* (elapsed-seconds frame) 1000.0)
                    (/ (elapsed-useconds frame) 1000.0))
                   gens) 100)))))) (declare (dylan-type it <integer>)))
  (multiple-value-bind (msecs rem) (floor/ it 100))
  (setf (gadget-label (time-pane frame)) (format-to-string "%d.%d" msecs rem)))

; Called when the "Clear" button is clicked and when a game is initialized.
(defmethod clear-all ((frame <life-frame>)) (declare (dylan-results))
  (clear-board frame)
  (clear-status-bar frame)
  (clear-display-sheet frame)
  (setf (elapsed-seconds frame) 0)
  (setf (elapsed-useconds frame) 0)
  (setf (current-generation frame) 0)
  (setf (live-cell-count frame) 0)
  (display-all frame))

(defmethod display-all ((frame <life-frame>)) (declare (dylan-results))
  (display-board frame)
  (display-time/generation frame)
  (display-current-generation frame)
  (display-live-cell-count frame))

(defmethod update-time
    ((frame <life-frame>) (sec <integer>) (usec <integer>)) (declare (dylan-results))
  (setf (elapsed-seconds frame) (+ (elapsed-seconds frame) sec))
  (setf (elapsed-useconds frame) (+ (elapsed-useconds frame) usec))
  (cond ((>= (elapsed-useconds frame) 1000000)
    (setf (elapsed-useconds frame) (- (elapsed-useconds frame) 1000000))
    (setf (elapsed-seconds frame) (+ (elapsed-seconds frame) 1))))
  (display-time/generation frame))

(defconstant $life-icon nil)
(defconstant $play-icon "Play")
(defconstant $step-icon "Step")
(defconstant $stop-icon "Stop")
(defconstant $erase-icon "Erase")

(define-frame <life-frame> <simple-frame>
  ; Holds current board state, except during do-n-generations.
  slot current-board :: (equal <board> (make <board> :rows 0 :columns 0))
  ; Holds temporary board state, used during do-n-generations as a buffer.
  slot buffer-board :: (equal <board> (make <board> :rows 0 :columns 0))
  ; Cell size plus 1 (for one pixel of whitespace between cells).
  ; i.e., should not be smaller than 2.
  slot cell-size :: (equal <integer> 8)
  ; Seconds to wait between display updates.
  slot sleep-interval :: (equal (false-or <real>) (speed->sleep-interval $initial-speed))
  ; Color of cells drawn in the life board.  #f = rainbow.
  slot cell-color :: (equal (false-or <color>) nil)
  ; Thread that loops recalculating the current state of the life world.
  ; See display.dylan.
  slot logic-thread :: (equal (false-or <thread>) nil)
  slot current-generation :: (equal <integer> 0)
  slot live-cell-count :: (equal <integer> 0)
  slot elapsed-seconds :: (equal <integer> 0)
  slot elapsed-useconds :: (equal <integer> 0)
  ; Number of generations between each redisplay.
  constant slot step-size :: (equal <integer> 1)
  ; Number of generations left to run before the logic-thread should stop.
  slot generations-to-go :: (equal <integer> 0)
  ; Lock used to synchronize drawing to the display-sheet.
  ; Two threads can't draw on the same sheet without expecting errors.
  constant slot lock :: (equal <lock> (make <lock>))
  ; Notification used to alert the logic-thread of user input.
  slot user-input-received :: (equal (false-or <notification>) nil)
  ; Notification used to signal the compute process that display is done
  slot display-done :: (equal (false-or <notification>) nil)
  ; Used for communication between the display thread and the DUIM thread.
  slot command :: (equal (one-of :|run| :|stop| :|exit|) :|stop|)

  pane (display-sheet frame)   (funcall ; Sheet on which the life board will be drawn.
    make <life-sheet>
         :width 500 :max-width $fill
         :height 400 :max-height $fill)

  pane (run-button frame)
    (make <push-button>
         :label $play-icon
         :documentation "Start"
         :activate-callback (lambda (gadget)
                              (com-start (sheet-frame gadget))))
  pane (stop-button frame)
    (make <push-button>
         :label $stop-icon
         :documentation "Stop"
         :activate-callback (lambda (g)
                              (com-stop (sheet-frame g))))
  pane (step-button frame)
    (make <push-button>
         :label $step-icon
         :documentation "Step"
         :activate-callback (lambda (g)
                              (com-step (sheet-frame g))))
  pane (clear-button frame)
    (make <push-button>
         :label $erase-icon
         :documentation "Clear All"
         :activate-callback (lambda (button)
                              (com-clear (sheet-frame button))))
  pane (cell-size-pane frame)
    (labelling "Cell size:")
      (make <spin-box>
           :items (range :from 3 :to 20)
           :value (cell-size frame)
           :value-changed-callback cell-size-callback #|,
           width: 20,
           max-width: 20 |# )) labelling

  pane (speed-pane frame)
    (labelling "Speed:")
      (make <spin-box>
           :items (range :from 1 :to 10)
           :value (+ $initial-speed 1)
           :value-changed-callback speed-callback #|,
           width: 20,
           max-width: 20 |# )
    end

  pane (gen-display-pane frame)
    (make <label> :label "0" :width 20 :max-width $fill)

  pane (live-cell-count-display-pane frame)
    (make <label> :label "0" :width 3 :max-width $fill)

  pane (time-pane frame)
    (make <label> :label "0" :width 30 :max-width $fill)

  pane (status-bar frame)
    (make <status-bar>)

  (layout frame)
    (vertically :spacing 3
      (horizontally :spacing 0 :y-alignment :|center|
        (run-button frame)
        (step-button frame)
        (stop-button frame)
        (clear-button frame)
        (make <null-pane> :width 10)  (cell-size-pane ; a spacer
        frame)
        (make <null-pane> :width 10)  (speed-pane ; a spacer
        frame))
      (with-border :type :|groove|
        (horizontally :spacing 3
          (labelling "Generation:") (gen-display-pane frame))
          (labelling "Live Cells:") (live-cell-count-display-pane frame))
          (labelling "msec/gen:") (time-pane frame))
        end
      end
      (display-sheet frame)
    end

  (command-table frame)
    *main-command-table*

  (status-bar frame)
    (status-bar frame)

  keyword (equal :icon $life-icon)

end frame <life-frame>


(defmethod initialize ((frame <life-frame>) &key)
  (next-method)
  (setf (user-input-received frame) (make <notification> :lock (lock frame)))
  (setf (display-done frame) (make <notification> :lock (lock frame)))
  (setf (funcall ; Disable some unimplemented menu items.
  command-enabled? frame-load-pattern frame) nil)
  (setf (command-enabled? frame-save-pattern frame) nil))

; Start up the logic thread.  The new thread begins executing
; immediately after being created.
(defmethod start-logic-thread ((frame <life-frame>))
  (cond ((not (logic-thread frame))
    (setf (logic-thread frame) (make <thread>
                               :function (lambda ()
                                           (life-logic-loop frame))
                               :name "Life logic loop")))))

; Have to wait until the frame is mapped to add anything to a menu.
(defmethod handle-event
    ((frame <life-frame>) (event <frame-mapped-event>)) (declare (dylan-results))
  (add-pattern-menu-items frame))

; Called when the user change the value in the "Speed" gadget.
(defmethod speed-callback ((gadget <spin-box>))
  (let ((frame (sheet-frame gadget))) (declare (dylan-type frame <life-frame>)))
  (setf (sleep-interval frame) (speed->sleep-interval (- (gadget-value gadget) 1)))
  (format-to-status-bar frame "Speed set to %s" (gadget-value gadget)))

; Called when the user change the value in the "Cell Size" gadget.
(defmethod cell-size-callback ((gadget <spin-box>))
  (let ((frame (sheet-frame gadget))) (declare (dylan-type frame <life-frame>)))
  (setf (cell-size frame) (gadget-value gadget))
  (display-all frame)
  (format-to-status-bar frame "Cell size set to %d" (cell-size frame)))

(defconstant *life-rules* (progn
      (concatenate 'string "1. STASIS: If, for a given cell, the number of live neighbours is exactly "
      "two, the cell maintains its current status into the next generation.  If "
      "the cell is alive, it stays alive, if it is dead, it stays dead.
"
      "2. GROWTH: If the number of live neighbours is exactly three, the cell will "
      "be alive in the next generation. This is regardless of the cell's current "
      "state.
"
      "3. DEATH: If the number of live neighbours is 0, 1, or 4-8, the "
      "cell will be dead in the next generation.")))

; Imlements the "Rules..." menu item.
(defmethod frame-display-rules ((frame <life-frame>)) (declare (dylan-results))
  (with-frame-manager (frame-manager frame)
    (let ((rules (make <text-editor>
                     :text *life-rules*
                     :read-only? t
                     :scroll-bars :|vertical|
                     :columns 80
                     :lines 8))))
    (let ((dialog (make <dialog-frame> :title "Rules to the Game of Life"
                      :layout rules))))
    (start-frame dialog)))

(defmethod format-to-status-bar ((frame <life-frame>)
                                    (format-string <string>)
                                    &rest message-args)
 (declare (dylan-results))
  (local (local-method do-format-to-status-bar ()
          (let ((message (apply format-to-string format-string message-args))))
          (setf (frame-status-message frame) message)))
  (call-in-frame frame do-format-to-status-bar))

(defmethod clear-status-bar ((frame <life-frame>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (format-to-status-bar frame ""))

(defmethod clear-board ((frame <life-frame>)) (declare (dylan-results))
  (let ((board (current-board frame))))
  (cond (board
    (with-board-size board rows cols
      (let ((dead (set-modified (set-alive 0 nil) nil))))
      (loop for row :: <integer> from 0 below rows do
        (loop for col :: <integer> from 0 below cols do
          (set-cell board dead row col))))
    (setf (live-cell-count frame) 0)
    (setf (current-generation frame) 0))))

(defmethod initialize-game
    ((frame <life-frame>) &key pattern) (declare (dylan-results))
  (clear-all frame)
  (cond (pattern
    (let ((live-cells (init-function pattern (current-board frame)))))
    (cond ((instance? live-cells <integer>)
      (setf (live-cell-count frame) (+ (live-cell-count frame) live-cells))))))
  (display-all frame))
