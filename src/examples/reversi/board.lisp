;;; Module:       reversi
;;; Author:       Andy Armstrong
;;; Synopsis:     Reversi game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;----------------------------------------------------------------------------
; Reversi square
;
; This is a sheet that draws itself as a square with an optional
; coloured piece upon it.
;----------------------------------------------------------------------------

(defparameter *reversi-square-color* $red)
(defparameter *reversi-square-size* 30)
(defparameter *reversi-piece-shape* :|circle|)

(defclass <reversi-square> (<simple-pane>) ((dylan-slot
  constant slot square-number = nil , :init-keyword :number) (dylan-slot
  slot %piece = nil , :init-keyword :piece)))

(defmethod square-piece
    ((sheet <reversi-square>)) (declare (dylan-results (piece <piece>)))
  (%piece sheet))

(defmethod square-piece-setter
    ((piece <piece>) (sheet <reversi-square>))
 (declare (dylan-results (piece <piece>)))
  (setf (%piece sheet) piece)
  (cond ((sheet-mapped? sheet)
    (repaint-sheet sheet $everywhere)))
  piece)

(defmethod do-compose-space
    ((sheet <reversi-square>) &key width height)
 (declare (dylan-results (space-requirement <space-requirement>)))
  (make <space-requirement>
       :width *reversi-square-size*
       :height *reversi-square-size*))


(defmethod handle-repaint
    ((sheet <reversi-square>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (let ((frame (sheet-frame sheet))))
  (with-drawing-options medium :brush (default-background sheet)
    (draw-rectangle medium left top right bottom :filled? t))
  (draw-piece sheet medium *reversi-piece-shape*))

(defmethod handle-event
    ((square <reversi-square>) (event <button-release-event>)) (declare (dylan-results))
  (let ((frame (sheet-frame square))))
  (cond (frame
    (cond ((equal (event-button event) $left-button)
      (reversi-frame-press-square frame (square-number square))
      (force-display (port square)))))))

(defmethod square-geometry
    ((sheet <reversi-square>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (cx <integer>) (cy <integer>) (xr <integer>) (yr <integer>)
     (color <color>)))
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (let ((cx (floor/ (- right left) 2))))
  (let ((cy (floor/ (- bottom top) 2))))
  (let ((xr (floor/ (- right left) 3))))
  (let ((yr (floor/ (- bottom top) 3))))
  (let ((color (dylan-select square-piece (sheet)
        :|black| => $black
        :|white| => $white))))
  (values cx cy xr yr color))

;----------------------------------------------------------------------------
; Reversi frame
;
; This really is just a presentation of the abstract game defined by
; the class <reversi-game>.
;----------------------------------------------------------------------------

;--- We need to pick up something pretty as the frame background
;--- (in CLOS, we'd use :default-init-keywords (:background ...))
(define-frame <reversi-frame> <simple-frame>
  constant slot (equal reversi-square-color *reversi-square-color*) ,
    :init-keyword :square-color
  slot %game :: (equal (false-or <reversi-game>) nil)
  slot %squares :: (equal (false-or <sequence>) nil)
  slot %saved-file-name :: (equal (false-or <pathname>) nil)
  pane (buttons frame)
    (make <push-button>
         :label "New game"
         :activate-callback reversi-frame-new-game)
  #|* Changing size is not fully implemented yet.
  pane size-box (frame)
    begin
      let game = reversi-frame-game(frame);
      make(<spin-box>,
           items: range(from: 6, to: 24, by: 2),
           value: reversi-game-size(game),
           value-changed-callback: method (b)
                                     reversi-frame-change-size(sheet-frame(b),
                                                               gadget-value(b))
                                   end,
           label-key: method (item)
                        format-to-string("%d", item)
                      end)
    end;
  |#
  pane (reversi-frame-table-pane frame)
    (progn
      (let ((game (reversi-frame-game frame))))
      (make <grid-layout>
           :children (reversi-frame-squares frame)
           :cell-space-requirement (make <space-requirement>
                                        :width *reversi-square-size*
                                        :height *reversi-square-size*)
           :rows (reversi-game-size game)
           :spacing 2))
  pane (status frame)
    (make <status-bar>)
  pane (main-layout frame)
    (vertically :spacing 2
      (horizontally :spacing 2 :y-alignment :|center|
        (buttons frame)
        #|* Removed for the demo since changing size isn't fully implemented.
        make(<label>, label: "Size:");
        frame.size-box;
        |#
      )
      (make <drawing-pane>
           :children (vector (reversi-frame-table-pane frame))
           :foreground *reversi-square-color*))
  pane (exit-button frame)
    (make <push-menu-button>
         :label "E&xit"
         :activate-callback (lambda (button)
                              (exit-application 0)))
  pane (file-menu frame)
    (make <menu>
         :label "&File"
         :children (vector (make <menu-button>
                               :label "New Game"
                               :activate-callback reversi-frame-new-game)
                          (make <menu-button>
                               :label "Open..."
                               :activate-callback
                                 (lambda (button)
                                   (let ((file (choose-file :direction :|input|
                                                          :owner frame))))
                                   (cond (file
                                     (reversi-frame-load-game frame
                                                             file))))
                               :enabled? *changed2?*)
                          (make <menu-button>
                               :label "Save"
                               :activate-callback
                                 (lambda (button)
                                   (let ((file (or (%saved-file-name frame)
                                     (progn
                                         (setf (%saved-file-name frame)
                                           (choose-file :direction :|output|
                                                       :owner frame)))))))
                                   (cond (file
                                     (reversi-frame-save-game frame file))))
                               :enabled? *changed2?*)
                          (make <menu-button>
                               :label "Save As..."
                               :activate-callback
                                 (lambda (button)
                                   (let ((file
                                     (choose-file :direction :|output|
                                                    :owner frame))))
                                   (cond (file
                                     (setf (%saved-file-name frame) file)
                                     (reversi-frame-save-game frame
                                                             file))))
                               :enabled? *changed2?*)
                          (make <push-menu-box>
                               :children (vector (exit-button frame)))))
  pane (options-menu frame)
    (make <menu>
         :label "&Options"
         :children (vector (make <radio-menu-box>
                               :items (list (list "&Black vs Computer" :|black|)
                                        (list "&White vs Computer" :|white|)
                                        (list "&Computer vs Computer"
                                          :|computers|)
                                        (list "&Two Players" :|two-players|))
                               :label-key first
                               :value-key second
                               :value-changed-callback
                                 (lambda (b)
                                   (reversi-frame-set-players (sheet-frame b)
                                                             (gadget-value b))))

                          (make <radio-menu-box>
                               :items (list (list "&Circles" :|circle|)
                                        (list "&Squares" :|square|)
                                        (list "&Triangles" :|triangle|))
                               :label-key first
                               :value-key second
                               :value-changed-callback
                                 (lambda (b)
                                   (reversi-frame-set-shape (sheet-frame b)
                                                           (gadget-value b)))
                               :enabled? *changed?*)))
#|  make(<menu-button>,
         label: "Black Algorithm...",
         activate-callback:
           rcurry(reversi-frame-choose-algorithm,
                  #"black")),
         make(<menu-button>,
              label: "White Algorithm...",
              activate-callback:
                rcurry(reversi-frame-choose-algorithm,
                       #"white")),
         make(<menu-button>,
              label: "Board Size...",
              activate-callback:
                method (b)
                  reversi-frame-change-size(sheet-frame(b))
                end) |#

  pane (help-menu frame)
    (make <menu>
         :label "Help"
         :children (vector (make <push-menu-button>
                               :label "About Reversi"
                               :activate-callback
                                 (lambda (button)
                                   (about-reversi (sheet-frame button))))))
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame)
                          (options-menu frame)
                          (help-menu frame)))
  (layout frame) (main-layout frame)
  (status-bar frame) (status frame))

(defmethod reversi-frame-game
    ((frame <reversi-frame>))
 (declare (dylan-results (game <reversi-game>)))
  (or (%game frame)
  (progn
      (let ((game (reversi-frame-make-game frame))))
      (setf (%game frame) game)
      (reversi-frame-new-game frame)
      game)))

#|
define method reversi-frame-game-setter
    (game :: <reversi-game>, frame :: <reversi-frame>)
 => (game :: <reversi-game>)
  frame.%game := game
end method reversi-frame-game-setter;
|#

(defmethod reversi-frame-squares
    ((frame <reversi-frame>))
 (declare (dylan-results (squares <sequence>)))
  (or (%squares frame)
  (progn
      (setf (%squares frame) (make-reversi-squares frame)))))

#|
define method reversi-frame-squares-setter
    (squares :: <sequence>, frame :: <reversi-frame>)
 => (squares :: <sequence>)
  frame.%squares := squares
end method reversi-frame-squares-setter;
|#

(defmethod make-reversi-squares
    ((frame <reversi-frame>)) (declare (dylan-results (squares <sequence>)))
  (let ((game (reversi-frame-game frame))))
  (let ((board (reversi-game-board game))))
  (let ((board-size (reversi-board-size board))))
  (let ((square-color (reversi-square-color frame))))
  (let ((no-of-squares (reversi-board-no-of-squares board))))
  (let ((squares (make <vector> :size no-of-squares))))
  (loop for i from 0 below no-of-squares do
    (setf (aref squares i)
      (make <reversi-square>
              :number i
              :background square-color)))

  squares)

(defmethod reversi-frame-press-square
    ((frame <reversi-frame>) (square <integer>)) (declare (dylan-results))
  (let ((game (reversi-frame-game frame))))
  (unless (reversi-game-play-square game square)
    (with-sheet-medium (equal medium (frame-layout frame))
      (beep medium))))

(defmethod reversi-frame-display-message
    ((frame <reversi-frame>) (format-string <string>) &rest message-args) (declare (dylan-results))
  (let ((status-bar (frame-status-bar frame))))
  (let ((message (apply format-to-string format-string message-args))))
  (setf (funcall ;--- Should there be an easier way to output into the status bar?
  ;--- Maybe it's own stream?
  gadget-label status-bar) message))

(defmethod reversi-frame-make-game
    ((frame <reversi-frame>) &key (board-size $default-board-size))
 (declare (dylan-results (game <reversi-game>)))
  (make <reversi-game>
       :update-callback (lambda (game)
                          (update-reversi-frame frame))
       :message-function (lambda (message &rest message-args)
                           (apply reversi-frame-display-message
                                 frame message message-args))
       :board-size board-size))

#|
define method reversi-frame-change-size
    (frame :: <reversi-frame>, board-size) => ()
  notify-user("Not yet implemented", frame: frame);
  #|
  reversi-frame-size(frame) := board-size;
  let table-pane = reversi-frame-table-pane(frame);
  pane-contents(table-pane)
    := make(<array>, dimensions: vector(board-size, board-size));
  sheet-children(table-pane) := make-reversi-squares(frame);
  //--- Reallocate space for the table pane
  //--- How should we be handle this, really?
  let (width, height) = box-size(reversi-frame-table-pane(frame));
  set-sheet-size(reversi-frame-table-pane(frame), width, height);
  new-game(reversi-frame-game(frame));
  frame
  |#
end method reversi-frame-change-size;
|#

(defmethod update-reversi-frame ((frame <reversi-frame>)) (declare (dylan-results))
  (let ((game (reversi-frame-game frame))))
  (let ((board (reversi-game-board game))))
  (loop for piece in reversi-board-squares (board) ,
       square in reversi-frame-squares (frame) do
    (unless (equal (square-piece square) piece)
      (setf (square-piece square) piece)))
  (force-display (port frame)))

(defmethod play-reversi
    (&key (port (default-port)) (board-size $default-board-size))
  (let ((frame (make <reversi-frame>
           :size board-size
           :title "Reversi"))))
  (start-frame frame)
  frame)


;/ Callbacks

(defmethod reversi-frame-save-game
    ((frame <reversi-frame>) (file <pathname>)) (declare (dylan-results))
  (let ((game (reversi-frame-game frame))))
  (reversi-game-save-game game file))

(defmethod reversi-frame-save-game
    ((sheet <sheet>) (file <pathname>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (reversi-frame-save-game frame file))

(defmethod reversi-frame-load-game
    ((frame <reversi-frame>) (file <pathname>)) (declare (dylan-results))
  (let ((game (reversi-frame-game frame))))
  (reversi-game-load-game game file))

(defmethod reversi-frame-load-game
    ((sheet <sheet>) (file <pathname>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (reversi-frame-load-game frame file))

(defmethod reversi-frame-new-game
    ((frame <reversi-frame>)) (declare (dylan-results))
  (let ((game (reversi-frame-game frame))))
  (new-game game))

(defmethod reversi-frame-new-game
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (reversi-frame-new-game frame))

(defmethod reversi-frame-set-players
    ((frame <reversi-frame>) new-players) (declare (dylan-results))
  (let ((game (reversi-frame-game frame))))
  (choose-players game new-players))

(defmethod reversi-frame-set-shape
    ((frame <reversi-frame>) new-shape) (declare (dylan-results))
  (cond (*changed?*
    (set-shape frame new-shape))))

#|
define method reversi-frame-choose-algorithm
    (sheet :: <sheet>, player :: <player>) => ()
  let frame = sheet-frame(sheet);
  let game = reversi-frame-game(frame);
  let algorithm
    = choose-from-dialog(all-algorithms(),
                         frame: frame,
                         label-key: algorithm-title,
                         value-key: identity,
                         default-item: algorithm-for-player(game, player));
  if (algorithm)
    algorithm-for-player(game, player) := algorithm
  end
end method reversi-frame-choose-algorithm;
|#

(defmethod about-reversi ((frame <reversi-frame>)) (declare (dylan-results))
  (notify-user "Reversi version 1.0" :owner frame))
