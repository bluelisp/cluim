;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-test-port-tests)

;/ Test Port

(defclass test-port (basic-port) ())

(defmethod class-for-make-port
    ((type (eql :test)) &rest initargs &key &allow-other-keys)
  (declare (ignore initargs))
  (values 'test-port nil))

(defmethod port-type ((port test-port))
  :test)

(defmethod port-name ((port test-port))
  nil)

(defvar *test-port* nil)

(defun find-test-port ()
  (or *test-port* (setf *test-port* (find-port :server-path (vector :test)))))

(defun find-test-pointer ()
  (port-pointer (find-test-port)))

(defun find-test-frame-manager ()
  (find-frame-manager :port (find-test-port)))

(defclass test-palette (cluim.internals:basic-palette)
  ((port :initarg :port :reader port)))

(defmethod make-palette
    ((port test-port) &key color-p dynamic-p &allow-other-keys)
  (make-instance 'test-palette :port port :color-p color-p :dynamic-p dynamic-p))

(defmethod do-pointer-position
    ((port test-port) (pointer pointer) (sheet sheet))
  (multiple-value-bind (px py) (pointer-position pointer)
    (values px py)))

(defmethod do-set-pointer-position
    ((port test-port) (pointer pointer) (sheet sheet)
     (x integer) (y integer))
  (values))

(defmethod do-set-pointer-cursor
    ((port test-port) (pointer pointer) cursor)
  (check-type cursor cursor)
  cursor)


(defmethod do-set-sheet-cursor
    ((port test-port) (sheet sheet) cursor)
  (check-type cursor cursor)
  cursor)


;/ Test Display

(defmethod initialize-display
    ((port test-port) (display display))
  (let ((region (make-bounding-box 0 0 1000 800)))
    (setf (sheet-region display) region
          (sheet-direct-mirror display) (make-instance 'test-mirror
                                                      :sheet display
                                                      :region region))))


;/ Test Medium

(defclass test-medium (basic-medium)
  ((graphic-operations :reader graphic-operations
                       :initform (make-array 0 :adjustable t :fill-pointer 0))))

(defmethod make-medium
    ((port test-port) (sheet sheet))
  (make-instance 'test-medium
                 :port port :sheet sheet))

(defmethod destroy-medium ((medium test-medium))
  ;--- deallocate all window system resources
  (call-next-method))

(defmethod clear-graphic-operations ((medium test-medium))
  (setf (fill-pointer (graphic-operations medium)) 0))


(defmethod glyph-for-character
    ((port test-port) (char character) (text-style text-style)
     &key font)
  (declare (ignore font))
  (let ((index (char-code char)))
    (values index text-style
            8 0 0 10 8 12)))

(defmethod font-width
    ((text-style text-style) (port test-port) &key character-set)
  (declare (ignore character-set))
  10)

(defmethod font-height
    ((text-style text-style) (port test-port) &key character-set)
  (declare (ignore character-set))
  14)

(defmethod font-ascent
    ((text-style text-style) (port test-port) &key character-set)
  (declare (ignore character-set))
  12)

(defmethod font-descent
    ((text-style text-style) (port test-port) &key character-set)
  (declare (ignore character-set))
  2)

(defmethod text-size
    ((port test-port) (string string)
     &key (text-style +default-text-style+)
          (start 0) end do-newlines do-tabs)
  (declare (ignore text-style do-newlines do-tabs))
  (let ((length (- (or end (length string)) start)))
    (values (* length 8) 12 (* length 8) 0 10)))

(defmethod text-size
    ((port test-port) (string character)
     &key (text-style +default-text-style+)
          (start 0) end do-newlines do-tabs)
  (declare (ignore text-style start end do-newlines do-tabs))
  (values 8 12 8 0 10))


(defmethod beep ((medium test-port))
  (format t "~%Beep!"))


;/ Test Mirrors

(defclass test-mirror (basic-mirror)
  ;---*** slot mirror-sheet, init-keyword: sheet:;
  ((%region :initarg :region :accessor test-mirror-region)))

(defmethod do-make-mirror
    ((port test-port) (sheet mirrored-sheet-mixin))
  ; We're not using a real window system to back this up, so
  ; just jiggle the coordinates so that it looks like we are
  (multiple-value-bind (left top right bottom) (box-edges sheet)
    (let* ((parent (if (sheet-direct-mirror sheet) sheet (sheet-device-parent sheet)))
           (transform (sheet-delta-transform sheet parent)))
      (multiple-value-bind (left top right bottom) (transform-box transform left top right bottom)
        (make-instance 'test-mirror
                       :sheet sheet
                       :region (make-bounding-box left top right bottom))))))

(defmethod destroy-mirror
    ((port test-port) (sheet sheet) (mirror mirror))
  (setf (sheet-direct-mirror sheet) nil))

(defmethod map-mirror
    ((port test-port) (sheet sheet) (mirror mirror))
  t)

(defmethod unmap-mirror
    ((port test-port) (sheet sheet) (mirror mirror))
  nil)

(defmethod raise-mirror
    ((port test-port) (sheet sheet) (mirror mirror)
     &key (activate t))
  (declare (ignore activate))
  t)

(defmethod lower-mirror
    ((port test-port) (sheet sheet) (mirror mirror))
  t)

(defmethod mirror-visible-p
    ((port test-port) (sheet sheet) (mirror mirror))
  t)

(defmethod mirror-edges
    ((port test-port) (sheet sheet) (mirror mirror))
  (box-edges (test-mirror-region mirror)))

(defmethod set-mirror-edges
    ((port test-port) (sheet sheet) (mirror mirror)
     (left integer) (top integer) (right integer) (bottom integer))
  (setf (test-mirror-region mirror)
        (set-box-edges (test-mirror-region mirror) left top right bottom)))


;/ Test Frame Manager

(defclass test-frame-manager (basic-frame-manager) ())

(defmethod make-frame-manager
    ((port test-port)
     &key palette (class 'test-frame-manager) &allow-other-keys)
  (make-instance class :port port :palette palette))


;/ Test panes

(defclass test-pane-mixin
    (standard-input-mixin
     standard-repainting-mixin
     mirrored-sheet-mixin) ())

; The test port uses phony mirrors, so we need to repaint them ourself
(defmethod port-handles-repaint-p
    ((port test-port) (sheet test-pane-mixin))
  nil)

; The test port uses phony mirrors, so we need to repaint them ourself
(defmethod port-handles-repaint-p
    ((port test-port) (sheet drawing-pane))
  nil)


(defclass test-gadget-mixin
    (sheet-with-medium-mixin                ; here to support kludge 'handle-repaint' methods
     test-pane-mixin)
  ((handled-events :reader handled-events
                   :initform (make-array 0 :adjustable t :fill-pointer 0))))

(defmethod record-event ((sheet test-gadget-mixin) (event event))
  (vector-push-extend event (handled-events sheet)))

(defclass test-event-sheet (test-gadget-mixin sheet) ())


(defclass test-top-level-sheet
    (permanent-medium-mixin
     test-pane-mixin
     top-level-sheet)
  ((top-level-sheet-region :initform nil :accessor top-level-sheet-region)))

(defmethod mirror-edges
    ((port test-port) (sheet test-top-level-sheet) (mirror mirror))
  (let ((region (top-level-sheet-region sheet)))
    (if region
        (box-edges region)
        (call-next-method))))

(defmethod class-for-make-pane
    ((framem test-frame-manager) (class (eql 'top-level-sheet)) &key &allow-other-keys)
  (values 'test-top-level-sheet nil))


(defclass test-viewport
    (test-pane-mixin
     viewport
     single-child-composite-pane) ()
  ;; The portable viewport already stores both bars. Unlike it, start without bars.
  (:default-initargs :horizontal-scroll-bar nil :vertical-scroll-bar nil))

(defmethod class-for-make-pane
    ((framem test-frame-manager) (class (eql 'viewport)) &key &allow-other-keys)
  (values 'test-viewport nil))


;/ Make functions

;; Distinguish the port-backed factory from the layout suite's make-test-pane.
(defun make-test-port-pane (class &rest initargs)
  (with-frame-manager ((find-test-frame-manager))
    (apply #'make-pane class initargs)))

(defclass test-frame (simple-frame)
  ((handled-events :reader handled-events
                   :initform (make-array 0 :adjustable t :fill-pointer 0))))

(defmethod record-event ((frame test-frame) (event event))
  (vector-push-extend event (handled-events frame)))

(defun make-test-frame (class &rest args &key (frame-manager (find-test-frame-manager))
                                                   &allow-other-keys)
  (with-frame-manager (frame-manager)
    (let ((frame (apply #'make-instance class :title "Test Frame"
                            :frame-manager frame-manager args)))
      (setf (frame-mapped-p frame) t)
      frame)))


(defun run-test-port-tests ()
  (let* ((port (find-test-port))
         (pointer (find-test-pointer))
         (manager (find-test-frame-manager))
         (display (find-display :port port))
         (palette (make-palette port :color-p t :dynamic-p t))
         (style +default-text-style+))
    (check-true "Port lookup" (eq port (find-port :server-path #(:test))))
    (check-equal "Port type" (port-type port) :test)
    (check-false "Anonymous port" (port-name port))
    (check-true "Palette belongs to port" (eq port (port palette)))
    (check-true "Color palette" (color-palette-p palette))
    (check-true "Dynamic palette" (dynamic-palette-p palette))
    (check-true "Test frame manager" (typep manager 'test-frame-manager))
    (check-true "Manager lookup" (eq manager (find-test-frame-manager)))
    (check-true "Manager port" (eq port (port manager)))
    (check-equal "Display region" (multiple-value-list (box-edges display)) '(0 0 1000 800))
    (check-true "Display mirror" (eq display (mirror-sheet (sheet-direct-mirror display))))
    (multiple-value-bind (x y) (pointer-position pointer)
      (unwind-protect
           (progn
             (set-pointer-position pointer 19 23 :sheet display)
             (check-equal "Pointer coordinates"
                          (multiple-value-list (pointer-position pointer :sheet display)) '(19 23)))
        (set-pointer-position pointer x y)))
    (check-equal "Glyph metrics" (multiple-value-list (glyph-for-character port #\A style))
                 (list (char-code #\A) style 8 0 0 10 8 12))
    (check-equal "Font metrics" (list (font-width style port) (font-height style port)
                                      (font-ascent style port) (font-descent style port))
                 '(10 14 12 2))
    (check-equal "String slice" (multiple-value-list (text-size port "abcde" :start 1 :end 4))
                 '(24 12 24 0 10))
    (check-equal "Character" (multiple-value-list (text-size port #\a)) '(8 12 8 0 10))
    (let ((medium (make-medium port display)))
      (unwind-protect
           (progn
             (vector-push-extend :line (graphic-operations medium))
             (clear-graphic-operations medium)
             (check-equal "Clear graphic operations" (length (graphic-operations medium)) 0))
        (destroy-medium medium)))
    (let* ((sheet (make-test-port-pane 'top-level-sheet :display display
                                      :x 7 :y 11 :width 60 :height 40))
           (viewport (make-test-port-pane 'viewport :child (make-instance 'leaf-pane))))
      (check-true "Top level class" (typep sheet 'test-top-level-sheet))
      (check-true "Viewport class" (typep viewport 'test-viewport))
      (check-false "Port leaves repaint to the pane" (port-handles-repaint-p port sheet))
      (unwind-protect
           (progn
             (add-child display sheet)
             (let ((mirror (make-mirror port sheet)))
               (check-true "Mirror owner" (eq sheet (mirror-sheet mirror)))
               (check-true "Visible mirror" (mirror-visible-p port sheet mirror))
               (check-equal "Mirror in parent coordinates"
                            (multiple-value-list (mirror-edges port sheet mirror)) '(7 11 67 51))
               (set-mirror-edges port sheet mirror 2 3 22 33)
               (check-equal "Changed mirror edges"
                            (multiple-value-list (mirror-edges port sheet mirror)) '(2 3 22 33))
               (setf (top-level-sheet-region sheet) (make-bounding-box 5 6 15 16))
               (check-equal "Top level region override"
                            (multiple-value-list (mirror-edges port sheet mirror)) '(5 6 15 16))))
        (when (eq display (sheet-parent sheet)) (remove-child display sheet)))
      (check-false "Detached sheet mirror" (sheet-direct-mirror sheet))))
  t)
