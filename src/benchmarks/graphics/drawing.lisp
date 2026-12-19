;;; Module:    duim-graphics-benchmarks
;;; Author:    Andy Armstrong, Shri Amit
;;; Synopsis:  Benchmarking of basic drawing operations
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(defpackage #:cluim.benchmarks
  (:use #:cl #:cluim)
  (:export #:run-drawing-benchmark #:start-drawing-benchmark))

(in-package #:cluim.benchmarks)

(defparameter $colors (vector +red+ +green+ +blue+ +black+))

(deftype <coordinates> () 'simple-vector)
(deftype <colors> () 'simple-vector)

(defparameter $drawing-operations (make-array 0 :adjustable t :fill-pointer 0))

(defclass <graphics-state> ()
  ((%color :initform +red+ :accessor %color
           :initarg :color)
   (%thickness :type (integer 0 *) :initform 1 :accessor %thickness
               :initarg :thickness)
   (%filled? :type boolean :initform nil :accessor %filled?
             :initarg :filled)))

(defclass <graphics-info> ()
  ((%state :type <graphics-state> :reader %state
           :initarg :state :initform (error "Missing :state"))
   (%count :type (integer 0 *) :reader %count
           :initarg :count :initform (error "Missing :count"))
   (%colors :type (or null <colors>) :initform nil :accessor %colors
            :initarg :colors)))

(defgeneric compute-random-colors (count))

(defmethod initialize-instance :after ((info <graphics-info>) &key)
  (let ((count (%count info)))
    (setf (%colors info) (compute-random-colors count))))

(defun install-drawing-benchmark (class title)
  (vector-push-extend (cons title class) $drawing-operations))

(defun drawing-operation-name (class)
  (loop for pair across $drawing-operations
        when (eq (cdr pair) class)
          return (car pair)))

(defclass <graphics-drawing-pane> (drawing-pane)
  ((%info :type (or null <graphics-info>) :initform nil :accessor %info)))

(defmethod invalidate-graphics-info ((pane <graphics-drawing-pane>))
  (setf (%info pane) nil)
;  pane.%info := old-info & make(object-class(old-info), count: old-info.%count)
)

; When the rectangle resizes then force the coordinates to be recomputed
; so that they fill the new space.
(defmethod allocate-space :after
    ((pane <graphics-drawing-pane>) x y width height)
  (declare (ignore x y width height))
  (invalidate-graphics-info pane))

; Returns max random coordinates based on the width and height
; of the drawing pane
(defmethod compute-random-coordinates
    ((nrects integer) (width integer) (height integer) &key (points 2))
  (check-type points (integer 1 *))
  (let* ((size (* points 2))
         (ncoords (* nrects size))
         (coordinates (make-array ncoords)))
    (loop for i from 0 below ncoords by size do
      (loop for j from 0 below size by 2 do
        (setf (aref coordinates (+ i j 0)) (random width)
              (aref coordinates (+ i j 1)) (random height))))
    coordinates))

; Returns max random coordinates based on the width and height
; of the drawing pane
; CL: this second routine actually selects colors from the palette.
(defmethod compute-random-colors ((count integer))
  (let ((colors (make-array count))
        (different-colors (length $colors)))
    (loop for i from 0 below count do
      (setf (aref colors i) (aref $colors (random different-colors))))
    colors))

(defgeneric draw-graphics (pane medium info))
(defgeneric %graphics-class (frame))

(defun allocated-bytes ()
  #+sbcl (sb-ext:get-bytes-consed)
  #+ccl (ccl::total-bytes-allocated)
  #-(or sbcl ccl) nil)

; The main display function to draw the rectangles with various
; options
(defmethod draw-benchmark-graphics
    ((pane <graphics-drawing-pane>) (medium medium) region)
  (declare (ignore region))
  (let ((frame (sheet-frame pane)))
    (multiple-value-bind (x y width height) (sheet-bounds pane)
      (declare (ignore x y))
      (when (or (zerop width) (zerop height))
        (return-from draw-benchmark-graphics 0))
      (let* ((graphics-class (%graphics-class frame))
             (info (or (%info pane)
                       (setf (%info pane)
                             (make-instance graphics-class
                                            :count (%count frame)
                                            :state (%state frame)
                                            :width width :height height))))
             (count (%count info)))

        ; Keep CPU profiling separate from the public elapsed wall time.
        (let ((before (allocated-bytes))
              (cpu (get-internal-run-time))
              (start (get-internal-real-time)))
          (draw-graphics pane medium info)
          (let* ((elapsed (- (get-internal-real-time) start))
                 (ticks (- (get-internal-run-time) cpu))
                 (allocation (and before (- (allocated-bytes) before)))
                 (rate (if (zerop ticks) "N/A"
                           (floor (* count internal-time-units-per-second) ticks))))
            (setf (frame-status-message frame)
                  (format nil "~A ~A/second, allocated ~A"
                          rate
                          (string-downcase (drawing-operation-name graphics-class))
                          (cond ((null allocation) "unknown")
                                ((< allocation (* 10 1024))
                                 (format nil "~D bytes" allocation))
                                ((< allocation (* 10 1024 1024))
                                 (format nil "~D Kbytes" (floor allocation 1024)))
                                (t
                                 (format nil "~D Mbytes" (floor allocation (* 1024 1024)))))))
            (/ elapsed internal-time-units-per-second)))))))


;/ drawing-benchmark-definer

(defmacro define-drawing-benchmark (class title points &body body)
  (let ((name (intern (format nil "<~A-INFO>" class))))
    `(progn
       (defclass ,name (<graphics-info>)
         ((%coordinates :type (or null <coordinates>) :initform nil
                        :accessor %coordinates :initarg :coordinates)))

       (defmethod initialize-instance :after
           ((info ,name) &key width height)
         (setf (%coordinates info)
               (compute-random-coordinates (%count info) width height :points ,points)))

       (defmethod draw-graphics
           ((pane <graphics-drawing-pane>) (medium medium) (info ,name))
         (let* ((coordinates (%coordinates info))
                (colors (%colors info))
                (ncoords (length coordinates))
                (points (* ,points 2))
                (state (%state info))
                (color (%color state))
                (thickness (%thickness state))
                (filled? (%filled? state))
                (pen (make-pen :width thickness)))
           (declare (ignorable filled?))
           (cond ((eq color :random)
                  (loop for i from 0 below ncoords by points
                        for color across colors do
                    (with-drawing-options (medium :brush color :pen pen)
                      ,@body)))
                 (t
                  (with-drawing-options (medium :brush color :pen pen)
                    (loop for i from 0 below ncoords by points do
                      ,@body))))))

       (install-drawing-benchmark ',name ,title))))

; CL: the portable medium decomposes these designs into lines and rectangles.
(define-drawing-benchmark ellipse "Ellipse" 2
  (draw-design medium
               (funcall (if filled? #'make-ellipse #'make-elliptical-arc)
                        (aref coordinates (+ i 0))
                        (aref coordinates (+ i 1))
                        (aref coordinates (+ i 2)) 0
                        0 (aref coordinates (+ i 3)))))

(define-drawing-benchmark line "Line" 2
  (draw-line medium
            (aref coordinates (+ i 0))
            (aref coordinates (+ i 1))
            (aref coordinates (+ i 2))
            (aref coordinates (+ i 3))))

(define-drawing-benchmark point "Point" 1
  (draw-design medium
               (make-point (aref coordinates (+ i 0))
                           (aref coordinates (+ i 1)))))

(define-drawing-benchmark rectangle "Rectangle" 2
  (draw-rectangle medium
                 (aref coordinates (+ i 0))
                 (aref coordinates (+ i 1))
                 (aref coordinates (+ i 2))
                 (aref coordinates (+ i 3))
                 :filled filled?))

(define-drawing-benchmark triangle "Triangle" 3
  (let ((vertices (subseq coordinates i (+ i 6))))
    (if filled?
        (draw-design medium (make-polygon vertices))
        (draw-polygon medium vertices))))


;/ Frame

(defconstant $default-drawing-operation '<rectangle-info>)

(defclass <basic-drawing-benchmark-frame> (simple-frame)
  ((%state :initform (make-instance '<graphics-state>) :initarg :graphics-state :reader %state)
   (%count :initform 10 :initarg :number :accessor %count)
   (%graphics-class :initform $default-drawing-operation
                    :initarg :graphics-class :accessor %graphics-class)
   (drawing-pane :reader benchmark-drawing-pane
                 :initform (make-instance '<graphics-drawing-pane> :width 500 :height 300
                                          :display-function #'draw-benchmark-graphics))
   (status-message :initform "" :accessor frame-status-message))
  (:default-initargs :title "Basic Drawing"))

(defmethod (setf frame-status-message) :after (message (frame <basic-drawing-benchmark-frame>))
  (when (frame-status-bar frame)
    (setf (gadget-label (frame-status-bar frame)) message)))

(defun drawing-benchmark-layout (frame)
  (let ((pane (benchmark-drawing-pane frame))
        (state (%state frame)))
    (flet ((choice (class items value callback)
             (make-pane class :items items :value value :label-key #'car :value-key #'cdr
                              :value-changed-callback callback))
           (redraw ()
             (invalidate-graphics-info pane)
             (repaint pane)))
      (let* ((shape (choice 'option-box $drawing-operations (%graphics-class frame)
                            (lambda (gadget)
                              (setf (%graphics-class frame) (gadget-value gadget))
                              (redraw))))
             (colors (list (cons "Red" +red+) (cons "Blue" +blue+)
                           (cons "Black" +black+) (cons "Random" :random)))
             (color (choice 'radio-box colors (%color state)
                            (lambda (gadget)
                              (setf (%color state) (gadget-value gadget))
                              (repaint pane))))
             (filled (choice 'radio-box '(("Yes" . t) ("No" . nil)) (%filled? state)
                             (lambda (gadget)
                               (setf (%filled? state) (gadget-value gadget))
                               (repaint pane))))
             (thickness (make-pane 'spin-box :items '(0 1 2 3) :value (%thickness state)
                                   :value-changed-callback
                                   (lambda (gadget)
                                     (setf (%thickness state) (gadget-value gadget))
                                     (repaint pane))))
             (count (make-pane 'text-field :value (%count frame) :value-type 'integer
                               :value-changed-callback
                               (lambda (gadget)
                                 (let ((value (gadget-value gadget)))
                                   (if (typep value '(integer 0 *))
                                       (progn (setf (%count frame) value) (redraw))
                                       (setf (gadget-value gadget) (%count frame)))))))
             (controls (make-instance 'table-layout :columns 2 :x-spacing 10 :y-spacing 2
                                      :children (loop for label in '("Shape" "Color" "Filled" "Thickness" "Count")
                                                      for control in (list shape color filled thickness count)
                                                      append (list (make-pane 'label :label label) control)))))
        (make-instance 'column-layout :y-spacing 8
                       :children (list controls (make-pane 'border :type :sunken :child pane)))))))

(defmethod initialize-instance :after ((frame <basic-drawing-benchmark-frame>) &key interactive)
  (setf (frame-layout frame) (if interactive (drawing-benchmark-layout frame)
                                (benchmark-drawing-pane frame)))
  (when interactive
    (setf (frame-status-bar frame) (make-pane 'status-bar))))

(defun start-drawing-benchmark (&key (port (default-port)))
  "Open the drawing benchmark using the selected CLUIM port."
  (let ((manager (find-frame-manager :port port)))
    (with-frame-manager (manager)
      (start-frame (make-instance '<basic-drawing-benchmark-frame>
                                  :interactive t :frame-manager manager)
                   :port port))))

(defun run-drawing-benchmark (&key (count 10000) (medium (make-recording-medium))
                                   (operation :rectangle) (color +red+) (thickness 1) filled)
  "Return elapsed seconds and the target medium. The default measures recording, not X11 throughput.
OPERATION names a registered shape. Ellipses and triangles can emit multiple records."
  (check-type count (integer 0 *))
  (check-type thickness (integer 0 *))
  (let* ((entry (or (find operation $drawing-operations :key #'car :test #'string-equal)
                    (error "Unknown drawing operation ~S" operation)))
         (state (make-instance '<graphics-state> :color color :thickness thickness :filled filled))
         (frame (make-instance '<basic-drawing-benchmark-frame>
                               :graphics-state state :number count :graphics-class (cdr entry))))
    (relayout-frame frame)
    (values (draw-benchmark-graphics (benchmark-drawing-pane frame) medium +everywhere+) medium)))
