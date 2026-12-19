;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

;/ DC classes

(defmethod make-test-instance
    ((class (eql 'contrasting-color)))
  (make-contrasting-colors 5 :k 1))

(defmethod make-test-instance
    ((class (eql 'color-not-found)))
  (make-condition class :color +red+))

(defmethod make-test-instance
    ((class (eql 'palette-full)))
  (make-condition class :palette (make-test-instance 'palette)))

(defmethod make-test-instance
    ((class (eql 'palette)))
  (make-palette (find-test-port)))

(defmethod make-test-instance
    ((class (eql 'dynamic-color)))
  (make-dynamic-color +red+))

(defmethod make-test-instance
    ((class (eql 'pattern)))
  (make-pattern #2A((0 1) (1 0)) (vector +red+ +blue+)))

(defmethod make-test-instance
    ((class (eql 'stencil)))
  (make-stencil #2A((0 1) (1 0))))

(defmethod make-test-instance
    ((class (eql 'device-font)))
  (make-device-font (find-test-port) :test-font))


;/ DUIM-Sheets classes

;; Bind fresh targets for each run, without opening a native display.
(defvar *dummy-sheet*)
(defvar *dummy-pointer*)
(defvar *dummy-frame*)

(defmethod make-test-instance
    ((class (eql 'undefined-text-style-mapping)))
  (make-condition class :port (find-test-port) :text-style +default-text-style+))

(defmethod make-test-instance
    ((class (eql 'button-press-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'button-release-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'double-click-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'key-press-event)))
  (make-instance class :sheet *dummy-sheet* :key-name :a :text "a"))

(defmethod make-test-instance
    ((class (eql 'key-release-event)))
  (make-instance class :sheet *dummy-sheet* :key-name :a :text "a"))

(defmethod make-test-instance
    ((class (eql 'pointer-boundary-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'pointer-drag-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'pointer-enter-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'pointer-exit-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'pointer-motion-event)))
  (make-instance class :sheet *dummy-sheet* :pointer *dummy-pointer* :x 17 :y 23))

(defmethod make-test-instance
    ((class (eql 'port-terminated-event)))
  (make-instance class :frame *dummy-frame*
                 :condition (make-condition 'type-error :expected-type 'string :datum 10)))

(defmethod make-test-instance
    ((class (eql 'timer-event)))
  (make-instance class :frame *dummy-frame*))

(defmethod make-test-instance
    ((class (eql 'window-configuration-event)))
  (make-instance class :sheet *dummy-sheet* :region +everywhere+))

(defmethod make-test-instance
    ((class (eql 'window-repaint-event)))
  (make-instance class :sheet *dummy-sheet* :region +everywhere+))

(defun test-<caret> ()
  ;---*** Fill this in...
  (let ((caret (make-caret (find-test-port) *dummy-sheet* :x 3 :y 4)))
    (check-true "caret owner" (and (typep caret 'caret) (eq (caret-sheet caret) *dummy-sheet*)))
    (check-equal "initial caret position" (multiple-value-list (caret-position caret)) '(3 4))))

(defun test-<clipboard> ()
  ;---*** Fill this in...
  (let* ((port (find-test-port))
         (clipboard (open-clipboard port *dummy-sheet*)))
    (unwind-protect
         (progn
           (check-true "clipboard instance" (typep clipboard 'clipboard))
           (check-true "clipboard sheet" (eq (clipboard-sheet clipboard) *dummy-sheet*)))
      (when clipboard (close-clipboard port clipboard)))))

(defun test-<display> ()
  ;---*** Fill this in...
  (check-true "display is a sheet" (subtypep 'display 'sheet))
  (check-true "port display" (typep (find-display :port (find-test-port)) 'display)))

(defun test-<medium> ()
  ;---*** Fill this in...
  (let ((medium (make-medium (find-test-port) *dummy-sheet*)))
    (unwind-protect
         (progn
           (check-true "medium is drawable" (typep medium '(and medium drawable)))
           (check-true "medium sheet" (eq (medium-sheet medium) *dummy-sheet*)))
      (destroy-medium medium))))

(defun test-<pointer> ()
  ;---*** Fill this in...
  (check-true "pointer instance" (typep *dummy-pointer* 'pointer))
  (check-true "pointer port" (eq (port *dummy-pointer*) (find-test-port))))

(defun test-<port> ()
  ;---*** Fill this in...
  (check-true "portable port" (typep (find-test-port) '(and port abstract-port))))

(defun test-<sheet> ()
  ;---*** Fill this in...
  (check-true "sheet is drawable" (typep *dummy-sheet* 'drawable))
  (allocate-space *dummy-sheet* 7 11 13 17)
  (check-equal "sheet bounds" (multiple-value-list (sheet-bounds *dummy-sheet*)) '(7 11 13 17))
  (check-equal "local sheet region" (multiple-value-list (box-edges (sheet-region *dummy-sheet*)))
               '(0 0 13 17)))

(defun test-<undefined-text-style-mapping> ()
  ;---*** Fill this in...
  (check-true "missing mapping condition"
              (typep (make-test-instance 'undefined-text-style-mapping)
                     '(and undefined-text-style-mapping error))))


;/ Extended Geometry classes

;; The point-based constructors carry the center coordinates in the point.
(defmethod make-test-instance
    ((class (eql 'ellipse)))
  (make-ellipse* (make-point 100 100) 100 100 100 100))

(defmethod make-test-instance
    ((class (eql 'elliptical-arc)))
  (make-elliptical-arc* (make-point 100 100) 100 100 100 100))

(defmethod make-test-instance
    ((class (eql 'line)))
  (make-line* (make-point 0 0) (make-point 100 100)))

(defmethod make-test-instance
    ((class (eql 'polygon)))
  (make-polygon* '()))

(defmethod make-test-instance
    ((class (eql 'polyline)))
  (make-polyline* '()))

(defmethod make-test-instance
    ((class (eql 'rectangle)))
  (make-rectangle* (make-point 0 0) (make-point 100 100)))

;/ Frame classes

(defmethod make-test-instance ((class (eql 'command-table)))
  (make-instance class :name :test-instance))
