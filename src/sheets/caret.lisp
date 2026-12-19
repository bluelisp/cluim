;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Carets

(in-package #:cluim)

(export '(basic-caret make-caret caret-sheet caret-position set-caret-position
          do-set-caret-position caret-size set-caret-size do-set-caret-size
          caret-visible-p do-show-caret do-hide-caret sheet-caret
          with-caret-position-saved with-caret-hidden))

(defgeneric make-caret (port sheet &key x y width height))
(defgeneric caret-sheet (caret))
(defgeneric caret-position (caret))
(defgeneric set-caret-position (caret x y &key fast-p))
(defgeneric do-set-caret-position (caret x y))
(defgeneric caret-size (caret))
(defgeneric set-caret-size (caret width height))
(defgeneric do-set-caret-size (caret width height))
(defgeneric caret-visible-p (caret))
(defgeneric (setf caret-visible-p) (visible-p caret &key tooltip-p))
(defgeneric do-show-caret (caret &key tooltip-p))
(defgeneric do-hide-caret (caret &key tooltip-p))


(defclass basic-caret (caret)
  ((port :initarg :port :initform nil :reader port :writer (setf %port))
   (sheet :initarg :sheet :initform nil :accessor caret-sheet)
   (x :type integer :initarg :x :initform 0)
   (y :type integer :initarg :y :initform 0)
   (width :type integer :initarg :width :initform 0)
   (height :type integer :initarg :height :initform 0)
   ; Incremented when we hide the caret, 0 => visible
   (hide-count :type integer :initform 0)))

(defmethod display ((caret basic-caret))
  (let ((sheet (caret-sheet caret)))
    (and sheet (display sheet))))

;; The portable implementation tracks state without a native text widget.
(defmethod make-caret (port (sheet sheet) &key (x 0) (y 0) (width 0) (height 0))
  (make-instance 'basic-caret :port port :sheet sheet :x x :y y :width width :height height))

(defmethod do-set-caret-position ((caret basic-caret) x y)
  (declare (ignore x y))
  (values))

(defmethod do-set-caret-size ((caret basic-caret) width height)
  (declare (ignore width height))
  (values))

(defmethod do-show-caret ((caret basic-caret) &key tooltip-p)
  (declare (ignore tooltip-p))
  (values))

(defmethod do-hide-caret ((caret basic-caret) &key tooltip-p)
  (declare (ignore tooltip-p))
  (values))


; Returns X and Y in the coordinate system of the caret's sheet
(defmethod caret-position ((caret basic-caret))
  (with-slots (x y) caret (values x y)))

(defmethod set-caret-position ((caret basic-caret) (x integer) (y integer) &key fast-p)
  (with-slots ((old-x x) (old-y y)) caret
    (unless (and (= old-x x) (= old-y y))
      (unless fast-p                ; do no work if we're trying to be fast
        (do-set-caret-position caret x y))
      (setf old-x x old-y y)))
  (values))


; Returns X and Y in the coordinate system of the caret's sheet
(defmethod caret-size ((caret basic-caret))
  (with-slots (width height) caret (values width height)))

(defmethod set-caret-size ((caret basic-caret) (width integer) (height integer))
  (with-slots ((old-width width) (old-height height)) caret
    (unless (and (= old-width width) (= old-height height))
      (do-set-caret-size caret width height)
      (setf old-width width old-height height)))
  (values))


(defmethod caret-visible-p ((caret basic-caret))
  (zerop (slot-value caret 'hide-count)))

(defmethod (setf caret-visible-p) (visible-p (caret basic-caret) &key tooltip-p)
  (with-slots (hide-count) caret
    (cond (visible-p
           (unless (zerop hide-count)        ; don't let it go negative
             (decf hide-count))
           (do-show-caret caret :tooltip-p tooltip-p))
          (t
           (incf hide-count)
           (do-hide-caret caret :tooltip-p tooltip-p))))
  visible-p)


;/ Carets and sheets

(defmethod sheet-caret ((sheet sheet))
  (slot-value sheet 'caret))

(defmethod (setf sheet-caret) (caret (sheet sheet))
  (check-type caret (or boolean caret))
  (setf (slot-value sheet 'caret) caret))

(defmacro with-caret-position-saved ((sheet) &body body)
  (let ((caret (gensym)) (x (gensym)) (y (gensym)))
    `(let ((,caret (sheet-caret ,sheet)))
       (multiple-value-bind (,x ,y) (and (typep ,caret 'caret) (caret-position ,caret))
         (unwind-protect
              (progn ,@body)
           (when (typep ,caret 'caret)
             (set-caret-position ,caret ,x ,y)))))))

(defmacro with-caret-hidden ((sheet) &body body)
  (let ((caret (gensym)))
    `(let ((,caret (sheet-caret ,sheet)))
       (unwind-protect
            (progn
              (when (typep ,caret 'caret)
                (setf (caret-visible-p ,caret :tooltip-p t) nil))
              ,@body)
         (when (typep ,caret 'caret)
           (setf (caret-visible-p ,caret :tooltip-p t) t))))))
