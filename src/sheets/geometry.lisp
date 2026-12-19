;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ User-level geometry, interacts correctly with layout (later)

(in-package #:cluim)

(export '(sheet-position set-sheet-position sheet-size set-sheet-size
          sheet-edges set-sheet-edges sheet-transform relayout-children relayout-parent
          sheet-laid-out-to-size-p validate-sheet-size))

  ; Simple geometry changes
(defgeneric sheet-position (sheet))
(defgeneric set-sheet-position (sheet x y))
(defgeneric sheet-size (sheet))
(defgeneric set-sheet-size (sheet width height))
(defgeneric sheet-edges (sheet))
(defgeneric set-sheet-edges (sheet left top right bottom))
  ; Geometry propagation
(defgeneric relayout-children (sheet))
(defgeneric relayout-parent (sheet &key width height))

(defgeneric sheet-bounds (sheet))
(defgeneric compose-space (sheet))
(defgeneric allocate-space (sheet x y width height))
(defgeneric sheet-laid-out-to-size-p (sheet width height))
(defgeneric validate-sheet-size (sheet width height))

;; Store the local transform, not an absolute position that goes stale
;; when an ancestor moves. Window coordinates include the root transform.
(defun sheet-to-window (sheet local-x local-y)
  (multiple-value-bind (x y) (transform-position (sheet-transform sheet) local-x local-y)
    (let ((parent (sheet-parent sheet)))
      (if parent (sheet-to-window parent x y) (values x y)))))

(defun window-to-sheet (sheet window-x window-y)
  (let ((parent (sheet-parent sheet)))
    (multiple-value-bind (x y)
        (if parent (window-to-sheet parent window-x window-y) (values window-x window-y))
      (untransform-position (sheet-transform sheet) x y))))

(defmethod sheet-bounds ((sheet sheet))
  (multiple-value-bind (x y) (sheet-to-window sheet 0 0)
    (multiple-value-bind (width height) (sheet-size sheet)
      (values x y width height))))

(defmethod compose-space ((sheet sheet))
  (values (preferred-width sheet) (preferred-height sheet)))

(defun move-sheet-origin (sheet x y)
  (multiple-value-bind (old-x old-y) (sheet-position sheet)
    (unless (and (= old-x x) (= old-y y))
      (setf (sheet-transform sheet)
            (compose-transforms (make-translation-transform (- x old-x) (- y old-y))
                                (sheet-transform sheet))))))

(defun resize-sheet-region (sheet width height)
  (multiple-value-bind (left top) (box-edges sheet)
    (setf (sheet-region sheet)
          (set-box-edges (sheet-region sheet) left top (+ left width) (+ top height)))))

(defmethod allocate-space ((sheet sheet) x y width height)
  (validate-sheet-size sheet width height)
  ;; The portable layout interface supplies absolute window coordinates.
  (let ((parent (sheet-parent sheet)))
    (multiple-value-bind (left top)
        (if parent (window-to-sheet parent x y) (values x y))
      (move-sheet-origin sheet left top)))
  (multiple-value-bind (old-width old-height) (sheet-size sheet)
    (unless (and (= width old-width) (= height old-height))
      (resize-sheet-region sheet width height)))
  (setf (sheet-layed-out-p sheet) t)
  sheet)


; Returns the position of the sheet in the parent's coordinate space
(defmethod sheet-position
    ((sheet sheet))
  (transform-position (sheet-transform sheet) 0 0))

(defmethod set-sheet-position
    ((sheet sheet) x y)
  (multiple-value-bind (width height) (sheet-size sheet)
    (set-sheet-edges sheet x y (+ x width) (+ y height))))

(defmethod sheet-size
    ((sheet sheet))
  (box-size (sheet-region sheet)))

(defmethod set-sheet-size
    ((sheet sheet) width height)
  (multiple-value-bind (x y) (sheet-position sheet)
    (set-sheet-edges sheet x y (+ x width) (+ y height))))

; Returns the edges of the sheet in the parent's coordinate space
; Note that this is different from calling 'box-edges' on a sheet!
(defmethod sheet-edges
    ((sheet sheet))
  (let ((transform (sheet-transform sheet)))
    (multiple-value-bind (left top right bottom) (box-edges sheet)
      (transform-box transform left top right bottom))))

(declaim (ftype function update-all-mirror-positions))
(defmethod set-sheet-edges
    ((sheet sheet) left top right bottom)
  (multiple-value-bind (old-x old-y) (sheet-position sheet)
    ; We would like to use volatile transformations here, but it's
    ; not really safe, since the current implementation of transformations
    ; is likely to cause them to be shared
    (let* ((new-transform (or (/= left old-x) (/= top old-y)))
           (width (- right left))
           (height (- bottom top))
           ; It should be safe to modify the sheet's region, since
           ; each sheet gets a fresh region when it is created
           (new-region (not (sheet-laid-out-to-size-p sheet width height)))) ; might cons a new region...
      (when new-region
        (validate-sheet-size sheet width height))
      (when new-transform
        (move-sheet-origin sheet left top))
        ;---*** Should we do this?  It's intended to move mirrors for
        ;---*** sheets that have been "regrafted" even if their sheet
        ;---*** position has not changed
        ; sheet-direct-mirror(sheet) =>
        ;   update-mirror-transform(port(sheet), sheet, sheet-direct-mirror(sheet));
      (when new-region
        (resize-sheet-region sheet width height)
        (setf (sheet-layed-out-p sheet) t)
        ; We need to relayout the kids only if the region changed.
        ; (Note that full-strength layout will take care of moving mirrors.)
        (relayout-children sheet))
      (when new-transform
        ;--- A new transform could cause any of the mirrors to be incorrectly
        ;--- positioned, so currently we update them all. There must be a more
        ;--- efficient algorithm...
        (update-all-mirror-positions sheet))
      (when (or new-transform new-region)
        (repaint sheet))))
  (values))


(defmethod sheet-laid-out-to-size-p
    ((sheet sheet) width height)
  (multiple-value-bind (old-width old-height) (sheet-size sheet)
    ; We don't need to check 'sheet-layed-out?' here because this
    ; only get called for non-composite sheets
    (and (= width old-width) (= height old-height))))


; On raw sheets, this doesn't need to do anything
(defmethod relayout-children
    ((pane sheet))
  (values))

(defmethod relayout-parent ((sheet sheet) &key width height)
  (let ((parent (sheet-parent sheet)))
    (when parent
      (multiple-value-bind (old-width old-height) (sheet-size parent)
        (if (or width height)
            (set-sheet-size parent (or width old-width) (or height old-height))
            (relayout-children parent)))
      t)))


(defmethod validate-sheet-size
    ((sheet sheet) width height)
  (check-type width (integer 0 *))
  (check-type height (integer 0 *))
  (values))
