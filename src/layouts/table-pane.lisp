;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(table-layout table-contents table-rows table-columns tabling
          grid-layout cell-space-requirement))

;/ Table panes

(defclass table-layout (layout-border-mixin horizontal-layout-mixin vertical-layout-mixin layout-pane)
  ((cells :initform (make-array '(0 0)) :reader table-cells)
   (rows :initarg :rows :initform nil)
   (columns :initarg :columns :initform nil)
   (row-space-requirements :initform nil :accessor %row-space-requirements)
   (cell-space-requirements :initform nil :accessor %cell-space-requirements))
  (:default-initargs :accepts-focus-p nil))

(defun table-rows (table) (array-dimension (table-cells table) 0))
(defun table-columns (table) (array-dimension (table-cells table) 1))

(defun copy-table-cells (cells)
  (let ((copy (make-array (array-dimensions cells))))
    (dotimes (i (array-total-size cells) copy)
      (setf (row-major-aref copy i) (row-major-aref cells i)))))

(defun table-contents (table)
  "Return a shallow snapshot; mutating the array cannot change sheet ownership."
  (copy-table-cells (table-cells table)))

(defgeneric (setf table-contents) (contents table))

(defmethod initialize-instance :around ((table table-layout) &rest options
                                        &key (contents nil contents-p) (children nil children-p)
                                          rows columns &allow-other-keys)
  ; Either the contents should be a sequence of sequences of sheets,
  ; or supply children with a number of rows and columns
  (when (and contents-p children-p)
    (error "You can't supply both contents and children to a table pane"))
  ;; Let the ordinary child setter install parent links once dimensions are known.
  ;; Keep :CONTENTS in OPTIONS for subclasses that retain the supplied sequence.
  (remf options :children)
  (apply #'call-next-method table options)
  ; Compute size of contents array and allocate it
  (cond (children
         (check-type rows (or null (integer 1 *)))
         (check-type columns (or null (integer 1 *)))
         (cond (rows (setf columns (or columns (ceiling (length children) rows))))
               (columns (setf rows (ceiling (length children) columns)))
               (t (error "You must supply either rows or columns for table panes"))))
        (contents-p
         (etypecase contents
           (sequence
            (setf rows (length contents)
                  columns (if (zerop rows)
                              0                ; he asked for a useless table
                              (reduce #'max contents :key #'length :initial-value 0))))
           ((array * (* *))
            (setf rows (array-dimension contents 0)
                  columns (array-dimension contents 1)))))
        (t (setf rows (or rows 0) columns (or columns 0))))
  (check-type rows (integer 0 *))        ; tighten up the types
  (check-type columns (integer 0 *))
  (cond (children
         ; Initialize contents from a sequence of children
         (setf (sheet-children table) children))
        (contents-p
         (etypecase contents
           (sequence
            ; Initialize children nested sequence of contents
            (let ((cells (make-array (list rows columns) :initial-element nil)))
              (loop for row-cells in (coerce contents 'list)        ; a row of panes, that is...
                    for row from 0 do
                (loop for cell in (coerce row-cells 'list)                ; a cell is one pane in a row
                      for column from 0 do
                  (setf (aref cells row column) cell)))
              (setf (table-contents table) cells)))
           ((array * (* *))
            ; Initialize children from a contents array
            (setf (table-contents table) contents))))
        (t (setf (slot-value table 'cells) (make-array (list rows columns) :initial-element nil))))
  table)

; Don't change the order of the sheets, because that will break the layout
; Note that 'raise-sheet' will arrange to raise mirrors, which is OK
(defmethod do-raise-sheet ((parent table-layout) (sheet sheet) &key activate)
  (declare (ignore activate))
  nil)

(defmethod (setf table-contents) (contents (table table-layout))
  (check-type contents (array * (* *)))
  (let ((cells (copy-table-cells contents)))
    ;; Preserve holes without bypassing the ownership checks in SHEET-CHILDREN.
    (setf (slot-value table 'rows) (array-dimension cells 0)
          (slot-value table 'columns) (array-dimension cells 1))
    (setf (sheet-children table)
          (loop for i below (array-total-size cells)
                for child = (row-major-aref cells i) when child collect child))
    (setf (slot-value table 'cells) cells))
  contents)

(defmethod (setf sheet-children) (children (table table-layout))
  (with-slots (rows columns cells) table
    (let* ((n (length children))
           (nr (or rows (and columns (plusp columns) (ceiling n columns))))
           (nc (or columns (and rows (plusp rows) (ceiling n rows)))))
      (unless (and nr nc)
        (error "You must supply either rows or columns for table panes"))
      (when (> n (* nr nc))
        (error "You are giving too many children to ~S" table))
      (let ((new (make-array (list nr nc) :initial-element nil)))
        (loop for child in (coerce children 'list) for i from 0 do
          (setf (row-major-aref new i) child))
        (call-next-method)
        (setf rows nr columns nc cells new (sheet-layed-out-p table) nil))))
  children)

(defun table-end-position (table)
  (let* ((contents (table-cells table)) (ncells (array-total-size contents)))
    ; Finds the first empty cell at the _end_ of the table
    (loop for index downfrom (1- ncells) to 0
          when (row-major-aref contents index)
            return (if (< index (1- ncells)) (1+ index) (error "The table pane ~S is full" table))
          ; If the table is empty, the last shall be the first
          finally (return 0))))

(defmethod do-add-child ((table table-layout) (child sheet)
                         &key (index :end) row column &allow-other-keys)
  ;; Use row-major order consistently, including rectangular tables with holes.
  (let* ((contents (table-cells table))
         (i (cond ((and row column) (array-row-major-index contents row column))
                  ((or row column) (error "Supply both row and column"))
                  ((eq index :start) 0)
                  ((eq index :end) (table-end-position table))
                  (t index))))
    (when (row-major-aref contents i)
      (error "Attempting to replace an existing child in ~S using ADD-CHILD" table))
    (call-next-method table child :index (loop for j below i count (row-major-aref contents j)))
    (setf (row-major-aref contents i) child))
  (values))

(declaim (ftype function find-table-child))
(defmethod do-remove-child ((table table-layout) (child sheet))
  (let ((contents (table-cells table)))
    (multiple-value-bind (row col) (find-table-child contents child)
      (call-next-method)
      (when row (setf (aref contents row col) nil))))
  (values))

(defmethod do-replace-child ((table table-layout) (old-child sheet) (new-child sheet))
  (let ((contents (table-cells table)))
    (multiple-value-bind (row col) (find-table-child contents old-child)
      (call-next-method)
      (setf (aref contents row col) new-child)))
  (values))

(defun find-table-child (contents child)
  (loop for i below (array-total-size contents)
        when (eq child (row-major-aref contents i))
          return (floor i (array-dimension contents 1))
        finally (return (values nil nil))))


; Options can be any of the pane sizing options
; Note that this has no syntax
(defmacro tabling ((&rest options) &body contents)
  `(make-instance 'table-layout :children (vector ,@contents) ,@options))

(defmethod do-compose-space ((table table-layout) &key width height)
  (let ((contents (table-contents table)))
    (if (zerop (array-total-size contents))
        (default-space-requirement table :width width :height height)
        (let ((nrows (array-dimension contents 0))
              (ncols (array-dimension contents 1))
              ; Overall preferred/min/max width and height
              (ow 0) (omin-w 0) (omax-w 0)
              (oh 0) (omin-h 0) (omax-h 0)
              (row-srs (make-array 0 :adjustable t :fill-pointer 0))
              (cell-srs (make-array 0 :adjustable t :fill-pointer 0)))
          ; Iterate over the rows, determining the height of each
          (dotimes (row nrows)
            (let ((row-height 0) (min-height 0) (max-height 0))
              (dotimes (cell ncols)
                (let ((item (aref contents row cell)))
                  (when (and item (not (sheet-withdrawn-p item)))
                    (let ((space-req (pane-space-requirement item)))
                      (multiple-value-bind (w w- w+ h h- h+)
                          (space-requirement-components item space-req)
                        (declare (ignore w w- w+))
                        ; Max the heights
                        (setf row-height (max row-height h)
                              min-height (max min-height h-))
                        ; That max height of the row is the largest max height
                        ; for any cell in the row
                        (setf max-height (max max-height h+)))))))
              (vector-push-extend
               (make-space-requirement
                :width 0 :height row-height
                :min-height min-height :max-height max-height)
               row-srs)
              ; Add the heights
              (incf oh row-height)
              (incf omin-h min-height)
              (incf omax-h max-height)))
          (setf (%row-space-requirements table) row-srs)
          ; Iterate over the cells determing the widths of each
          (dotimes (cell ncols)
            (let ((cell-width 0) (min-width 0) (max-width 0))
              (dotimes (row nrows)
                (let ((item (aref contents row cell)))
                  (when (and item (not (sheet-withdrawn-p item)))
                    (let ((space-req (pane-space-requirement item)))
                      (multiple-value-bind (w w- w+ h h- h+)
                          (space-requirement-components item space-req)
                        (declare (ignore h h- h+))
                        ; Max the widths
                        (setf cell-width (max cell-width w)
                              min-width (max min-width w-))
                        ; That max width of the column is the largest max height
                        ; for any cell in the column
                        (setf max-width (max max-width w+)))))))
              (vector-push-extend
               (make-space-requirement
                :width cell-width :min-width min-width :max-width max-width :height 0)
               cell-srs)
              (incf ow cell-width)
              (incf omin-w min-width)
              (incf omax-w max-width)))
          (let* ((border*2 (* (layout-border table) 2))
                 (total-x-spacing (+ (* (layout-x-spacing table) (1- ncols)) border*2))
                 (total-y-spacing (+ (* (layout-y-spacing table) (1- nrows)) border*2)))
            (incf ow total-x-spacing)
            (incf omin-w total-x-spacing)
            (incf omax-w total-x-spacing)
            (incf oh total-y-spacing)
            (incf omin-h total-y-spacing)
            (incf omax-h total-y-spacing)
            (when width
              (setf ow (max omin-w (min width omax-w))))
            (when height
              (setf oh (max omin-h (min height omax-h))))
            (setf (%cell-space-requirements table) cell-srs)
            (make-space-requirement
             :width ow :min-width omin-w :max-width omax-w
             :height oh :min-height omin-h :max-height omax-h))))))

(defun table-two-value-only-sheet-p (sheet)
  ;; Legacy two-value COMPOSE-SPACE panes fill their tracks on axes without
  ;; explicit constraints. DO-COMPOSE-SPACE panes always use min/max.
  (eq (first (compute-applicable-methods #'do-compose-space (list sheet)))
      (find-method #'do-compose-space '() (list (find-class 'sheet)))))

(defmethod do-allocate-space ((table table-layout) width height)
  (let ((contents (table-contents table)))
    (unless (zerop (array-total-size contents))
      (let* ((space-req (pane-space-requirement table :width width :height height))
             (nrows (array-dimension contents 0))
             (ncols (array-dimension contents 1))
             (x-spacing (layout-x-spacing table))
             (y-spacing (layout-y-spacing table))
             (border (layout-border table))
             (total-x-spacing (* x-spacing (1- ncols)))
             (total-y-spacing (* y-spacing (1- nrows)))
             ;; CL: distribute only the inner extent, not the two borders.
             (row-heights
               (compose-space-for-items
                table (- height total-y-spacing (* 2 border)) space-req (%row-space-requirements table)
                #'space-requirement-height #'space-requirement-min-height
                #'space-requirement-max-height #'identity
                :ratios (layout-y-ratios table)))
             (cell-widths
               (compose-space-for-items
                table (- width total-x-spacing (* 2 border)) space-req (%cell-space-requirements table)
                #'space-requirement-width #'space-requirement-min-width
                #'space-requirement-max-width #'identity
                :ratios (layout-x-ratios table)))
             (y border))
        (loop for row below nrows
              for row-height across row-heights do
          (let ((x border))
            (loop for cell below ncols
                  for cell-width across cell-widths do
              (let ((item (aref contents row cell)))
                (when (and item (not (sheet-withdrawn-p item)))
                  (let ((item-space
                          (pane-space-requirement item :width cell-width :height row-height)))
                    (multiple-value-bind (w w- w+ h h- h+)
                        (space-requirement-components item item-space)
                      (declare (ignore w h))
                      (let* ((two-value-only (table-two-value-only-sheet-p item))
                             (explicit (and two-value-only (explicit-space-requirement item)))
                             (item-width (if (and two-value-only (not explicit)
                                                  (not (sheet-force-fixed-width-p item))
                                                  (not (plusp (or (slot-value item 'min-width) 0)))
                                                  (not (slot-value item 'max-width)))
                                             cell-width (constrain-size cell-width w- w+)))
                             (item-height (if (and two-value-only (not explicit)
                                                   (not (sheet-force-fixed-height-p item))
                                                   (not (plusp (or (slot-value item 'min-height) 0)))
                                                   (not (slot-value item 'max-height)))
                                              row-height (constrain-size row-height h- h+)))
                             (aligned-x
                               (layout-align-sheet-x
                                table item x (+ x (- cell-width item-width)) :key cell))
                             (aligned-y
                               (layout-align-sheet-y
                                table item y (+ y (- row-height item-height)) :key row)))
                        (set-sheet-edges
                         item aligned-x aligned-y
                         ; Ensure end cells stay within table
                         (max aligned-x (min (+ aligned-x item-width) width))
                         (max aligned-y (min (+ aligned-y item-height) height))))))))
              (incf x (+ cell-width x-spacing))))
          (incf y (+ row-height y-spacing)))))))


;/ Default implementation

(defclass table-layout-pane (table-layout) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'table-layout)) &key &allow-other-keys)
  (values 'table-layout-pane nil))


;/ Grid panes

(defclass grid-layout (table-layout)
  ((cell-space-requirement :initarg :cell-space-requirement
                           :reader cell-space-requirement)))

(defmethod initialize-instance :after ((grid grid-layout) &key)
  (unless (slot-boundp grid 'cell-space-requirement)
    (error "You must supply a cell space requirement for grid panes"))
  (check-type (slot-value grid 'cell-space-requirement) space-requirement))

(defmethod do-compose-space ((grid grid-layout) &key width height)
  (let ((contents (table-contents grid)))
    (if (zerop (array-total-size contents))
        (default-space-requirement grid :width width :height height)
        (let ((nrows (array-dimension contents 0))
              (ncols (array-dimension contents 1)))
          (let* ((border*2 (* (layout-border grid) 2))
                 (total-x-spacing (+ (* (layout-x-spacing grid) (1- ncols)) border*2))
                 (total-y-spacing (+ (* (layout-y-spacing grid) (1- nrows)) border*2)))
            (multiple-value-bind (cell-width min-width max-width
                                  cell-height min-height max-height)
                (space-requirement-components grid (cell-space-requirement grid))
              ;; CL: complete both min and max aggregates; the upstream source
              ;; accidentally assigned each maximum aggregate to its minimum.
              (let ((ow (+ (* cell-width ncols) total-x-spacing))
                    (omin-w (+ (* min-width ncols) total-x-spacing))
                    (omax-w (+ (* max-width ncols) total-x-spacing))
                    (oh (+ (* cell-height nrows) total-y-spacing))
                    (omin-h (+ (* min-height nrows) total-y-spacing))
                    (omax-h (+ (* max-height nrows) total-y-spacing)))
                (make-space-requirement
                 :width ow :min-width omin-w :max-width omax-w
                 :height oh :min-height omin-h :max-height omax-h))))))))

(defmethod do-allocate-space ((grid grid-layout) width height)
  (declare (ignore width height))
  (let ((contents (table-contents grid)))
    (unless (zerop (array-total-size contents))
      (let ((nrows (array-dimension contents 0))
            (ncols (array-dimension contents 1))
            (border (layout-border grid))
            (x-spacing (layout-x-spacing grid))
            (y-spacing (layout-y-spacing grid)))
        (multiple-value-bind (cell-width min-width max-width
                              cell-height min-height max-height)
            (space-requirement-components grid (cell-space-requirement grid))
          (declare (ignore min-width max-width min-height max-height))
          ;--- This should give extra space to the cell, obeying min and max sizes
          ;; Match Dylan: the bounds describe the grid's aggregate requirement;
          ;; allocation still uses each cell's preferred dimensions.
          (let ((y border))
            (dotimes (row nrows)
              (let ((x border))
                (dotimes (cell ncols)
                  (let ((item (aref contents row cell)))
                    (when (and item (not (sheet-withdrawn-p item)))
                      (set-sheet-edges item x y (+ x cell-width) (+ y cell-height))))
                  (incf x (+ cell-width x-spacing))))
              (incf y (+ cell-height y-spacing)))))))))


;/ Default implementation

(defclass grid-layout-pane (grid-layout) ()
  (:default-initargs :accepts-focus-p nil))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'grid-layout)) &key &allow-other-keys)
  (values 'grid-layout-pane nil))
