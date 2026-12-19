;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Table formatting

(export '(table-record row-record column-record cell-record formatted-table-layout
          table-x-spacing table-y-spacing equalize-column-widths-p row-table-p
          cell-align-x cell-align-y cell-minimum-width cell-minimum-height
          formatting-table do-formatting-table formatting-row do-formatting-row
          formatting-column do-formatting-column formatting-cell do-formatting-cell
          do-table-rows-or-columns do-table-rows do-table-columns do-table-cells
          layout-table layout-multiple-columns))

; Table output record
(defclass table-record (sequence-record)
  ((x-spacing :initarg :x-spacing :initform 0 :reader table-x-spacing)
   (y-spacing :initarg :y-spacing :initform 0 :reader table-y-spacing)
   (equalize-column-widths :initarg :equalize-column-widths
                           :initarg :equalize-column-widths? :initform nil
                           :reader equalize-column-widths-p)
   (row-table :initform :unknown :accessor %row-table-p)
   (layout :initform nil :accessor formatted-table-layout)))

; Skip the 'update-region-for-new-child', because we're going to do
; layout and 'recompute-region' right away
;; Parent ownership is still installed.
(defmethod note-child-added :after ((record table-record) (child output-record))
  (declare (ignore child))
  (setf (%row-table-p record) :unknown))

(defgeneric match-output-records (record &key &allow-other-keys))
(defmethod match-output-records
    ((record table-record)
     &key (x-spacing 0) (y-spacing 0) equalize-column-widths
       (equalize-column-widths? equalize-column-widths) &allow-other-keys)
  ; Reset this to the unknown state in case the table is changing
  ; from a row table to a column table (or vice-versa)
  (setf (%row-table-p record) :unknown)
  (and (eql (table-x-spacing record) x-spacing)
       (eql (table-y-spacing record) y-spacing)
       (eql (equalize-column-widths-p record) equalize-column-widths?)))

(defgeneric do-table-rows-or-columns (function table))
(defgeneric row-table-p (table))

; Row output record
(defclass row-record (sequence-record) ())

; Column output record
(defclass column-record (sequence-record) ())

(defmethod row-table-p ((table table-record))
  (when (eq (%row-table-p table) :unknown)
    ; Find the first row or column
    (do-table-rows-or-columns
     (lambda (record)
       (setf (%row-table-p table) (typep record 'row-record))
       (return-from row-table-p (%row-table-p table)))
     table)
    (when (eq (%row-table-p table) :unknown) (setf (%row-table-p table) nil)))
  (%row-table-p table))

; Cell output record
(defclass cell-record (sequence-record)
  ((align-x :initarg :align-x :initform :left :reader cell-align-x)
   (align-y :initarg :align-y :initform :top :reader cell-align-y)
   (min-width :initarg :min-width :initform 0 :reader cell-minimum-width)
   (min-height :initarg :min-height :initform 0 :reader cell-minimum-height)
   (column-width :initform 0 :accessor cell-column-width)
   (renderer :initarg :renderer :initform nil :accessor cell-renderer)))

(defmethod initialize-instance :after ((cell cell-record) &key)
  (with-slots (align-x align-y min-width min-height) cell
    (check-type align-x (member :left :center :right))
    (check-type align-y (member :top :center :bottom))
    (check-type min-width (integer 0 *))
    (check-type min-height (integer 0 *))))

(defmethod match-output-records
    ((record cell-record)
     &key (align-x :left) (align-y :top) (min-width 0) (min-height 0) &allow-other-keys)
  (and (eq (cell-align-x record) align-x)
       (eq (cell-align-y record) align-y)
       (eql (cell-minimum-width record) min-width)
       (eql (cell-minimum-height record) min-height)))


;/ Walking table structure

(defgeneric do-table-elements (function record type))
(defgeneric do-table-elements-1 (function record type))

(defmethod do-table-rows-or-columns (function (table table-record))
  (do-table-elements function table '(or row-record column-record)))

(defun do-table-rows (function table)
  (do-table-elements function table 'row-record))

(defun do-table-columns (function table)
  (do-table-elements function table 'column-record))

(defun do-table-cells (function row-or-column)
  (do-table-elements function row-or-column 'cell-record))

(defmethod do-table-elements (function (record sequence-record) type)
  ; FUNCTION is applied to each child of type TYPE.  Error checking is
  ; done to verify that the children are, in fact, of type TYPE.
  (map nil (lambda (child) (do-table-elements-1 function child type))
       (output-record-children record)))

(defmethod do-table-elements-1 (function (record sequence-record) type)
  (cond ((typep record type) (funcall function record))
        ((typep record '(or row-record column-record cell-record))
         (error "Expected a record of type ~S, got ~S" type record))
        ; Just recurse into this guy, including presentations around cells.
        (t
         ; Just recurse into this guy
         (do-table-elements function record type))))

(defmethod do-table-elements-1 (function (record output-record) type)
  (declare (ignore function))
  (error "Expected a record of type ~S, but this is not a table component" type))


;/ Table formatting engine

(defmethod compose-space ((cell cell-record))
  (multiple-value-bind (width height) (call-next-method)
    (values (max width (cell-minimum-width cell) (cell-column-width cell))
            (max height (cell-minimum-height cell)))))

(defun collect-elements (walker record)
  (let ((elements nil))
    (funcall walker (lambda (element) (push element elements)) record)
    (nreverse elements)))

(defun render-cell (cell medium)
  ;; Draw in the cell's local coordinates. Its transform already positions
  ;; the contents in the table for both replay and selection.
  (when (cell-renderer cell)
    (multiple-value-bind (left top) (box-position cell)
      (let* ((dx (- (box-width cell) (preferred-width cell)))
             (dy (- (box-height cell) (preferred-height cell)))
             ;; The cell is already in its parent. Do not append it again.
             (target (make-recording-medium :history cell :metrics medium)))
        (funcall (cell-renderer cell) target
                 (+ left (ecase (cell-align-x cell)
                           (:left 0) (:right dx) (:center (floor dx 2))))
                 (+ top (ecase (cell-align-y cell)
                          (:top 0) (:bottom dy) (:center (floor dy 2)))))
        (setf (cell-renderer cell) nil))))
  cell)

(defun allocate-formatted-layout (record cells x y x-spacing y-spacing)
  ;; TABLE-LAYOUT is used for its mature track-sizing algorithm, not as a
  ;; second owner of the output records.  Populate its cell array directly;
  ;; the table/row/column records retain the sole parent links.
  (let ((layout (make-instance 'table-layout))
        (originals nil))
    (dotimes (i (array-total-size cells))
      (let ((cell (row-major-aref cells i)))
        (when cell
          (push (list cell (multiple-value-list (box-edges cell)) (sheet-transform cell))
                originals))))
    (setf (slot-value layout 'cells) cells
          (slot-value layout 'rows) (array-dimension cells 0)
          (slot-value layout 'columns) (array-dimension cells 1)
          (slot-value layout 'x-spacing) x-spacing
          (slot-value layout 'y-spacing) y-spacing)
    (when (equalize-column-widths-p record)
      (let ((widest 0))
        (dotimes (i (array-total-size cells))
          (let ((cell (row-major-aref cells i)))
            (when cell (setf widest (max widest (compose-space cell))))))
        (dotimes (i (array-total-size cells))
          (let ((cell (row-major-aref cells i)))
            (when cell (setf (cell-column-width cell) widest))))))
    (multiple-value-bind (width height) (compose-space layout)
      (allocate-space layout 0 0 width height)
      ;; TABLE-LAYOUT assigns parent-style edges. Output cells instead retain
      ;; their local contents and use their transforms to move to those edges.
      (dolist (original originals)
        (destructuring-bind (cell old-edges old-transform) original
          (multiple-value-bind (new-x new-y) (sheet-position cell)
            (multiple-value-bind (new-width new-height) (sheet-size cell)
              (destructuring-bind (old-left old-top old-right old-bottom) old-edges
                (declare (ignore old-right old-bottom))
                (setf (slot-value cell 'region)
                      (make-bounding-box old-left old-top
                                         (+ old-left new-width) (+ old-top new-height))
                      (slot-value cell 'transform) old-transform)
                (invalidate-cached-transforms cell)
                (set-sheet-position cell new-x new-y))))))
      (allocate-space record x y width height))
    (setf (formatted-table-layout record) layout)
    layout))

;---*** Reconcile with 'compose-space' and 'allocate-space'
(defun layout-table (table x y)
  (let* ((row-table-p (row-table-p table))
         (walker (if row-table-p #'do-table-rows #'do-table-columns))
         (rows (collect-elements walker table))
         (nrows (length rows))
         (ncells 0))                     ; tighten up the type
    ; Calculate nrows & ncells (= ncells per row)
    (let ((groups (loop for row in rows
                        for cells = (collect-elements #'do-table-cells row)
                        do (setf ncells (max ncells (length cells)))
                        collect cells)))
      ; If there are no rows, COUNT-ROWS won't get invoked and NCELLS
      ; will be #f.  If all the rows and columns are empty, NCELLS will
      ; be 0.  In either case, that means we're done.
      ;; Empty tables still get a zero-size layout for the two-value CL API.
      (when (zerop ncells) (setf nrows 0))
    ; Figure out max height for each row,
    ;            max width for each column.
    ; Collect row heights and column widths into temporary vectors.
    ; We need to remember for each row its total height and the
    ; difference between the smallest top and the largest top.
    ; For each row remember the total height and then remember the maximum
    ; difference between the row top and the y-position of the row.
    ; Rows and columns are pretty symmetric, but we need to arrange for
    ; a few things to work out right...
      ;; Table-layout computes both track vectors in compose-space. Transpose
      ;; column groups first so that ragged columns keep their empty positions.
      (let ((cells (make-array (if row-table-p (list nrows ncells) (list ncells nrows))
                               :initial-element nil)))
        (loop for group in groups for i from 0 do
          (loop for cell in group for j from 0 do
            (setf (aref cells (if row-table-p i j) (if row-table-p j i)) cell)))
        (allocate-formatted-layout table cells x y (table-x-spacing table) (table-y-spacing table)))))
  (recompute-region table)
  table)

(defun render-table (table medium)
  (do-table-rows-or-columns
   (lambda (row)
     (do-table-cells
      (lambda (cell)
        ;---*** This assumes that the cell is right inside of the row.
        ;---*** What if you want a presentation around a cell?
        (render-cell cell medium))
      row))
   table)
  table)


; Table has already been laid out.  Break it into multiple columns.
(defmethod layout-multiple-columns
    ((table table-record) sheet n-columns x-spacing)
  (let ((row-count 0))
    (when (row-table-p table)
      (do-table-rows (lambda (row) (declare (ignore row)) (incf row-count)) table)
      ; Break into columns if the table is of any significant size,
      ; or the user requested an explicit number of columns
      (when (> row-count 5)
        (multiple-value-bind (table-left table-top table-right table-bottom) (box-edges table)
          (declare (ignore table-top table-bottom))
          (multiple-value-bind (sheet-width sheet-height) (box-size sheet)
            (declare (ignore sheet-height))       ; for now
            (let* ((table-width (- table-right table-left))
                   (between-column-margin
                     (or (process-spacing-arg sheet x-spacing :horizontal
                                              :form :formatting-table)
                         (nth-value 0 (text-size sheet " "))))
                   (column-width (+ table-width between-column-margin))
                   (possible-columns (or n-columns
                                         (max 1 (floor sheet-width (max 1 column-width)))))
                   (y-spacing (table-y-spacing table))
                   (rows-per-column (max 3 (ceiling row-count possible-columns)))
                   (row-number 0) (row-x 0) (row-y 0))
              (do-table-rows
               (lambda (row)
                 (multiple-value-bind (row-left row-top) (sheet-position row)
                   (declare (ignore row-top))
                   ; Position the row so that the X position relative to the
                   ; original table is preserved, so that :ALIGN-X :RIGHT works
                   ;--- ROW-Y needs the same treatment for :ALIGN-Y
                   (%set-sheet-position row (+ row-x (- row-left table-left)) row-y)
                   (incf row-number)
                   (incf row-y (+ (box-height row) y-spacing))
                   (when (zerop (mod row-number rows-per-column))
                     (incf row-x column-width)
                     (setf row-y 0))))
               table)))))))
  (recompute-region table)
  table)


;/ The table formatter

(defgeneric do-formatting-table (target continuation &rest options &key &allow-other-keys))

;; Each recording-medium continuation takes a target.  Cell renderers take X,Y
;; as well.  Sheet continuations retain the original zero-argument protocol.
(defmethod do-formatting-table
    ((medium recording-medium) continuation
     &rest options &key (x 0) (y 0) (x-spacing 0) (y-spacing 0)
       equalize-column-widths (equalize-column-widths? equalize-column-widths)
       (record-class 'table-record) body-record &allow-other-keys)
  (declare (ignore options))
  (let ((table (make-instance record-class :x-spacing x-spacing :y-spacing y-spacing
                              :equalize-column-widths equalize-column-widths?)))
    (if body-record
        ;; Original macros bind the record and draw into the lexically named
        ;; medium. Keeping the same medium also makes nested macros compose.
        (progn
          (do-with-output-record
           medium table
           (lambda (record)
             (declare (ignore record))
             (funcall continuation table)
             (layout-table table x y)
             (render-table table medium)))
          (add-output-record medium table))
        (call-with-record-group
         medium table
         (lambda (target)
           (funcall continuation target)
           (layout-table table x y)
           (render-table table target))))
    (values table (formatted-table-layout table))))

(defmethod do-formatting-table
    ((sheet output-recording-mixin) (continuation function)
     &rest initargs &key x y x-spacing y-spacing equalize-column-widths
       (equalize-column-widths? equalize-column-widths)
       multiple-columns multiple-columns? multiple-columns-x-spacing
       (record-class 'table-record) (move-caret t) (move-caret? move-caret)
     &allow-other-keys)
  (let ((filtered (remove-record-initargs initargs)))
    (setf filtered (%remove-plist-keys filtered
                                     '(:x :y :x-spacing :y-spacing :equalize-column-widths
                                       :equalize-column-widths? :multiple-columns :multiple-columns?
                                       :multiple-columns-x-spacing :move-caret :move-caret? :body-record)))
    (let ((table
            (do-with-output-recording-options
             sheet
             (lambda ()
               (do-with-end-of-line-action
                sheet
                (lambda ()
                  (do-with-end-of-page-action
                   sheet
                   (lambda ()
                     (apply #'do-with-new-output-record
                            sheet continuation :record-class record-class
                            :x-spacing (or (process-spacing-arg sheet x-spacing :horizontal
                                                                :form :formatting-table)
                                           (nth-value 0 (text-size sheet " ")))
                            :y-spacing (or (process-spacing-arg sheet y-spacing :vertical
                                                                :form :formatting-table) 2)
                            :equalize-column-widths equalize-column-widths? filtered))
                   :allow))
                :allow))
             :draw nil :record t)))
      (layout-table table 0 0)
      (when (or multiple-columns multiple-columns?)
        (layout-multiple-columns table sheet (or multiple-columns multiple-columns?)
                                 multiple-columns-x-spacing))
      (if (and x y)
          (%set-sheet-position table x y)
          (multiple-value-bind (x y) (sheet-caret-position sheet)
            (%set-sheet-position table x y)))
      (recompute-region table)
      (when (and (sheet-drawing-p sheet) (sheet-medium sheet))
        (replay-output-record table (sheet-medium sheet)))
      (when move-caret? (move-caret-beyond-output-record sheet table))
      table)))

(defgeneric do-formatting-row (target continuation &rest options &key &allow-other-keys))
(defmethod do-formatting-row ((medium recording-medium) continuation
                              &rest options &key (record-class 'row-record) body-record
                              &allow-other-keys)
  (declare (ignore options))
  (if body-record
      (do-with-new-output-record medium continuation :record-class record-class)
      (call-with-record-group medium (make-instance record-class) continuation)))
(defmethod do-formatting-row ((sheet output-recording-mixin) (continuation function)
                              &rest options &key (record-class 'row-record) body-record
                              &allow-other-keys)
  (declare (ignore options body-record))
  (do-with-new-output-record sheet continuation :record-class record-class))

(defgeneric do-formatting-column (target continuation &rest options &key &allow-other-keys))
(defmethod do-formatting-column ((medium recording-medium) continuation
                                 &rest options &key (record-class 'column-record) body-record
                                 &allow-other-keys)
  (declare (ignore options))
  (if body-record
      (do-with-new-output-record medium continuation :record-class record-class)
      (call-with-record-group medium (make-instance record-class) continuation)))
(defmethod do-formatting-column ((sheet output-recording-mixin) (continuation function)
                                 &rest options &key (record-class 'column-record) body-record
                                 &allow-other-keys)
  (declare (ignore options body-record))
  (do-with-new-output-record sheet continuation :record-class record-class))

(defgeneric do-formatting-cell (target continuation &rest options &key &allow-other-keys))
(defmethod do-formatting-cell
    ((medium recording-medium) continuation
     &rest options &key (width 0) (height 0) (align-x :left) (align-y :top)
       (min-width 0) (min-height 0) (record-class 'cell-record) body-record &allow-other-keys)
  "Reserve WIDTH by HEIGHT pixels. CONTINUATION draws once at (medium x y)."
  (declare (ignore options))
  (if body-record
      (do-with-new-output-record
       medium continuation :record-class record-class :width width :height height
       :align-x align-x :align-y align-y
       :min-width (max width min-width) :min-height (max height min-height))
      (let* ((drawing-options (medium-drawing-options medium))
             (cell (make-instance record-class :width width :height height
                                  :align-x align-x :align-y align-y
                                  :min-width min-width :min-height min-height
                                  :renderer (lambda (target x y)
                                              (apply #'do-with-drawing-options target
                                                     (lambda () (funcall continuation target x y))
                                                     drawing-options)))))
        (add-output-record medium cell)
        cell)))

(defmethod do-formatting-cell
    ((sheet output-recording-mixin) (continuation function)
     &rest initargs &key (align-x :left) (align-y :top) min-width min-height
       (record-class 'cell-record) &allow-other-keys)
  (let ((filtered (%remove-plist-keys (remove-record-initargs initargs)
                                    '(:align-x :align-y :min-width :min-height :body-record)))
        (min-width (or (process-spacing-arg sheet min-width :horizontal :form :formatting-cell) 0))
        (min-height (or (process-spacing-arg sheet min-height :vertical :form :formatting-cell) 0)))
    (let ((old-text (stream-text-output-record sheet)))
      (unwind-protect
           (progn
             (setf (stream-text-output-record sheet) nil)
             (with-caret-position-saved (sheet)
               (apply #'do-with-new-output-record
                      sheet continuation :record-class record-class
                      :align-x align-x :align-y align-y
                      :min-width min-width :min-height min-height filtered)))
        (setf (stream-text-output-record sheet) old-text)))))

(defun format-text-cell (object medium printer type-function align-x align-y min-width min-height)
  (let ((text (copy-seq (funcall printer object)))
        (type (funcall type-function object)))
    (multiple-value-bind (width height last-x last-y baseline) (text-size medium text)
      (declare (ignore last-x last-y))
      (do-formatting-cell
       medium (lambda (target x y) (present object type target :text text :x x :y (+ y baseline)))
       :width (ceiling width) :height (ceiling height) :align-x align-x :align-y align-y
       :min-width min-width :min-height min-height))))

(defun formatting-table
    (rows medium &key (x 0) (y 0) (x-spacing 0) (y-spacing 0)
                    (printer #'princ-to-string) (type-function #'type-of)
                    equalize-column-widths (align-x :left) (align-y :top)
                    (min-width 0) (min-height 0) (orientation :rows))
  "Format a ragged sequence of rows (or :orientation :columns) as selectable
text. Return the table record and its allocated layout. X,Y denote the top left."
  (let ((group (ecase orientation (:rows #'do-formatting-row) (:columns #'do-formatting-column))))
    (do-formatting-table
     medium
     (lambda (target)
       (map nil (lambda (row)
                  (funcall group target
                           (lambda (line)
                             (map nil (lambda (object)
                                        (format-text-cell object line printer type-function
                                                          align-x align-y min-width min-height))
                                  row))))
            rows))
     :x x :y y :x-spacing x-spacing :y-spacing y-spacing
     :equalize-column-widths equalize-column-widths)))
