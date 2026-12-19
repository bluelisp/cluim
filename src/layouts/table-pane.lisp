;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Table panes

(defclass <table-layout>
    (<layout-border-mixin>
     <horizontal-layout-mixin>
     <vertical-layout-mixin>
     <layout-pane>) ((dylan-slot
  sealed slot table-contents = nil ,
    :setter %contents-setter) (dylan-slot
  sealed constant slot table-rows :: false-or (<integer>) = nil ,
    :init-keyword :rows) (dylan-slot
  sealed constant slot table-columns :: false-or (<integer>) = nil ,
    :init-keyword :columns) (dylan-slot
  sealed slot %row-space-requirements :: false-or (<sequence>) = nil) (dylan-slot
  sealed slot %cell-space-requirements :: false-or (<sequence>) = nil)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((table <table-layout>) &key contents children rows columns) (declare (dylan-results))
  (funcall ; Either the contents should be a sequence of sequences of sheets,
  ; or supply children with a number of rows and columns
  assert (not (and contents children))
         "You can't supply both contents and children to a table pane")
  (next-method)
  (when (or contents (and children (not (empty? children))))
    ; Compute size of contents array and allocate it
    (cond (children
      (dylan-case
        rows => (setf columns (or columns (ceiling/ (size children) rows)))
        columns => (setf rows (or rows (ceiling/ (size children) columns)))
        otherwise => (error "You must supply either rows or columns for table panes")))
    (contents
      (dylan-select contents by instance?
        <sequence> =>
          (setf rows (size contents))
          (setf columns (cond ((empty? contents)
                       0)                ; he asked for a useless table
                     (t
                       (reduce (lambda (v x) (max v (size x))) 0 contents))))
        <array> =>
          (setf rows (dimension contents 0))
          (setf columns (dimension contents 1)))))
    (let ((rows rows)) (declare (dylan-type rows <integer>)))        ; tighten up the types
    (let ((columns columns)) (declare (dylan-type columns <integer>)))
    (setf (%contents table) (make <array>
                            :dimensions (list rows columns)))
    (cond (children
      (funcall ; Initialize contents from a sequence of children
      assert (<= (size children) (* rows columns))
             "You are giving too many children to %=" table)
      (fill-array! (table-contents table) children))
    ((and contents (not (empty? contents)))
      (dylan-select contents by instance?
        <sequence> =>
          ; Initialize children nested sequence of contents
          (loop for cells in contents ,        ; a row of panes, that is...
               row :: <integer> from 0 do
            (loop for cell in cells ,                ; a cell is one pane in a row
                 column :: <integer> from 0 do
              (when cell
                (add-child table cell :row row :column column))))
        <array> =>
          ; Initialize children from a contents array
          (loop for row :: <integer> from 0 below rows do
            (loop for column :: <integer> from 0 below columns do
              (let ((cell (aref contents row column))))
              (when cell
                (add-child table cell :row row :column column)))))))))

; Don't change the order of the sheets, because that will break the layout
; Note that 'raise-sheet' will arrange to raise mirrors, which is OK
(defmethod do-raise-sheet
    ((parent <table-layout>) (sheet <sheet>) &key (activate? t)) (declare (dylan-results))
  (ignore activate?)
  nil)

(defmethod table-contents-setter
    ((contents <array>) (table <table-layout>))
  (assert (equal (size (dimensions contents)) 2)
         "You are supplying a non-two dimensional array for %=" table)
  (setf (%contents table) contents))

(defmethod sheet-children-setter
    ((children <sequence>) (table <table-layout>)) (declare (dylan-results (children <sequence>)))
  (let ((rows (table-rows table))))
  (let ((columns (table-columns table))))
  (dylan-case
    rows => (setf columns (or columns (ceiling/ (size children) rows)))
    columns => (setf rows (or rows (ceiling/ (size children) columns)))
    otherwise => (error "You must supply either rows or columns for table panes"))
  (next-method)
  (setf (%contents table) (make <array> :dimensions (list rows columns)))
  (fill-array! (table-contents table) children)
  children)

(defmethod table-end-position
    ((table <table-layout>)) (declare (dylan-results (index <integer>)))
  (block return
    (let ((contents (table-contents table))))
    (let ((nrows (dimension contents 1))) (declare (dylan-type nrows <integer>)))
    (let ((ncells (* (dimension contents 0) nrows))) (declare (dylan-type ncells <integer>)))
    ; Finds the first empty cell at the _end_ of the table
    (loop for index :: <integer> from ncells - 1 to 0 by -1 do
      (multiple-value-bind (row column) (floor/ index nrows))
      (when (aref contents row column)
        (return (cond ((< index (- ncells 1))
                 (+ index 1))
               (t
                 (error "The table pane %= is full" table))))))
    ; If the table is empty, the last shall be the first
    0))

(defmethod do-add-child
    ((table <table-layout>) (child <sheet>)
     &key (index :|end|) row column) (declare (dylan-results))
  (let ((contents (table-contents table))))
  (unless (and row column)
    (let ((nrows (dimension contents 0))))
    (let ((index (dylan-select index
                  :|start| => 0
                  :|end| => (table-end-position table)
                  otherwise => index))))
    (multiple-value-bind (the-column the-row) (floor/ index nrows))
    (setf row the-row)
    (setf column the-column))
  (assert (not (aref contents row column))
         "Attempting to replace an existing child in %= using ADD-CHILD" table)
  (setf (aref contents row column) child)
  (next-method))

(defmethod do-remove-child
    ((table <table-layout>) (child <sheet>)) (declare (dylan-results))
  (let ((contents (table-contents table))))
  (multiple-value-bind (row col) (find-table-child contents child))
  (when row
    (setf (aref contents row col) nil))
  (next-method))

(defmethod do-replace-child
    ((table <table-layout>) (old-child <sheet>) (new-child <sheet>)) (declare (dylan-results))
  (let ((contents (table-contents table))))
  (multiple-value-bind (row col) (find-table-child contents old-child))
  (setf (aref contents row col) new-child)
  (next-method))

(defmethod find-table-child
    ((contents <array>) child) (declare (dylan-results row col))
  (let ((nrows (dimension contents 0))) (declare (dylan-type nrows <integer>)))
  (let ((ncols (dimension contents 1))) (declare (dylan-type ncols <integer>)))
  (block return
    (loop for row :: <integer> from 0 below nrows do
      (loop for col :: <integer> from 0 below ncols do
        (when (eq (aref contents row col) child)
          (return row col))))
    (values nil nil)))


; Options can be any of the pane sizing options
; Note that this has no syntax
(define-macro tabling
  (dylan-brace (tabling &rest ? options:expression
      ? contents:*))
    => (dylan-brace (make <table-layout> :children (vector ? contents) ? options))
 :contents
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? pane-spec:* ...) => (dylan-brace ? pane-spec ...)
 :pane-spec
  (dylan-brace ? pane:expression) => (dylan-brace ? pane))

(defmethod do-compose-space
    ((table <table-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((contents (table-contents table))))
  (cond ((or (not contents) (empty? contents))
    (default-space-requirement table :width width :height height))
  (t
    (let ((nrows (dimension contents 0))) (declare (dylan-type nrows <integer>)))
    (let ((ncols (dimension contents 1))) (declare (dylan-type ncols <integer>)))
    ; Overall preferred/min/max width and height
    (let ((ow 0)) (declare (dylan-type ow <integer>)))
    (let ((omin-w 0)) (declare (dylan-type omin-w <integer>)))
    (let ((omax-w 0)) (declare (dylan-type omax-w <integer>)))
    (let ((oh 0)) (declare (dylan-type oh <integer>)))
    (let ((omin-h 0)) (declare (dylan-type omin-h <integer>)))
    (let ((omax-h 0)) (declare (dylan-type omax-h <integer>)))
    (let ((row-srs (make <stretchy-vector>))) (declare (dylan-type row-srs <stretchy-object-vector>)))
    (let ((cell-srs (make <stretchy-vector>))) (declare (dylan-type cell-srs <stretchy-object-vector>)))
    ; Iterate over the rows, determining the height of each
    (loop for row :: <integer> from 0 below nrows do
      (let ((height 0)) (declare (dylan-type height <integer>)))
      (let ((min-height 0)) (declare (dylan-type min-height <integer>)))
      (let ((max-height 0)) (declare (dylan-type max-height <integer>)))
      (loop for cell :: <integer> from 0 below ncols do
        (let ((item (aref contents row cell))))
        (when (and item (not (sheet-withdrawn? item)))
          (let ((space-req (compose-space item))))
          (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components item space-req))
          (ignore w w- w+)
          (funcall ; Max the heights
          max! height h)
          (max! min-height h-)
          (funcall ; That max height of the row is the largest max height
          ; for any cell in the row
          max! max-height h+)))
      (add! row-srs
           (make <space-requirement>
                :width 0
                :height height :min-height min-height :max-height max-height))
      (funcall ; Add the heights
      inc! oh height)
      (inc! omin-h min-height)
      (inc! omax-h max-height))
    (setf (%row-space-requirements table) row-srs)
    ; Iterate over the cells determing the widths of each
    (loop for cell :: <integer> from 0 below ncols do
      (let ((width 0)) (declare (dylan-type width <integer>)))
      (let ((min-width 0)) (declare (dylan-type min-width <integer>)))
      (let ((max-width 0)) (declare (dylan-type max-width <integer>)))
      (loop for row :: <integer> from 0 below nrows do
        (let ((item (aref contents row cell))))
        (when (and item (not (sheet-withdrawn? item)))
          (let ((space-req (compose-space item))))
          (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components item space-req))
          (ignore h h- h+)
          (funcall ; Max the widths
          max! width w)
          (max! min-width w-)
          (funcall ; That max width of the column is the largest max height
          ; for any cell in the column
          max! max-width w+)))
      (add! cell-srs
           (make <space-requirement>
                :width width :min-width min-width :max-width max-width
                :height 0))
      (inc! ow width)
      (inc! omin-w min-width)
      (inc! omax-w max-width))
    (let ((border*2 (* (layout-border table) 2))))
    (let ((total-x-spacing (+ (* (layout-x-spacing table) (- ncols 1)) border*2))) (declare (dylan-type total-x-spacing <integer>)))
    (let ((total-y-spacing (+ (* (layout-y-spacing table) (- nrows 1)) border*2))) (declare (dylan-type total-y-spacing <integer>)))
    (inc! ow total-x-spacing)
    (inc! omin-w total-x-spacing)
    (inc! omax-w total-x-spacing)
    (inc! oh total-y-spacing)
    (inc! omin-h total-y-spacing)
    (inc! omax-h total-y-spacing)
    (when width
      (setf ow (max omin-w (min width omax-w))))
    (when height
      (setf oh (max omin-h (min height omax-h))))
    (setf (%cell-space-requirements table) cell-srs)
    (make <space-requirement>
         :width ow :min-width omin-w :max-width omax-w
         :height oh :min-height omin-h :max-height omax-h))))

(defmethod do-allocate-space
    ((table <table-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((contents (table-contents table))))
  (when (and contents (not (empty? contents)))
    (let ((space-req (compose-space table :width width :height height))))
    (let ((nrows (dimension contents 0))) (declare (dylan-type nrows <integer>)))
    (let ((ncols (dimension contents 1))) (declare (dylan-type ncols <integer>)))
    (let ((x-spacing (layout-x-spacing table))) (declare (dylan-type x-spacing <integer>)))
    (let ((y-spacing (layout-y-spacing table))) (declare (dylan-type y-spacing <integer>)))
    (let ((border (layout-border table))) (declare (dylan-type border <integer>)))
    (let ((total-x-spacing (* x-spacing (- ncols 1)))) (declare (dylan-type total-x-spacing <integer>)))
    (let ((total-y-spacing (* y-spacing (- nrows 1)))) (declare (dylan-type total-y-spacing <integer>)))
    (let ((row-heights (compose-space-for-items
          table
           (- height total-y-spacing) space-req (%row-space-requirements table)
           space-requirement-height space-requirement-min-height space-requirement-max-height
           identity
           :ratios (layout-y-ratios table)))))
    (let ((cell-widths (compose-space-for-items
          table
           (- width total-x-spacing) space-req (%cell-space-requirements table)
           space-requirement-width space-requirement-min-width space-requirement-max-width
           identity
           :ratios (layout-x-ratios table)))))
    (let ((y border)) (declare (dylan-type y <integer>)))
    (loop for row :: <integer> from 0 below nrows ,
         row-height :: <integer> in row-heights do
      (let ((cell-widths cell-widths)))
      (let ((x border)) (declare (dylan-type x <integer>)))
      (loop for cell :: <integer> from 0 below ncols ,
           cell-width :: <integer> in cell-widths do
        (let ((item (aref contents row cell))))
        (when (and item (not (sheet-withdrawn? item)))
          (let ((item-space (compose-space item :width cell-width :height row-height))))
          (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components item item-space))
          (ignore w h)
          (let ((item-width (constrain-size cell-width w- w+))) (declare (dylan-type item-width <integer>)))
          (let ((item-height (constrain-size row-height h- h+))) (declare (dylan-type item-height <integer>)))
          (let ((aligned-x (layout-align-sheet-x table item
                                   x (- (+ x cell-width) item-width)
                                   :key cell))) (declare (dylan-type aligned-x <integer>)))
          (let ((aligned-y (layout-align-sheet-y table item
                                   y (- (+ y row-height) item-height)
                                   :key row))) (declare (dylan-type aligned-y <integer>)))
          (set-sheet-edges item
                          aligned-x aligned-y
                          (funcall ; Ensure end cells stay within table
                          min (+ aligned-x item-width) width)
                          (min (+ aligned-y item-height) height)))
        (inc! x (+ cell-width x-spacing)))
      (inc! y (+ row-height y-spacing)))))


;/ Default implementation

(defclass <table-layout-pane> (<table-layout>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <table-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <table-layout-pane> nil))

(define-domain make sealed singleton (<table-layout-pane>))
(define-domain initialize sealed <table-layout-pane>)


;/ Grid panes

(defclass <grid-layout> (<table-layout>) ((dylan-slot
  sealed slot cell-space-requirement :: <space-requirement> ,
    :required-init-keyword :cell-space-requirement)) (declare (dylan-modifiers open abstract)))

(defmethod do-compose-space
    ((grid <grid-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((contents (table-contents grid))))
  (cond ((or (not contents) (empty? contents))
    (default-space-requirement grid :width width :height height))
  (t
    (let ((nrows (dimension contents 0))) (declare (dylan-type nrows <integer>)))
    (let ((ncols (dimension contents 1))) (declare (dylan-type ncols <integer>)))
    (let ((border*2 (* (layout-border grid) 2))))
    (let ((total-x-spacing (+ (* (layout-x-spacing grid) (- ncols 1)) border*2))) (declare (dylan-type total-x-spacing <integer>)))
    (let ((total-y-spacing (+ (* (layout-y-spacing grid) (- nrows 1)) border*2))) (declare (dylan-type total-y-spacing <integer>)))
    (multiple-value-bind ((width <integer>) (min-width <integer>) (max-width <integer>)
         (height <integer>) (min-height <integer>) (max-height <integer>)) (space-requirement-components grid (cell-space-requirement grid)))
    (setf width (+ (* width ncols) total-x-spacing))
    (setf min-width (+ (* min-width ncols) total-x-spacing))
    (setf min-width (+ (* max-width ncols) total-x-spacing))
    (setf height (+ (* height nrows) total-y-spacing))
    (setf min-height (+ (* min-height nrows) total-y-spacing))
    (setf min-height (+ (* max-height nrows) total-y-spacing))
    (make <space-requirement>
         :width width :min-width min-width :max-width max-width
         :height height :min-height min-height :max-height max-height))))

(defmethod do-allocate-space
    ((grid <grid-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((contents (table-contents grid))))
  (when (and contents (not (empty? contents)))
    (let ((nrows (dimension contents 0))) (declare (dylan-type nrows <integer>)))
    (let ((ncols (dimension contents 1))) (declare (dylan-type ncols <integer>)))
    (let ((border (layout-border grid))) (declare (dylan-type border <integer>)))
    (let ((x-spacing (layout-x-spacing grid))) (declare (dylan-type x-spacing <integer>)))
    (let ((y-spacing (layout-y-spacing grid))) (declare (dylan-type y-spacing <integer>)))
    (multiple-value-bind ((cell-width <integer>) min-width max-width
         (cell-height <integer>) min-height max-height) (space-requirement-components grid (cell-space-requirement grid)))
    (ignore min-width max-width min-height max-height)
    ;--- This should give extra space to the cell, obeying min and max sizes
    (let ((y border)) (declare (dylan-type y <integer>)))
    (loop for row :: <integer> from 0 below nrows do
      (let ((x border)) (declare (dylan-type x <integer>)))
      (loop for cell :: <integer> from 0 below ncols do
        (let ((item (aref contents row cell))))
        (when (and item (not (sheet-withdrawn? item)))
          (set-sheet-edges item x y (+ x cell-width) (+ y cell-height)))
        (inc! x (+ cell-width x-spacing)))
      (inc! y (+ cell-height y-spacing)))))


;/ Default implementation

(defclass <grid-layout-pane> (<grid-layout>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <grid-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <grid-layout-pane> nil))

(define-domain make sealed singleton (<grid-layout-pane>))
(define-domain initialize sealed <grid-layout-pane>)
