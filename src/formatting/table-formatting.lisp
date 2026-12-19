;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Table formatting

; Table output record
(defclass <table-record> (<sequence-record>) ((dylan-slot
  sealed slot %x-spacing :: <integer> ,
    :required-init-keyword :x-spacing) (dylan-slot
  sealed slot %y-spacing :: <integer> ,
    :required-init-keyword :y-spacing) (dylan-slot
  sealed slot %equalize-column-widths? :: <boolean> = nil ,
    :init-keyword :equalize-column-widths?) (dylan-slot
  sealed slot %row-table? = :|unknown|)) (declare (dylan-modifiers sealed)))

(define-output-record-constructor <table-record>
    &key parent , sheet , region , transform ,
          x-spacing , y-spacing , equalize-column-widths?
  :parent parent , :sheet sheet ,
  :region region , :transform transform ,
  :x-spacing x-spacing , :y-spacing y-spacing ,
  :equalize-column-widths? equalize-column-widths?
end)

; Skip the 'update-region-for-new-child', because we're going to do
; layout and 'recompute-region' right away
(defmethod note-child-added
    ((record <table-record>) (child <output-record>)) (declare (dylan-results))
  (note-child-added-1 record child))

(defmethod match-output-records
    ((record <table-record>)
     &key x-spacing y-spacing equalize-column-widths? &allow-other-keys) (declare (dylan-results (true? <boolean>)))
  (setf (%row-table? ; Reset this to the unknown state in case the table is changing
  ; from a row table to a column table (or vice-versa)
  record) :|unknown|)
  (and (and (eq (%x-spacing record) x-spacing)
  (eq (%y-spacing record) y-spacing))
  (eq (%equalize-column-widths? record) equalize-column-widths?)))

(defmethod row-table? ((table <table-record>)) (declare (dylan-results (true? <boolean>)))
  (when (eq (%row-table? table) :|unknown|)
    (block return
      ; Find the first row or column
      (local (local-method find-row-or-column (record) (declare (dylan-results))
              (setf (%row-table? table) (instance? record <row-record>))
              (return)))
      (do-table-rows-or-columns find-row-or-column table)))
  (%row-table? table))


; Row output record
(defclass <row-record> (<sequence-record>) () (declare (dylan-modifiers sealed)))

(define-output-record-constructor <row-record>
    &key parent , sheet , region , transform
  :parent parent , :sheet sheet ,
  :region region , :transform transform
end)

(defmethod note-child-added
    ((record <row-record>) (child <output-record>)) (declare (dylan-results))
  (note-child-added-1 record child))


; Column output record
(defclass <column-record> (<sequence-record>) () (declare (dylan-modifiers sealed)))

(define-output-record-constructor <column-record>
    &key parent , sheet , region , transform
  :parent parent , :sheet sheet ,
  :region region , :transform transform
end)

(defmethod note-child-added
    ((record <column-record>) (child <output-record>)) (declare (dylan-results))
  (note-child-added-1 record child))


; Cell output record
(defclass <cell-record> (<sequence-record>) ((dylan-slot
  sealed slot %align-x = :|left| ,
    :init-keyword :align-x) (dylan-slot
  sealed slot %align-y = :|top| ,
    :init-keyword :align-y) (dylan-slot
  sealed slot %min-width :: <integer> = 0 ,
    :init-keyword :min-width) (dylan-slot
  sealed slot %min-height :: <integer> = 0 ,
    :init-keyword :min-height)) (declare (dylan-modifiers sealed)))

(define-output-record-constructor <cell-record>
    &key parent , sheet , region , transform ,
          align-x , align-y , min-width , min-height
  :parent parent , :sheet sheet ,
  :region region , :transform transform ,
  :align-x align-x , :align-y align-y ,
  :min-width min-width , :min-height min-height
end)

(defmethod match-output-records
    ((record <cell-record>)
     &key align-x align-y min-width min-height &allow-other-keys) (declare (dylan-results (true? <boolean>)))
  (and (and (and (eq (%align-x record) align-x)
  (eq (%align-y record) align-y))
  (eq (%min-width record) min-width))
  (eq (%min-height record) min-height)))


;/ Walking table structure

(defmethod do-table-rows-or-columns
    ((function <function>) (table <table-record>)) (declare (dylan-results))
  (do-table-elements function table :|row-or-column|))

(defmethod do-table-rows
    ((function <function>) (table <table-record>)) (declare (dylan-results))
  (do-table-elements function table :|row|))

(defmethod do-table-columns
    ((function <function>) (table <table-record>)) (declare (dylan-results))
  (do-table-elements function table :|column|))

(defmethod do-table-cells
    ((function <function>) (table <row-record>)) (declare (dylan-results))
  (do-table-elements function table :|cell|))

(defmethod do-table-cells
    ((function <function>) (table <column-record>)) (declare (dylan-results))
  (do-table-elements function table :|cell|))


(defmethod do-table-elements
    ((function <function>) (record <output-record>) type) (declare (dylan-results))
  ; FUNCTION is applied to each child of type TYPE.  Error checking is
  ; done to verify that the children are, in fact, of type TYPE.
  (local (local-method do-elements (child) (declare (dylan-results))
          (do-table-elements-1 function child type)))
  (do-sheet-children do-elements record))

(defmethod do-table-elements-1
    ((function <function>) (record <row-record>) type) (declare (dylan-results))
  (unless (member? type (vector :|row| :|row-or-column|))
    (error "Expected a record of type %=, but this is a row" type))
  (function record))

(defmethod do-table-elements-1
    ((function <function>) (record <column-record>) type) (declare (dylan-results))
  (unless (member? type (vector :|column| :|row-or-column|))
    (error "Expected a record of type %=, but this is a column" type))
  (function record))

(defmethod do-table-elements-1
    ((function <function>) (record <cell-record>) type) (declare (dylan-results))
  (unless (eq type :|cell|)
    (error "Expected a record of type %=, but this is a cell" type))
  (function record))

(defmethod do-table-elements-1
    ((function <function>) (record <composite-output-record-mixin>) type) (declare (dylan-results))
  (funcall ; Just recurse into this guy
  do-table-elements function record type))

(defmethod do-table-elements-1
    ((function <function>) (record <output-record-element-mixin>) type) (declare (dylan-results))
  (ignore function)
  (error "Expected a record of type %=, but this is not a table component" type))


;/ Table formatting engine

;---*** Reconcile with 'compose-space' and 'allocate-space'
(defmethod layout-table
    ((table <table-record>) (sheet <output-recording-mixin>)) (declare (dylan-results))
  (block return
    (let ((nrows 0)) (declare (dylan-type nrows <integer>)))
    (let ((ncells nil)))
    (let ((cells 0)) (declare (dylan-type cells <integer>)))
    (let ((row-table? (row-table? table))))
    (let ((table-mapper (cond (row-table? do-table-rows) (t do-table-columns)))))
    (let ((x-spacing (%x-spacing table))))
    (let ((y-spacing (%y-spacing table))))
    (let ((equalize? (%equalize-column-widths? table))))
    (local (local-method count-rows (row)
            (inc! nrows)
            (setf cells 0)
            (do-table-cells count-cells row)
            (assert (not (zero? cells))
                   "Row or column does not contain any cells")
            (cond ((not ncells) (setf ncells cells)) (t (max! ncells cells))))
          (local-method count-cells (cell)
            (assert (instance? cell <cell-record>)
                   "Bogus record found where a cell was expected")
            (inc! cells)))
    (let ((ncells ncells)) (declare (dylan-type ncells <integer>)))        (funcall ; tighten up the type
    ; Calculate nrows & ncells (= ncells per row)
    table-mapper count-rows table)
    ; If there are no rows, COUNT-ROWS won't get invoked and NCELLS
    ; will be #f.  If all the rows and columns are empty, NCELLS will
    ; be 0.  In either case, that means we're done.
    (when (or (not ncells) (zero? ncells))
      (return))
    (let ((row-heights (make <simple-vector> :size nrows :fill 0))) (declare (dylan-type row-heights <simple-object-vector>)))
    (let ((column-widths (make <simple-vector> :size ncells :fill 0))) (declare (dylan-type column-widths <simple-object-vector>)))
    (let ((x-pos 0)) (declare (dylan-type x-pos <integer>)))
    (let ((y-pos 0)) (declare (dylan-type y-pos <integer>)))
    (let ((total-width 0)) (declare (dylan-type total-width <integer>)))
    (let ((total-height 0)) (declare (dylan-type total-height <integer>)))
    (let ((row-count 0)) (declare (dylan-type row-count <integer>)))
    (let ((column-count 0)) (declare (dylan-type column-count <integer>)))
    ; Figure out max height for each row,
    ;            max width for each column.
    ; Collect row heights and column widths into temporary vectors.
    ; We need to remember for each row its total height and the
    ; difference between the smallest top and the largest top.
    ; For each row remember the total height and then remember the maximum
    ; difference between the row top and the y-position of the row.
    ; Rows and columns are pretty symmetric, but we need to arrange for
    ; a few things to work out right...
    (unless row-table?
      (swap! row-heights column-widths))
    (cond (row-table? (setf row-count -1)) (t (setf column-count -1)))
    (local (local-method row-mapper (row) (declare (dylan-results))
            (cond (row-table? (inc! row-count)) (t (inc! column-count)))
            (cond (row-table? (setf column-count -1)) (t (setf row-count -1)))
            (layout-row-or-column row sheet)
            (local (local-method cell-mapper (cell) (declare (dylan-results))
                    (cond (row-table? (inc! column-count)) (t (inc! row-count)))
                    (multiple-value-bind (width height) (box-size cell))
                    (max! (aref row-heights row-count) (max height (%min-height cell)))
                    (max! (aref column-widths column-count) (max width (%min-width cell)))))
            (do-table-cells cell-mapper row)))
    (table-mapper row-mapper table)
    (when equalize?
      (let ((column-width 0)) (declare (dylan-type column-width <integer>)))
      (let ((n-columns (+ column-count 1))) (declare (dylan-type n-columns <integer>)))
      (loop for i :: <integer> from 0 below n-columns do
        (max! column-width (aref column-widths i)))
      (loop for i :: <integer> from 0 below n-columns do
        (setf (aref column-widths i) column-width)))
    (cond (row-table? (setf row-count -1)) (t (setf column-count -1)))
    (local (local-method row-mapper (row) (declare (dylan-results))
            (cond (row-table? (inc! row-count)) (t (inc! column-count)))
            (let ((this-row-height (aref row-heights row-count))))
            (let ((this-column-width (aref column-widths column-count))))
            (cond (row-table? (setf column-count -1)) (t (setf row-count -1)))
            (setf total-width x-pos)
            (setf total-height y-pos)
            (local (local-method cell-mapper (cell) (declare (dylan-results))
                    (cond (row-table? (inc! column-count)) (t (inc! row-count)))
                    (let ((column-width (aref column-widths column-count))))
                    (let ((row-height (aref row-heights row-count))))
                    (multiple-value-bind (cell-width cell-height) (box-size cell))
                    (let ((x-alignment-adjust 0)))
                    (let ((y-alignment-adjust 0)))
                    (dylan-select cell . %align-x
                      :|left| => nil
                      :|right| => (setf x-alignment-adjust (- column-width cell-width))
                      :|center| => (setf x-alignment-adjust (floor/ (- column-width cell-width) 2)))
                    (dylan-select cell . %align-y
                      :|top| => nil
                      :|bottom| => (setf y-alignment-adjust (- row-height cell-height))
                      :|center| => (setf y-alignment-adjust (floor/ (- row-height cell-height) 2)))
                    (setf (funcall ;---*** This assumes that the cell is right inside of the row.
                    ;---*** What if you want a presentation around a cell?
                    sheet-transform cell)
                      (make <mutable-translation-transform>
                              :tx (+ total-width x-alignment-adjust)
                              :ty (+ total-height y-alignment-adjust)))
                    (cond (row-table?
                      (inc! total-width (+ column-width x-spacing)))
                    (t
                      (inc! total-height (+ row-height y-spacing))))))
            (do-table-cells cell-mapper row)
            (cond (row-table?
              (inc! y-pos (+ this-row-height y-spacing)))
            (t
              (inc! x-pos (+ this-column-width x-spacing))))))
    (table-mapper row-mapper table)))

(defmethod layout-row-or-column
    ((row <row-record>) (sheet <output-recording-mixin>)) (declare (dylan-results))
  nil)

(defmethod layout-row-or-column
    ((row <column-record>) (sheet <output-recording-mixin>)) (declare (dylan-results))
  nil)


; Table has already been laid out.  Break it into multiple columns.
(defmethod layout-multiple-columns
    ((table <table-record>) (sheet <output-recording-mixin>)
     (n-columns <integer>) (x-spacing <integer>)) (declare (dylan-results))
  (let ((row-count 0)))
  (when (row-table? table)
    (let ((row-counter (lambda (row) (ignore row) (inc! row-count)))))
    (do-table-rows row-counter table)
    ; Break into columns if the table is of any significant size,
    ; or the user requested an explicit number of columns
    (when (> row-count 5)
      (multiple-value-bind (tleft ttop tright tbottom) (box-edges table))
      (multiple-value-bind (sheet-width sheet-height) (box-size sheet))
      (ignore sheet-height)                ; for now
      (let ((table-width (- tright tleft))))
      (let ((table-height (- tbottom ttop))))
      (let ((between-column-margin (cond (x-spacing
            (process-spacing-arg sheet x-spacing :|horizontal|
                                :form :|formatting-table|))
          (t
            (text-size sheet #\Space))))))
      (let ((column-width (+ table-width between-column-margin))))
      (let ((possible-columns (or n-columns (max (floor/ stream-width column-width) 1)))))
      (let ((y-spacing (%y-spacing table))))
      (let ((rows-per-column (max 3 (ceiling/ row-count possible-columns)))))
      (let ((row-number 0)))
      (let ((row-x 0)) (declare (dylan-type row-x <integer>)))
      (let ((row-y 0)) (declare (dylan-type row-y <integer>)))
      (local (local-method layout-columns (row) (declare (dylan-results))
              (multiple-value-bind (rl rt) (sheet-position row))
              (funcall ; Position the row so that the X position relative to the
              ; original table is preserved, so that :ALIGN-X :RIGHT works
              ;--- ROW-Y needs the same treatment for :ALIGN-Y
              %set-sheet-position row (- (+ row-x rl) tleft) row-y)
              (inc! row-number)
              (inc! row-y (+ (box-height row) y-spacing))
              (when (zero? (modulo row-number rows-per-column))
                (setf row-x (+ row-x column-width))
                (setf row-y 0))))
      (do-table-rows layout-columns table))))


;/ The table formatter

(defmethod do-formatting-table
    ((sheet <output-recording-mixin>) (continuation <function>)
     &rest initargs
     &key x y x-spacing y-spacing equalize-column-widths?
          multiple-columns? multiple-columns-x-spacing
          (record-class <table-record>) (move-caret? t)
     &allow-other-keys) (declare (dylan-results (record <table-record>)))
  (dynamic-extent initargs)
  (with-keywords-removed (equal initargs initargs) (vector :x :y :x-spacing :y-spacing
                                                :equalize-column-widths?
                                                :multiple-columns? :multiple-columns-x-spacing
                                                :record-class :move-caret?)
    (let ((table (with-output-recording-options sheet :draw? nil :record? t
          (with-end-of-line-action sheet :|allow|
            (with-end-of-page-action sheet :|allow|
              (apply do-with-new-output-record
                    sheet continuation
                    :record-class record-class
                    (and (:constructor (eq record-class <table-record>))
                                 <table-record>-constructor)
                    :x-spacing
                      (or (process-spacing-arg sheet x-spacing :|horizontal|
                                          :form :|formatting-table|)
                      (text-size sheet #\Space))
                    :y-spacing
                      (or (process-spacing-arg sheet y-spacing :|vertical|
                                          :form :|formatting-table|)
                      2)
                    :equalize-column-widths? equalize-column-widths?
                    initargs)))))))
    (layout-table table sheet)
    (when multiple-columns?
      (layout-multiple-columns table sheet multiple-columns? multiple-columns-x-spacing))
    (cond ((and x y)
      (%set-sheet-position table x y))
    (t
      (multiple-value-bind (x y) (sheet-caret-position sheet))
      (%set-sheet-position table x y)))
    (recompute-region table)
    (when (sheet-drawing? sheet)
      (repaint-sheet table $everywhere))
    (when move-caret?
      (move-caret-beyond-output-record sheet table))
    table))

(defmethod do-formatting-row
    ((sheet <output-recording-mixin>) (continuation <function>)
     &rest initargs &key (record-class <row-record>) &allow-other-keys)
 (declare (dylan-results (record <row-record>)))
  (dynamic-extent initargs)
  (with-keywords-removed (equal initargs initargs) (vector :record-class)
    (apply do-with-new-output-record-1
          sheet continuation
          record-class
          (and (eq record-class <row-record>) <row-record>-constructor)
          nil
          initargs)))

(defmethod do-formatting-column
    ((sheet <output-recording-mixin>) (continuation <function>)
     &rest initargs &key (record-class <column-record>) &allow-other-keys)
 (declare (dylan-results (record <column-record>)))
  (dynamic-extent initargs)
  (with-keywords-removed (equal initargs initargs) (vector :record-class)
    (apply do-with-new-output-record-1
          sheet continuation
          record-class
          (and (eq record-class <column-record>) <column-record>-constructor)
          nil
          initargs)))

(defmethod do-formatting-cell
    ((sheet <output-recording-mixin>) (continuation <function>)
     &rest initargs
     &key (align-x :|left|) (align-y :|top|) min-width min-height
          (record-class <cell-record>)
     &allow-other-keys) (declare (dylan-results (record <cell-record>)))
  (dynamic-extent initargs)
  (dynamic-bind (equal (stream-text-output-record sheet) nil)
    (with-keywords-removed (equal initargs initargs)
                           (vector :align-x :align-y :min-width :min-height :record-class)
      (setf min-width (or (and min-width
                    (process-spacing-arg sheet min-width :|horizontal|
                                          :form :|formatting-cell|)) 0))
      (setf min-height (or (and min-height
                     (process-spacing-arg sheet min-height :|vertical|
                                           :form :|formatting-cell|)) 0))
      (with-caret-position-saved sheet
        (apply do-with-new-output-record-1
              sheet continuation
              record-class
              (and (eq record-class <cell-record>) <cell-record>-constructor)
              nil
              :align-x align-x :align-y align-y
              :min-width min-width :min-height min-height
              initargs)))))
