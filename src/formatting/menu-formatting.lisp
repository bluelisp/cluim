;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Menu formatting, aka item list formatting

; Item list output record
(defclass <item-list-record> (<sequence-record>) ((dylan-slot
  sealed slot %x-spacing :: <integer> ,
    :required-init-keyword :x-spacing) (dylan-slot
  sealed slot %y-spacing :: <integer> ,
    :required-init-keyword :y-spacing) (dylan-slot
  sealed slot %initial-spacing = nil ,
    :init-keyword :initial-spacing) (dylan-slot
  sealed slot %n-columns = nil ,
    :init-keyword :n-columns) (dylan-slot
  sealed slot %n-rows = nil ,
    :init-keyword :n-rows) (dylan-slot
  sealed slot %max-width = nil ,
    :init-keyword :max-width) (dylan-slot
  sealed slot %max-height = nil ,
    :init-keyword :max-height) (dylan-slot
  sealed slot %row-wise? = t ,
    :init-keyword :row-wise?)) (declare (dylan-modifiers sealed)))

(define-output-record-constructor <item-list-record>
    &key parent , sheet , region , transform ,
          x-spacing , y-spacing , initial-spacing ,
          n-columns , n-rows , max-width , max-height , row-wise? = t
  :parent parent , :sheet sheet ,
  :region region , :transform transform ,
  :x-spacing x-spacing , :y-spacing y-spacing , :initial-spacing initial-spacing ,
  :n-columns n-columns , :n-rows n-rows , :max-width max-width , :max-height max-height ,
  :row-wise? row-wise?
end)

(defmethod note-child-added
    ((record <item-list-record>) (child <output-record>)) (declare (dylan-results))
  (note-child-added-1 record child))

(defmethod match-output-records
    ((record <item-list-record>)
     &key x-spacing y-spacing initial-spacing
          n-columns n-rows max-width max-height (row-wise? t)
     &allow-other-keys) (declare (dylan-results (true? <boolean>)))
  (and (and (and (and (and (and (and (eq (%x-spacing record) x-spacing)
  (eq (%y-spacing record) y-spacing))
  (eq (%initial-spacing record) initial-spacing))
  (eq (%n-columns record) n-columns))
  (eq (%n-rows record) n-rows))
  (eq (%max-width record) max-width))
  (eq (%max-height record) max-height))
  (eq (%row-wise? record) row-wise?)))

(defmethod do-item-list-cells
    ((function <function>) (item-list <item-list-record>)) (declare (dylan-results))
  (do-table-elements function item-list :|cell|))

;---*** Reconcile with 'compose-space' and 'allocate-space'
(defmethod layout-item-list
    ((item-list <item-list-record>) (sheet <output-recording-mixin>)) (declare (dylan-results))
  ; We will set the local variables NROWS and NCOLUMNS below, but we never
  ; change the slot values themselves, because that will break redisplay.
  ; Ditto, X-SPACING and Y-SPACING.
  (let ((ncolumns (%n-columns item-list))))
  (let ((nrows (%n-rows item-list))))
  (let ((ncells 0)))
  (let ((max-cell-width 0)))
  (let ((max-cell-height 0)))
  (let ((x-spacing (%x-spacing item-list))))
  (let ((y-spacing (%y-spacing item-list))))
  (let ((initial-spacing (%initial-spacing item-list))))
  (let ((max-width (%max-width item-list))))        ; don't make the men;
  (let ((max-height (%max-height item-list))))        ; exceed these bound;
  (let ((row-wise? (%row-wise? item-list))))
  (local (local-method count-cells (cell) (declare (dylan-results))
          (multiple-value-bind (width height) (box-size cell))
          (max! max-cell-width (max width (%min-width cell)))
          (max! max-cell-height (max height (%min-height cell)))
          (inc! ncells)))
  (do-item-list-cells count-cells item-list)
  ; Compute geometry
  (dylan-case
    ncolumns =>
      (setf nrows (max (ceiling/ ncells ncolumns) 1))
    nrows =>
      (setf ncolumns (max (ceiling/ ncells nrows) 1))
    max-height =>
      ; Could compute nrows/ncols better...
      (let ((total-height max-cell-height)))
      (let ((count 0)))
      (block break
        (loop while t do
          (inc! total-height max-cell-height)
          (when (> total-height max-height)
            (break))
          (inc! count)
          (inc! total-height y-spacing)))
      (setf nrows (max count 1))
      (setf ncolumns (max (ceiling/ ncells nrows) 1))
    max-width =>
      (let ((spacing (or x-spacing (text-size sheet #\Space)))))
      (setf ncolumns (or (block break
                    (let ((total-width spacing)))
                    (local (local-method sum-width (cell) (declare (dylan-results))
                            (inc! total-width (+ (box-width cell) spacing))
                            (when (> total-width max-width)
                              (break))))
                    (do-item-list-cells sum-width item-list)
                    (max ncells 1))
                  ; Won't fit in one row, use a more conservative computation
                  ; that uses max-cell-width instead of the actual widths
                  ; This could still be more accurate than it is.
                  (progn
                      (let ((total-width spacing)))
                      (let ((count 0)))
                      (block break
                        (loop while t do
                          (inc! total-width (+ max-cell-width spacing))
                          (when (> total-width max-width)
                            (break))
                          (inc! count)))
                      (max count 1))))
        (setf nrows (max (ceiling/ ncells ncolumns) 1))
    otherwise =>
      (setf ; Try to make this a golden-ratio menu
      ; Deduce golden ratio from other parameters
      ncolumns (max (floor/ (sqrt (/ (* (* ncells max-cell-width) max-cell-height) 1.6))
                             (max max-cell-width 1)) 1))
      (setf nrows (max (ceiling/ ncells ncolumns) 1)))
  (let ((row-heights (make <simple-vector> :size nrows :fill 0))) (declare (dylan-type row-heights <simple-object-vector>)))
  (let ((column-widths (make <simple-vector> :size ncolumns :fill 0))) (declare (dylan-type column-widths <simple-object-vector>)))
  (let ((row-count 0)))
  (let ((column-count 0)))
  ; Collect row heights and column widths into temp arrays.
  ; We need to remember for each row its total height and
  ; the difference between the smallest top and the largest top.
  ; For each row remember the total height and then remember the maximum
  ; difference between the row top and the y-position of the row.
  (local (local-method size-cells (cell) (declare (dylan-results))
          (multiple-value-bind (width height) (box-size cell))
          (max! (aref column-widths column-count)
               (max width (%min-width cell)))
          (max! (aref row-heights row-count)
               (max height (%min-height cell)))
          (cond (row-wise?
            (inc! column-count)
            (when (equal column-count ncolumns)
              (inc! row-count)
              (setf column-count 0)))
          (t
              (inc! row-count)
            (when (equal nrows row-count)
              (inc! column-count)
              (setf row-count 0))))))
  (do-item-list-cells size-cells item-list)
  ; Now default the x-spacing to a spacing that spreads the
  ; columns evenly over the entire width of the menu
  (unless x-spacing
    (setf x-spacing (cond (max-width
                   (let ((total-width 0)))
                   (loop for column :: <integer> from 0 below ncolumns do
                     (inc! total-width (aref column-widths column)))
                   (floor/ (- max-width total-width) (+ ncolumns 1)))
                 (t
                   (text-size sheet #\Space)))))
  (setf row-count 0)
  (setf column-count 0)
  (let ((total-height 0)))
  (let ((total-width (cond (initial-spacing x-spacing) (t 0)))))
  (local (local-method adjust-cells (cell) (declare (dylan-results))
          (multiple-value-bind (cell-width cell-height) (box-size cell))
          (let ((column-width (aref column-widths column-count))))
          (let ((row-height (aref row-heights row-count))))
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
          (cond (row-wise?
            (inc! total-width (+ column-width x-spacing))
            (inc! column-count)
            (when (equal ncolumns column-count)
              (setf total-width (cond (initial-spacing x-spacing) (t 0)))
              (inc! total-height (+ row-height y-spacing))
              (setf column-count 0)
              (inc! row-count)))
          (t
            (inc! total-height (+ row-height y-spacing))
            (inc! row-count)
            (when (equal nrows row-count)
              (setf total-height 0)
              (inc! total-width (+ column-width x-spacing))
              (setf row-count 0)
              (inc! column-count))))))
  (do-item-list-cells adjust-cells item-list))

(defmethod do-formatting-items
    ((sheet <output-recording-mixin>) (continuation <function>)
     &rest initargs
     &key x y x-spacing y-spacing initial-spacing
          n-columns n-rows max-width max-height (row-wise? t)
          (record-class <item-list-record>) (move-caret? t)
     &allow-other-keys) (declare (dylan-results (record <item-list-record>)))
  (dynamic-extent initargs)
  (with-keywords-removed (equal initargs initargs) (vector :x :y :x-spacing :y-spacing :initial-spacing
                                                :n-rows :n-columns :max-width :max-height
                                                :row-wise? :record-class :move-caret?)
    (let ((item-list (with-output-recording-options sheet :draw? nil :record? t
          (with-end-of-line-action sheet :|allow|
            (with-end-of-page-action sheet :|allow|
              (apply do-with-new-output-record
                    sheet continuation
                    :record-class record-class
                    (and (:constructor (eq record-class <item-list-record>))
                                 <item-list-record>-constructor)
                    :x-spacing
                      (process-spacing-arg sheet x-spacing :|horizontal|
                                          :form :|formatting-items|)
                    :y-spacing
                      (or (process-spacing-arg sheet y-spacing :|vertical|
                                          :form :|formatting-items|)
                      2)
                    :initial-spacing initial-spacing
                    :n-columns n-columns :n-rows n-rows
                    :max-width max-width :max-height max-height
                    :row-wise? row-wise?
                    initargs)))))))
    (layout-item-list item-list sheet)
    (cond ((and x y)
      (%set-sheet-position item-list x y))
    (t
      (multiple-value-bind (x y) (sheet-caret-position sheet))
      (%set-sheet-position item-list x y)))
    (recompute-region item-list)
    (when (sheet-drawing? sheet)
      (repaint-sheet item-list $everywhere))
    (when move-caret?
      (move-caret-beyond-output-record sheet item-list))
    item-list))

(defmethod format-items
    ((items <sequence>) (sheet <output-recording-mixin>) (object-printer <function>)
     &key x y x-spacing y-spacing initial-spacing (row-wise? t)
          n-rows n-columns max-width max-height
          (record-class <item-list-record>)
          (cell-align-x :|left|) (cell-align-y :|top|)) (declare (dylan-results (record <item-list-record>)))
  (formatting-items sheet
                    :x x :y y :x-spacing x-spacing :y-spacing y-spacing
                    :initial-spacing initial-spacing :row-wise? row-wise?
                    :n-rows n-rows :n-columns n-columns
                    :max-width max-width :max-height max-height
                    :record-class record-class
    (local (local-method format-item (item) (declare (dylan-results))
            (formatting-cell sheet
                             :align-x cell-align-x
                             :align-y cell-align-y
              (object-printer item sheet))))
    (do format-item items)))
