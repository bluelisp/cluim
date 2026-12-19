;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Menu formatting, aka item list formatting

(export '(item-list-record format-items formatting-items do-formatting-items layout-item-list
          do-item-list-cells))

; Item list output record
;; Share spacing, layout and equalization with table records. Items contain
;; cells directly rather than enclosing them in row or column records.
(defclass item-list-record (table-record)
  ((initial-spacing :initarg :initial-spacing :initform nil :reader %initial-spacing)
   (n-columns :initarg :n-columns :initform nil :reader %n-columns)
   (n-rows :initarg :n-rows :initform nil :reader %n-rows)
   (max-width :initarg :max-width :initform nil :reader %max-width)
   (max-height :initarg :max-height :initform nil :reader %max-height)
   (row-wise :initarg :row-wise :initarg :row-wise? :initform t :reader %row-wise-p)))

(defmethod initialize-instance :after ((record item-list-record) &key)
  (with-slots (n-columns n-rows max-width max-height) record
    (check-type n-columns (or null (integer 1 *)))
    (check-type n-rows (or null (integer 1 *)))
    (check-type max-width (or null (integer 0 *)))
    (check-type max-height (or null (integer 0 *)))))

(defmethod match-output-records
    ((record item-list-record)
     &key initial-spacing n-columns n-rows max-width max-height (row-wise t)
       (row-wise? row-wise) &allow-other-keys)
  (and (call-next-method)
       (eql (%initial-spacing record) initial-spacing)
       (eql (%n-columns record) n-columns)
       (eql (%n-rows record) n-rows)
       (eql (%max-width record) max-width)
       (eql (%max-height record) max-height)
       (eql (%row-wise-p record) row-wise?)))

(defun do-item-list-cells (function item-list)
  (do-table-elements function item-list 'cell-record))

;---*** Reconcile with 'compose-space' and 'allocate-space'
(defun layout-item-list (item-list medium x y)
  ; We will set the local variables NROWS and NCOLUMNS below, but we never
  ; change the slot values themselves, because that will break redisplay.
  ; Ditto, X-SPACING and Y-SPACING.
  (let ((ncolumns (%n-columns item-list))
        (nrows (%n-rows item-list))
        (ncells 0)
        (max-cell-width 0)
        (max-cell-height 0)
        (x-spacing (table-x-spacing item-list))
        (y-spacing (table-y-spacing item-list))
        (initial-spacing (%initial-spacing item-list))
        (max-width (%max-width item-list))        ; don't make the men;
        (max-height (%max-height item-list))      ; exceed these bound;
        (row-wise-p (%row-wise-p item-list))
        (total-width 0))
    (flet ((count-cells (cell)
             (multiple-value-bind (width height) (compose-space cell)
               (setf max-cell-width (max width max-cell-width)
                     max-cell-height (max height max-cell-height))
               (incf total-width width)
               (incf ncells))))
      (do-item-list-cells #'count-cells item-list))
    ; Compute geometry
    (check-type x-spacing (or null (integer 0 *)))
    (check-type y-spacing (integer 0 *))
    (cond
      ((zerop ncells) (setf nrows 0 ncolumns 0 x-spacing 0))
      (ncolumns (setf nrows (ceiling ncells ncolumns)))
      (nrows (setf ncolumns (ceiling ncells nrows)))
      (max-height
       ; Could compute nrows/ncols better...
       ;; Count the gaps *between* rows. Avoid the original unbounded loop
       ;; when both the cell height and spacing are zero.
       (let ((stride (+ max-cell-height y-spacing)))
         (setf nrows (if (zerop stride) ncells
                         (max 1 (min ncells (floor (+ max-height y-spacing) stride))))
               ncolumns (ceiling ncells nrows))))
      (max-width
       (let ((spacing (or x-spacing (ceiling (text-size medium " ")))))
         (when (equalize-column-widths-p item-list)
           (setf total-width (* ncells max-cell-width)))
         (setf ncolumns
               (if (<= (+ total-width (* (1+ ncells) spacing)) max-width)
                   ncells
                   ; Won't fit in one row, use a more conservative computation
                   ; that uses max-cell-width instead of the actual widths
                   ; This could still be more accurate than it is.
                   (max 1 (floor (- max-width spacing) (+ max-cell-width spacing))))
               nrows (ceiling ncells ncolumns))))
      (t
       (setf ; Try to make this a golden-ratio menu
        ; Deduce golden ratio from other parameters
        ncolumns (max 1 (min ncells (floor (sqrt (/ (* ncells max-cell-width max-cell-height) 1.6d0))
                                          (max max-cell-width 1))))
        nrows (ceiling ncells ncolumns))))
    (let ((cells (make-array (list nrows ncolumns) :initial-element nil))
          (column-widths (make-array ncolumns :initial-element 0))
          (index 0))
      ; Collect row heights and column widths into temp arrays.
      ; We need to remember for each row its total height and
      ; the difference between the smallest top and the largest top.
      ; For each row remember the total height and then remember the maximum
      ; difference between the row top and the y-position of the row.
      ;; Table-layout maintains the heights. We also need widths here to
      ;; distribute spare space before the layout is constructed.
      (flet ((size-cells (cell)
               (multiple-value-bind (major minor) (floor index (if row-wise-p ncolumns nrows))
                 (let ((row (if row-wise-p major minor))
                       (column (if row-wise-p minor major)))
                   (setf (aref cells row column) cell
                         (aref column-widths column) (max (aref column-widths column)
                                                          (compose-space cell))))
                 (incf index))))
        (do-item-list-cells #'size-cells item-list))
      ; Now default the x-spacing to a spacing that spreads the
      ; columns evenly over the entire width of the menu
      (unless x-spacing
        (let ((width (if (equalize-column-widths-p item-list)
                         (* max-cell-width ncolumns)
                         (reduce #'+ column-widths :initial-value 0))))
          (setf x-spacing (if max-width
                              (max 0 (floor (- max-width width) (1+ ncolumns)))
                              (ceiling (text-size medium " "))))))
      (allocate-formatted-layout item-list cells (if initial-spacing (+ x x-spacing) x) y
                                 x-spacing y-spacing)
      (flet ((adjust-cells (cell)
               ;---*** This assumes that the cell is right inside of the row.
               ;---*** What if you want a presentation around a cell?
               (render-cell cell medium)))
        (do-item-list-cells #'adjust-cells item-list))))
  (recompute-region item-list)
  item-list)


(defgeneric do-formatting-items (target continuation &rest options &key &allow-other-keys))
(defmethod do-formatting-items
    ((medium recording-medium) continuation
     &rest options &key (x 0) (y 0) x-spacing (y-spacing 2) initial-spacing
       n-columns n-rows max-width max-height (row-wise t) (row-wise? row-wise)
       equalize-column-widths (equalize-column-widths? equalize-column-widths)
       (record-class 'item-list-record) body-record &allow-other-keys)
  (declare (ignore options))
  "Call CONTINUATION with a recording medium to collect cells. Return the
item list and allocated layout. A NIL X-SPACING requests automatic spacing."
  (let ((item-list (make-instance record-class
                                  :x-spacing x-spacing :y-spacing y-spacing
                                  :initial-spacing initial-spacing
                                  :n-columns n-columns :n-rows n-rows
                                  :max-width max-width :max-height max-height
                                  :row-wise row-wise?
                                  :equalize-column-widths equalize-column-widths?)))
    (if body-record
        (progn
          (do-with-output-record
           medium item-list
           (lambda (record)
             (declare (ignore record))
             (funcall continuation item-list)
             (layout-item-list item-list medium x y)))
          (add-output-record medium item-list))
        (call-with-record-group
         medium item-list
         (lambda (target)
           (funcall continuation target)
           (layout-item-list item-list target x y))))
    (values item-list (formatted-table-layout item-list))))

; Sheet/caret item continuation from the original implementation.
(defmethod do-formatting-items
    ((sheet output-recording-mixin) (continuation function)
     &rest initargs &key x y x-spacing y-spacing initial-spacing
       n-columns n-rows max-width max-height (row-wise t) (row-wise? row-wise)
       equalize-column-widths (equalize-column-widths? equalize-column-widths)
       (record-class 'item-list-record) (move-caret t) (move-caret? move-caret)
     &allow-other-keys)
  (let ((filtered (%remove-plist-keys
                   (remove-record-initargs initargs)
                   '(:x :y :x-spacing :y-spacing :initial-spacing :n-rows :n-columns
                     :max-width :max-height :row-wise :row-wise? :equalize-column-widths
                     :equalize-column-widths? :move-caret :move-caret? :body-record))))
    (let ((item-list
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
                            :x-spacing (process-spacing-arg sheet x-spacing :horizontal
                                                            :form :formatting-items)
                            :y-spacing (or (process-spacing-arg sheet y-spacing :vertical
                                                                :form :formatting-items) 2)
                            :initial-spacing initial-spacing :n-columns n-columns :n-rows n-rows
                            :max-width max-width :max-height max-height :row-wise row-wise?
                            :equalize-column-widths equalize-column-widths? filtered))
                   :allow))
                :allow))
             :draw nil :record t)))
      (layout-item-list item-list sheet 0 0)
      (if (and x y)
          (%set-sheet-position item-list x y)
          (multiple-value-bind (x y) (sheet-caret-position sheet)
            (%set-sheet-position item-list x y)))
      (recompute-region item-list)
      (when (and (sheet-drawing-p sheet) (sheet-medium sheet))
        (replay-output-record item-list (sheet-medium sheet)))
      (when move-caret? (move-caret-beyond-output-record sheet item-list))
      item-list)))

(defun %format-items
    (items medium &key (x 0) (y 0) n-rows n-columns max-width max-height
                     (x-spacing (unless max-width 0)) (y-spacing 0) initial-spacing (row-wise t)
                     (record-class 'item-list-record)
                     (align-x :left) (align-y :top) (cell-align-x align-x) (cell-align-y align-y)
                     (printer #'princ-to-string) (type-function #'type-of) equalize-column-widths
                     (min-width 0) (min-height 0))
  "Record selectable text items. Specify a column or row count, maximum
height or width, or leave all four unspecified for golden-ratio sizing.
PRINTER returns a string. For arbitrary drawings use DO-FORMATTING-ITEMS."
  (flet ((format-item (target)
           (map nil (lambda (item)
                      (format-text-cell item target printer type-function
                                        cell-align-x cell-align-y min-width min-height))
                items)))
    (do-formatting-items medium #'format-item
                         :x x :y y :x-spacing x-spacing :y-spacing y-spacing
                         :initial-spacing initial-spacing :row-wise row-wise
                         :n-rows n-rows :n-columns n-columns
                         :max-width max-width :max-height max-height
                         :equalize-column-widths equalize-column-widths
                         :record-class record-class)))

; The two-argument CL printer remains the default.  A third positional function
; selects the original OBJECT-PRINTER protocol, which draws directly into a cell.
(defun format-items (items target &rest arguments)
  (if (and arguments (functionp (first arguments)))
      (let* ((object-printer (pop arguments))
             (options (%remove-plist-keys arguments '(:printer :type-function)))
             (align-x (or (getf arguments :cell-align-x) :left))
             (align-y (or (getf arguments :cell-align-y) :top)))
        (flet ((format-item (record)
                 (declare (ignore record))
                 (map nil (lambda (item)
                            (if (typep target 'recording-medium)
                                (do-formatting-cell
                                 target
                                 (lambda (cell-target x y)
                                   (declare (ignore x y))
                                   (funcall object-printer item cell-target))
                                 :align-x align-x :align-y align-y)
                                (do-formatting-cell
                                 target (lambda () (funcall object-printer item target))
                                 :align-x align-x :align-y align-y)))
                      items)))
          (apply #'do-formatting-items target #'format-item options)))
      (apply #'%format-items items target arguments)))
