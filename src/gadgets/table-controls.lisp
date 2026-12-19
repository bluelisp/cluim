;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(table-control make-table-control table-control-view table-control-columns
          table-column make-table-column table-column-heading table-column-width
          table-column-alignment table-column-generator table-column-callback
          table-item add-column remove-column))

;/ Table controls

(deftype table-control-view () '(member :table :list :small-icon :large-icon))

; The items in a table control are layed out as a sets of rows,
; and the rows can have multiple columns
; Note that items are not modelled as sheets!
(defclass table-control (basic-choice-gadget)
  ((view :initarg :view :initform :table :reader table-control-view :accessor %table-control-view)
   ; Takes an object, produces two icons -- a small and a large icon
   (icon-function :initarg :icon-function :initform nil :reader table-control-icon-function)
   ; Describes each column in the table
   (columns :initarg :columns :reader table-control-columns :accessor %table-control-columns)))

(defun make-table-control (&rest initargs) (apply #'make-instance 'table-control initargs))

; 'columns' is a vector of <table-column> objects...
; ...or your must supply 'headings' and 'generators'
(defmethod initialize-instance :after ((pane table-control)
                                       &key (columns nil columns-p)
                                         (headings nil headings-p) (generators nil generators-p)
                                         widths alignments callbacks)
  ; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
  ;; The collection superclass instead copies sequences into replaceable CL vectors.
  (check-type (table-control-view pane) table-control-view)
  (assert (or columns-p (and headings-p generators-p)) ()
          "You must supply either columns, or headings and generators")
  (setf (%table-control-columns pane)
        (if columns-p
            (map 'vector (lambda (column) (check-type column table-column) column) columns)
            (let ((count (length headings)))
              (assert (= count (length generators)) () "There must be as many generators as headings")
              (loop for option in (list widths alignments callbacks)
                    for name in '(:widths :alignments :callbacks)
                    when option do (assert (= count (length option)) ()
                                           "~S must have as many entries as headings" name))
              (map 'vector
                   (lambda (index)
                     (make-table-column :heading (elt headings index)
                                        :generator (elt generators index)
                                        :width (or (and widths (elt widths index)) 100)
                                        :alignment (or (and alignments (elt alignments index)) :left)
                                        :callback (and callbacks (elt callbacks index))))
                   (loop for index below count collect index))))))

; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
;; The shared item setter makes the same copy on replacement.

(defclass table-column ()
  ((heading :initarg :heading :reader table-column-heading)
   (width :initarg :width :initform 100 :reader table-column-width)
   (alignment :initarg :alignment :initform :left :reader table-column-alignment)
   (generator :initarg :generator :reader table-column-generator)
   (callback :initarg :callback :initform nil :reader table-column-callback)))

(defmethod initialize-instance :after ((column table-column) &key)
  (unless (stringp (table-column-heading column))
    (error 'type-error :datum (table-column-heading column) :expected-type 'string))
  (unless (typep (table-column-width column) '(integer 1))
    (error 'type-error :datum (table-column-width column) :expected-type '(integer 1)))
  (unless (typep (table-column-alignment column) 'x-alignment)
    (error 'type-error :datum (table-column-alignment column) :expected-type 'x-alignment))
  (unless (functionp (table-column-generator column))
    (error 'type-error :datum (table-column-generator column) :expected-type 'function))
  (unless (or (null (table-column-callback column)) (functionp (table-column-callback column)))
    (error 'type-error :datum (table-column-callback column) :expected-type '(or null function))))

(defun make-table-column (&rest initargs) (apply #'make-instance 'table-column initargs))

(defclass table-item (item)
  ((object :initarg :object :initform nil :reader item-object)))

; Views, etc
(defmethod (setf table-control-view) (view (pane table-control))
  (check-type view table-control-view)
  (setf (%table-control-view pane) view)
  (repaint pane)
  view)

(defmethod control-item-class ((pane table-control)) 'table-item)

; AFTER indicates which item to place the new item after
; Update the set of items, bypassing 'note-gadget-items-changed'
; Update the selection by incrementing the indices of anything
; after the newly added item
; Update the selection by decrementing the indices of anything
; after the deleted item
;; Tables inherit the same add/remove implementation as list controls.

(defun add-column (pane column index)
  (do-add-column pane column index))

(defgeneric do-add-column (pane column index))
(defmethod do-add-column ((pane table-control) column index)
  (check-type column table-column)
  (setf (%table-control-columns pane) (insert-collection-element (table-control-columns pane) column index))
  (repaint pane)
  column)

(defun remove-column (pane index)
  (do-remove-column pane index))

(defgeneric do-remove-column (pane index))
(defmethod do-remove-column ((pane table-control) index)
  (let ((removed (aref (table-control-columns pane) index)))
    (setf (%table-control-columns pane) (remove-collection-element (table-control-columns pane) index))
    (repaint pane)
    removed))

;/ Column-click callbacks

(defmethod collection-header-height ((gadget table-control))
  (if (eq (table-control-view gadget) :table) +collection-row-height+ 0))

(defmethod collection-click ((gadget table-control) x y event)
  (declare (ignore event))
  (if (and (<= 0 y) (< y (collection-header-height gadget)))
      (loop for column across (table-control-columns gadget)
            for left = 0 then right
            for right = (+ left (table-column-width column))
            when (<= left x (1- right)) do
              (let ((callback (table-column-callback column)))
                ;--- Perhaps this should pass both the gadget and the column
                (when callback (funcall callback gadget)))
              (return))
      (call-next-method)))

(defun paint-table-cells (gadget medium y color text-key)
  (loop for column across (table-control-columns gadget)
        for left = 0 then right
        for right = (+ left (table-column-width column))
        for text = (princ-to-string (funcall text-key column))
        for free = (max 0 (- (table-column-width column) 12 (* 8 (length text))))
        for x = (+ left 6 (case (table-column-alignment column)
                            (:right free) ((:center :centre) (floor free 2)) (otherwise 0)))
        do (draw-text medium text x (+ y 15) :color color)))

(defmethod paint-collection-row ((gadget table-control) medium item index y selected-p)
  (declare (ignore index))
  (if (eq (table-control-view gadget) :table)
      (paint-table-cells gadget medium y (if selected-p #xffffff #x222222)
                         (lambda (column) (funcall (table-column-generator column) item)))
      (call-next-method)))

(defmethod paint-sheet :after ((gadget table-control) (medium medium) region)
  (declare (ignore region))
  (let ((height (collection-header-height gadget)))
    (when (plusp height)
      (draw-rectangle medium 1 1 (1- (sheet-size gadget)) height :filled t :color #xe8e8e8)
      (paint-table-cells gadget medium 0 #x222222 #'table-column-heading))))
