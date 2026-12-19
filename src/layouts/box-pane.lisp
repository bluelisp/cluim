;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Box Panes

; In Motif, this would be a row-column widget...
(defclass <box-layout-pane>
    (<layout-border-mixin>
     <layout-pane>) ((dylan-slot
  sealed slot %max-major-size :: <integer> = 0) (dylan-slot
  sealed slot %max-minor-size :: <integer> = 0)) (declare (dylan-modifiers open abstract)))

; Bits 12..13 of 'sheet-flags' are reserved for box layouts
(defconstant %equalize_widths #o10000 (declare (dylan-type %equalize_widths <integer>)))
(defconstant %equalize_heights #o20000 (declare (dylan-type %equalize_heights <integer>)))

(defmethod initialize
    ((box <box-layout-pane>) &key (equalize-widths? nil) (equalize-heights? nil))
  (next-method)
  (let ((bits (logior (cond (equalize-widths? %equalize_widths) (t 0))
                    (cond (equalize-heights? %equalize_heights) (t 0))))))
  (setf (sheet-flags box) (logior (sheet-flags box) bits)))

; Don't change the order of the sheets, because that will break the layout
; Note that 'raise-sheet' will arrange to raise mirrors, which is OK
(defmethod do-raise-sheet
    ((parent <box-layout-pane>) (sheet <sheet>) &key (activate? t)) (declare (dylan-results))
  (ignore activate?)
  nil)

(defmethod layout-equalize-widths?
    ((box <box-layout-pane>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (equalize? <boolean>)))
  (equal (logand (sheet-flags box) %equalize_widths) %equalize_widths))

(defmethod layout-equalize-heights?
    ((box <box-layout-pane>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (equalize? <boolean>)))
  (equal (logand (sheet-flags box) %equalize_heights) %equalize_heights))

(defun box-pane-compose-space
    ((box-pane <box-layout-pane>)
     (requested-major (false-or <integer>))
     (fn-major <function>) (fn-major- <function>) (fn-major+ <function>)
     (requested-minor (false-or <integer>))
     (fn-minor <function>) (fn-minor- <function>) (fn-minor+ <function>)
     (space-composer <function>) (space-req-creator <function>)
     &key equalize-major-size? equalize-minor-size?)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore equalize-minor-size?)
  (let ((children (sheet-children box-pane))))
  (let ((n-children (- (size children) (count sheet-withdrawn? children)))) (declare (dylan-type n-children <integer>)))
  (let ((major 0)) (declare (dylan-type major <integer>)))
  (let ((major+ 0)) (declare (dylan-type major+ <integer>)))
  (let ((major- 0)) (declare (dylan-type major- <integer>)))
  (let ((minor 0)) (declare (dylan-type minor <integer>)))
  (let ((minor+ 0)) (declare (dylan-type minor+ <integer>)))
  (let ((minor- 0)) (declare (dylan-type minor- <integer>)))
  (let ((minor-min 0)) (declare (dylan-type minor-min <integer>)))
  (let ((minor-max 0)) (declare (dylan-type minor-max <integer>)))
  (let ((max-major-size 0)) (declare (dylan-type max-major-size <integer>)))
  (let ((max-minor-size 0)) (declare (dylan-type max-minor-size <integer>)))
  (local (local-method update-major-space (space-req) (declare (dylan-results))
          (let ((m (fn-major box-pane space-req))) (declare (dylan-type m <integer>)))
          (let ((m+ (fn-major+ box-pane space-req))) (declare (dylan-type m+ <integer>)))
          (let ((m- (fn-major- box-pane space-req))) (declare (dylan-type m- <integer>)))
          (max! max-major-size m)
          (inc! major m)
          (inc! major+ m+)
          (inc! major- m-))
        (local-method update-minor-space (space-req) (declare (dylan-results))
          (let ((m (fn-minor box-pane space-req))) (declare (dylan-type m <integer>)))
          (let ((m+ (fn-minor+ box-pane space-req))) (declare (dylan-type m+ <integer>)))
          (let ((m- (fn-minor- box-pane space-req))) (declare (dylan-type m- <integer>)))
          (max! max-minor-size m)
          (max! minor-max m+)
          (max! minor-min m-)
          (setf minor (min (max minor m minor-min) minor-max))))
  (loop for child in children do
    (when child
      (let ((child child)) (declare (dylan-type child <basic-sheet>)))        ; force tighter type...
      (unless (sheet-withdrawn? child)
        (let ((space-req (space-composer child))))
        (update-major-space space-req)
        (update-minor-space space-req))))
  (let ((border*2 (* (layout-border box-pane) 2))))
  (local (local-method cleanup-major-space () (declare (dylan-results))
          (let ((size-for-spacing (+ (* (- n-children 1) (box-pane-major-spacing box-pane)) border*2))) (declare (dylan-type size-for-spacing <integer>)))
          (cond (equalize-major-size?
            (setf major (+ (* n-children max-major-size) size-for-spacing))
            (when (< major- $fill) (setf major- major))
            (when (< major+ $fill) (setf major+ major)))
          (t
            (inc! major size-for-spacing)
            (inc! major- size-for-spacing)
            (inc! major+ size-for-spacing)))
          ; If there's a requested size, use it, but ensure that it
          ; falls between the min and max sizes
          (when requested-major
            (setf major (max major- (min major+ requested-major)))))
        (local-method cleanup-minor-space () (declare (dylan-results))
          (setf minor- (+ minor-min border*2))
          (setf minor+ (+ minor-max border*2))
          (setf minor (+ minor border*2))
          (when requested-minor
            (setf minor (max minor- (min minor+ requested-minor))))))
  (cleanup-major-space)
  (cleanup-minor-space)
  (setf (%max-major-size box-pane) max-major-size)
  (setf (%max-minor-size box-pane) max-minor-size)
  (space-req-creator major major- major+ minor minor- minor+))

(defun box-pane-allocate-space
    ((box-pane <box-layout-pane>)
     (major-sizes <vector>) (box-major-size <integer>) (box-minor-size <integer>)
     (compose <function>) (alignment-function <function>) (set-child-edges <function>)
     &key major-size-override minor-size-override) (declare (dylan-results))
  (let ((border (layout-border box-pane))))
  (let ((major-spacing (box-pane-major-spacing box-pane))) (declare (dylan-type major-spacing <integer>)))
  (let ((major-position border)) (declare (dylan-type major-position <integer>)))
  (loop for sheet in sheet-children (box-pane) ,
       suggested-major-size :: <integer> in major-sizes do
    (when sheet
      (let ((sheet sheet)) (declare (dylan-type sheet <basic-sheet>)))        ; force tighter type...
      (unless (sheet-withdrawn? sheet)
        (multiple-value-bind ((major-size <integer>) (minor-size <integer>)) (compose sheet
                    :minor box-minor-size
                    :major suggested-major-size))
        (let ((minor-position (+ (alignment-function box-pane sheet 0 (- box-minor-size minor-size)) border))) (declare (dylan-type minor-position <integer>)))
        (let ((major-size (or major-size-override major-size))) (declare (dylan-type major-size <integer>)))
        (let ((minor-size (or minor-size-override minor-size))) (declare (dylan-type minor-size <integer>)))
        (set-child-edges sheet
                        major-position minor-position
                        (+ major-position major-size) (+ minor-position minor-size))
        (inc! major-position (+ major-size major-spacing))))))


;/ Row panes, formerly known as hboxes

(defclass <row-layout>
    (<horizontal-layout-mixin> <box-layout-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod box-pane-major-spacing
    ((box <row-layout>)) (declare (dylan-results (spacing <integer>)))
  (layout-x-spacing box))

(defmethod do-compose-space
    ((box-pane <row-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (local (local-method space-composer
            (child) (declare (dylan-results (sr <space-requirement>)))
          (compose-space child :height height))
        (local-method space-req-creator
            (width min-width max-width height min-height max-height)
         (declare (dylan-results (sr <space-requirement>)))
          (make <space-requirement>
               :width width :min-width min-width :max-width max-width
               :height height :min-height min-height :max-height max-height)))
  (dynamic-extent space-composer space-req-creator)
  (cond ((empty? (sheet-children box-pane))
    (default-space-requirement box-pane :width width :height height))
  (t
    (box-pane-compose-space
      box-pane
       width
       space-requirement-width space-requirement-min-width space-requirement-max-width
       height
       space-requirement-height space-requirement-min-height space-requirement-max-height
       space-composer space-req-creator
       :equalize-major-size? (layout-equalize-widths? box-pane)
       :equalize-minor-size? (layout-equalize-heights? box-pane)))))

(defmethod do-allocate-space
    ((box-pane <row-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((space-requirement (compose-space box-pane :width width :height height))))
  (let ((children (sheet-children box-pane))))
  (let ((n-children (- (size children) (count sheet-withdrawn? children)))) (declare (dylan-type n-children <integer>)))
  (let ((total-spacing (* (- n-children 1) (box-pane-major-spacing box-pane)))))
  (let ((sizes (compose-space-for-items
        box-pane
         (- width total-spacing) space-requirement children
         space-requirement-width space-requirement-min-width space-requirement-max-width
         (lambda (child)
           (compose-space child :height height))
         :ratios (layout-x-ratios box-pane)))))
  (box-pane-allocate-space
    box-pane sizes width height
     (lambda (child &key major minor)
       (let ((space-req (compose-space child :width major :height minor))))
       (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
       (values (constrain-size (or major w) w- w+)
              (constrain-size (or minor h) h- h+)))
     layout-align-sheet-y set-sheet-edges
     :major-size-override (and (layout-equalize-widths? box-pane) (%max-major-size box-pane))
     :minor-size-override (and (layout-equalize-heights? box-pane) (%max-minor-size box-pane))))


; Options can be any of the pane sizing options, plus SPACING: and X-RATIOS:, etc
(define-macro horizontally
  (dylan-brace (horizontally &rest ? options:expression
      ? contents:*))
    => (dylan-brace (make <row-layout> :children (vector ? contents) ? options))
 :contents
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? pane-spec:* ...) => (dylan-brace ? pane-spec ...)
 :pane-spec
  ;--- It would be nice to have syntax for ratios...
  (dylan-brace ? pane:expression) => (dylan-brace ? pane))


;/ Default implementation

(defclass <row-layout-pane> (<row-layout>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <row-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <row-layout-pane> nil))

(define-domain make sealed singleton (<row-layout-pane>))
(define-domain initialize sealed <row-layout-pane>)


;/ Column panes, formerly known as vboxes

(defclass <column-layout>
    (<vertical-layout-mixin> <box-layout-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod box-pane-major-spacing
    ((box <column-layout>)) (declare (dylan-results (spacing <integer>)))
  (layout-y-spacing box))

(defmethod do-compose-space
    ((box-pane <column-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (local (local-method space-composer
            (child) (declare (dylan-results (space-req <space-requirement>)))
          (compose-space child :width width))
        (local-method space-req-creator
            (height min-height max-height width min-width max-width)
         (declare (dylan-results (space-req <space-requirement>)))
          (make <space-requirement>
               :width width :min-width min-width :max-width max-width
               :height height :min-height min-height :max-height max-height)))
  (dynamic-extent space-composer space-req-creator)
  (cond ((empty? (sheet-children box-pane))
    (default-space-requirement box-pane :width width :height height))
  (t
    (box-pane-compose-space
      box-pane
       height
       space-requirement-height space-requirement-min-height space-requirement-max-height
       width
       space-requirement-width space-requirement-min-width space-requirement-max-width
       space-composer space-req-creator
       :equalize-major-size? (layout-equalize-heights? box-pane)
       :equalize-minor-size? (layout-equalize-widths? box-pane)))))

(defmethod do-allocate-space
    ((box-pane <column-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((space-requirement (compose-space box-pane :width width :height height))))
  (let ((children (sheet-children box-pane))))
  (let ((n-children (- (size children) (count sheet-withdrawn? children)))) (declare (dylan-type n-children <integer>)))
  (let ((total-spacing (* (- n-children 1) (box-pane-major-spacing box-pane)))))
  (let ((sizes (compose-space-for-items
        box-pane
         (- height total-spacing) space-requirement children
         space-requirement-height space-requirement-min-height space-requirement-max-height
         (lambda (sheet)
           (compose-space sheet :width width))
         :ratios (layout-y-ratios box-pane)))))
  (box-pane-allocate-space
    box-pane sizes height width
     (lambda (child &key major minor)
       (let ((space-req (compose-space child :width major :height minor))))
       (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
       (values (constrain-size (or major h) h- h+)
              (constrain-size (or minor w) w- w+)))
     layout-align-sheet-x
     (lambda ((sheet <basic-sheet>)
             (top <integer>) (left <integer>) (bottom <integer>) (right <integer>))
       (set-sheet-edges sheet left top right bottom))
     :major-size-override (and (layout-equalize-heights? box-pane) (%max-major-size box-pane))
     :minor-size-override (and (layout-equalize-widths? box-pane) (%max-minor-size box-pane))))


; Options can be any of the pane sizing options, plus SPACING:
(define-macro vertically
  (dylan-brace (vertically &rest ? options:expression
      ? contents:*))
    => (dylan-brace (make <column-layout> :children (vector ? contents) ? options))
 :contents
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? pane-spec:* ...) => (dylan-brace ? pane-spec ...)
 :pane-spec
  ;--- It would be nice to have syntax for ratios...
  (dylan-brace ? pane:expression) => (dylan-brace ? pane))


;/ Default implementation

(defclass <column-layout-pane> (<column-layout>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <column-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <column-layout-pane> nil))

(define-domain make sealed singleton (<column-layout-pane>))
(define-domain initialize sealed <column-layout-pane>)
