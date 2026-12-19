;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Font mapping

(define-protocol <<font-mapping-protocol>> <<text-style-protocol>>
  ; Mapping text styles to fonts
  function (text-style-mapping
    port :: <abstract-port> style :: <text-style> &key character-set)
 (=> font)
  function (do-text-style-mapping
    port :: <abstract-port> style :: <text-style> character-set) (=> font)
  function (text-style-mapping-setter
    mapping port :: <abstract-port> style :: <text-style> &key character-set)
 (=> mapping)
  function (text-style-mapping-exists?
    port :: <abstract-port> style :: <text-style> &key character-set exact-size?)
 (=> true? :: <boolean>)
  function (standardize-text-style
    port :: <abstract-port> style :: <text-style> &key character-set)
 (=> style :: <text-style>)
  function (standardize-text-style-size
    port :: <abstract-port> style :: <text-style> size-alist &key character-set)
 (=> style :: <text-style>))

(define-protocol <<font-protocol>> <<text-style-protocol>>
  ; Font metrics, which get done in the back end
  function (font-metrics
    text-style :: <text-style> port :: <abstract-port> &key character-set)
 (=> font width :: <real> height :: <real> ascent :: <real> descent :: <real>)
  function (font-width
    text-style :: <text-style> port :: <abstract-port> &key character-set)
 (=> width :: <real>)
  function (font-height
    text-style :: <text-style> port :: <abstract-port> &key character-set)
 (=> height :: <real>)
  function (font-ascent
    text-style :: <text-style> port :: <abstract-port> &key character-set)
 (=> ascent :: <real>)
  function (font-descent
    text-style :: <text-style> port :: <abstract-port> &key character-set)
 (=> descent :: <real>)
  function (fixed-width-font?
    text-style :: <text-style> port :: <abstract-port> &key character-set)
 (=> true? :: <boolean>)
  ; Text measurement
  function (text-size
    drawable :: (type-union <abstract-port> <drawable>) string-or-char
     &key text-style :start _start :end _end do-newlines? do-tabs?)
 (=> largest-x :: <real> largest-y :: <real>
     cursor-x :: <real> cursor-y :: <real> baseline :: <real>)
  function (glyph-for-character
    port :: <abstract-port> char :: <character> text-style :: <text-style> &key font)
 (=> index :: <integer> font
     escapement-x :: <real> escapement-y :: <real>
     origin-x :: <real> origin-y :: <real> bb-x :: <real> bb-y :: <real>))


;/ Text style mapping

; Return a key into the mapping tables that ignores the text style size
(defun make-text-style-key (style) (declare (dylan-modifiers inline)) (declare (dylan-results key))
  (multiple-value-bind (family name weight slant size underline? strikeout?) (text-style-components style))
  (ignore size)
  (make-text-style family name weight slant nil
                  :underline? underline? :strikeout? strikeout?))

(defmethod text-style-mapping-setter
    (font (_port <basic-port>) (style <standard-text-style>)
     &key (character-set $standard-character-set)) (declare (dylan-results font))
  (setf style (standardize-text-style _port style :character-set character-set))
  (let ((table (port-font-mapping-table _port))) (declare (dylan-type table <object-table>)))
  (let ((cache (port-font-mapping-cache _port))) (declare (dylan-type cache <pair>)))
  (setf (head cache) nil)                (setf (funcall ; invalidate the key first...
  tail cache) nil)                ; ...so nothing else will see a valid cache
  (dylan-case
    (eq (%text-style-size-mapping _port) :|exact|) =>
      (setf (gethash table style) font)
    (eq (%text-style-size-mapping _port) :|loose|) =>
      (let ((key (make-text-style-key style))))
      ; Each entry in the hash table has a stretchy vector of
      ; (text-style, font) pairs sorted by their numeric size
      (let ((fonts (or (gethash table key) (make <stretchy-vector>)))) (declare (dylan-type fonts <stretchy-object-vector>)))
      (let ((old-entry (find-pair fonts style))))
      (dylan-case
        old-entry =>
          (setf (aref old-entry 1) font)
        otherwise =>
          (add! fonts (list style font))
          (setf fonts
            (sort! fonts
                     :test (lambda (e1 e2)
                             (< (text-style-size (aref e1 0)) (text-style-size (aref e2 0))))))
          (setf (gethash table key) fonts))
    (eq (%text-style-size-mapping _port) :|scalable|) =>
      ; If it's scalable, we only want to cache based on the family,
      ; weight, and slant
      (let ((key (make-text-style-key style))))
      (setf (gethash table key) font))
  font)

(defclass <undefined-text-style-mapping> (<error>) ((dylan-slot
  sealed constant slot %the-port ,
    :required-init-keyword :port) (dylan-slot
  sealed constant slot %text-style ,
    :required-init-keyword :text-style)) (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <undefined-text-style-mapping>)) (declare (dylan-results (string <string>)))
  (format-to-string "The text style %= has no mapping for the port type %="
                   (%text-style condition) (port-type (%the-port condition))))

(defmethod text-style-mapping
    ((_port <basic-port>) (style <text-style>)
     &key (character-set $standard-character-set)) (declare (dylan-results font))
  (let ((cache (port-font-mapping-cache _port))))
  (cond ((eq style (head cache))
    (tail cache))                        ; one-element cache hit
  (t
    (let ((font (do-text-style-mapping _port style character-set))))
    (unless font
      (error (make <undefined-text-style-mapping>
                 :port _port :text-style style)))
    (setf (head cache) nil)                (setf (funcall ; ensure nobody sees a valid cache...
    tail cache) font)
    (setf (head cache) style)
    font)))

(defmethod text-style-mapping
    ((_port <basic-port>) (style <device-font>)
     &key (character-set $standard-character-set)) (declare (dylan-results font))
  (ignore character-set)
  (funcall ;--- 'type-equal'?  This is too restrictive as it stands...
  assert (eq _port (device-font-port style))
         (concatenate 'string "The device font %= was defined for port %= "
         "but is being used on port %=")
         style (device-font-port style) _port)
  (device-font-font style))

(defmethod do-text-style-mapping
    ((_port <basic-port>) (style <standard-text-style>) character-set) (declare (dylan-results font))
  (setf style (standardize-text-style _port style :character-set character-set))
  (let ((mapping-type (%text-style-size-mapping _port))))
  (let ((table (port-font-mapping-table _port))) (declare (dylan-type table <object-table>)))
  (let ((result (or (dylan-select mapping-type
        :|exact| =>
          (gethash table style)
        :|loose| =>
          (find-closest-font style table)
        :|scalable| =>
          (let ((key (make-text-style-key style))))
          (gethash table key)
        otherwise => nil)
      (dylan-select mapping-type
          :|exact| =>
            (gethash table (port-undefined-text-style _port))
          :|loose| =>
            (find-closest-font (port-undefined-text-style _port) table)
          :|scalable| =>
            (let ((key (make-text-style-key style))))
            (gethash table key)
          otherwise => nil)))))
  (when (text-style? result)        (setf ; logical translations
    result (do-text-style-mapping _port result character-set)))
  result)

(defmethod text-style-mapping-exists?
    ((_port <basic-port>) (style <text-style>)
     &key (character-set $standard-character-set) exact-size?) (declare (dylan-results (true? <boolean>)))
  (setf style (standardize-text-style _port style :character-set character-set))
  (let ((mapping-type (%text-style-size-mapping _port))))
  (let ((table (port-font-mapping-table _port))))
  (let ((result (dylan-select mapping-type
        :|exact| =>
          (gethash table style)
        :|loose| =>
          (find-closest-font style table :exact-size? exact-size?)
        :|scalable| =>
          (let ((key (make-text-style-key style))))
          (gethash table key)
        otherwise => nil))))
  (dylan-case
    (not result) => nil
    (text-style? result) =>        (funcall ; logical translations
      text-style-mapping-exists? _port style :character-set character-set)
    otherwise => t))

(defmethod find-closest-font
    ((style <text-style>) mapping-table &key exact-size?) (declare (dylan-results font))
  (let ((key (make-text-style-key style))))
  (let ((size (text-style-size style))))
  (let ((entries (gethash mapping-table key))))
  (let ((last-entry nil)))
  (let ((last-size nil)))
  (when entries
    (block return
      (loop for entry in entries do
        (let ((font-size (text-style-size (aref entry 0)))))
        (cond (exact-size?
          (when (equal size font-size)
            (return (aref entry 1))))
        (t
          (when (<= size font-size)
            (dylan-case
              (not last-entry) =>
                (return (aref entry 1))
              (< (abs (- size font-size)) (abs (- size last-size))) =>
                (return (aref entry 1))
              otherwise =>
                (return (aref last-entry 1))))))
        (setf last-entry entry)
        (setf last-size font-size)
      finally
        (when (and (not (empty? entries)) (not exact-size?))
          (aref (last entries) 1))))))

; This method allows the device to convert logical sizes into point
; sizes, etc.  The default method doesn't do much of anything.
(defmethod standardize-text-style
    ((_port <basic-port>) (style <text-style>) &key character-set)
 (declare (dylan-results (style <text-style>)))
  (ignore character-set)
  (unless (instance? (text-style-size style) <number>)
    (standardize-text-style-error style))
  style)

; For use by more specific 'standardize-text-style' methods
(defmethod standardize-text-style-size
    ((_port <basic-port>) (style <text-style>) size-alist
     &key character-set) (declare (dylan-results (style <text-style>)))
  (ignore character-set)
  (let ((size (text-style-size style))))
  (cond ((instance? size <number>)
    style)
  (t
    (let ((new-size (find-pair size-alist size))))
    (dylan-case
      new-size =>
        (make-text-style (text-style-family style)
                        (text-style-name style)
                        (text-style-weight style)
                        (text-style-slant style)
                        (second new-size))
      otherwise =>
        (standardize-text-style-error style)))))

(defmethod standardize-text-style-error
    ((text-style <text-style>)) (declare (dylan-results (text-style <text-style>)))
  (cond ((fully-merged-text-style? text-style)
    (cerror "Use the undefined text style stand-in instead"
           (concatenate 'string "The size component of %= is not numeric.  This port does not know "
           "how to map logical text style sizes") text-style))
  (t
    (cerror "Use the undefined text style stand-in instead"
           "The text style %= must be a fully merged text style" text-style)))
  $undefined-text-style)


;/ Font metrics and text measurement

; For now, only standard character set characters are understood...
(defun index-and-character-set
    ((character <character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (index <integer>) character-set))
  (values (as <integer> character) $standard-character-set))

; Return the glyph, font, and all measurements for a character
; Default method
(defmethod glyph-for-character
    ((_port <port>) (char <character>) (text-style <text-style>) &key font)
 (declare (dylan-results (index <integer>) font
     (escapement-x <real>) (escapement-y <real>)
     (origin-x <real>) (origin-y <real>) (bb-x <real>) (bb-y <real>)))
  (multiple-value-bind (index char-set) (index-and-character-set char))
  (multiple-value-bind (_font width height ascent descent) (font-metrics text-style _port :character-set char-set))
  (ignore descent)
  (let ((font (or font _font))))
  (let ((escapement-x width)))
  (let ((escapement-y 0)))
  (let ((origin-x 0)))
  (let ((origin-y ascent)))
  (let ((bb-x escapement-x)))        ; not available yet
  (let ((bb-y height)))
  (values index font escapement-x escapement-y origin-x origin-y bb-x bb-y))


; First two values are the width and height of the box surrounding the text.
; The next two values are the final X and Y position of the "cursor".
; The last value is the baseline.
(defmethod text-size
    ((medium <basic-medium>) (char <character>)
     &rest keys
     &key (text-style <text-style> (medium-merged-text-style medium))
          :start _start :end _end (do-newlines? nil) (do-tabs? nil))
 (declare (dylan-results (largest-x <real>) (largest-y <real>)
     (cursor-x <real>) (cursor-y <real>) (baseline <real>)))
  (ignore _start _end do-newlines? do-tabs?)
  (funcall ; Ask the port to do the real work...
  apply text-size (port medium) char :text-style text-style keys))

(defmethod text-size
    ((medium <basic-medium>) (string <string>)
     &rest keys
     &key (text-style <text-style> (medium-merged-text-style medium))
          :start _start :end _end (do-newlines? nil) (do-tabs? nil))
 (declare (dylan-results (largest-x <real>) (largest-y <real>)
     (cursor-x <real>) (cursor-y <real>) (baseline <real>)))
  (ignore _start _end do-newlines? do-tabs?)
  (funcall ; Ask the port to do the real work...
  apply text-size (port medium) string :text-style text-style keys))

; Provide a default method for 'text-size' in case back-ends don't have a
; primitive for measuring a whole string
(defmethod text-size
    ((_port <basic-port>) (char <character>)
     &key (text-style <text-style> $default-text-style)
          :start _start :end _end (do-newlines? nil) (do-tabs? nil))
 (declare (dylan-results (largest-x <real>) (largest-y <real>)
     (cursor-x <real>) (cursor-y <real>) (baseline <real>)))
  (ignore _start _end do-newlines?)
  (cond ((and do-tabs? (eq char #\Tab))
    (multiple-value-bind (index font escapement-x escapement-y origin-x origin-y bb-x bb-y) (glyph-for-character _port #\Space text-style))
    (ignore index font origin-x)
    (values (* bb-x 8) bb-y (* escapement-x 8) escapement-y origin-y))
  (t
    (multiple-value-bind (index font escapement-x escapement-y origin-x origin-y bb-x bb-y) (glyph-for-character _port char text-style))
    (ignore index font origin-x)
    (values bb-x bb-y escapement-x escapement-y origin-y))))

; Provide a default method for 'text-size' in case back-ends don't have a
; primitive for measuring a whole string
(defmethod text-size
    ((_port <basic-port>) (string <string>)
     &key (text-style <text-style> $default-text-style)
          :start _start :end _end (do-newlines? nil) (do-tabs? nil))
 (declare (dylan-results (largest-x <real>) (largest-y <real>)
     (cursor-x <real>) (cursor-y <real>) (baseline <real>)))
  (let ((length (size string))) (declare (dylan-type length <integer>)))
  (let ((_start (or _start 0))) (declare (dylan-type _start <integer>)))
  (let ((_end (or _end length))) (declare (dylan-type _end <integer>)))
  (let ((largest-x 0)))
  (let ((largest-y 0)))
  (let ((last-x 0)))
  (let ((last-y 0)))
  (multiple-value-bind (font width height ascent descent) (font-metrics text-style _port))
  (ignore font ascent)
  (let ((baseline (- height descent))))
  (let ((tab-width (* width 8))))
  (range-check string length _start _end)
  (without-bounds-checks
    (loop for i :: <integer> from _start below _end do
      (let ((char (aref string i))))
      (dylan-case
        (and ; By default, treat Newline and Return the same
        do-newlines? (or (eq char #\Newline) (eq char #\Return))) =>
          (inc! largest-y height)
          (inc! last-y height)
          (setf last-x 0)
        (and do-tabs? (eq char #\Tab)) =>
          (setf last-x (* (floor/ (+ last-x tab-width) tab-width) tab-width))
          (max! largest-x last-x)
          (max! largest-y height)
        otherwise =>
          (multiple-value-bind (index font escapement-x escapement-y origin-x origin-y bb-x bb-y) (glyph-for-character _port char text-style))
          (ignore index font escapement-y origin-x origin-y bb-x)
          (inc! last-x escapement-x)
          (max! largest-x last-x)
          (max! largest-y bb-y))))
  (values largest-x largest-y last-x last-y baseline))


(defmethod compute-text-adjustment
    ((medium <basic-medium>) text (text-style <text-style>)
     align-x align-y &rest keys &key &allow-other-keys)
 (declare (dylan-results (x-adjust <integer>) (y-adjust <integer>)))
  (dynamic-extent keys)
  (let ((x-adjust (dylan-select align-x
        :|left| => 0
        :|right| (- => (apply text-size medium text :text-style text-style keys))
        :|center| , :|centre| (- =>
          (floor/ (apply text-size medium text :text-style text-style keys) 2))))))
  (multiple-value-bind (font width height ascent descent) (font-metrics text-style (port medium)))
  (ignore font width)
  (let ((y-adjust (dylan-select align-y
        :|baseline| => 0
        :|top| => ascent
        :|bottom| (- => descent)
        :|center| , :|centre| => (- ascent (floor/ height 2))))))
  (values (floor x-adjust) (floor y-adjust)))


;/ Trampolines from sheets to mediums

(defmethod sheet-line-height
    ((sheet <sheet>)) (declare (dylan-results (height <integer>)))
  (with-sheet-medium (equal medium sheet)
    (let ((text-style (medium-merged-text-style medium))))
    (floor (font-ascent text-style (port medium)))))

(defmethod sheet-line-spacing
    ((sheet <sheet>)) (declare (dylan-results (spacing <integer>)))
  (with-sheet-medium (equal medium sheet)
    (let ((text-style (medium-merged-text-style medium))))
    (floor (font-descent text-style (port medium)))))
