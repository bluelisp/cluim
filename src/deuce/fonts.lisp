;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Fonts

(defconstant $fonts (make <stretchy-vector>) (declare (dylan-type $fonts <stretchy-object-vector>)))

(defclass <font> (<object>) ((dylan-slot
  ; #"fix", #"serif", or #"sans-serif", e.g.
  sealed constant slot font-family = :|fix| ,
    :init-keyword :family) (dylan-slot
  ; "Courier", "Times New Roman", or #f, e.g.
  sealed constant slot font-name :: false-or (<string>) = nil ,
    :init-keyword :name) (dylan-slot
  ; #"normal" or #"bold", e.g.
  sealed constant slot font-weight = :|normal| ,
    :init-keyword :weight) (dylan-slot
  ; #"roman" or #"italic", e.g.
  sealed constant slot font-slant = :|roman| ,
    :init-keyword :slant) (dylan-slot
  ; A "logical" size or a point size
  sealed constant slot font-size = :|normal| ,
    :init-keyword :size)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<font>))
(define-domain initialize sealed <font>)

(defmethod =
    ((font1 <font>) (font2 <font>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (or (eq ; 'font-name' is compared for equality rather than identity since it can be a string
  font1 font2)
  (and (and (and (and (eq (font-family font1) (font-family font2))
     (equal (font-name font1) (font-name font2)))
     (eq (font-weight font1) (font-weight font2)))
     (eq (font-slant font1) (font-slant font2)))
     (eq (font-size font1) (font-size font2)))))

(defun make-font
    (family name weight slant point-size) (declare (dylan-results (font <font>)))
  (block return
    (let ((fonts $fonts)) (declare (dylan-type fonts <stretchy-object-vector>)))
    (let ((nfonts (size fonts))) (declare (dylan-type nfonts <integer>)))
    (without-bounds-checks
      (loop for i :: <integer> from 0 below nfonts do
        (let ((font (aref fonts i))) (declare (dylan-type font <font>)))
        ; 'font-name' is compared for equality rather than identity since it can be a string
        (when (and (and (and (and (eq (font-family font) family)
              (equal (font-name font) name))
              (eq (font-weight font) weight))
              (eq (font-slant font) slant))
              (eq (font-size font) point-size))
          (return font))))
    (let ((font (make <font>
                    :family family :name name :weight weight :slant slant
                    :size point-size))))
    (add! fonts font)
    font))

(defun font->index
    ((font <font>)) (declare (dylan-modifiers inline)) (declare (dylan-results (index <integer>)))
  (or (position $fonts font :test =)
  (error "The font %= has no index" font)))

(defun index->font
    ((index <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results (font <font>)))
  (aref $fonts index))

; Default fonts
(defparameter $default-font (make-font :|fix| nil :|normal| :|roman| :|normal|) (declare (dylan-type $default-font <font>)))
(defparameter $default-bold-font (make-font :|fix| nil :|bold| :|roman| :|normal|) (declare (dylan-type $default-bold-font <font>)))
(defparameter $default-italic-font (make-font :|fix| nil :|normal| :|italic| :|normal|) (declare (dylan-type $default-italic-font <font>)))

; ---*** hughg, 1999/08/12: This is currently being kept in sync with
; $win32-logical-sizes in win32-duim, but that's fragile and non-portable.
; A good solution would seem to be, to make the logical<->literal size
; mapping a part of the front-end of Deuce's and DUIM's protocols, potentially
; implemented differently in each Deuce/DUIM backend (and possibly
; even changeable on-the-fly by users of DUIM, though that could lead to
; all sorts of complications, e.g., cache cleaning, conflicts with existing
; <text-style> intstances etc.).  The duim-deuce backend would delegate to
; the DUIM frontend.  Having something like "font-point-size" (and maybe
; "font-logical-size" as well) in the Deuce (and DUIM?) frontend would be
; good, too.
(defconstant $deuce-font-sizes (vector (vector 5 :|tiny|)
        (vector 6 :|very-small|)
        (vector 7 :|small|)
        (vector 8 :|normal|)
        (vector 10 :|large|)
        (vector 12 :|very-large|)
        (vector 16 :|huge|)) (declare (dylan-type $deuce-font-sizes <simple-object-vector>)))

(defun font-point-size
    ((font <font>))
 (declare (dylan-results (integer-size (false-or <integer>))))
  (let ((f-size (font-size font))))
  (dylan-select f-size by instance?
    <integer> => f-size
    <symbol> =>
      (any? (lambda (literal-logical)
             (when (eq (second literal-logical) f-size)
               (first literal-logical)))
           $deuce-font-sizes)
    otherwise => nil))
