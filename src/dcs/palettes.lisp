;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Palettes

(define-protocol <<palette-protocol>>
  function (make-palette
    port &key &allow-other-keys) (=> palette :: <palette>)
  function (add-colors
    palette :: <palette> &rest colors) (=> palette :: <palette>)
  function (do-add-colors
    palette :: <palette> &rest colors) (=>)
  function (remove-colors
    palette :: <palette> &rest colors) (=> palette :: <palette>)
  function (do-remove-colors
    palette :: <palette> &rest colors) (=>)
  function (find-color
    name palette &key error?) (=> color :: <color>)
  function (allocate-color
    color :: <color> palette :: <palette>) (=> pixel)
  function (deallocate-color
    color :: <color> palette :: <palette>) (=>)
  function (update-palette-entry
    palette :: <palette> pixel color) (=>)
  function (update-palette-entries
    palette :: <palette> updates) (=>)
  getter (color-palette?
    palette :: <palette>) (=> true? :: <boolean>)
  getter (dynamic-palette?
    palette :: <palette>) (=> true? :: <boolean>))


(defclass <basic-palette> (<palette>) ((dylan-slot
  sealed slot color-palette? :: <boolean> = nil ,
    :init-keyword :color?) (dylan-slot
  sealed slot dynamic-palette? :: <boolean> = nil ,
    :init-keyword :dynamic?) (dylan-slot
  sealed slot palette-color-cache :: <object-table> = make (<table>)) (dylan-slot
  sealed slot palette-dynamic-color-cache :: <object-table> = make (<table>)) (dylan-slot
  sealed slot palette-layered-color-cache :: <object-table> = make (<table>)) (dylan-slot
  ; A vector of pairs of (cell, color)...
  sealed slot palette-delayed-recolors :: <stretchy-object-vector> = make (<stretchy-vector>))) (declare (dylan-modifiers open abstract primary)))

(defmethod make
    ((class (eql <palette>)) &rest initargs &key port &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (palette <palette>)))
  (dynamic-extent initargs)
  (apply make-palette port initargs))


(defparameter *palettes* (make <stretchy-vector>) (declare (dylan-type *palettes* <stretchy-object-vector>)))

(defmethod initialize ((palette <palette>) &key)
  (next-method)
  (add! *palettes* palette))


(defclass <palette-full> (<error>) ((dylan-slot
  sealed constant slot %palette , :required-init-keyword :palette)) (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <palette-full>)) (declare (dylan-results (string <string>)))
  (format-to-string "The palette %= is full" (%palette condition)))


(defmethod add-colors
    ((palette <palette>) &rest colors) (declare (dylan-results (palette <palette>)))
  (dynamic-extent colors)
  (let ((colors-done (list))))
  (loop for color in colors do
    (block
      (push! colors-done color)
      (allocate-color color palette)
    (dylan-exception condition :: <palette-full>
      (loop for color in colors-done do
        (deallocate-color color palette))
      (error condition))))
  (apply do-add-colors palette colors)
  palette)

(defmethod do-add-colors ((palette <palette>) &rest colors) (declare (dylan-results))
  (dynamic-extent colors)
  nil)

(defmethod remove-colors
    ((palette <palette>) &rest colors) (declare (dylan-results (palette <palette>)))
  (dynamic-extent colors)
  (apply do-remove-colors palette colors)
  (loop for color in colors do
    (deallocate-color color palette))
  palette)

(defmethod do-remove-colors ((palette <palette>) &rest colors) (declare (dylan-results))
  (dynamic-extent colors)
  nil)


;/ Dynamic Colors

(define-protocol <<dynamic-color-protocol>>
  getter (dynamic-color-color
    dynamic-color) (=> color :: <color>)
  setter (dynamic-color-color-setter
    color :: <color> dynamic-color) (=> color :: <color>))


(defclass <dynamic-color> (<color>) ((dylan-slot
  sealed slot dynamic-color-color :: <color> ,
    :required-init-keyword :color ,
    :setter %color-setter) (dylan-slot
  sealed slot dynamic-color-palettes :: <list> = #() ,
    :setter %palettes-setter)) (declare (dylan-modifiers sealed)))

(defmethod dynamic-color-color-setter
    ((color <color>) (dynamic-color <dynamic-color>)) (declare (dylan-results (color <color>)))
  (setf (%color dynamic-color) color)
  (recolor-dynamic-color dynamic-color color)
  color)

(defmethod dynamic-color-palettes-setter
    ((palettes <list>) (dynamic-color <dynamic-color>)) (declare (dylan-results (palettes <list>)))
  (setf (%palettes dynamic-color) palettes))

; make(<dynamic-color>) works, too
(defun make-dynamic-color
    ((color <color>)) (declare (dylan-modifiers inline)) (declare (dylan-results (color <dynamic-color>)))
  (make <dynamic-color> :color color))

(defmethod color-rgb
    ((color <dynamic-color>))
 (declare (dylan-results (red <real>) (green <real>) (blue <real>) (opacity <real>)))
  (color-rgb (dynamic-color-color color)))

(defmethod color-ihs
    ((color <dynamic-color>))
 (declare (dylan-results (intensity <real>) (hue <real>) (saturation <real>) (opacity <real>)))
  (color-ihs (dynamic-color-color color)))

(defparameter *doing-delayed-recolors* nil (declare (dylan-modifiers thread)))

(defmethod recolor-dynamic-color
    ((dynamic-color <dynamic-color>) (color <color>)) (declare (dylan-results))
  (cond (*doing-delayed-recolors*
    (loop for palette in dynamic-color-palettes (dynamic-color) do
      (let ((cell (gethash (palette-dynamic-color-cache palette) dynamic-color))))
      (let ((recolors (palette-delayed-recolors palette))))
      (add! recolors (pair cell color))))
  (t
    (loop for palette in dynamic-color-palettes (dynamic-color) do
      (let ((cell (gethash (palette-dynamic-color-cache palette) dynamic-color))))
      (update-palette-entry palette cell color)))))

; Note that the actual color recoloring occurs on exiting the outermost
; call to 'with-delayed-recoloring'
(define-macro with-delayed-recoloring
  (dylan-brace (with-delayed-recoloring ? : body))
    => (dylan-brace (progn
           (let ((_doing-delayed-recolors *doing-delayed-recolors*)))
           (dynamic-bind (equal *doing-delayed-recolors* t)
             (block
               ? body
             (dylan-cleanup
               (unless _doing-delayed-recolors
                 (loop for _palette in *palettes* do
                   (let ((_recolors (palette-delayed-recolors _palette))))
                   (update-palette-entries _palette _recolors)
                   (setf (size _recolors) 0)))))))))


;/ Layered Colors

(define-protocol <<layered-color-protocol>>)


(defclass <layered-color-set-table> (<table>) () (declare (dylan-modifiers sealed)))

(defmethod table-protocol
    ((table <layered-color-set-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (test <function>) (hash <function>)))
  (values = sequence-hash))


(defclass <layered-color-set> (<object>) ((dylan-slot
  sealed slot layered-color-set-layers = #() ,
    :init-keyword :layers) (dylan-slot
  sealed slot layered-color-set-cache = make (<layered-color-set-table>)) (dylan-slot
  sealed slot layered-color-set-dynamic-array ,
    :init-keyword :dynamic-array)) (declare (dylan-modifiers sealed)))

(defgeneric layered-color (layered-color-set &rest layers) (declare (dylan-modifiers open)))

(defun make-layered-color-set
    (&rest layers) (declare (dylan-modifiers inline)) (declare (dylan-results (color-set <layered-color-set>)))
  (make <layered-color-set>
       :layers (copy-sequence layers)
       :dynamic-array (make <array> :dimensions layers)))


(defclass <layered-color> (<ink>) ((dylan-slot
  sealed slot layered-color-set ,
    :init-keyword :set) (dylan-slot
  sealed slot layered-color-layers = #[] ,
    :init-keyword :layers) (dylan-slot
  sealed slot %dynamic-colors = #[])) (declare (dylan-modifiers sealed)))

(defun make-layered-color
    (set layers) (declare (dylan-modifiers inline)) (declare (dylan-results (layered-color <layered-color>)))
  (make <layered-color> :set set :layers layers))

(defmethod do-layered-colors
    ((function <function>) (set <layered-color-set>) &key (layers (list))) (declare (dylan-results))
  (local (local-method do-layers (layers set-layers dims) (declare (dylan-results))
          (cond ((empty? set-layers)
            (function dimensions))
          (t
            (let ((layer (head layers))))
            (let ((rest-layers (tail layers))))
            (let ((set-layer (head set-layers))) (declare (dylan-type set-layer <integer>)))
            (let ((rest-set-layers (tail set-layers))))
            (let ((rest-dims (tail dims))))
            (cond (layer
              (setf (head dims) layer)
              (do-layers rest-layers rest-set-layers rest-dims))
            (t
              (loop for i :: <integer> from 0 below set-layer do
                (setf (head dims) i)
                (do-layers rest-layers rest-set-layers rest-dims))))))))
  (let ((set-layers (layered-color-set-layers set))))
  (let ((dimensions (make <list> :size (size set-layers)))))
  (do-layers (as <list> layers) set-layers dimensions))

(defmethod initialize
    ((set <layered-color-set>) &key dynamic-array) (declare (dylan-modifiers sealed))
  (next-method)
  (do-layered-colors
    (lambda (dimensions)
       (apply aref-setter (make-dynamic-color $black) dynamic-array dimensions))
     set))

(defmethod layered-color
    ((set <layered-color-set>) &rest layers) (declare (dylan-results (color <layered-color>)))
  (let ((cache (layered-color-set-cache set))))
  (or (gethash cache layers)
  (progn
      (let ((layers (copy-sequence layers))))
      (setf (gethash cache layers) (make-layered-color set layers)))))

(defmethod layered-color-color-setter
    ((color <color>) (layered-color <layered-color>)) (declare (dylan-results (color <color>)))
  (with-delayed-recoloring
    (loop for dynamic-color in layered-color-dynamic-colors (layered-color) do
      (setf (dynamic-color-color dynamic-color) color)))
  color)

; 'layered-color-dynamic-colors' should not be exported to the user.  It
; is important that these dynamics are not drawn with.  Instead, the
; fully specified layered is used.
(defmethod layered-color-dynamic-colors
    ((layered-color <layered-color>)) (declare (dylan-results (dynamic-colors <sequence>)))
  (cond ((not (empty? (%dynamic-colors layered-color)))
    (%dynamic-colors layered-color))
  (t
    (setf (%dynamic-colors layered-color)
      (progn
           (let ((dynamic-array (layered-color-set-dynamic-array (layered-color-set layered-color)))))
           (let ((dynamics (make <stretchy-vector>))) (declare (dylan-type dynamics <stretchy-object-vector>)))
           (do-layered-colors
             (lambda (dimensions)
                (add! dynamics (apply aref dynamic-array dimensions)))
              (layered-color-set layered-color)
              :layers (layered-color-layers layered-color))
           dynamics)))))


;/ Color constants

(defclass <color-not-found> (<error>) ((dylan-slot
  sealed constant slot %color , :required-init-keyword :color)) (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <color-not-found>)) (declare (dylan-results (string <string>)))
  (format-to-string "The color named %= was not found" (%color condition)))


; Silly canned color table for people who don't implement real palettes
(defparameter $default-named-color-table (make <table>) (declare (dylan-type $default-named-color-table <object-table>)))

; Simplest possible palette returns canned, silly X Windows colors
(defmethod find-color
    (name (palette <basic-palette>) &key (error? t)) (declare (dylan-results (color <color>)))
  (let ((color (element $default-named-color-table name :default nil))))
  (cond ((and (not color) error?)
    (error (make <color-not-found> :color name)))
  (t
    color)))


(define-macro named-color-definer
  (dylan-brace define named-color ? : (equal name (values ? red:expression ? green:expression ? blue:expression)))
    => (dylan-brace (setf (aref $default-named-color-table ? :|name|)
           (make-rgb-color ? (/ red 255.0) ? (/ green 255.0) ? (/ blue 255.0)))))

; Default values for named colors -- the primaries
(define-named-color red (values 255 0 0))
(define-named-color green (values 0 255 0))
(define-named-color blue (values 0 0 255))
(define-named-color cyan (values 0 255 255))
(define-named-color magenta (values 255 0 255))
(define-named-color yellow (values 255 255 0))
(define-named-color white (values 255 255 255))
(define-named-color black (values 0 0 0))

; Default values for named colors -- the silly X colors
(define-named-color snow (values 255 250 250))
(define-named-color ghost-white (values 248 248 255))
(define-named-color white-smoke (values 245 245 245))
(define-named-color gainsboro (values 220 220 220))
(define-named-color floral-white (values 255 250 240))
(define-named-color old-lace (values 253 245 230))
(define-named-color linen (values 250 240 230))
(define-named-color antique-white (values 250 235 215))
(define-named-color papaya-whip (values 255 239 213))
(define-named-color blanched-almond (values 255 235 205))
(define-named-color bisque (values 255 228 196))
(define-named-color peach-puff (values 255 218 185))
(define-named-color navajo-white (values 255 222 173))
(define-named-color moccasin (values 255 228 181))
(define-named-color cornsilk (values 255 248 220))
(define-named-color ivory (values 255 255 240))
(define-named-color lemon-chiffon (values 255 250 205))
(define-named-color seashell (values 255 245 238))
(define-named-color honeydew (values 240 255 240))
(define-named-color mint-cream (values 245 255 250))
(define-named-color azure (values 240 255 255))
(define-named-color alice-blue (values 240 248 255))
(define-named-color lavender (values 230 230 250))
(define-named-color lavender-blush (values 255 240 245))
(define-named-color misty-rose (values 255 228 225))
(define-named-color dark-slate-gray (values 47 79 79))
(define-named-color dim-gray (values 105 105 105))
(define-named-color slate-gray (values 112 128 144))
(define-named-color light-slate-gray (values 119 136 153))
(define-named-color gray (values 192 192 192))
(define-named-color light-gray (values 211 211 211))
(define-named-color midnight-blue (values 25 25 112))
(define-named-color navy-blue (values 0 0 128))
(define-named-color cornflower-blue (values 100 149 237))
(define-named-color dark-slate-blue (values 72 61 139))
(define-named-color slate-blue (values 106 90 205))
(define-named-color medium-slate-blue (values 123 104 238))
(define-named-color light-slate-blue (values 132 112 255))
(define-named-color medium-blue (values 0 0 205))
(define-named-color royal-blue (values 65 105 225))
(define-named-color dodger-blue (values 30 144 255))
(define-named-color deep-sky-blue (values 0 191 255))
(define-named-color sky-blue (values 135 206 235))
(define-named-color light-sky-blue (values 135 206 250))
(define-named-color steel-blue (values 70 130 180))
(define-named-color light-steel-blue (values 176 196 222))
(define-named-color light-blue (values 173 216 230))
(define-named-color powder-blue (values 176 224 230))
(define-named-color pale-turquoise (values 175 238 238))
(define-named-color dark-turquoise (values 0 206 209))
(define-named-color medium-turquoise (values 72 209 204))
(define-named-color turquoise (values 64 224 208))
(define-named-color light-cyan (values 224 255 255))
(define-named-color cadet-blue (values 95 158 160))
(define-named-color medium-aquamarine (values 102 205 170))
(define-named-color aquamarine (values 127 255 212))
(define-named-color dark-green (values 0 100 0))
(define-named-color dark-olive-green (values 85 107 47))
(define-named-color dark-sea-green (values 143 188 143))
(define-named-color sea-green (values 46 139 87))
(define-named-color medium-sea-green (values 60 179 113))
(define-named-color light-sea-green (values 32 178 170))
(define-named-color pale-green (values 152 251 152))
(define-named-color spring-green (values 0 255 127))
(define-named-color lawn-green (values 124 252 0))
(define-named-color chartreuse (values 127 255 0))
(define-named-color medium-spring-green (values 0 250 154))
(define-named-color green-yellow (values 173 255 47))
(define-named-color lime-green (values 50 205 50))
(define-named-color yellow-green (values 154 205 50))
(define-named-color forest-green (values 34 139 34))
(define-named-color olive-drab (values 107 142 35))
(define-named-color dark-khaki (values 189 183 107))
(define-named-color khaki (values 240 230 140))
(define-named-color pale-goldenrod (values 238 232 170))
(define-named-color light-goldenrod-yellow (values 250 250 210))
(define-named-color light-yellow (values 255 255 224))
(define-named-color gold (values 255 215 0))
(define-named-color light-goldenrod (values 238 221 130))
(define-named-color goldenrod (values 218 165 32))
(define-named-color dark-goldenrod (values 184 134 11))
(define-named-color rosy-brown (values 188 143 143))
(define-named-color indian-red (values 205 92 92))
(define-named-color saddle-brown (values 139 69 19))
(define-named-color sienna (values 160 82 45))
(define-named-color peru (values 205 133 63))
(define-named-color burlywood (values 222 184 135))
(define-named-color beige (values 245 245 220))
(define-named-color wheat (values 245 222 179))
(define-named-color sandy-brown (values 244 164 96))
(define-named-color tan (values 210 180 140))
(define-named-color chocolate (values 210 105 30))
(define-named-color firebrick (values 178 34 34))
(define-named-color brown (values 165 42 42))
(define-named-color dark-salmon (values 233 150 122))
(define-named-color salmon (values 250 128 114))
(define-named-color light-salmon (values 255 160 122))
(define-named-color orange (values 255 165 0))
(define-named-color dark-orange (values 255 140 0))
(define-named-color coral (values 255 127 80))
(define-named-color light-coral (values 240 128 128))
(define-named-color tomato (values 255 99 71))
(define-named-color orange-red (values 255 69 0))
(define-named-color hot-pink (values 255 105 180))
(define-named-color deep-pink (values 255 20 147))
(define-named-color pink (values 255 192 203))
(define-named-color light-pink (values 255 182 193))
(define-named-color pale-violet-red (values 219 112 147))
(define-named-color maroon (values 176 48 96))
(define-named-color medium-violet-red (values 199 21 133))
(define-named-color violet-red (values 208 32 144))
(define-named-color violet (values 238 130 238))
(define-named-color plum (values 221 160 221))
(define-named-color orchid (values 218 112 214))
(define-named-color medium-orchid (values 186 85 211))
(define-named-color dark-orchid (values 153 50 204))
(define-named-color dark-violet (values 148 0 211))
(define-named-color blue-violet (values 138 43 226))
(define-named-color purple (values 160 32 240))
(define-named-color medium-purple (values 147 112 219))
(define-named-color thistle (values 216 191 216))
