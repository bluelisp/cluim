;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Palettes

(defgeneric make-palette (port &key &allow-other-keys))
(defgeneric add-colors (palette &rest colors))
(defgeneric do-add-colors (palette &rest colors))
(defgeneric remove-colors (palette &rest colors))
(defgeneric do-remove-colors (palette &rest colors))
(defgeneric find-color (name palette &key error-p))
(defgeneric allocate-color (color palette))
(defgeneric deallocate-color (color palette))
(defgeneric update-palette-entry (palette pixel color))
(defgeneric update-palette-entries (palette updates))
(defgeneric color-palette-p (palette))
(defgeneric dynamic-palette-p (palette))


(defclass basic-palette (palette)
  ((color-p :reader color-palette-p :initform nil :initarg :color-p)
   (dynamic-p :reader dynamic-palette-p :initform nil :initarg :dynamic-p)
   (colors :reader palette-color-cache :initform (make-hash-table))
   (dynamics :reader palette-dynamic-color-cache :initform (make-hash-table))
   (layered :reader palette-layered-color-cache :initform (make-hash-table))
   (references :reader palette-references :initform (make-hash-table))
   (entries :reader palette-entries :initform (make-hash-table))
   (next-cell :accessor palette-next-cell :initform 0)))

(defmethod make-palette (port &key color-p dynamic-p &allow-other-keys)
  (declare (ignore port))
  (make-instance 'basic-palette :color-p color-p :dynamic-p dynamic-p))


;; Keep only touched palettes in the dynamic extent of a batch. A global
;; registry would retain every port and share mutable queues across threads.
(defvar *palettes* nil)

(defun palette-delayed-recolors (palette)
  ; A vector of pairs of (cell, color)...
  (or (gethash palette *palettes*)
      (setf (gethash palette *palettes*) (make-array 0 :adjustable t :fill-pointer 0))))


(define-condition palette-full (error)
  ((palette :reader full-palette :initarg :palette))
  (:report (lambda (condition stream)
             (format stream "The palette ~S is full" (full-palette condition)))))


(defmethod add-colors ((palette palette) &rest colors)
  (let ((colors-done nil))
    (handler-case
        (dolist (color colors)
          ;; Only roll back allocations which actually succeeded.
          (allocate-color color palette)
          (push color colors-done))
      (palette-full (condition)
        (dolist (color colors-done)
          (deallocate-color color palette))
        (error condition))))
  (apply #'do-add-colors palette colors)
  palette)

(defmethod do-add-colors ((palette palette) &rest colors)
  (declare (ignore colors))
  (values))

(defmethod remove-colors ((palette palette) &rest colors)
  (apply #'do-remove-colors palette colors)
  (dolist (color colors)
    (deallocate-color color palette))
  palette)

(defmethod do-remove-colors ((palette palette) &rest colors)
  (declare (ignore colors))
  (values))


;/ Dynamic Colors

(defgeneric dynamic-color-color (dynamic-color))
(defgeneric (setf dynamic-color-color) (color dynamic-color))


(defclass dynamic-color (color)
  ((color :reader dynamic-color-color :initarg :color :type color)
   (palettes :accessor dynamic-color-palettes :initform nil)))

(defgeneric recolor-dynamic-color (dynamic-color color))
(defmethod (setf dynamic-color-color) ((color color) (dynamic-color dynamic-color))
  (loop for next = color then (dynamic-color-color next)
        while (typep next 'dynamic-color)
        when (eq next dynamic-color) do (error "Circular dynamic color"))
  (setf (slot-value dynamic-color 'color) color)
  (recolor-dynamic-color dynamic-color color)
  color)

; make(<dynamic-color>) works, too
(defun make-dynamic-color (color)
  (check-type color color)
  (make-instance 'dynamic-color :color color))

(defmethod color-rgb ((color dynamic-color))
  (color-rgb (dynamic-color-color color)))

(defmethod color-ihs ((color dynamic-color))
  (color-ihs (dynamic-color-color color)))

(defmethod color-luminosity ((color dynamic-color))
  (color-luminosity (dynamic-color-color color)))

(defvar *doing-delayed-recolors* nil)

(defmethod recolor-dynamic-color ((dynamic-color dynamic-color) (color color))
  (dolist (palette (dynamic-color-palettes dynamic-color))
    (let ((cell (gethash dynamic-color (palette-dynamic-color-cache palette))))
      (if *doing-delayed-recolors*
          (vector-push-extend (cons cell color) (palette-delayed-recolors palette))
          (update-palette-entry palette cell color)))))

; Note that the actual color recoloring occurs on exiting the outermost
; call to 'with-delayed-recoloring'
(defmacro with-delayed-recoloring (&body body)
  (let ((outer (gensym "OUTER")))
    `(let ((,outer *doing-delayed-recolors*)
           (*palettes* (or *palettes* (make-hash-table)))
           (*doing-delayed-recolors* t))
       (unwind-protect (progn ,@body)
         (unless ,outer
           (let ((*doing-delayed-recolors* nil))
             (maphash #'update-palette-entries *palettes*)))))))

;; In-memory cells are independent of device pixels and can be overridden
;; by a port. Retain the cell until the matching last REMOVE-COLORS.
(defmethod allocate-color ((color color) (palette basic-palette))
  (let* ((dynamic (typep color 'dynamic-color))
         (cache (if dynamic (palette-dynamic-color-cache palette)
                    (palette-color-cache palette))))
    (prog1 (or (gethash color cache)
               (let ((cell (palette-next-cell palette)))
                 (update-palette-entry palette cell (if dynamic (dynamic-color-color color) color))
                 (incf (palette-next-cell palette))
                 (when dynamic (push palette (dynamic-color-palettes color)))
                 (setf (gethash color cache) cell)))
      (incf (gethash color (palette-references palette) 0)))))

(defmethod deallocate-color ((color color) (palette basic-palette))
  (let ((refs (palette-references palette)))
    (when (and (gethash color refs) (zerop (decf (gethash color refs))))
      (let ((cache (if (typep color 'dynamic-color)
                       (progn (setf (dynamic-color-palettes color)
                                    (remove palette (dynamic-color-palettes color)))
                              (palette-dynamic-color-cache palette))
                       (palette-color-cache palette))))
        (remhash (gethash color cache) (palette-entries palette))
        (remhash color cache)
        (remhash color refs))))
  (values))

(defmethod update-palette-entry ((palette basic-palette) pixel color)
  (setf (gethash pixel (palette-entries palette)) color)
  (values))

(defmethod update-palette-entries ((palette palette) updates)
  (map nil (lambda (pair) (update-palette-entry palette (car pair) (cdr pair))) updates)
  (values))


;/ Layered Colors

;; EQUAL provides the sequence equality and hash for lists of layer indices.
(defclass layered-color-set ()
  ((layers :reader layered-color-set-layers :initarg :layers)
   (cache :reader layered-color-set-cache :initform (make-hash-table :test 'equal))
   (dynamic-array :reader layered-color-set-dynamic-array :initarg :dynamic-array)))

(defgeneric layered-color (layered-color-set &rest layers))

(defun make-layered-color-set (&rest layers)
  (make-instance 'layered-color-set
    :layers (copy-list layers)
    :dynamic-array (make-array layers)))


(defclass layered-color (ink)
  ((set :reader layered-color-set :initarg :set)
   (layers :reader layered-color-layers :initarg :layers)
   (dynamic-colors :accessor %dynamic-colors :initform nil)))

(defun make-layered-color (set layers)
  (make-instance 'layered-color :set set :layers layers))

(defun do-layered-colors (function set &key layers)
  (labels ((do-layers (layers set-layers dimensions)
             (cond ((null set-layers)
                    (funcall function (reverse dimensions)))
                   ((first layers)
                    (do-layers (rest layers) (rest set-layers) (cons (first layers) dimensions)))
                   (t
                    (dotimes (i (first set-layers))
                      (do-layers (rest layers) (rest set-layers) (cons i dimensions)))))))
    (do-layers layers (layered-color-set-layers set) nil)))

(defmethod initialize-instance :after ((set layered-color-set) &key dynamic-array)
  (do-layered-colors
   (lambda (dimensions)
     (setf (apply #'aref dynamic-array dimensions) (make-dynamic-color +black+)))
   set))

(defmethod layered-color ((set layered-color-set) &rest layers)
  (let ((cache (layered-color-set-cache set)))
    (or (gethash layers cache)
        (let ((layers (copy-list layers)))
          (assert (<= (length layers) (length (layered-color-set-layers set))))
          (loop for layer in layers for size in (layered-color-set-layers set)
                when layer do (assert (and (integerp layer) (<= 0 layer) (< layer size))))
          (setf (gethash layers cache) (make-layered-color set layers))))))

(defgeneric layered-color-dynamic-colors (layered-color))
(defgeneric (setf layered-color-color) (color layered-color))
(defmethod (setf layered-color-color) ((color color) (layered-color layered-color))
  (with-delayed-recoloring
    (loop for dynamic-color across (layered-color-dynamic-colors layered-color) do
      (setf (dynamic-color-color dynamic-color) color)))
  color)

; 'layered-color-dynamic-colors' should not be exported to the user.  It
; is important that these dynamics are not drawn with.  Instead, the
; fully specified layered is used.
(defmethod layered-color-dynamic-colors ((layered-color layered-color))
  (or (%dynamic-colors layered-color)
      (setf (%dynamic-colors layered-color)
            (let* ((set (layered-color-set layered-color))
                   (dynamic-array (layered-color-set-dynamic-array set))
                   (dynamics (make-array 0 :adjustable t :fill-pointer 0)))
              (do-layered-colors
               (lambda (dimensions)
                 (vector-push-extend (apply #'aref dynamic-array dimensions) dynamics))
               set :layers (layered-color-layers layered-color))
              dynamics))))

(defun layered-color-color (layered-color)
  (let ((colors (layered-color-dynamic-colors layered-color)))
    (unless (= (length colors) 1) (error "Drawing requires a single layered color."))
    (dynamic-color-color (aref colors 0))))


;/ Color constants

(define-condition color-not-found (error)
  ((color :reader missing-color :initarg :color))
  (:report (lambda (condition stream)
             (format stream "The color named ~S was not found" (missing-color condition)))))


; Silly canned color table for people who don't implement real palettes
(defparameter $default-named-color-table (make-hash-table :test 'equalp))

; Simplest possible palette returns canned, silly X Windows colors
(defmethod find-color (name (palette basic-palette) &key (error-p t))
  (or (gethash (string name) $default-named-color-table)
      (when error-p (error 'color-not-found :color name))))


(defmacro define-named-color (name components)
  `(multiple-value-bind (red green blue) ,components
     (setf (gethash ,(symbol-name name) $default-named-color-table)
           (make-rgb-color (/ red 255.0) (/ green 255.0) (/ blue 255.0)))))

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
