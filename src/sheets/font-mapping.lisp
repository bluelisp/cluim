;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Font mapping

(in-package #:cluim)

(export '(text-style-mapping do-text-style-mapping text-style-mapping-exists-p
          standardize-text-style standardize-text-style-size undefined-text-style-mapping
          font-metrics font-width font-height font-ascent font-descent fixed-width-font-p
          text-size glyph-for-character index-and-character-set compute-text-adjustment
          sheet-line-height sheet-line-spacing))

(progn
  ; Mapping text styles to fonts
  (defgeneric text-style-mapping (port style &key character-set))
  (defgeneric do-text-style-mapping (port style character-set))
  (defgeneric (setf text-style-mapping) (font port style &key character-set))
  (defgeneric text-style-mapping-exists-p (port style &key character-set exact-size))
  (defgeneric standardize-text-style (port style &key character-set))
  (defgeneric standardize-text-style-size (port style size-alist &key character-set)))

(progn
  ; Font metrics, which get done in the back end
  (defgeneric font-metrics (style port &key character-set)
    (:documentation "Return font, width, height, ascent and descent."))
  (defgeneric font-width (style port &key character-set))
  (defgeneric font-height (style port &key character-set))
  (defgeneric font-ascent (style port &key character-set))
  (defgeneric font-descent (style port &key character-set))
  (defgeneric fixed-width-font-p (style port &key character-set))
  ; Text measurement
  (defgeneric text-size
      (drawable text &key text-style start end do-newlines do-tabs &allow-other-keys)
    (:documentation "Return width, height, cursor X, cursor Y and baseline from top.
A backend must supply actual font metrics; recording never guesses glyph widths.
Portable methods also accept :DO-NEWLINES and :DO-TABS."))
  (defgeneric glyph-for-character (port char text-style &key font)))


;/ Text style mapping

; Return a key into the mapping tables that ignores the text style size
(defun make-text-style-key (style &optional size)
  (multiple-value-bind (family name weight slant old-size underline strikeout)
      (text-style-components style)
    (declare (ignore old-size))
    (make-text-style :family family :name name :weight weight :slant slant :size size
                     :underline underline :strikeout strikeout)))

(defmethod (setf text-style-mapping)
    (font (port port) (style standard-text-style) &key (character-set +standard-character-set+))
  (setf style (standardize-text-style port style :character-set character-set))
  (let ((table (port-font-mapping-table port))
        (cache (port-font-mapping-cache port)))
    (setf (car cache) nil                ; invalidate the key first...
          (cdr cache) nil)               ; ...so nothing else will see a valid cache
    (ecase (%text-style-size-mapping port)
      (:exact (setf (gethash style table) font))
      (:loose
       ; Each entry in the hash table has a stretchy vector of
       ; (text-style, font) pairs sorted by their numeric size
       (let* ((key (make-text-style-key style))
              (fonts (or (gethash key table) (make-array 0 :adjustable t :fill-pointer 0)))
              (old-entry (find style fonts :key #'car)))
         (if old-entry
             (setf (cdr old-entry) font)
             (progn
               (vector-push-extend (cons style font) fonts)
               (setf (gethash key table)
                     (sort fonts #'< :key (lambda (entry) (text-style-size (car entry)))))))))
      (:scalable
       ; If it's scalable, we only want to cache based on the family,
       ; weight, and slant
       (setf (gethash (make-text-style-key style) table) font))))
  font)

(define-condition undefined-text-style-mapping (error)
  ((port :reader mapping-port :initarg :port)
   (style :reader mapping-style :initarg :text-style))
  (:report (lambda (condition stream)
             (format stream "The text style ~S has no mapping for the port type ~S"
                     (mapping-style condition) (port-type (mapping-port condition))))))

(defmethod text-style-mapping
    ((port port) (style text-style) &key (character-set +standard-character-set+))
  (let ((cache (port-font-mapping-cache port)))
    (if (and (eq style (car cache)) (eql character-set +standard-character-set+))
        (cdr cache)                        ; one-element cache hit
        (let ((font (do-text-style-mapping port style character-set)))
          (unless font
            (error 'undefined-text-style-mapping :port port :text-style style))
          (when (eql character-set +standard-character-set+)
            (setf (car cache) nil          ; ensure nobody sees a valid cache...
                  (cdr cache) font
                  (car cache) style))
          font))))

(defmethod text-style-mapping ((port port) (style device-font) &key character-set)
  (declare (ignore character-set))
  ;--- 'type-equal'?  This is too restrictive as it stands...
  (assert (eq port (device-font-port style)) ()
          "The device font ~S was defined for port ~S but is being used on port ~S"
          style (device-font-port style) port)
  (device-font-font style))

(defgeneric find-closest-font (style table &key exact-size))

(defun lookup-style-mapping (port style exact-size)
  (let ((table (port-font-mapping-table port)))
    (ecase (%text-style-size-mapping port)
      (:exact (gethash style table))
      (:loose (find-closest-font style table :exact-size exact-size))
      (:scalable (gethash (make-text-style-key style) table)))))

;; Follow the translation's target (not its source), rejecting circular aliases.
(defvar *mapping-chain* nil)

(defmethod do-text-style-mapping ((port port) (style standard-text-style) character-set)
  (setf style (standardize-text-style port style :character-set character-set))
  (unless (member style *mapping-chain*)
    (let* ((*mapping-chain* (cons style *mapping-chain*))
           (result (or (lookup-style-mapping port style nil)
                       (lookup-style-mapping port (port-undefined-text-style port) nil))))
      (cond ((typep result 'device-font) (text-style-mapping port result))
            ((typep result 'text-style)        ; logical translations
             (do-text-style-mapping port result character-set))
            (t result)))))

(defmethod text-style-mapping-exists-p
    ((port port) (style text-style) &key (character-set +standard-character-set+) exact-size)
  (when (typep style 'device-font)
    (return-from text-style-mapping-exists-p (eq port (device-font-port style))))
  (setf style (standardize-text-style port style :character-set character-set))
  (unless (member style *mapping-chain*)
    (let ((*mapping-chain* (cons style *mapping-chain*))
          (result (lookup-style-mapping port style exact-size)))
      (cond ((not result) nil)
            ((typep result 'text-style)        ; logical translations
             (text-style-mapping-exists-p port result :character-set character-set
                                                      :exact-size exact-size))
            (t t)))))

(defmethod find-closest-font ((style text-style) mapping-table &key exact-size)
  (let ((entries (gethash (make-text-style-key style) mapping-table))
        (size (text-style-size style))
        (best nil) (distance nil))
    (when entries
      (loop for entry across entries
            for delta = (abs (- size (text-style-size (car entry))))
            when (zerop delta) return (cdr entry)
            when (and (not exact-size) (or (null distance) (< delta distance)))
              do (setf best (cdr entry) distance delta)
            finally (return best)))))

; This method allows the device to convert logical sizes into point
; sizes, etc.  The default method doesn't do much of anything.
(defgeneric standardize-text-style-error (style))
(defmethod standardize-text-style ((port port) (style text-style) &key character-set)
  (declare (ignore character-set))
  (if (realp (text-style-size style)) style (standardize-text-style-error style)))

; For use by more specific 'standardize-text-style' methods
(defmethod standardize-text-style-size
    ((port port) (style text-style) size-alist &key character-set)
  (declare (ignore character-set))
  (let* ((size (text-style-size style)) (entry (find size size-alist :key #'car)))
    (cond ((realp size) style)
          (entry (make-text-style-key style (if (consp (cdr entry)) (second entry) (cdr entry))))
          (t (standardize-text-style-error style)))))

(defmethod standardize-text-style-error ((style text-style))
  (cerror "Use the undefined text style stand-in instead"
          (if (fully-merged-text-style-p style)
              "The size component of ~S is not numeric.  This port does not know how to map logical text style sizes"
              "The text style ~S must be a fully merged text style")
          style)
  +undefined-text-style+)


;/ Font metrics and text measurement

; For now, only standard character set characters are understood...
(declaim (inline index-and-character-set))
(defun index-and-character-set (character)
  (values (char-code character) +standard-character-set+))

; Return the glyph, font, and all measurements for a character
; Default method
(defmethod glyph-for-character
    ((port port) (char character) (text-style text-style) &key font)
  (multiple-value-bind (index character-set)
      (index-and-character-set char)
    (multiple-value-bind (default-font width height ascent descent)
        (font-metrics text-style port :character-set character-set)
      (declare (ignore descent))
      (let ((resolved-font (or font default-font))
            (escapement-x width)
            (escapement-y 0)
            (origin-x 0)
            (origin-y ascent)
            (bb-x width)                ; not available yet
            (bb-y height))
        (values index resolved-font escapement-x escapement-y
                origin-x origin-y bb-x bb-y)))))


; First two values are the width and height of the box surrounding the text.
; The next two values are the final X and Y position of the "cursor".
; The last value is the baseline.
(defmethod text-size
    ((medium medium) (char character)
     &rest keys
     &key (text-style (medium-merged-text-style medium))
          start end do-newlines do-tabs
     &allow-other-keys)
  (declare (ignore start end do-newlines do-tabs))
  ; Ask the port to do the real work...
  (apply #'text-size (port medium) char :text-style text-style keys))

(defmethod text-size
    ((medium medium) (string string)
     &rest keys
     &key (text-style (medium-merged-text-style medium))
          start end do-newlines do-tabs
     &allow-other-keys)
  (declare (ignore start end do-newlines do-tabs))
  ; Ask the port to do the real work...
  (apply #'text-size (port medium) string :text-style text-style keys))

; Provide a default method for 'text-size' in case back-ends don't have a
; primitive for measuring a whole string
(defmethod text-size
    ((port port) (char character)
     &key (text-style +default-text-style+)
          start end do-newlines do-tabs
     &allow-other-keys)
  (declare (ignore start end do-newlines))
  (if (and do-tabs (char= char #\Tab))
      (multiple-value-bind (index font escapement-x escapement-y
                            origin-x origin-y bb-x bb-y)
          (glyph-for-character port #\Space text-style)
        (declare (ignore index font origin-x))
        (values (* bb-x 8) bb-y (* escapement-x 8) escapement-y origin-y))
      (multiple-value-bind (index font escapement-x escapement-y
                            origin-x origin-y bb-x bb-y)
          (glyph-for-character port char text-style)
        (declare (ignore index font origin-x))
        (values bb-x bb-y escapement-x escapement-y origin-y))))

; Provide a default method for 'text-size' in case back-ends don't have a
; primitive for measuring a whole string
(defmethod text-size
    ((port port) (string string)
     &key (text-style +default-text-style+)
          start end do-newlines do-tabs
     &allow-other-keys)
  (let* ((length (length string))
         (start (or start 0))
         (end (or end length))
         (largest-x 0)
         (largest-y 0)
         (last-x 0)
         (last-y 0))
    (multiple-value-bind (font width height ascent descent)
        (font-metrics text-style port)
      (declare (ignore font ascent))
      (let ((baseline (- height descent))
            (tab-width (* width 8)))
        (range-check string length start end)
        (loop for i from start below end
              for char = (char string i)
              do (cond
                   ; By default, treat Newline and Return the same
                   ((and do-newlines (or (char= char #\Newline) (char= char #\Return)))
                    (incf largest-y height)
                    (incf last-y height)
                    (setf last-x 0))
                   ((and do-tabs (char= char #\Tab))
                    (setf last-x (* (floor (+ last-x tab-width) tab-width) tab-width))
                    (setf largest-x (max largest-x last-x))
                    (setf largest-y (max largest-y height)))
                   (t
                    (multiple-value-bind (index font escapement-x escapement-y
                                          origin-x origin-y bb-x bb-y)
                        (glyph-for-character port char text-style)
                      (declare (ignore index font escapement-y origin-x origin-y bb-x))
                      (incf last-x escapement-x)
                      (setf largest-x (max largest-x last-x))
                      (setf largest-y (max largest-y bb-y))))))
        (values largest-x largest-y last-x last-y baseline)))))


(defmethod compute-text-adjustment
    ((medium medium) text (text-style text-style)
     align-x align-y &rest keys &key &allow-other-keys)
  (declare (dynamic-extent keys))
  (let ((x-adjust
          (ecase align-x
            (:left 0)
            (:right (- (apply #'text-size medium text :text-style text-style keys)))
            ((:center :centre)
             (- (floor (apply #'text-size medium text :text-style text-style keys) 2))))))
    (multiple-value-bind (font width height ascent descent)
        (font-metrics text-style (port medium))
      (declare (ignore font width))
      (let ((y-adjust
              (ecase align-y
                (:baseline 0)
                (:top ascent)
                (:bottom (- descent))
                ((:center :centre) (- ascent (floor height 2))))))
        (values (floor x-adjust) (floor y-adjust))))))


;/ Trampolines from sheets to mediums

(defmethod sheet-line-height ((sheet sheet))
  (with-sheet-medium (medium sheet)
    (let ((text-style (medium-merged-text-style medium)))
      (floor (font-ascent text-style (port medium))))))

(defmethod sheet-line-spacing ((sheet sheet))
  (with-sheet-medium (medium sheet)
    (let ((text-style (medium-merged-text-style medium)))
      (floor (font-descent text-style (port medium))))))
