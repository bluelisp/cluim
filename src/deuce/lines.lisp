;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Lines

(defgeneric line-empty-p (line &key index))
(defgeneric copy-line (line &key start end))
(defgeneric note-line-changed (line))
(defgeneric line-read-only-p (line))
(defgeneric (setf line-read-only-p) (read-only line))
(defgeneric line-for-display-only-p (line))
  ; Text lines
(defgeneric line-length (line))
(defgeneric (setf line-length) (length line))
(defgeneric line-contents (line))
(defgeneric (setf line-contents) (contents line))
(defgeneric line-style-changes (line))
(defgeneric (setf line-style-changes) (changes line))
  ; Saving lines to files
(defgeneric dump-line (line stream))
  ; Conserving memory
(defgeneric gc-line (line))

(defvar *tick* 0)

; Lines are the primary storage unit for data, and are maintained as
; a doubly-linked list.  Lines are held in sections.  Note that lines
; can be what you normally think of as textual lines, but we also
; support the notion of a diagram line that contains graphical data.
(defclass basic-line (line) (
  (owner :initarg :owner :initform nil :reader owner)
  (number :initform nil :accessor line-number)
  (next :initarg :next :initform nil :accessor line-next)
  (previous :initarg :previous :initform nil :accessor line-previous)
  (section :initarg :section :initform nil :accessor line-section)
  ; The line modification tick is used to help drive redisplay
  (tick :initform *tick* :accessor line-modification-tick)
  ; A set of any moving BPs that point to this line
  (bps :initform nil :accessor line-bps)
  ; The (relatively) permanent properties of the line
  (properties :initarg :properties :initform nil :accessor line-properties)
  ; The properties of the line based on its contents
  (contents-properties :initform nil :accessor line-contents-properties)))

(defgeneric do-note-line-changed (buffer line))
(defgeneric note-section-changed (section))

;--- Zwei has "copy on write" lines in 'mung-line' -- do we need this?
(defmethod note-line-changed ((line basic-line))
  (setf (line-modification-tick line) ; Bump the modification tick and flush contents properties
        (incf *tick*)
        (line-contents-properties line) nil)
  ; Let the major mode know the line changed
  (let ((buffer (owner line)))
    (when buffer (setf line (do-note-line-changed buffer line))))
  ; Notify the section that one of its lines changed
  ;; The shared edit publishes the notification once all views are updated.
  line)


(defmethod line-read-only-p ((line basic-line))
  (= (line-modification-tick line) ; We overload the modification tick to indicate a read-only line
  ; This has the advantage that 'display-line-tick' of a display line
  ; will always be greater than the tick of a read-only line
     -1))

(defmethod (setf line-read-only-p) (read-only (line basic-line))
  (setf (line-modification-tick line) (if read-only -1 *tick*))
  read-only)


(defmethod line-for-display-only-p ((line basic-line)) nil)


;/ Text lines

; A line containing text
(defclass text-line (basic-line) (
  ; We keep the length separately from since strings aren't stretchy.
  ; That is, we allocate more contents than we need, and use 'line-length'
  ; to indicate the active part of the string.
  (text :accessor line-string)))

;;; CL fill pointers hold the active length, distinct from array capacity.
(defmethod initialize-instance :after ((line text-line) &key (contents "") (length (length contents)))
  (setf (line-string line) (make-array (length contents) :element-type 'character
                                      :initial-contents contents :fill-pointer length)))

(defun text-line-p (line) (typep line 'text-line))


; For deciding how much to "pre-emptively" grow line contents
(defconstant +line-expansion-factor+ 1.2)

; For deciding when to shrink lines during "garbage collection"
;--- Make this be the platform's smallest memory allocation unit?
(defconstant +line-gc-size-margin+ 8)

(defmethod line-length ((line text-line)) (length (line-string line)))

(defmethod (setf line-length) (length (line text-line))
  (when (line-number line)
    (let ((text (make-string length :initial-element #\Space)))
      (replace text (line-string line))
      (setf (line-contents line) text))
    (return-from line-length length))
  (let* ((contents (line-string line)) (capacity (array-total-size contents)))
    (when (> length capacity)
    ; Ensure there's enough room in the contents for the new length
      (let ((new (make-array (max length (floor (* capacity +line-expansion-factor+)))
                             :element-type 'character :fill-pointer length)))
        (replace new contents)
        (setf (line-string line) new)))
    (setf (fill-pointer (line-string line)) length))
  (note-line-changed line)        ; note the change!
  length)

(defun set-line-text (line contents)
  (let ((read-only (line-read-only-p line)))
    (setf (line-string line) (make-array (length contents) :element-type 'character
                                        :initial-contents contents :fill-pointer t))
    (note-line-changed line)        ; note the change!
    (when read-only (setf (line-read-only-p line) t)))
  contents)

(defmethod (setf line-contents) ((contents string) (line text-line))
  (if (line-number line)
      (progn
        (when (find #\Newline contents) (error "Use INSERT! for newlines."))
        (replace-interval! (make-interval (line-start line) (line-end line)) contents))
      (set-line-text line contents))
  contents)

; This copies neither the line's section nor its properties.  That can be
; done at a higher level if necessary.
(defmethod copy-line ((line text-line) &key (start 0) (end (line-length line)))
  (make-instance (class-of line)
                 :next nil :previous nil :section nil
                 :length (- end start)
                 :contents (subseq (line-string line) start end)))

; Text lines are considered empty if they contain only whitespace
(defmethod line-empty-p ((line text-line) &key (index 0))
  (or (zerop (line-length line))
      (not (position-if-not (lambda (ch) (member ch '(#\Space #\Tab #\Return #\Newline #\Page)))
                            (line-string line)
                 ; Whitespace tends to be at the beginning of a line, so
                 ; searching backwards for non-whitespace is likely faster
                            :start index :end (line-length line) :from-end t))))

(defmethod gc-line ((line text-line))
  (when (> (array-total-size (line-string line)) (+ (line-length line) +line-gc-size-margin+))
    (set-line-text line (line-contents line))))

(defun make-text-line (&rest initargs)
  (apply #'make-instance 'fixed-text-line initargs))


; A line containing only fixed-width text of the default style
(defclass fixed-text-line (text-line) ())

(defmethod line-style-changes ((line fixed-text-line)) (vector))

(defmethod (setf line-style-changes) (changes (line fixed-text-line))
(declare (ignore changes))
  (error "You can't set the style attributes of a fixed text line this way"))

(defmethod dump-line ((line fixed-text-line) stream)
  (write-line (line-string line) stream :start 0 :end (line-length line)))


; A line containing arbitrary ("rich") text and images
(defclass rich-text-line (text-line)
  ((style-changes :initform #() :initarg :style-changes :accessor line-style-changes)))

; Lines start out with the window's default font and color $default-foreground,
; and all shifts happen explicitly (which is why there's no end index)
(defclass style-change () (
  ; The index at which the font/color shift happens
  (index :initarg :index :accessor style-change-index)
  ; The font, given as a <font>
  ; Images are represented having this be an image instead of a font
  (font :initform nil :initarg :font :accessor style-change-font)                ; use 'window-default-font'
  ; The color, given as a <color> or foreground/background
  (color :initform :default-foreground :initarg :color :accessor style-change-color)))

(defmethod copy-line ((line rich-text-line) &key start end)
  (declare (ignore start end))
  (let ((new-line (call-next-method)))
    (setf (line-style-changes new-line) (copy-seq (line-style-changes line)))
    new-line))

(defmethod dump-line ((line rich-text-line) stream)
  ;---*** Dump 'line-style-changes' as well as the text
  (write-line (line-string line) stream))


; Calls the function with three arguments: the character, the line, and the
; index of the character within the line
(defgeneric do-characters (function line &key start end from-end skip-test))
(defmethod do-characters (function (line text-line)
                         &key (start 0) (end (line-length line)) from-end skip-test)
  (declare (ignore skip-test))
  (unless (<= 0 start end (line-length line)) (error "Invalid line bounds."))
  (let ((contents (line-string line)))
    (dotimes (offset (- end start))
      (let ((i (if from-end (- end 1 offset) (+ start offset))))
        (funcall function (char contents i) line i)))))

; Note that this does not include a trailing '\n' character!
(defmethod line-contents ((line text-line))
  (copy-seq ; Use the fastest method available to copy the line contents
   (line-string line)))


;/ Diagram lines

; A line containing arbitrary text and/or diagrams.  Note that Deuce
; doesn't support editing of diagram lines, just their display.
(defclass diagram-line (basic-line) ())

(defun diagram-line-p (line) (typep line 'diagram-line))

; The text length of a diagram line is zero
(defmethod line-length ((line diagram-line)) 0)

; The text contents of a diagram line is the null string
(defmethod line-contents ((line diagram-line)) "")

(defmethod (setf line-contents) (contents (line diagram-line))
(declare (ignore contents))
  (error "There is no 'line-contents-setter' method for the diagram line ~S" line))

; Diagram lines usually act as though they're empty
(defmethod line-empty-p ((line diagram-line) &key index)
  (declare (ignore index))
  t)


(defmethod do-characters (function (line diagram-line) &key start end from-end skip-test)
  (declare (ignore function start end from-end skip-test))
  (error "There is no 'do-characters' method for the diagram line ~S" line))

(defmethod dump-line ((line diagram-line) stream)
(declare (ignore stream))
  (error "There is no 'dump-line' method for the diagram line ~S" line))

(defmethod gc-line ((line diagram-line))
  ; Nothing to GC for the basic <diagram-line> class
  nil)


; A diagram line used for display only.
; Note that client-level navigation functions (such as 'line-next-in-buffer')
; generally skip over structural diagram lines.
(defclass structural-diagram-line (diagram-line) ())

(defun structural-diagram-line-p (line) (typep line 'structural-diagram-line))

(defmethod do-characters (function (line structural-diagram-line) &key start end from-end skip-test)
  (declare (ignore function start end from-end skip-test))
  nil)

; By default, structural diagram lines don't get saved.
(defmethod dump-line ((line structural-diagram-line) stream)
  (declare (ignore stream))
  nil)

(defmethod line-for-display-only-p ((line structural-diagram-line)) t)
