;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ BPs, that is, buffer pointers

(defgeneric bp-line (bp))
(defgeneric (setf bp-line) (line bp))
(defgeneric bp-index (bp))
(defgeneric (setf bp-index) (index bp))
(defgeneric bp-buffer (bp))
(defgeneric (setf bp-buffer) (buffer bp))
(defgeneric bp-character (bp))
(defgeneric (setf bp-character) (char bp))
(defgeneric simple-bp-p (bp))
(defgeneric moving-bp-p (bp))
(defgeneric bp< (bp1 bp2))
(defgeneric bp> (bp1 bp2))
(defgeneric copy-bp (bp &key moving))
(defgeneric move-bp! (bp line index))
(defgeneric kill-bp! (bp))

; A BP ("buffer pointer") points to a line and an index in the line.
; "Moving" BPs will get this index updated as insertions and deletions
; take place within the same line.
(defclass basic-bp (bp) (                ; _not_ open!
  (line :initarg :line :reader bp-line)
  (index :initarg :index :reader bp-index)))

(defun bp-class (buffer moving)
  (if buffer
      (if moving 'permanent-moving-bp 'permanent-bp)
      (if moving 'simple-moving-bp 'simple-bp)))

(defun check-position (line index)
  (unless (and (line-number line) (integerp index) (<= 0 index (line-length line)))
    (error "Invalid column ~S or detached line ~S." index line)))

; Simple, error-checking interface to create a <simple-bp>
(defun make-bp (line index &key moving buffer)
  (check-position line index)
  (when (and buffer (not (eq buffer (owner line)))) (error "Foreign line."))
  (apply #'make-instance (bp-class buffer moving) :line line :index index
         (when buffer (list :buffer buffer))))

(defun bp= (a b) (and (eq (bp-line a) (bp-line b)) (= (bp-index a) (bp-index b))))
(defmethod bp< ((a bp) (b bp))
  (unless (eq (bp-buffer a) (bp-buffer b)) (error "Points in different buffers."))
  (check-position (bp-line a) (bp-index a))
  (check-position (bp-line b) (bp-index b))
  (if (eq (bp-line a) (bp-line b)) (< (bp-index a) (bp-index b))
      (< (line-number (bp-line a)) (line-number (bp-line b)))))

(defmethod bp> ((bp1 bp) (bp2 bp))
  (bp< bp2 bp1))

(defun order-bps (bp1 bp2)
  (if (bp< bp2 bp1) (values bp2 bp1) (values bp1 bp2)))


; Moving BPs get their line and index updated as insertions and
; deletions occur
(defclass moving-bp-mixin (bp)
  ((moving :initform t :reader moving-bp-p)))

(defmethod initialize-instance :after ((bp moving-bp-mixin) &key)
  (push bp ; This line needs to keep track of the new BP
        (line-bps (bp-line bp))))

(defmethod moving-bp-p ((bp basic-bp)) nil)


; A simple BP is associated with the "current" buffer, that is, when
; you call 'bp-buffer' on a simple BP, you get the value of *buffer*
(defclass simple-bp (basic-bp) ())

(defclass simple-moving-bp (moving-bp-mixin simple-bp) ())

;;; A vector line has one owner, so no dynamic *buffer* binding is needed.
(defmethod bp-buffer ((bp simple-bp))
  (owner (bp-line bp)))

(defmethod copy-bp ((bp simple-bp) &key (moving (moving-bp-p bp)))
  (make-bp (bp-line bp) (bp-index bp) :moving moving))

(defmethod simple-bp-p ((bp simple-bp)) t)


; A permanent BP is associated with a given buffer
(defclass permanent-bp (basic-bp)
  ((buffer :initarg :buffer :reader bp-buffer)))

(defclass permanent-moving-bp (moving-bp-mixin permanent-bp) ())

(defmethod copy-bp ((bp permanent-bp) &key (moving (moving-bp-p bp)))
  (make-bp (bp-line bp) (bp-index bp) :buffer (bp-buffer bp) :moving moving))

(defmethod simple-bp-p ((bp permanent-bp)) nil)

(defgeneric as-permanent-bp (bp))
(defmethod as-permanent-bp ((bp simple-bp))
  (make-bp (bp-line bp) (bp-index bp) :buffer (bp-buffer bp) :moving (moving-bp-p bp)))

(defmethod as-permanent-bp ((bp permanent-bp)) bp)


;/ Seal the domains on BPs

;;; CLOS has no sealed domains. All four constructors share MAKE-BP.


;/ BP motion

(defun check-not-boundary (point)
  (let ((buffer (bp-buffer point)))
    (when (or (eq point (interval-start-bp buffer)) (eq point (interval-end-bp buffer)))
      (error "Copy buffer boundaries before moving or releasing them."))))

(defun relocate (point line index)
  (when (and (moving-bp-p point) (not (eq line (bp-line point))))
    (setf (line-bps (bp-line point)) ; It's a moving BP, need to update BP relocation list
          (delete point (line-bps (bp-line point))))
    (push point (line-bps line)))
  (setf (slot-value point 'line) line (slot-value point 'index) index)
  point)

(defmethod move-bp! ((point bp) line index)
  (check-not-boundary point)
  (check-position line index)
  (unless (eq (owner line) (bp-buffer point)) (error "Foreign line."))
  (relocate point line index))

(defmethod (setf bp-line) ((line basic-line) (bp basic-bp))
  (move-bp! bp line (bp-index bp))
  line)

(defmethod (setf bp-index) ((index integer) (bp basic-bp))
  (move-bp! bp (bp-line bp) index)
  index)

(defmethod (setf bp-buffer) ((buffer buffer) (bp permanent-bp))
  (unless (eq buffer (owner (bp-line bp))) (error "Foreign line."))
  (setf (slot-value bp 'buffer) buffer))

; Ensure no line is hanging onto this BP
(defmethod kill-bp! ((point bp))
  (check-not-boundary point)
  (let ((line (bp-line point)))
    (when (moving-bp-p point)
      (setf (line-bps line) (delete point (line-bps line))
            (slot-value point 'moving) nil))))


; This "works" on diagram lines due to the default method for 'line-contents'
(defmethod bp-character ((bp basic-bp))
  (let ((line (bp-line bp)) (index (bp-index bp)))
    (if (= index (line-length line))
        #\Newline
        (char (line-string line) index))))

; NB: You can't insert '\n' this way!
; Also note that the caller is responsible for calling 'note-line-changed'
;;; In CL the setter uses the buffer change record, including line notification.
(defmethod (setf bp-character) ((character character) (point basic-bp))
  (when (or (char= character #\Newline) (= (bp-index point) (line-length (bp-line point))))
    (error "Use INSERT! or DELETE! for newlines."))
  (let ((end (copy-bp point :moving nil)))
    (replace-interval! (make-interval point (increment-bp! end)) (string character)))
  character)

(defun bp-character-before (point)
  (if (zerop (bp-index point)) #\Newline (char (line-string (bp-line point)) (1- (bp-index point)))))

(defun bp-character-after (bp)
  (let ((line (bp-line bp)) (index (1+ (bp-index bp))))
    (if (>= index (line-length line)) #\Newline (char (line-string line) index))))


; Intended only to compare against strings within a single line.
; So don't bother comparing against strings with '\n' in them...
(defun bp-looking-at-p (point string)
  (let ((line (bp-line point)) (index (bp-index point)))
    (and (text-line-p line)
         (string-equal string (line-string line) :start2 index
                       :end2 (min (line-length line) (+ index (length string)))))))

(defun bp-looking-at-word-p (bp string &optional (word-syntax #'alphanumericp))
  (let ((line (bp-line bp)) (end (+ (bp-index bp) (length string))))
    (and (bp-looking-at-p bp string)
         (or (>= end (line-length line))
             (not (funcall word-syntax (char (line-string line) end)))))))

(defun bp-looking-at-atom-p (bp string)
  (bp-looking-at-word-p bp string
    (lambda (c) (or (alphanumericp c) (find c "!\"#$%&*+-/:<=>?^_|~")))))

(defun bp->char-index (point &key skip-test)
  "Return the zero-based character index of POINT, counting line terminators."
  (check-position (bp-line point) (bp-index point))
  (let* ((line (bp-line point))
         (before (loop for previous = (line-previous line) then (line-previous previous)
                       while previous
                       unless (and skip-test (funcall skip-test previous)) sum (1+ (line-length previous)))))
    (if (and skip-test (funcall skip-test line))
        (if (loop for following = (line-next line) then (line-next following)
                  while following thereis (not (funcall skip-test following)))
            before
            (max 0 (1- before)))
        (+ before (bp-index point)))))

(defun char-index->bp (buffer index &key skip-test (errorp t))
  "Return a point at zero-based INDEX in BUFFER, including implicit newlines."
  (check-type index (integer 0))
  (loop for line = (bp-line (interval-start-bp buffer)) then (line-next line)
        while line
        unless (and skip-test (funcall skip-test line))
          do (let ((length (line-length line)))
               (when (<= index length) (return (make-bp line index)))
               (decf index (1+ length)))
        finally (when errorp (error "Character index is past the buffer end."))))
