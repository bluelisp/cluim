(in-package #:cluim.deuce)

;;; One contiguous text interval per buffer. Lines own their strings, with
;;; implicit newlines between (never after) lines. Rows and columns start at 0.
(defgeneric count-lines (object &key skip-test))
(defmethod count-lines ((buffer buffer) &key skip-test)
  (if skip-test (count-if-not skip-test (lines buffer)) (length (lines buffer))))
(defun buffer-line (buffer number) (aref (lines buffer) number))
(defun split-lines (string)
  (loop for start = 0 then (1+ end)
        for end = (position #\Newline string :start start)
        collect (subseq string start end) until (null end)))

(defmethod do-note-line-changed ((buffer buffer) (line basic-line))
  (setf (slot-value buffer 'tick) (line-modification-tick line))
  line)

(defun install-lines (buffer vector start)
  (setf (lines buffer) vector)
  (loop for i from start below (length vector) for line = (aref vector i)
        do (setf (line-number line) i
                 (line-previous line) (when (plusp i) (aref vector (1- i)))
                 (line-next line) (when (< (1+ i) (length vector)) (aref vector (1+ i))))))

(defgeneric replace-interval! (interval text)
  (:documentation "Replace a half-open interval as one undoable edit; return a BP after TEXT."))
(defgeneric make-interval (a b &key in-order))
(defgeneric increment-bp! (point &key fixup interval))
