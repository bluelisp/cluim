;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Sections

; A section is the basic unit of user data, which is represented as a sequence
; of lines. A section can be contained by more than one node, but a section node
; can contain only one section. This containment of sections by section nodes
; means that the same section can simultaneously appear in multiple buffers.
(defclass basic-section (section)
  ((container :initform nil :accessor section-container)
   ;; Buffer-local line objects project this text and carry positions and BPs
   ;; in their own buffer. Include any terminal newline in TEXT explicitly.
   (text :initarg :text :reader section-string)
   ; All of the nodes in which this section is contained.
   (nodes :initform nil :accessor section-nodes)
   (tick :initform *tick* :reader section-modification-tick)
   (revision :initform (gensym "SECTION-REVISION-") :accessor section-revision)))

(defclass simple-section (basic-section) ())
(defclass definition-section (basic-section) ())

(defmethod make-section-node ((section basic-section))
  (make-instance 'section-node :section section))

(defmethod make-section-node ((section definition-section))
  (make-instance 'definition-node :section section))

(defgeneric section-definition-signature (section))
(defgeneric section-definition-name (section))
(defgeneric section-definition-type (section))
(defgeneric section-read-only-p (section))

(defmethod section-definition-signature ((section basic-section)) nil)
(defmethod section-definition-name ((section basic-section)) nil)
(defmethod section-definition-type ((section basic-section)) nil)
(defmethod section-read-only-p ((section basic-section)) nil)

(defun make-section (&key (text ""))
  (check-type text string)
  (make-instance 'simple-section :text (copy-seq text)))

(defun make-empty-section () (make-section))

(defmethod note-section-changed ((section basic-section))
  (setf (slot-value section 'tick) (incf *tick*)))

(defmethod count-lines ((section basic-section) &key skip-test)
  (if skip-test
      (let ((count 0))
        (do-lines (lambda (line start end last)
                    (declare (ignore line start end last))
                    (incf count))
                  section :skip-test skip-test)
        count)
      (1+ (count #\Newline (section-string section)))))

(defun section-home-buffer (section)
  (let ((container (section-container section)))
    ;; The section came from a source container. Return its primary buffer.
    (when container (container-home-buffer container))))

(defun section-text (section)
  (copy-seq (section-string section)))

(defun section-node (section buffer)
  (find buffer (section-nodes section) :key #'node-buffer))

(defun section-line-range (section index)
  (let ((text (section-string section)))
    (check-type index (integer 0))
    (loop with start = 0 for row below index
          for end = (position #\Newline text :start start)
          unless end do (error "No line ~D in this section." index)
          do (setf start (1+ end))
          finally (return (values start (position #\Newline text :start start))))))

; Adding and removing a section line uses section-relative coordinates.
; The projected line objects and their moving points belong to each buffer.
(defun insert-section-line! (section index text)
  (when (find #\Newline text) (error "Insert one section line at a time."))
  (let ((count (count-lines section)))
    (cond ((and (zerop index) (zerop (length (section-string section))))
           (edit-section section 0 "" text))
          ((= index count)
           (edit-section section (length (section-string section)) "" (format nil "~%~A" text)))
          (t (let ((start (section-line-range section index)))
               (edit-section section start "" (format nil "~A~%" text)))))))

(defun delete-section-line! (section index)
  (multiple-value-bind (start end) (section-line-range section index)
    (let ((text (section-string section)))
      (cond (end (incf end))
            (t (setf end (length text) start (max 0 (1- start)))))
      (edit-section section start (subseq text start end) ""))))

(defmethod do-lines (function (section basic-section) &key from-end skip-test)
  (let ((view (or (section-node section (section-home-buffer section))
                  (first (section-nodes section)))))
    (do-lines function (or view (make-buffer :text (section-string section)))
              :from-end from-end :skip-test skip-test)))
