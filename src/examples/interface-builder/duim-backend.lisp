;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

(defparameter *indentation* "  ")
(defparameter *double-indentation* (concatenate 'string *indentation* *indentation*))

(defun save-model (model filename)
  (let ((source (with-output-to-string (stream)
                  (print-header stream model)
                  (print-model stream model))))
    (with-open-file (stream filename :direction :output :if-exists :supersede)
      (write-string source stream))))

(defun print-header (stream model)
  (let ((package (string-upcase (model-module-name model))))
    (format stream "(defpackage ~S (:use ~S ~S))~%(in-package ~S)~%~%"
            package "COMMON-LISP" "CLUIM" package)))

(defgeneric print-model (stream model))

(defmethod print-model ((stream stream) (model model-frame))
  (let ((names (make-hash-table :test #'equalp)))
    (labels ((check-names (child)
               (let ((name (model-name child)))
                 (when name
                   (when (gethash name names) (error "More than one pane is named ~S." name))
                   (setf (gethash name names) t)))
               (map nil #'check-names (model-children child))))
      (map nil #'check-names (model-children model))))
  (format stream "(define-frame ")
  (print-local-name stream (or (model-name model) "my-frame"))
  (let ((superclasses (remove "" (uiop:split-string (model-superclasses model)) :test #'string=)))
    (unless superclasses (error "Enter at least one frame superclass."))
    (format stream " (~{~A~^ ~})~%" (mapcar #'checked-superclass superclasses)))
  (dolist (child (model-children model))
    (print-model stream child))
  (loop for child in (list (model-menu-bar model) (model-tool-bar model)
                          (model-layout model) (model-status-bar model))
        for section in '(:menu-bar :tool-bar :layout :status-bar)
        when child do (print-duim-model-section stream child section))
  (format stream "~A(:default-initargs :title ~S))~%" *indentation* (model-title model)))

(defun checked-superclass (name)
  (unless (and (plusp (length name))
               (every (lambda (character) (or (alphanumericp character) (char= character #\-))) name))
    (error "Invalid superclass name ~S" name))
  name)

(defun print-local-name (stream name)
  ;; Quoting a symbol keeps spaces, punctuation and case changes in the
  ;; model from turning generated identifiers into executable forms.
  (write-char #\| stream)
  (loop for character across (string-upcase name)
        do (when (find character '(#\| #\\)) (write-char #\\ stream))
           (write-char character stream))
  (write-char #\| stream))

(defun print-duim-model-section (stream model section)
  (format stream "~A(~(~S~) (frame)~%~A" *indentation* section *double-indentation*)
  (print-model-reference stream model *double-indentation*)
  (format stream ")~%"))

(defun print-model-reference (stream model indentation)
  (if (model-name model)
      (progn
        (write-char #\( stream)
        (print-local-name stream (concatenate 'string "pane-" (model-name model)))
        (write-string " frame)" stream))
      (print-duim-make-code stream model :indentation indentation)))

(defun print-duim-make-code (stream model &key (indentation *indentation*))
  (let* ((class (representation-class model))
         (children (model-children model))
         (child-key (representation-child-key class))
         (child-indent (concatenate 'string indentation *indentation*)))
    (format stream "(make-instance 'cluim:~(~A~)" (symbol-name class))
    (loop for (key value) on (representation-arguments model) by #'cddr
          do (format stream "~%~A~(~S~) " child-indent key)
             (when (and value (symbolp value)) (write-char #\' stream))
             (let ((*package* (find-package :cluim))) (write value :stream stream :readably t)))
    (when (and children child-key)
      (format stream "~%~A~(~S~) " child-indent child-key)
      (case child-key
        (:child
         (if (cdr children)
             (progn
               (write-string "(make-instance 'cluim:row-layout :children (list" stream)
               (dolist (child children)
                 (format stream "~%~A~A" child-indent *indentation*)
                 (print-model-reference stream child child-indent))
               (write-string "))" stream))
             (print-model-reference stream (first children) child-indent)))
        (otherwise
         (write-string "(list" stream)
         (dolist (child children)
           (format stream "~%~A~A" child-indent *indentation*)
           (print-model-reference stream child child-indent))
         (write-char #\) stream))))
    (write-char #\) stream)))

(defmethod print-model ((stream stream) (model model-sheet))
  (dolist (child (model-children model))
    (print-model stream child))
  (when (model-name model)
    (format stream "~A(:pane (" *indentation*)
    (print-local-name stream (concatenate 'string "pane-" (model-name model)))
    (format stream " frame)~%~A" *double-indentation*)
    (print-duim-make-code stream model :indentation *double-indentation*)
    (format stream ")~%")))
