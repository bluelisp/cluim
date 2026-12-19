;;; Module:       DUIM-Presentations-Internals
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(defpackage #:cluim.presentation-examples
  (:use #:cl #:cluim)
  (:export #:install-example #:start-examples #:make-examples-harness))

(in-package #:cluim.presentation-examples)

;/ Presentations test harness

;---*** This is all stolen intact from duim/examples/harness.dylan

(defvar *example-frames* nil)

(defun find-example-class (class)
  (find class *example-frames* :key #'first :test #'eq))

(defun install-example (frame-class title)
  (let ((example (find-example-class frame-class)))
    (if example
        (setf (second example) title)
        (setf *example-frames*
              (append *example-frames* (list (list frame-class title))))))
  frame-class)

(defun start-example-frame
    (frame class &rest args &key frame-manager &allow-other-keys)
  (declare (ignore frame-manager))
  (let* ((example (find-example-class class))
         (frame-class (if example (first example) class))
         (title (if example (second example) "Example"))
         (options (loop for (key value) on args by #'cddr
                        unless (eq key :frame-manager) append (list key value)))
         (example-frame (if (functionp frame-class)
                            (let ((child (funcall frame-class)))
                              (setf (frame-owner child) frame
                                    (frame-manager child) (frame-manager frame)
                                    (frame-title child) title)
                              child)
                            (apply #'make-instance frame-class
                                   :owner frame :title title options))))
    (start-frame example-frame)
    example-frame))

(defun sorted-example-frames ()
  (sort (copy-list *example-frames*) #'string-lessp :key #'second))

(defclass examples-harness (simple-frame)
  ((examples :initarg :examples :reader harness-examples)))

(defun update-examples-harness (sheet)
  (let ((frame (sheet-frame sheet)))
    (when frame
      (setf (gadget-items (harness-examples frame)) (sorted-example-frames)))))

(defun make-examples-harness ()
  (let* ((update nil)
         (examples nil)
         (activate (lambda (sheet)
                     (let ((frame (sheet-frame sheet))
                           (example (gadget-value sheet)))
                       (when example (start-example-frame frame example)))))
         (frame nil))
    (setf examples (make-list-box
                    :items (sorted-example-frames)
                    :label-key #'second :value-key #'first
                    :activate-callback activate)
          update (make-button :label "Update" :activate-callback #'update-examples-harness)
          frame (make-instance
                 'examples-harness :title "Presentations Examples" :examples examples
                 :layout (make-instance 'column-layout :children (list update examples))))
    frame))

(defun start-examples (&key port)
  "Explicitly start the presentation example harness; loading never opens a frame."
  (let ((frame (make-examples-harness)))
    (if port (start-frame frame :port port) (start-frame frame)))
  nil)


;/ Simple presentation tests

;; The upstream 'tests' section is empty.  Meaningful assertions live in
;; src/tests/contracts/presentation-tests.lisp and native integration checks.


;/ Initialization

;; No START-EXAMPLES call: examples start only when explicitly invoked.

; end
