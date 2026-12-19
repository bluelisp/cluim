;;; Module:    win32-duim-regression-test-suite
;;; Author:    Andy Armstrong, Scott McKay
;;; Synopsis:  An interactive test-suite for Win32 DUIM
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ A simple harness for all of the tests

(defconstant $regression-tests (make <stretchy-vector>) (declare (dylan-type $regression-tests <stretchy-object-vector>)))

(defclass <test-info> (<object>) ((dylan-slot
  sealed constant slot test-class :: subclass (<simple-frame>) ,
    :required-init-keyword :class) (dylan-slot
  sealed constant slot test-bug-number :: <integer> ,
    :required-init-keyword :bug-number) (dylan-slot
  sealed constant slot test-summary :: <string> ,
    :required-init-keyword :summary) (dylan-slot
  sealed constant slot test-documentation :: <string> ,
    :required-init-keyword :documentation)))

(defmethod find-test-class ((class <class>))
  (block return
    (loop for test :: <test-info> in $regression-tests do
      (cond ((eq (test-class test) class)
        (return test))))))

(defmethod install-test
    ((frame-class <class>) (bug-number <integer>) (summary <string>)
     (documentation <string>))
 (declare (dylan-results))
  (let ((test (find-test-class frame-class))))
  (and test (remove! $regression-tests test))
  (add! $regression-tests
       (make <test-info>
            :class frame-class
            :bug-number bug-number
            :summary summary
            :documentation documentation)))

(defmethod test-label
    ((test <test-info>) &key short?) (declare (dylan-results (label <string>)))
  (cond (short?
    (format-to-string "Bug %d" (test-bug-number test)))
  (t
    (format-to-string "Bug %d: %s"
                     (test-bug-number test)
                     (test-summary test)))))

(defmethod start-test-frame
    ((frame <frame>) (class <class>)
     &rest args
     &key :frame-manager framem)
 (declare (dylan-results (thread <thread>)))
  (with-busy-cursor frame
    (let ((test (find-test-class class))))
    (let ((frame-class (test-class test))))
    (let ((title (test-label test :short? t))))
    (local (local-method create-test-frame () (declare (dylan-results))
            (with-abort-restart
              (let ((test-frame (cond (test
                    (apply make frame-class :title title args))
                  (t
                    (apply make class :title "Test" args))))))
              (start-frame test-frame))))
    (make <thread>
         :name title
         :function create-test-frame)))

(defmethod sorted-test-frames ()
  (sort $regression-tests
       :test (lambda ((test1 <test-info>) (test2 <test-info>))
               (> (test-bug-number test1) (test-bug-number test2)))))


;/ A frame to show them in

(define-frame <tests-harness> <simple-frame>
  pane (tests-pane frame)
    (make <list-box>
         :documentation "Double-click on a test name to run it"
         :items (sorted-test-frames)
         :lines 15
         :label-key test-label
         :value-changed-callback (lambda ((sheet <sheet>))
                                   (let ((frame (sheet-frame sheet))))
                                   (let ((test (gadget-value sheet))))
                                   (note-test-selected frame test))
         :activate-callback (lambda ((sheet <sheet>))
                              (let ((frame (sheet-frame sheet))))
                              (let ((test (gadget-value sheet))))
                              (start-test-frame frame (test-class test))))
  pane (test-description-pane frame)
    (make <text-editor>
         ;---*** Should use a functional space requirement
         :read-only? t
         :min-width 400 :max-width $fill
         :lines 5 :fixed-height? t
         :scroll-bars :|none|)
  pane (main-layout frame)
    (vertically :spacing 5
      (grouping "Start a DUIM regression test:")
        (vertically :spacing 8
          (tests-pane frame)
          (test-description-pane frame))))
  (layout frame)
    (main-layout frame)
end frame <tests-harness>

(defmethod initialize
    ((frame <tests-harness>) &key) (declare (dylan-results))
  (next-method)
  (note-test-selected frame (gadget-value (tests-pane frame))))

(defmethod note-test-selected
    ((frame <tests-harness>) (test <test-info>)) (declare (dylan-results))
  (setf (gadget-text (test-description-pane frame)) (test-documentation test)))

(defmethod start-tests
    () (declare (dylan-results (status-code <integer>)))
  (let ((frame (make <tests-harness> :title "Tests"))))
  (start-frame frame))

#|---*** Not used yet...
define macro test-frame-definer
  { define test-frame ?class:name (?number:expression, ?summary:expression)
      ?details:*
    end }
    => { define test-frame ?class (<simple-frame>)
         end;
         install-test(?class, ?number, ?summary) }
details:
  { } => { }
  { ?stuff:*; ... } => { ?stuff; ... }
end macro test-frame-definer;
|#
