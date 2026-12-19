;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

(defun check-reference-search (function source index)
  (dolist (bounds '(nil (:start 5) (:start 5 :end 25)))
    (assert (= index (apply function "test" source bounds)))
    (assert (null (apply function "frob" source bounds)))
    (assert (= index (apply function "TEST" source bounds)))
    (assert (null (apply function "TEST" source :test #'char= bounds))))
  (assert (null (funcall function "test" source :end (+ 3 index)))))

(defun simple-search-test ()
  ; Reverse
  (check-reference-search #'string-search "this is a simple test source string" 17)
  ; Reverse
  (check-reference-search #'string-reverse-search "this is a simple test source string" 17))

(defun boyer-search-test ()
  ; Reverse
  (check-reference-search #'boyer-search "this is a boyer test source string" 16))

(defun search-suite ()
  (simple-search-test)
  (boyer-search-test)
  (assert (= 3 (string-reverse-search "" "test" :end 3)))
  (assert (= 2 (boyer-search "aaab" "aaaaab")))
  (let ((b (make-buffer :text (format nil "testify test~%Test testing"))))
    (assert (bp= (at b 0 8) (buffer-search (at b 0 0) "test" :whole-word t)))
    (assert (bp= (at b 1 0) (buffer-search (interval-end-bp b) "test" :whole-word t :reverse t)))
    (assert (bp= (at b 0 8) (buffer-search (at b 1 0) "test" :reverse t)))
    (assert (not (buffer-search (at b 1 0) "test" :test #'char= :whole-word t)))
    (assert (not (buffer-search (at b 0 0) (format nil "test~%Test"))))))
