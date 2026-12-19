;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(defpackage #:cluim.reference-tests
  (:use #:cl #:cluim)
  (:export #:run-tests #:run-string-tests))

(in-package #:cluim.reference-tests)

;/ some useful utilities

(defgeneric printable-value (object))

(defmethod printable-value (object)
  object)

(defun check-true (name result)
  (unless result (error "~A: expected true" name))
  t)

(defun check-false (name result)
  (when result (error "~A: expected false, got ~S" name result))
  t)

(defun check-equal (name actual expected)
  (unless (cond ((and (region-p actual) (region-p expected))
                 (region-equal actual expected))
                ((and (transform-p actual) (transform-p expected))
                 (transform-equal actual expected))
                (t (equalp actual expected)))
    (error "~A: got ~S, expected ~S" name
           (printable-value actual) (printable-value expected)))
  t)

(defun run-string-tests ()
  (check-true "ASCII case pair" (ascii-char-equal #\a #\A))
  (check-false "Nonletters differing by the case bit" (ascii-char-equal #\[ #\{))
  (check-true "Fold before ordering" (ascii-char-less #\z #\[))
  (check-true "Reverse order" (ascii-char-greater #\B #\a))
  (check-false "Strict comparison" (ascii-char-greater #\z #\Z))
  (check-true "Mixed case slices" (ascii-string-equal "_Ab_" "--aB" :start1 1 :end1 3 :start2 2))
  (check-false "Different lengths" (ascii-string-equal "ab" "ABC"))
  (check-true "Prefix" (ascii-string-less "abc" "AB" :end1 1))
  (check-true "Greater slice" (ascii-string-greater "abc" "_Ba" :start1 1 :start2 1))
  (check-false "Equal empty slices" (ascii-string-less "x" "" :start1 1))
  (check-equal "Zero count" (string-compare "a" 0 "b" 0 0) 0)
  (check-equal "Relative mismatch" (string-compare "_ab" 1 "AC" 0 2) -2)
  (check-equal "Reverse mismatch" (string-compare "_ac" 1 "AB" 0 3) 2)
  (check-equal "Short first" (string-compare "_a" 1 "AB" 0 2) -2)
  (check-equal "Short second" (string-compare "_ab" 1 "A" 0 2) 2)
  (check-equal "Both short, absolute negative" (string-compare "_a" 1 "AB" 0 3) -3)
  (check-equal "Both short, absolute positive" (string-compare "_ab" 1 "A" 0 3) 3)
  (check-equal "Both short, equal" (string-compare "_ab" 1 "AB" 0 3) 0)

  (check-true "Upper bound" (ascii-upper-case-p #\Z))
  (check-true "Lower bound" (ascii-lower-case-p #\a))
  (check-false "Gap between cases" (ascii-alpha-char-p #\_))
  (check-true "Decimal digit regardless of radix" (ascii-digit-char-p #\9 :radix 2))
  (check-true "Hexadecimal letter" (ascii-digit-char-p #\f :radix 16))
  (check-false "Beyond radix" (ascii-digit-char-p #\G :radix 16))
  (check-false "Dylan excludes radix 36" (ascii-digit-char-p #\A :radix 36))
  (check-true "Alphanumeric" (ascii-alphanumeric-char-p #\5))
  (check-true "Graphic space" (ascii-graphic-char-p #\Space))
  (check-false "Control" (ascii-graphic-char-p #\Return))
  (dolist (char '(#\Newline #\Return #\Tab #\Backspace #\Page))
    (check-true "Standard control" (ascii-standard-char-p char)))
  (check-true "Tab whitespace" (whitespace-char-p #\Tab))
  (check-false "Newline is not horizontal whitespace" (whitespace-char-p #\Newline))
  (let ((text (copy-seq "xhELLO-2ABC_Zz")))
    (check-true "Capitalize slice" (string= (ascii-string-capitalize text :start 1 :end 12)
                                            "xHello-2abc_Zz"))
    (check-true "Original unchanged" (string= text "xhELLO-2ABC_Zz"))
    (check-true "Destructive identity" (eq text (string-capitalize! text)))
    (check-true "Destructive contents" (string= text "Xhello-2abc_Zz")))

  (let ((text (copy-seq "city")))
    (check-true "Singular identity" (eq text (string-pluralize text :count 1))))
  (loop for (input expected) in '(("" "") ("city" "cities") ("day" "days")
                                  ("red ox" "red oxen") ("VAX" "VAXen") ("index" "indices")
                                  ("church" "churches") ("box" "boxes") ("woman" "women")
                                  ("a human" "a humans") ("knife" "knives") ("child" "children"))
        do (check-true input (string= expected (string-pluralize input :count 0))))
  (loop for (input expected) in '(("" "") ("one" "a ") ("ONE day" "a ") ("x" "an ")
                                  ("fff" "an ") ("xylophone" "a ") ("xl400" "an ")
                                  ("egg" "an ") ("eunich" "a ") ("up" "an ") ("umbrella" "an ")
                                  ("unix" "a ") ("unicycle" "a ") ("uninformed" "an "))
        do (check-true input (string= expected (string-a-or-an input))))
  (let ((text (copy-seq "123")))
    (check-true "Identity pronunciation" (eq text (pronounce-string text)))
    (check-true "No infinite recursion" (handler-case (progn (string-a-or-an text) nil)
                                         (simple-error () t))))
  (check-equal "Set search index zero" (string-search-set "AbA" "a") 0)
  (check-equal "Reverse search" (string-search-set "AbAa" '(#\a) :from-end t :end 3) 2)
  (check-false "Case-sensitive search" (string-search-set "aA" "a" :start 1 :test #'char=))
  (check-false "Empty set" (string-search-set "abc" nil))
  (check-true "Checked range" (handler-case (progn (ascii-string-equal "" "a" :end2 2) nil)
                                (error () t)))
  t)
