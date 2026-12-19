;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ String and character functions
;/ Note that this assumes <byte-string> implements 7-bit ASCII encoding

(in-package #:cluim)

(export '(ascii-char-equal ascii-char-less ascii-char-greater
          ascii-string-equal ascii-string-less ascii-string-greater string-compare
          ascii-alpha-char-p ascii-digit-char-p ascii-alphanumeric-char-p
          ascii-upper-case-p ascii-lower-case-p ascii-graphic-char-p
          ascii-standard-char-p whitespace-char-p
          ascii-string-capitalize string-capitalize!
          string-pluralize string-a-or-an pronounce-string string-search-set))

;/ Utilities

(declaim (inline upper-case-code-p lower-case-code-p))
(defun upper-case-code-p (code)
  (<= (char-code #\A) code (char-code #\Z)))

(defun lower-case-code-p (code)
  (<= (char-code #\a) code (char-code #\z)))


;/ Case-insensitive character comparisons

(defgeneric ascii-char-equal (char1 char2))
(defmethod ascii-char-equal
    ((char1 character) (char2 character))
  (let ((code1 (char-code char1))
        (code2 (char-code char2)))
    (or (= code1 code2)
        (and (zerop (logand #o337 (logxor code1 code2)))
             (or (upper-case-code-p code1) (lower-case-code-p code1))
             (or (upper-case-code-p code2) (lower-case-code-p code2))))))

(defgeneric ascii-char-less (char1 char2))
(defmethod ascii-char-less
    ((char1 character) (char2 character))
  (let ((code1 (char-code char1))
        (code2 (char-code char2)))
    (when (lower-case-code-p code1)
      (setf code1 (logxor code1 #o40)))
    (when (lower-case-code-p code2)
      (setf code2 (logxor code2 #o40)))
    (< code1 code2)))

(defgeneric ascii-char-greater (char1 char2))
(defmethod ascii-char-greater
    ((char1 character) (char2 character))
  (ascii-char-less char2 char1))


;/ Case-insensitive string comparisons

(defgeneric ascii-string-equal (string1 string2 &key start1 end1 start2 end2))
(defmethod ascii-string-equal
    ((string1 string) (string2 string)
     &key (start1 0) (end1 (length string1))
          (start2 0) (end2 (length string2)))
  (range-check string1 (length string1) start1 end1)
  (range-check string2 (length string2) start2 end2)
  (and (= (- end1 start1) (- end2 start2))
       (loop for i from start1 below end1
             for j from start2 below end2
             always (ascii-char-equal (char string1 i) (char string2 j)))))

(defgeneric string-compare (string1 start1 string2 start2 count))
(defgeneric ascii-string-less (string1 string2 &key start1 end1 start2 end2))
(defmethod ascii-string-less
    ((string1 string) (string2 string)
     &key (start1 0) (end1 (length string1))
          (start2 0) (end2 (length string2)))
  (range-check string1 (length string1) start1 end1)
  (range-check string2 (length string2) start2 end2)
  (let* ((length1 (- end1 start1))
         (length2 (- end2 start2))
         (result (string-compare string1 start1
                                 string2 start2 (min length1 length2))))
    (if (zerop result)
        (< length1 length2)
        (< result 0))))

(defgeneric ascii-string-greater (string1 string2 &key start1 end1 start2 end2))
(defmethod ascii-string-greater
    ((string1 string) (string2 string)
     &key (start1 0) (end1 (length string1))
          (start2 0) (end2 (length string2)))
  (range-check string1 (length string1) start1 end1)
  (range-check string2 (length string2) start2 end2)
  (let* ((length1 (- end1 start1))
         (length2 (- end2 start2))
         (result (string-compare string1 start1
                                 string2 start2 (min length1 length2))))
    (if (zerop result)
        (> length1 length2)
        (> result 0))))

(defmethod string-compare
    ((string1 string) (start1 integer)
     (string2 string) (start2 integer) (count integer))
  (range-check string1 (length string1) start1 start1)
  (range-check string2 (length string2) start2 start2)
  (check-type count (integer 0 *))
  (let ((subrange1 (- (length string1) start1))
        (subrange2 (- (length string2) start2)))
    (loop for i1 from start1
          for i2 from start2
          repeat (min count subrange1 subrange2)
          do (let ((char1 (char string1 i1))
                   (char2 (char string2 i2)))
               (unless (ascii-char-equal char1 char2)
                 (return (if (ascii-char-less char1 char2)
                             (- start1 i1 1)
                             (- (1+ i1) start1)))))
          finally
             (return
               (cond ((<= count (min subrange1 subrange2)) 0)
                     ;; When both ranges run out Dylan uses the absolute index.
                     ((> count (max subrange1 subrange2))
                      (cond ((= subrange1 subrange2) 0)
                            ((< subrange1 subrange2) (- -1 i1))
                            (t (1+ i1))))
                     ((> count subrange1) (- start1 i1 1))
                     (t (1+ (- i1 start1))))))))


;/ Predicates

(defgeneric ascii-alpha-char-p (char))
(defmethod ascii-alpha-char-p ((char character))
  (let ((code (char-code char)))
    (or (upper-case-code-p code) (lower-case-code-p code))))

(defgeneric ascii-digit-char-p (char &key radix))
(defmethod ascii-digit-char-p ((char character) &key (radix 10))
  (let ((code (char-code char)))
    (or (<= (char-code #\0) code (char-code #\9))
        (and (< 10 radix 36)
             (or (<= 0 (- code (char-code #\A)) (- radix 11))
                 (<= 0 (- code (char-code #\a)) (- radix 11)))))))

(defgeneric ascii-alphanumeric-char-p (char))
(defmethod ascii-alphanumeric-char-p ((char character))
  (or (ascii-alpha-char-p char) (ascii-digit-char-p char)))


(defgeneric ascii-upper-case-p (char))
(defmethod ascii-upper-case-p ((char character))
  (upper-case-code-p (char-code char)))

(defgeneric ascii-lower-case-p (char))
(defmethod ascii-lower-case-p ((char character))
  (lower-case-code-p (char-code char)))


; Returns #t iff the character is a "graphic" (printing) character
(defgeneric ascii-graphic-char-p (char))
(defmethod ascii-graphic-char-p ((char character))
  (<= (char-code #\Space) (char-code char) (char-code #\~)))

; Returns #t iff the character is a "graphic" (printing) character
; or is one of the other "standard" characters
(defgeneric ascii-standard-char-p (char))
(defmethod ascii-standard-char-p ((char character))
  (or (ascii-graphic-char-p char)
      (char= char #\Newline) (char= char #\Return) (char= char #\Tab)
      (char= char #\Backspace) (char= char #\Page)))

(defgeneric whitespace-char-p (char))
(defmethod whitespace-char-p ((char character))
  (or (char= char #\Space) (char= char #\Tab)))


;/ Other string utilities

(defgeneric string-capitalize! (string &key start end))
(defun ascii-string-capitalize
    (string &key (start 0) (end (length string)))
  (string-capitalize! (copy-seq string) :start start :end end))

(defmethod string-capitalize!
    ((string string) &key (start 0) (end (length string)))
  (range-check string (length string) start end)
  (let ((state nil))
    (loop for i from start below end
          for char = (char string i)
          do (cond ((not state)                ; between words
                    (when (ascii-alpha-char-p char)
                      (setf (char string i) (char-upcase char)))
                    (setf state (ascii-alphanumeric-char-p char)))
                   ((ascii-alpha-char-p char)
                    (setf (char string i) (char-downcase char)))
                   ((not (ascii-digit-char-p char))
                    (setf state nil)))))
  string)


;/ Cool string hacks

(defgeneric string-search-set (string char-set &key start end from-end test))

; Pluralize the given string
(defgeneric string-pluralize (string &key count))
(defmethod string-pluralize ((string string) &key count)
  (let* ((length (length string))
         (pos (1+ (or (string-search-set string '(#\Space #\Tab) :from-end t) -1))))
    (if (or (zerop length) (eql count 1))
        string
        (let ((last-char (char string (1- length)))
              (penult-char (if (> length 1) (char string (- length 2)) #\*)))
          (flet ((find-char (chars char)
                   (find char chars :test #'ascii-char-equal))
                 (ends-in (suffix)
                   (and (>= length (length suffix))
                        (ascii-string-equal string suffix :start1 (- length (length suffix)))))
                 (append-suffix (suffix &optional (flush 0))
                   (concatenate 'string (if (zerop flush) string
                                            (subseq string 0 (- length flush)))
                                suffix)))
            (cond ((and (ascii-char-equal last-char #\y)
                        (not (find-char "aeiou" penult-char)))
                   (append-suffix "ies" 1))
                  ((or (ascii-string-equal string "ox" :start1 pos)
                       (ascii-string-equal string "vax" :start1 pos))
                   (append-suffix "en"))
                  ((ends-in "index")
                   (append-suffix "ices" 2))
                  ((or (and (ascii-char-equal last-char #\h) (find-char "cs" penult-char))
                       (find-char "szx" last-char))
                   (append-suffix "es"))
                  ((and (ends-in "man")
                        (not (ascii-string-equal string "human" :start1 pos)))
                   (append-suffix "en" 2))
                  ((ends-in "ife")
                   (append-suffix "ves" 2))
                  ((ends-in "child")
                   (append-suffix "ren"))
                  (t (append-suffix "s"))))))))

(defgeneric pronounce-string (string))

; Returns an article to be used with the specified string
; We admittedly heuristicate...
(defgeneric string-a-or-an (string))
(defmethod string-a-or-an ((string string))
  (let ((length (length string)))
    (when (zerop length)
      (return-from string-a-or-an ""))
    (let ((char (char string 0)))
      (when (ascii-digit-char-p char)        ; pronounce leading digits number
        (let ((spoken (pronounce-string string)))
          ;; The upstream identity method would recurse forever.
          (when (equal spoken string)
            (error "No pronunciation for leading digits in ~S." string))
          (return-from string-a-or-an (string-a-or-an spoken))))
      (flet ((find-char (chars char)
               (find char chars :test #'ascii-char-equal)))
        (cond ((or (ascii-string-equal string "one")
                   (and (>= length 4) (ascii-string-equal string "one " :end1 4)))
               "a ")
              ((or (= length 1)
                   ; "an x", but "a xylophone"
                   ; "an fff", but "a frog"
                   (not (string-search-set string "aeiou"))
                   ; "an xl400", but "a xylophone"
                   (string-search-set string "0123456789"))
               (if (find-char "aefhilmnorsx" char) "an " "a "))
              ((or (find-char "aio" char)
                   ; "an egg", but "a eunich"
                   (and (ascii-char-equal char #\e)
                        (not (ascii-string-equal string "eu" :end1 2)))
                   ; "an umbrella", but "a unicorn"
                   ; "a uniform", but "an uninformed ..."
                   ; And of course, "a unix"
                   (and (ascii-char-equal char #\u)
                        (not (and (>= length 3)
                                  (ascii-string-equal string "uni" :end1 3)
                                  (or (< length 5)
                                      ; Treat "y" as a vowel here, e.g., "unicycle"
                                      (not (find-char "bcdfghjklmnpqrstvwxz" (char string 4))))))))
               "an ")
              (t "a "))))))

;--- Implement this sometime!
(defmethod pronounce-string ((string string))
  string)

; Find any of the given characters within a string
(defmethod string-search-set
    ((string string) (char-set sequence)
     &key (start 0) (end (length string)) (from-end nil) (test #'ascii-char-equal))
  (range-check string (length string) start end)
  (position-if (lambda (char)
                 (some (lambda (candidate) (funcall test char candidate)) char-set))
               string :start start :end end :from-end from-end))
