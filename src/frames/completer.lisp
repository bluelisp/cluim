;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(complete-from-sequence complete-from-generator chunkwise-complete-string
          chunkwise-string-compare))

;/ Chunkwise completer

; Complete STRING chunk-wise against the completion possibilities in the
; COMPLETIONS, using DELIMITERS to break the strings into chunks.  ACTION
; should be #"complete", #"complete-limited", #"complete-maximal", or
; #"completions" (see below).  LABEL-KEY and VALUE-KEY are used to extract
; the completion string and object from the entries in COMPLETIONS, and
; PREDICATE (if supplied) is applied to filter out unwanted objects.
; Returns five values, the completed string, whether or not the completion
; successfully matched, the object associated with the completion, the
; number of things that matches, and (if ACTION is #"completions") a sequence
; of possible completions.
;
; When ACTION is #"complete", this completes the input as much as possible,
; except that if the user's input exactly matches one of the possibilities,
; the shorter possibility is returned as the result, even if it is a left
; substring of another possibility.
; When ACTION is #"complete-limited", this completes the input up to the next
; partial delimiter.
; When ACTION is #"complete-maximal", this completes the input as much as possible.
; When ACTION is #"completions" or #"apropos-completions", this returns a sequence
; of the possible completions.
;
; For example,
;   complete-from-sequence("s w mc",
;                          #["one fish two fish", "red fish blue fish",
;                            "single white male", "scott wesley mckay",
;                            "on beyond zebra"], #[' ', '-'],
;                          label-key: identity, value-key: identity)
(defconstant +completion-not-found+ '+completion-not-found+)

(defun complete-from-sequence
    (string possibilities delimiters
     &key (action :complete) predicate (label-key #'first) (value-key #'second))
  (block complete
    (when (and (not (member action '(:completions :apropos-completions)))
               (zerop (length string)))
      (return-from complete (values nil nil nil 0 #())))
    (let ((best-completion nil) (best-length nil)
          (best-object +completion-not-found+) (n-matches 0) (completions nil))
      (flet ((complete-1 (possibility)
               (let ((completion (funcall label-key possibility))
                     (object (funcall value-key possibility)))
                 (when (or (not predicate) (funcall predicate object))
                   ; If we are doing simple completion and the user-supplied string is
                   ; exactly equal to this completion, then claim success (even if there
                   ; are other completions that have this one as a left substring!).
                   (when (and (eq action :complete) (string-equal string completion))
                     (return-from complete (values completion t object 1 #())))
                   (multiple-value-bind (bc bl bo nm p)
                       (chunkwise-complete-string
                        string completion object action delimiters
                        best-completion best-length best-object n-matches completions)
                     (setf best-completion bc best-length bl best-object bo
                           n-matches nm completions p))))))
        ;--- If the completions were guaranteed to be sorted, this could be a bit faster
        (map nil #'complete-1 possibilities))
      (values (if best-completion (subseq best-completion 0 best-length) string)
              (not (eq best-object +completion-not-found+))
              (and (not (eq best-object +completion-not-found+)) best-object)
              n-matches (coerce completions 'vector)))))

; Just like 'complete-from-sequence', except that the possibilities are
; gotten by funcalling a generator rather than from a completion alist.
; GENERATOR is a function of two arguments: the string to be completed and
; a continuation coroutine to call to do the completion.  It should call the
; continuation with two arguments, the completion string and an object.
; For example,
;   complete-from-generator
;     ("th", method (string, completer)
;                for (b in #["one", "two", "three", "four"])
;                  completer(b, b)
;                end
;              end method, #[' ', '-'])
(defun complete-from-generator
    (string generator delimiters &key (action :complete) predicate)
  (block complete
    (when (and (not (member action '(:completions :apropos-completions)))
               (zerop (length string)))
      (return-from complete (values nil nil nil 0 #())))
    (let ((best-completion nil) (best-length nil)
          (best-object +completion-not-found+) (n-matches 0) (completions nil))
      (flet ((complete-1 (completion object)
               (when (or (not predicate) (funcall predicate object))
                 (when (and (eq action :complete) (string-equal string completion))
                   (return-from complete (values completion t object 1 #())))
                 (multiple-value-bind (bc bl bo nm c)
                     (chunkwise-complete-string
                      string completion object action delimiters
                      best-completion best-length best-object n-matches completions)
                   (setf best-completion bc best-length bl best-object bo
                         n-matches nm completions c)))))
        (funcall generator string #'complete-1))
      (values (if best-completion (subseq best-completion 0 best-length) string)
              (not (eq best-object +completion-not-found+))
              (and (not (eq best-object +completion-not-found+)) best-object)
              n-matches (coerce completions 'vector)))))

; The common subroutine used to do chunkwise completion
(defun chunkwise-complete-string
    (string completion object action delimiters best-completion best-length best-object
     n-matches completions)
  (let* ((length (length string))
        (matches (if (eq action :apropos-completions)
                     (if (search string completion :test #'char-equal) length 0)
                     (chunkwise-string-compare string completion delimiters))))
    (when (= matches length)
      (incf n-matches)
      (case action
        ((:completions :apropos-completions)
         (setf completions (append completions (list (list completion object)))))
        ((:complete :complete-maximal) nil)
        (:complete-limited
         ; Match up only as many chunks as the user has typed
         (flet ((count-delimiters (string)
                  (count-if (lambda (char) (find char delimiters)) string))
                (find-delimiter (string start)
                  (position-if (lambda (char) (find char delimiters)) string :start start)))
           (let* ((nchunks (1+ (count-delimiters string)))
                  (start 0) (cutoff nil))
             (dotimes (index nchunks)
               (let ((new (find-delimiter completion start)))
                 (unless new (return))
                 (setf cutoff new start (1+ new))))
             (when cutoff
               (setf completion (subseq completion 0 (1+ cutoff)))
               ; Increment this once more to make the calling function think
               ; that the completion is ambiguous
               (incf n-matches))))))
      (if best-completion
          (let ((new-length (chunkwise-string-compare best-completion completion delimiters
                                                      :merge-p t :end1 best-length)))
            (if (or (not best-length) (> new-length best-length))
                (setf best-length new-length best-object object)
                (setf best-length new-length best-object +completion-not-found+)))
          (setf best-completion (copy-seq completion)
                best-length (length best-completion) best-object object)))
    (values best-completion best-length best-object n-matches completions)))

; Compare STRING1 against STRING2 in "chunks", using DELIMITERS to break
; the strings into chunks.  Returns two values, the index of the first place
; where the strings mismatch and the index of the last character that was
; unambiguous.  When MERGE? is #t, STRING1 gets side-effected.
(defun chunkwise-string-compare
    (string1 string2 delimiters &key merge-p end1 end2)
  (let ((len1 (or end1 (length string1))) (len2 (or end2 (length string2)))
        (matched 0) (ambiguous nil) (i1 0) (i2 0))
    (block break
      (loop
        (when (or (>= i1 len1) (>= i2 len2)) (return-from break))
        (let ((char1 (char string1 i1)) (char2 (char string2 i2)))
          (if (or (eql char1 char2) (char-equal char1 char2))
              (progn
                (when merge-p (setf (char string1 matched) char1))
                (incf matched) (incf i1) (incf i2))
              (progn
                (unless ambiguous (setf ambiguous matched))
                (cond ((find char1 delimiters)
                       (when (or (and (not merge-p) (> i1 matched))
                                 (find char2 delimiters))
                         (return-from break)))
                      ((find char2 delimiters)
                       (when (and (not merge-p) (> i2 matched))
                         (return-from break)))
                      ((not merge-p) (return-from break)))
                (loop while (and (< i1 len1) (not (find (char string1 i1) delimiters)))
                      do (incf i1))
                (loop while (and (< i2 len2) (not (find (char string2 i2) delimiters)))
                      do (incf i2)))))))
    (values matched (or ambiguous matched))))
