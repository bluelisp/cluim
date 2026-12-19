;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

; -=- Intervals -=-

(defun interval-creation-test ()
  ; Check that the "in-order?" keyword is obeyed.
  (let* ((buffer (make-buffer :text "A line of text"))
         (start (interval-start-bp buffer)) (end (interval-end-bp buffer)))
    (dolist (interval (list (make-interval start end) (make-interval end start)))
      (assert (bp< (interval-start-bp interval) (interval-end-bp interval))))
    (let ((reversed (make-interval end start :in-order t)))
      (assert (bp< (interval-end-bp reversed) (interval-start-bp reversed)))
      (expect-error (interval-text reversed)))
    (expect-error (make-interval start (interval-end-bp (make-empty-buffer))))))

(defun interval-characters-test ()
  (let* ((buffer (make-buffer :text (format nil "Line 1~%Line 2~%Line 3~%Line 4")))
         (whole buffer) (part (make-interval (at buffer 0 2) (at buffer 3 4)))
         (empty (make-interval (at buffer 0 0) (at buffer 0 0)))
         (line (make-interval (at buffer 0 0) (at buffer 0 6)))
         (eol (make-interval (at buffer 0 6) (at buffer 1 0))))
    ; -=- do-lines -=-
    (flet ((collect-lines (interval &key from-end skip-test)
             (with-output-to-string (stream)
               (do-lines (lambda (line start end last)
                           (when last (write-char #\* stream))
                           (write-string (line-contents line) stream :start start :end end))
                         interval :from-end from-end :skip-test skip-test))))
      (assert (string= "*" (collect-lines empty)))
      (assert (string= "*Line 1" (collect-lines line)))
      ;; The zero-length slice of the last line still receives its callback.
      (assert (string= "*" (collect-lines eol)))
      (assert (string= "Line 1Line 2Line 3*Line 4" (collect-lines whole)))
      (assert (string= "ne 1Line 2Line 3*Line" (collect-lines part)))
      (assert (string= "Line 4Line 3Line 2*Line 1" (collect-lines whole :from-end t)))
      (assert (string= "LineLine 3Line 2*ne 1" (collect-lines part :from-end t)))
      ; ... skip second line
      (let ((skip (lambda (line) (= 1 (line-number line)))))
        (assert (string= "ne 1Line 3*Line" (collect-lines part :skip-test skip)))
        (assert (string= "LineLine 3*ne 1" (collect-lines part :skip-test skip :from-end t))))
      ; ... skip first line
      (let ((skip (lambda (line) (zerop (line-number line)))))
        (assert (string= "" (collect-lines empty :skip-test skip)))
        (assert (string= "" (collect-lines line :skip-test skip)))
        (assert (string= "*" (collect-lines eol :skip-test skip)))
        (assert (string= "Line 2Line 3*Line" (collect-lines part :skip-test skip)))
        (assert (string= "LineLine 3Line 2" (collect-lines part :skip-test skip :from-end t))))
      ; ... skip all lines
      (assert (string= "" (collect-lines part :skip-test (constantly t))))
      (assert (string= "" (collect-lines part :skip-test (constantly t) :from-end t))))
    (assert (equal '(1 1 2 4 4) (mapcar #'count-lines (list empty line eol part whole))))

    ; -=- do-characters -=-
    (dolist (interval (list empty line eol part whole))
      (let ((text (interval-text interval)))
        (dolist (from-end '(nil t))
          (let ((visited (with-output-to-string (stream)
                           (do-characters (lambda (char line index)
                                            (assert (<= 0 index (line-length line)))
                                            (write-char char stream))
                                          interval :from-end from-end))))
            (assert (string= (if from-end (reverse text) text) visited))))
        (assert (= (length text) (count-characters interval)))))
    ; ... default skip test
    (flet ((even-characters (interval from-end)
             (with-output-to-string (stream)
               (let ((count 0))
                 (do-characters (lambda (character line index)
                                  (declare (ignore line index))
                                  (when (evenp count) (write-char character stream))
                                  (incf count))
                                interval :from-end from-end)))))
      (assert (string= "" (even-characters empty nil)))
      (assert (string= "Ln " (even-characters line nil)))
      (assert (string= (string #\Newline) (even-characters eol nil)))
      (assert (string= (format nil "Ln ~%ie2Ln ~%ie4") (even-characters whole nil)))
      (assert (string= (format nil "n ~%ie2Ln ~%ie") (even-characters part nil)))
      (assert (string= (format nil "4ei~% nL2ei~% nL") (even-characters whole t)))
      (assert (string= (format nil "ei~% nL2ei~% n") (even-characters part t))))
    (assert (equal (list "" "Line 1" (string #\Newline)
                        (format nil "ne 1~%Line 2~%Line 3~%Line")
                        (format nil "Line 1~%Line 2~%Line 3~%Line 4"))
                   (mapcar #'interval-text (list empty line eol part whole))))))

(defun interval-contents-test ()
  (let* ((buffer (make-buffer :sections (section-fixture)))
         (intervals (fixture-intervals buffer))
         (copy (copy-interval (sixth intervals))))
    ; -=- copy-interval -=-
    ; Only need to test this on one representative complex interval,
    ; because that guarantees it's right for smaller intervals, since
    ; we've already tested copy-line and do-lines.
    (check-buffer copy (interval-text (sixth intervals)))
    (assert (not (eq (bp-line (interval-start-bp copy))
                     (bp-line (interval-start-bp (sixth intervals))))))

    ; -=- bp-within-interval? -=-
    (loop for interval in intervals
          for inside in '((0 0) (0 6) (0 4) (1 0) (2 2) (3 0) (4 6))
          for outside in '((0 1) (0 1) (1 0) (2 6) (3 0) (4 6) nil)
          do (assert (bp-within-interval-p (apply #'at buffer inside) interval))
             (assert (not (bp-within-interval-p (interval-start-bp copy) interval)))
             (when outside (assert (not (bp-within-interval-p (apply #'at buffer outside) interval)))))
    (assert (bp-within-interval-p (at buffer 1 0) (second intervals)))

    ; A read-only line anywhere in an interval makes the interval read-only.
    (dolist (interval intervals) (assert (not (interval-read-only-p interval))))
    (setf (cluim.deuce::line-read-only-p (buffer-line buffer 0)) t)
    (assert (equal '(t t t t t nil t) (mapcar #'interval-read-only-p intervals)))
    (setf (cluim.deuce::line-read-only-p (buffer-line buffer 0)) nil
          (cluim.deuce::line-read-only-p (buffer-line buffer 2)) t)
    (assert (equal '(nil nil nil t t t t) (mapcar #'interval-read-only-p intervals)))))
