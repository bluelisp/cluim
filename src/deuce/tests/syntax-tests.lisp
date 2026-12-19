;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

(defun syntax-suite ()
  (let* ((mode (find-mode :fundamental))
         (table (word-syntax-table mode))
         (copy (copy-syntax-table table)))
    (assert (= +word-alphabetic+ (character-syntax #\A copy)))
    (assert (= +word-delimiter+ (character-syntax #\, copy)))
    (setf (character-syntax #\, copy) +word-alphabetic+)
    (assert (= +word-delimiter+ (character-syntax #\, table)))
    (let* ((custom-mode (make-instance 'fundamental-mode :word-syntax copy))
           (buffer (make-buffer :text "a,b c" :major-mode custom-mode))
           (point (at buffer 0 0)))
      (assert (eq copy (word-syntax-table buffer)))
      (assert (= +word-alphabetic+ (word-syntax #\, buffer)))
      (move-over-words point 1)
      (assert (= 3 (bp-index point))))))

(defun test-dylan-syntax ()
  (let* ((source (format nil "~{~A~^~%~}"
                         '("define open function sample ()"
                           "if (foo(\"else ) // end\"))"
                           "/* comment"
                           "/* nested */ end if */"
                           "foo(#[1, 2]);"
                           "else"
                           "bar(); // end function"
                           "end if;"
                           "end function;"
                           "define constant example = 42;")))
         (buffer (make-buffer :major-mode :dylan :text source))
         (editor (make-editor)))
    (add-buffer editor buffer)
    (assert (equal '("sample" "example") (mapcar #'source-definition-name (editor-definitions editor))))
    (let ((start (at buffer 0 0)))
      (move-over-expressions start 1)
      (assert (bp= start (at buffer 8 (length "end function"))))
      (move-over-expressions start -1)
      (assert (bp= start (at buffer 0 0))))
    (dolist (entry '((1 2) (4 4) (5 2) (6 4) (7 2) (8 0) (9 0)))
      (destructuring-bind (row indentation) entry
        (indent-line! (at buffer row 0))
        (assert (= indentation (position-if-not (lambda (char) (char= char #\Space))
                                                 (line-contents (buffer-line buffer row)))))))
    (let ((start (buffer-search (interval-start-bp buffer) "sample")))
      (replace-interval! (make-interval start (at buffer 0 (+ (bp-index start) 6))) "renamed"))
    (insert! (interval-start-bp buffer) (format nil "// header~%"))
    (let* ((definition (first (editor-definitions editor)))
           (range (definition-interval definition)))
      (assert (string= "renamed" (source-definition-name definition)))
      (assert (bp= (at buffer 1 0) (interval-start-bp range)))
      (assert (search "end function" (interval-text range))))))

(defun test-xml-syntax ()
  (let* ((source (format nil "~{~A~^~%~}"
                         '("<root data=\">\">"
                           "<!-- comment"
                           "</root> -->"
                           "<item attr=\"<>\"/>"
                           "<nested>"
                           "<![CDATA[<fake>]]>"
                           "</nested>"
                           "</root>")))
         (buffer (make-buffer :major-mode :xml :text source))
         (point (at buffer 0 0)))
    (assert (= (cluim.deuce::character-syntax #\< (atom-syntax-table buffer)) (atom-syntax #\< buffer)))
    (assert (= cluim.deuce::+list-open+ (list-syntax #\< buffer)))
    (move-over-expressions point 1)
    (assert (bp= point (interval-end-bp buffer)))
    (move-over-expressions point -1)
    (assert (bp= point (at buffer 0 0)))
    (move-up-or-down-expressions point 1)
    (assert (end-of-line-p point))
    (move-up-or-down-expressions point -1)
    (assert (bp= point (at buffer 0 0)))
    (dolist (entry '((1 2) (3 2) (4 2) (5 4) (6 2) (7 0)))
      (destructuring-bind (row indentation) entry
        (indent-line! (at buffer row 0))
        (assert (= indentation (position #\< (line-contents (buffer-line buffer row)))))))))

(defun test-list-syntax-motion ()
  (let* ((buffer (make-buffer :text "(one [two]) tail (open"))
         (point (at buffer 0 0)))
    (move-over-lists point 1)
    (assert (bp= point (at buffer 0 11)))
    (move-over-lists point -1)
    (assert (bp= point (at buffer 0 0)))
    (move-up-or-down-lists point 2)
    (assert (bp= point (at buffer 0 6)))
    (move-up-or-down-lists point -2)
    (assert (bp= point (at buffer 0 0)))
    (assert (null (move-over-lists point 3 :fixup nil)))
    (assert (bp= point (at buffer 0 0)))
    (assert (bp= (move-over-lists point 3) (interval-end-bp buffer)))))

(defun test-source-edits ()
  (let ((buffer (make-buffer :major-mode :xml :text "<root><child>")))
    (insert-closing-construct! (buffer-major-mode buffer) (interval-end-bp buffer))
    (insert-closing-construct! (buffer-major-mode buffer) (interval-end-bp buffer))
    (check-buffer buffer "<root><child></child></root>")
    (comment-region! buffer)
    (check-buffer buffer "<!-- <root><child></child></root> -->")
    (comment-region! buffer :comment nil)
    (check-buffer buffer "<root><child></child></root>"))
  (let ((buffer (make-buffer :major-mode :dylan :text (format nil "function();~%next();"))))
    (comment-region! buffer)
    (check-buffer buffer (format nil "// function();~%// next();"))
    (comment-region! buffer :comment nil)
    (check-buffer buffer (format nil "function();~%next();"))
    (undo! buffer)
    (check-buffer buffer (format nil "// function();~%// next();"))))


(defclass observed-minor-mode (minor-mode) ())

(defvar *minor-command-observed* nil)

(defmethod execute-mode-command ((mode observed-minor-mode) (buffer buffer) command &rest arguments)
  (declare (ignore command arguments))
  (let ((*minor-command-observed* t))
    (call-next-method)))

(defun test-minor-modes ()
  (let* ((mode (find-mode 'observed-minor-mode))
         (major (make-instance 'fundamental-mode :minor-modes (list mode)))
         (buffer (make-buffer :major-mode major)))
    (assert (equal (buffer-minor-modes buffer) (list mode)))
    (assert (eq mode (find-mode 'observed-minor-mode)))
    (assert (execute-mode-command major buffer (lambda () *minor-command-observed*)))
    (exit-mode buffer mode)
    (assert (null (buffer-minor-modes buffer)))
    (assert (not (execute-mode-command major buffer (lambda () *minor-command-observed*))))
    (enter-mode buffer mode)
    (setf (buffer-major-mode buffer) :text)
    (assert (null (buffer-minor-modes buffer)))
    (expect-error (setf (buffer-major-mode buffer) mode))
    (assert (typep (buffer-major-mode buffer) 'text-mode))))


(defun test-line-commands ()
  (let* ((buffer (make-buffer :major-mode :xml :text (format nil "<root>~%<child/>~%</root>")))
         (sample (make-buffer :text (format nil "zebra~%Apple~%banana~%"))))
    (indent-region! buffer)
    (check-buffer buffer (format nil "<root>~%  <child/>~%</root>"))
    (assert (= 1 (undo-history-state buffer)))
    (indent-rigidly! buffer 2)
    (check-buffer buffer (format nil "  <root>~%    <child/>~%  </root>"))
    (indent-rigidly! buffer -2)
    (check-buffer buffer (format nil "<root>~%  <child/>~%</root>"))
    (assert (equal '("zebra" "Apple" "banana") (matching-lines sample "A")))
    (assert (equal '("zebra" "Apple" "") (matching-lines sample "na" :invert t :test #'char=)))
    (sort-interval-lines! sample)
    (check-buffer sample (format nil "Apple~%banana~%zebra~%"))
    (undo! sample)
    (check-buffer sample (format nil "zebra~%Apple~%banana~%"))))
