;;; Module:       web-browser
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM web browser
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ HTML parsing

(defclass <html-page> (<web-page>) ((dylan-slot
  slot page-tokens = nil , :init-keyword :tokens)))

(defclass <html-token> (<object>) ())

(defclass <html-tag> (<html-token>) ((dylan-slot
  slot token-name = nil , :init-keyword :name) (dylan-slot
  slot token-options = nil , :init-keyword :options)))

(defclass <html-text> (<html-token>) ((dylan-slot
  slot html-text = nil , :init-keyword :text)))

(defmethod blank-string? ((string <string>) &key start :end _end)
  (block return
    (loop for position from start | 0 below _end | size (string) do
      (unless (equal (aref string position) #\Space)
        (return nil))
      finally t)))

(defmethod make-text-token ((string <string>) &key start :end _end)
  (unless (blank-string? string :start start :end _end)
    (make <html-text>
         :text (copy-sequence string
                             :start (or start 0)
                             :end (or _end (size string))))))

(defmethod make-tag ((string <string>) &key start :end _end)
  (let ((string (copy-sequence string :start (or start 0) :end (or _end (size string))))))
  (let ((options-pos (find-key string (curry = #\Space)))))
  (cond (options-pos
    (make <html-tag>
         :name (as-lowercase! (copy-sequence string :end options-pos))
         :options (copy-sequence string :start (+ options-pos 1))))
  (t
    (make <html-tag> :name (as-lowercase string)))))

(defmethod tokenize-line ((line <string>) &key tokens)
  (let ((tokens (or tokens (make <stretchy-vector>)))))
  (let ((in-string? nil)))
  (let ((start 0)))
  (let ((pos 0)))
  (let ((class <html-text>)))
  (loop for char in line do
    (dylan-select char
      #\" =>
        (setf in-string? (not in-string?))
        (setf pos (+ pos 1))
      #\< =>
        (cond ((equal class <html-text>)
          (cond ((> pos start)
            (let ((token (make-text-token line :start start :end pos))))
            (cond (token
              (setf tokens (add! tokens token))))))
          (setf start pos)
          (setf class <html-tag>)))
        (setf pos (+ pos 1))
      #\> =>
        (cond ((equal class <html-tag>)
          (setf tokens (add! tokens
                         (make-tag line :start (+ start 1) :end pos)))
          (setf start (+ pos 1))
          (setf class <html-text>)))
        (setf pos (+ pos 1))
      otherwise =>
        (setf pos (+ pos 1))))
  (values tokens (cond ((> pos 0) (copy-sequence line :start start)))))

(defmethod find-web-page-title ((tokens <sequence>))
  (let ((title-position (find-key tokens
                                (lambda (token)
                                  (and (instance? token <html-tag>)
                                    (equal (token-name token) "title")))))))
  (cond ((and title-position (< title-position (- (size tokens) 1)))
    (let ((title-token (aref tokens (+ title-position 1)))))
    (cond ((instance? title-token <html-text>)
      (html-text title-token))))))

;---*** This is terrible... rewrite it to work with multiple options
;---*** at some point.

(defmethod html-tag-link ((tag <html-tag>))
  (cond ((equal (token-name tag) "a")
    (html-link-from-options (token-options tag)))))

(defmethod html-link-from-options ((options <string>))
  (copy-sequence options :start 6 :end (- (size options) 1)))

(defmethod find-html-links ((tokens <html-page>))
  (let ((tokens (page-tokens tokens))))
  (let ((link-tokens (choose (lambda (token)
                             (and (instance? token <html-tag>)
                               (equal (token-name token) "a")))
                           tokens))))
  (map-as <vector> html-tag-link link-tokens))


;/ stream reading

(defmethod tokenize-web-page ((stream <stream>)) (declare (dylan-results tokens))
  (let ((tokens (make <stretchy-vector>))))
  (let ((remainder nil)))
  (block return
    (loop until (stream-at-end? stream) do
      (let ((line (read-line stream :on-end-of-stream nil))))
      (cond (line
        (cond (remainder
          (setf line (concatenate remainder " " line))))
        (multiple-value-bind (new-tokens new-remainder) (tokenize-line line :tokens tokens))
        (setf tokens new-tokens)
        (setf remainder new-remainder))
      (t
        (return)))))
  tokens)

(defmethod tokenize-web-page ((file <string>)) (declare (dylan-results tokens))
  (cond ((equal (subsequence-position file "http://") 0)
    (let ((stream (make <http-stream> :location file))))
    (block
      (tokenize-web-page stream)
    (dylan-cleanup
      (close stream))))
  (t
    (with-open-file (equal stream file) :direction :|input|
      (tokenize-web-page stream)))))

(defmethod read-web-page ((page <html-page>)) (declare (dylan-results (page <html-page)))
  (let ((tokens (tokenize-web-page (page-location page)))))
  (setf (page-tokens page) tokens)
  (setf (page-title page) (find-web-page-title tokens))
  page)

(defmethod read-web-page ((file <string>)) (declare (dylan-results (page <web-page)))
  (block
    (let ((page (make <html-page> :location file))))
    (read-web-page page)
    page))

(defparameter *default-html-text-width* 60)

(defmethod print-html-as-type
    ((page <html-page>) (stream <stream>) (type (eql :|text|))
     &key (text-width *default-html-text-width*))
  (let ((separator (make <string> :size (- text-width 4) :fill #\-))))
  (let ((in-header? nil)))
  (loop for token in page-tokens (page) do
    (dylan-select token by instance?
      <html-tag> =>
        (dylan-select token-name (token) by =
          "p" , "/h1" , "/h2" , "ul" , "/ul" , "br" , "tr" =>
            (format stream "
")
          "li" =>
            (format stream "
 - ")
          "hr" =>
            (format stream "

  %s

" separator)
          "img" =>
            (format stream "[Image] ")
          "head" =>
            (setf in-header? t)
          "/head" , "body" =>
            (setf in-header? nil)
          "/td" =>
            (format stream " ")
          "/p" , "a" , "/a" , "/body" , "html" , "/html" ,
          "head" , "/head" , "/title" , "!--" , "!doctype" ,
          "font" , "/font" , "table" , "/table" , "td" , "/tr" =>
          "h1" =>
            (format stream "
     ")
          "h2" =>
            (format stream "
  ")
          otherwise =>
            (unless in-header?
              (format stream "<%s> " (token-name token))))
      <html-text> =>
        (unless in-header?
          (format stream "%s " (html-text token))))))

(defmethod print-html-as-type
    ((page <html-page>) (stream <stream>) (type (eql :|html|))
     &key (text-width *default-html-text-width*))
  (loop for token in page-tokens (page) do
    (dylan-select token by instance?
      <html-tag> =>
        (let ((name (token-name token))))
        (dylan-select name by =
          "head" , "body" , "h1" , "hr" , "ul" , "/ul" , "/body" , "/html" =>
            (format stream "
")
          "li" =>
            (format stream "
  ")
          otherwise =>)
        (format stream "<%s" name)
        (let ((options (token-options token))))
        (cond (options
          (format stream " %s" options)))
        (format stream "> " name)
        (dylan-select name by =
          "html" , "head" , "/head" , "body" , "/body" , "/h1" , "/title" ,
          "br" , "/ul" =>
            (format stream "
")
          "hr" =>
            (format stream "

")
          otherwise =>)
      <html-text> =>
        (format stream "%s " (html-text token)))))

(defmethod print-html
    ((page <html-page>) (stream <stream>)
     &key (text-width *default-html-text-width*) (type :|text|))
  (print-html-as-type page stream type))

(defmethod print-html-as-string
    ((page <html-page>)
     &key (text-width *default-html-text-width*)
          (type :|text|))
  (let ((stream (make <string-stream> :direction :|output|))))
  (print-html page stream :text-width text-width :type type)
  (as <string> (stream-contents stream)))
