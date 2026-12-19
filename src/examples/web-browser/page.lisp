;;; Module:       web-browser
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM web browser
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ <web-page>

(defclass <web-page> (<object>) ((dylan-slot
  slot page-location :: <string> , :required-init-keyword :location) (dylan-slot
  slot page-title :: <string> = "Untitled" , :init-keyword :title)))


;/ stream reading protocol

(defgeneric read-web-page (location)) (=> page :: <web-page>)


;/ web-relative-location

(defmethod web-page-directory ((page <web-page>))
  (let ((location (page-location page))))
  (web-page-directory location))

(defmethod web-page-directory ((location <string>))
  (block return
    (loop for position from size (location) - 1 to 0 by -1 do
      (cond ((equal (aref location position) #\/)
        (return (copy-sequence location :end (+ position 1))))))))

(defmethod web-relative-location
    ((new-location <string>) (page <web-page>))
  (dylan-case
    (http-address? new-location) =>
      new-location
    (equal (aref new-location 0) #\/) =>
      (let ((web-site (web-site page))))
      (concatenate (or web-site "") new-location)
    otherwise =>
      (concatenate (web-page-directory page) new-location)))

(defmethod http-address? ((location <string>))
  (equal (subsequence-position location "http:") 0))

(defmethod web-site ((page <web-page>))
  (let ((location (page-location page))))
  (web-site location))

(defmethod web-site ((location <string>))
  (cond ((http-address? location)
    (let ((start (cond ((and (equal (aref location 5) #\/) (equal (aref location 6) #\/)) 7) (t 5)))))
    (let ((end-pos (loop for i from start below size (location) ,
                       :until location [i] = #\/ do
                    finally i))))
    (copy-sequence location :end end-pos))))
