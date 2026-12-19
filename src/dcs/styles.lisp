;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Style descriptors

(defgeneric default-foreground
    (object) (declare (dylan-modifiers open))) (=> ink :: (false-or <ink>))
(defgeneric default-foreground-setter
    ((ink (false-or <ink>)) object) (declare (dylan-modifiers open))) (=> ink :: (false-or <ink>))

(defgeneric default-background
    (object) (declare (dylan-modifiers open))) (=> ink :: (false-or <ink>))
(defgeneric default-background-setter
    ((ink (false-or <ink>)) object) (declare (dylan-modifiers open))) (=> ink :: (false-or <ink>))

(defgeneric default-text-style
    (object) (declare (dylan-modifiers open))) (=> text-style :: (false-or <text-style>))
(defgeneric default-text-style-setter
    ((text-style (false-or <text-style>)) object) (declare (dylan-modifiers open))) (=> text-style :: (false-or <text-style>))


(defclass <style-descriptor> (<object>) ((dylan-slot
  ; Default these to #f so that the port can fill them in appropriately
  sealed slot default-foreground :: false-or (<ink>) = nil ,
    :init-keyword :foreground) (dylan-slot
  sealed slot default-background :: false-or (<ink>) = nil ,
    :init-keyword :background) (dylan-slot
  sealed slot default-text-style :: false-or (<text-style>) = nil ,
    :init-keyword :text-style)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<style-descriptor>))
(define-domain initialize sealed <style-descriptor>)
