;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Group box handling

(define-frame <group-box-frame> <simple-frame>
  pane (first-layout frame)
    (vertically :spacing 4
      (labelling "Color Type:")
        (make <check-box> :items (list "Color" "Monochrome")))
      (labelling "Color:")
        (make <check-box> :items (list "Red" "Green" "Blue")))
    end
  pane (second-layout frame)
    (labelling "Text:")
      (make <text-field>)
    end
  pane (main-layout frame)
    (vertically :spacing 5
      (grouping "Colors:") (first-layout frame))
      (grouping "Text:") (second-layout frame) end
    end
  (layout frame) (main-layout frame)
end frame <group-box-frame>

(install-example <group-box-frame> "Group Boxes")
