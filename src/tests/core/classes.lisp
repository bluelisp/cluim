;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ DC classes

(defmethod make-test-instance
    ((class (eql <contrasting-color>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <contrasting-color>)))
  (make <contrasting-color> :how-many 5 :which-one 1))

(defmethod make-test-instance
    ((class (eql <color-not-found>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <color-not-found>)))
  (make <color-not-found> :color $red))

(defmethod make-test-instance
    ((class (eql <palette-full>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <palette-full>)))
  (make <palette-full> :palette (make <palette> :port (find-test-port))))

(defmethod make-test-instance
    ((class (eql <palette>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <palette>)))
  (make <palette> :port (find-test-port)))

(defmethod make-test-instance
    ((class (eql <dynamic-color>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <dynamic-color>)))
  (make <dynamic-color> :color $red))

(defmethod make-test-instance
    ((class (eql <pattern>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <pattern>)))
  (make <pattern> :array (make <array> :dimensions (list 2 2)) :colors (vector)))

(defmethod make-test-instance
    ((class (eql <stencil>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <stencil>)))
  (make <stencil> :array (make <array> :dimensions (list 2 2))))

(defmethod make-test-instance
    ((class (eql <device-font>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <device-font>)))
  (make <device-font> :port (find-test-port) :font :|test-font|))


;/ DUIM-Sheets classes

(defconstant $dummy-sheet (make-test-pane <simple-pane>))
(defconstant $dummy-gadget (make-test-pane <push-button>))
(defconstant $dummy-frame (make-test-frame <test-frame>))

(defmethod make-test-instance
    ((class (eql <undefined-text-style-mapping>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <undefined-text-style-mapping>)))
  (make <undefined-text-style-mapping>
       :port (find-test-port)
       :text-style $default-text-style))

(defmethod make-test-instance
    ((class (eql <application-exited-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <application-exited-event>)))
  (make <application-exited-event> :frame $dummy-frame))

(defmethod make-test-instance
    ((class (eql <button-press-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <button-press-event>)))
  (make <button-press-event> :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <button-release-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <button-release-event>)))
  (make <button-release-event>
       :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <double-click-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <double-click-event>)))
  (make <double-click-event> :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <key-press-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <key-press-event>)))
  (make <key-press-event> :sheet $dummy-sheet))

(defmethod make-test-instance
    ((class (eql <key-release-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <key-release-event>)))
  (make <key-release-event> :sheet $dummy-sheet))

(defmethod make-test-instance
    ((class (eql <frame-created-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <frame-created-event>)))
  (make <frame-created-event> :frame $dummy-frame))

(defmethod make-test-instance
    ((class (eql <frame-destroyed-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <frame-destroyed-event>)))
  (make <frame-destroyed-event> :frame $dummy-frame))

(defmethod make-test-instance
    ((class (eql <frame-exit-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <frame-exit-event>)))
  (make <frame-exit-event> :frame $dummy-frame))

(defmethod make-test-instance
    ((class (eql <frame-exited-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <frame-exited-event>)))
  (make <frame-exited-event> :frame $dummy-frame))

(defmethod make-test-instance
    ((class (eql <pointer-boundary-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <pointer-boundary-event>)))
  (make <pointer-boundary-event>
       :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <pointer-drag-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <pointer-drag-event>)))
  (make <pointer-drag-event> :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <pointer-enter-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <pointer-enter-event>)))
  (make <pointer-enter-event>
       :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <pointer-exit-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <pointer-exit-event>)))
  (make <pointer-exit-event> :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <pointer-motion-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <pointer-motion-event>)))
  (make <pointer-motion-event>
       :sheet $dummy-sheet :pointer (find-test-pointer)))

(defmethod make-test-instance
    ((class (eql <port-terminated-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <port-terminated-event>)))
  (make <port-terminated-event>
       :frame $dummy-frame
       :condition (make <type-error> :type <object> :value 10)))

(defmethod make-test-instance
    ((class (eql <timer-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <timer-event>)))
  (make <timer-event> :frame $dummy-frame))

(defmethod make-test-instance
    ((class (eql <window-configuration-event>))) (declare (dylan-modifiers sideways))
 (declare (dylan-results (instance <window-configuration-event>)))
  (make <window-configuration-event> :sheet $dummy-sheet :region $everywhere))

(defmethod make-test-instance
    ((class (eql <window-repaint-event>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <window-repaint-event>)))
  (make <window-repaint-event> :sheet $dummy-sheet :region $everywhere))

(define-test test-<caret>
  ;---*** Fill this in...
)

(define-test test-<clipboard>
  ;---*** Fill this in...
)

(define-test test-<display>
  ;---*** Fill this in...
)

(define-test test-<medium>
  ;---*** Fill this in...
)

(define-test test-<pointer>
  ;---*** Fill this in...
)

(define-test test-<port>
  ;---*** Fill this in...
)

(define-test test-<sheet>
  ;---*** Fill this in...
)

(define-test test-<undefined-text-style-mapping>
  ;---*** Fill this in...
)


;/ Frame classes

(defmethod make-test-instance
    ((class (eql <functional-command>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <functional-command>)))
  (make <functional-command> :function identity))

(defmethod make-test-instance
    ((class (eql <command-table>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <command-table>)))
  (make <command-table> :name :|test instance|))


;/ Extended Geometry classes

(defmethod make-test-instance
    ((class (eql <ellipse>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <ellipse>)))
  (make <ellipse>
       :center-point (make-point 100 100)
       :center-x 100 :center-y 100
       :radius-1-dx 100 :radius-1-dy 100
       :radius-2-dx 100 :radius-2-dy 100))

(defmethod make-test-instance
    ((class (eql <elliptical-arc>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <elliptical-arc>)))
  (make <elliptical-arc>
       :center-point (make-point 100 100)
       :center-x 100 :center-y 100
       :radius-1-dx 100 :radius-1-dy 100
       :radius-2-dx 100 :radius-2-dy 100))

(defmethod make-test-instance
    ((class (eql <line>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <line>)))
  (make <line>
       :start-point (make-point 0 0)
       :end-point (make-point 100 100)))

(defmethod make-test-instance
    ((class (eql <polygon>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <polygon>)))
  (make <polygon> :points (list)))

(defmethod make-test-instance
    ((class (eql <polyline>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <polyline>)))
  (make <polyline> :points (list)))

(defmethod make-test-instance
    ((class (eql <rectangle>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <rectangle>)))
  (make <rectangle>
       :min-point (make-point 0 0)
       :max-point (make-point 100 100)))


;/ Gadget pane classes

#|---*** Removed duim-gadget-panes tests
define sideways method make-test-instance
    (class == <table-control-pane>) => (instance :: <table-control-pane>)
  make(<table-control-pane>,
       headings: #["Heading"], generators: vector(identity))
end method make-test-instance;

define sideways method make-test-instance
    (class == <tree-control-pane>) => (instance :: <tree-control-pane>)
  make(<tree-control-pane>, children-generator: always(#[]))
end method make-test-instance;
|#
