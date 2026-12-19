;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)
(export '(run-style-tests))

;/ Color constants

(defun test-$foreground ()
  ;---*** Fill this in...
  (check-equal "foreground" (color-pixel +foreground+) #x000000))

(defun test-$background ()
  ;---*** Fill this in...
  (check-equal "background" (color-pixel +background+) #xffffff))

(defun test-$black ()
  ;---*** Fill this in...
  (check-equal "black" (color-pixel +black+) #x000000))

(defun test-$blue ()
  ;---*** Fill this in...
  (check-equal "blue" (color-pixel +blue+) #x0000ff))

(defun test-$cyan ()
  ;---*** Fill this in...
  (check-equal "cyan" (color-pixel +cyan+) #x00ffff))

(defun test-$green ()
  ;---*** Fill this in...
  (check-equal "green" (color-pixel +green+) #x00ff00))

(defun test-$magenta ()
  ;---*** Fill this in...
  (check-equal "magenta" (color-pixel +magenta+) #xff00ff))

(defun test-$red ()
  ;---*** Fill this in...
  (check-equal "red" (color-pixel +red+) #xff0000))

(defun test-$white ()
  ;---*** Fill this in...
  (check-equal "white" (color-pixel +white+) #xffffff))

(defun test-$yellow ()
  ;---*** Fill this in...
  (check-equal "yellow" (color-pixel +yellow+) #xffff00))


;/ Color classes

(defmethod make-test-instance
    ((class (eql 'color)))
  (make-color :red 1 :green 0 :blue 0))

(defun test-<color-not-found> ()
  ;---*** Fill this in...
  (let ((palette (make-palette nil)))
    (check-false "Optional lookup" (find-color :absent palette :error-p nil))
    (check-true "Missing color"
                (handler-case (find-color :absent palette) (color-not-found () t)))))

(defun test-<color> ()
  ;---*** Fill this in...
  (check-true "RGB constructor" (color-equal (make-test-instance 'color) +red+)))

(defun test-<contrasting-color> ()
  ;---*** Fill this in...
  (check-equal "Contrast index and count"
               (multiple-value-list (cluim.internals:contrasting-color-index
                                     (make-contrasting-colors 3 :k 1))) '(1 3)))

(defclass recolor-test-palette (cluim.internals:basic-palette)
  ((batches :initform 0 :accessor batch-count)))

(defmethod cluim.internals:update-palette-entries :before ((palette recolor-test-palette) updates)
  (declare (ignore updates))
  (incf (batch-count palette)))

(defmethod cluim.internals:allocate-color ((color color) (palette recolor-test-palette))
  (when (eq color +white+) (error 'palette-full :palette palette))
  (call-next-method))

(defun test-<dynamic-color> ()
  ;---*** Fill this in...
  (let* ((palette (make-instance 'recolor-test-palette))
         (color (make-dynamic-color +red+))
         (cell (cluim.internals:allocate-color color palette)))
    (add-colors palette color)
    (remove-colors palette color)
    (catch 'done
      (cluim.internals:with-delayed-recoloring
        (cluim.internals:with-delayed-recoloring
          (setf (dynamic-color-color color) +green+))
        (check-equal "Still delayed" (gethash cell (cluim::palette-entries palette)) +red+)
        (setf (dynamic-color-color color) +blue+)
        (throw 'done nil)))
    (check-equal "Outermost cleanup" (batch-count palette) 1)
    (check-equal "Last update wins" (gethash cell (cluim::palette-entries palette)) +blue+)
    (check-true "Dynamic RGB" (color-equal color +blue+))
    (remove-colors palette color)
    (check-false "Unregistered" (cluim.internals:dynamic-color-palettes color)))
  (let* ((set (cluim.internals:make-layered-color-set 2 3))
         (row (cluim.internals:layered-color set 1 nil))
         (cell (cluim.internals:layered-color set 1 2)))
    (check-true "Cached layer" (eq cell (cluim.internals:layered-color set 1 2)))
    (setf (cluim.internals:layered-color-color row) +yellow+)
    (check-equal "Shared layer" (cluim.internals:layered-color-color cell) +yellow+)
    (check-equal "Other row" (cluim.internals:layered-color-color
                              (cluim.internals:layered-color set 0 2)) +black+)))


;/ DC tests

(defun test-<brush> ()
  ;---*** Fill this in...
  (check-equal "XOR" (brush-mode +xor-brush+) +boole-xor+)
  (check-true "Equal brushes"
              (brush-equal (make-brush :foreground +red+ :stipple +bricks-stipple+)
                           (make-brush :foreground (make-rgb-color 1 0 0) :stipple +bricks-stipple+)))
  (check-equal "Stipple is row-major" (make-stipple '((1 0 1) (0 1 0))) #2A((1 0 1) (0 1 0))))

(defun test-<device-font> ()
  ;---*** Fill this in...
  (let ((font (make-device-font :port :native)))
    (check-true "Device fonts are complete" (fully-merged-text-style-p font))
    (check-equal "Device font wins" (merge-text-styles +default-text-style+ font) font)))

(defmethod read-image-as ((class (eql (find-class 'pattern))) locator (type (eql :style-test))
                          &rest keys &key &allow-other-keys)
  (list locator keys))

(defun test-<image> ()
  ;---*** Fill this in...
  (check-equal "Image type removed before dispatch"
               (read-image :fixture :image-type :style-test :scale 2) '(:fixture (:scale 2))))

(defun test-image-constructor-validation ()
  (flet ((rejects-p (constructor)
           (handler-case (progn (funcall constructor) nil) (error () t))))
    (dolist (contents (list nil '(() ()) '((0 1) (0)) '(0 1)
                            (make-array '(0 2)) (make-array '(2 0))
                            (make-array '(1 1 1) :initial-element 0)
                            '((-1)) '((2)) '((1/2)) '((:bad))))
      (check-true (format nil "Stencil rejects ~S" contents)
                  (rejects-p (lambda () (make-stencil contents))))
      (check-true (format nil "Pattern rejects ~S" contents)
                  (rejects-p (lambda () (make-pattern contents (list +red+ +blue+))))))
    (check-true "Pattern rejects an empty palette"
                (rejects-p (lambda () (make-pattern '((0)) #()))))
    (check-true "Pattern rejects a non-sequence palette"
                (rejects-p (lambda () (make-pattern '((0)) +red+)))))
  (let* ((bitmap (make-array '(2 3) :element-type 'bit :initial-contents '((0 1 0) (1 0 1))))
         (stencil (make-stencil bitmap)))
    (check-true "Stencil retains a rank-two bit array" (eq bitmap (decode-pattern stencil)))
    (check-equal "Pattern accepts mixed row sequences"
                 (decode-pattern (make-pattern #((0 1 0) #(1 0 1)) (list +red+ +blue+)))
                 #2A((0 1 0) (1 0 1)))))

(defun test-<ink> ()
  ;---*** Fill this in...
  (check-true "Color and image inks" (and (ink-p +red+) (ink-p (make-stencil '((1)))))))

(defun test-<palette-full> ()
  ;---*** Fill this in...
  (let ((palette (make-instance 'recolor-test-palette))
        (color (make-dynamic-color +black+)))
    (check-true "Full palette" (handler-case (progn (add-colors palette color +white+) nil)
                                 (palette-full () t)))
    (check-false "Allocation rolled back" (cluim.internals:dynamic-color-palettes color))))

(defun test-<palette> ()
  ;---*** Fill this in...
  (let ((palette (make-palette nil :color-p t :dynamic-p t)))
    (check-true "Palette flags" (and (color-palette-p palette) (dynamic-palette-p palette)))
    (check-equal "Named color" (color-pixel (find-color :alice-blue palette)) #xf0f8ff)
    (check-equal "Named string" (color-pixel (find-color "thistle" palette)) #xd8bfd8)))

(defun test-<pattern> ()
  ;---*** Fill this in...
  (let* ((transform (make-translation-transform 3 4))
         (pattern (make-pattern #(#(0 1 2)) (list +red+ +green+ +blue+))))
    (check-equal "Depth" (image-depth pattern) 2)
    (multiple-value-bind (array colors matrix) (decode-pattern (transform-image transform pattern))
      (check-equal "Pattern index" (aref colors (aref array 0 2)) +blue+)
      (check-true "Stored transform" (eq transform matrix)))))

(defun test-<pen> ()
  ;---*** Fill this in...
  (check-true "Stock dashed pen" (eq (make-pen :dashes t) +dashed-pen+))
  (check-equal "Scaled dash" (make-contrasting-dash-patterns 2 :k 1) #(6 3))
  (check-equal "All patterns" (length (make-contrasting-dash-patterns 16))
               (contrasting-dash-patterns-limit nil)))

(defun test-<stencil> ()
  ;---*** Fill this in...
  (let ((stencil (make-stencil '((0 1 0) (1 0 1)))))
    (check-equal "Stencil edges" (multiple-value-list (box-edges stencil)) '(0 0 3 2))
    (check-true "Identity shares stencil" (eq stencil (transform-image +identity-transform+ stencil)))
    (check-equal "Indirect inks" (nth-value 1 (decode-pattern stencil))
                 (vector +background+ +foreground+))))

(defun test-<text-style> ()
  ;---*** Fill this in...
  (let* ((base (make-text-style :family :fix :name "Courier" :size 12 :slant :roman :weight :normal))
         (style (make-text-style :size :larger :weight :bold :strikeout t :underline t))
         (merged (merge-text-styles style base)))
    (check-true "Complete" (fully-merged-text-style-p merged))
    (check-equal "Merged face" (multiple-value-list (text-style-components merged))
                 '(:fix "Courier" :bold :roman 14 t t))
    (check-true "Interned by value" (eq merged (merge-text-styles style base)))))


;/ Color functions

(defun test-color-ihs ()
  ;---*** Fill this in...
  (check-equal "Black IHS" (multiple-value-list (color-ihs +black+)) '(0 0 0 1)))

(defun test-color-rgb ()
  ;---*** Fill this in...
  (check-equal "Green RGB" (multiple-value-list (color-rgb +green+)) '(0 1 0 1)))

(defun test-color-luminosity ()
  ;---*** Fill this in...
  (check-equal "Dynamic luminosity" (color-luminosity (make-dynamic-color +blue+)) .114))

(defun test-color? ()
  ;---*** Fill this in...
  (check-false "Indirect ink is not a color" (color-p +foreground+)))

(defun test-contrasting-colors-limit ()
  ;---*** Fill this in...
  (check-equal "Portable contrast limit" (contrasting-colors-limit nil) 8))

(defun test-make-contrasting-colors ()
  ;---*** Fill this in...
  (check-equal "Contrasts" (map 'list #'color-pixel (make-contrasting-colors 3))
               '(#xff0000 #x0000ff #x00ff00)))

(defun test-make-gray-color ()
  ;---*** Fill this in...
  (check-true "Opaque white" (eq +white+ (make-gray-color 1))))

(defun test-make-ihs-color ()
  ;---*** Fill this in...
  (check-equal "Transparent black" (color-opacity (make-ihs-color 0 0 0 :opacity 1/2)) .5)
  (loop for color in (list +red+ +green+ +blue+ +yellow+ +cyan+ +magenta+ +white+) do
    (multiple-value-bind (i h s) (color-ihs color)
      (check-equal "IHS round trip" (color-pixel (make-ihs-color i h s)) (color-pixel color)))))

(defun test-make-rgb-color ()
  ;---*** Fill this in...
  (check-true "Reject out-of-range channel"
              (handler-case (progn (make-rgb-color 1 -1 0) nil) (type-error () t))))


;/ Text style tests

;; Test the descriptors independently of the test frame/port fixtures.
(defun default-text-styles-test ()
  (let* ((text-style +default-text-style+)
         (button-text-style (make-text-style :family "courier"))
         (button (make-style-descriptor :text-style button-text-style)))
    ; check-equal("pane text style",
    ;             pane-text-style(button), button-text-style);
    (check-equal "pane text style" (default-text-style button) button-text-style)
    (let ((frame (make-style-descriptor :text-style text-style)))
      (check-equal "frame descriptor text-style" (default-text-style frame) text-style)
      frame)))


;/ Color tests

(defun color-equality-test ()
  (let ((color (make-rgb-color 1 0 0)))
    (check-true "make-rgb-color = $red" (color-equal color +red+)))
  (let ((color (make-rgb-color 0 1 0)))
    (check-true "make-rgb-color = $green" (color-equal color +green+)))
  (let ((color (make-rgb-color 0 0 1)))
    (check-true "make-rgb-color = $blue" (color-equal color +blue+))))

(defun default-colors-test ()
  (let* ((foreground +red+)
         (background +green+)
         (button-foreground +blue+)
         (button-background +black+)
         (button (make-style-descriptor :foreground button-foreground
                                        :background button-background)))
    (check-equal "pane foreground" (default-foreground button) button-foreground)
    (check-equal "pane background" (default-background button) button-background)
    (let ((frame (make-style-descriptor)))
      (check-false "No default until set" (default-background frame))
      (setf (default-foreground frame) foreground
            (default-background frame) background)
      (check-equal "frame descriptor foreground" (default-foreground frame) foreground)
      (check-equal "frame descriptor background" (default-background frame) background)
      frame)))


;/ Define the colors test suite

(defun run-style-tests ()
  (test-$foreground)
  (test-$background)
  (test-$black)
  (test-$blue)
  (test-$cyan)
  (test-$green)
  (test-$magenta)
  (test-$red)
  (test-$white)
  (test-$yellow)
  (test-<color-not-found>)
  (test-<color>)
  (test-<contrasting-color>)
  (test-<dynamic-color>)
  (test-<brush>)
  (test-<device-font>)
  (test-<image>)
  (test-image-constructor-validation)
  (test-<ink>)
  (test-<palette-full>)
  (test-<palette>)
  (test-<pattern>)
  (test-<pen>)
  (test-<stencil>)
  (test-<text-style>)
  (test-color-ihs)
  (test-color-rgb)
  (test-color-luminosity)
  (test-color?)
  (test-contrasting-colors-limit)
  (test-make-contrasting-colors)
  (test-make-gray-color)
  (test-make-ihs-color)
  (test-make-rgb-color)
  (default-text-styles-test)
  (color-equality-test)
  (default-colors-test)
  t)
