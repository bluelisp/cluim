;;; Module:       gtk-duim
;;; Synopsis:     GTK font mapping implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;---*** Temporary hack until Pango exports this.
(defconstant $pango-scale 1024)

;/ GTK font management

(defclass <gtk-font> (<object>) ((dylan-slot
  sealed slot %font-name :: <string> ,
    :required-init-keyword :name) (dylan-slot
  sealed slot %font-description :: <pangofontdescription> ,
    :required-init-keyword :description)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<gtk-font>))
(define-domain initialize sealed <gtk-font>)


(defclass <font-error> (<error>) () (declare (dylan-modifiers abstract)))

(defclass <font-name-parse-error> (<font-error>) ((dylan-slot
  sealed constant slot %font-name , :required-init-keyword :name)) (declare (dylan-modifiers abstract)))

(defclass <font-name-private-font-registry> (<font-name-parse-error>) () (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <font-name-private-font-registry>)) (declare (dylan-results (string <string>)))
  (format-to-string "Font name %s is from a private registry"
                   (%font-name condition)))

(defclass <font-name-numeric-field-non-numeric> (<font-name-parse-error>) ((dylan-slot
  sealed constant slot %start , :required-init-keyword :start) (dylan-slot
  sealed constant slot %end , :required-init-keyword :end) (dylan-slot
  sealed constant slot %token , :required-init-keyword :token)) (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <font-name-numeric-field-non-numeric>)) (declare (dylan-results (string <string>)))
  (format-to-string "Font name %s should have had an integer in %d..%d while looking for %s)"
                   (%font-name condition) (%start condition) (%end condition) (%token condition)))


;/ Font mapping

(defconstant $gtk-font-families (list (list :|fix| "Monospace")
      (list :|sans-serif| "Sans")
      (list :|serif| "Serif")
      (list :|symbol| "symbol")) (declare (dylan-type $gtk-font-families <list>)))

;--- We should compute the numbers based on either device characteristics
;--- or some user option
(defconstant $gtk-logical-sizes (vector (vector :|normal| 10)        ; put most common one first for efficiency
        (vector :|small| 8)
        (vector :|large| 12)
        (vector :|very-small| 6)
        (vector :|very-large| 14)
        (vector :|tiny| 5)
        (vector :|huge| 18)) (declare (dylan-type $gtk-logical-sizes <simple-object-vector>)))

(defmethod install-default-text-style-mappings
    ((_port <gtk-port>)) (declare (dylan-results))
  (ignoring "install-default-text-style-mappings"))

(defmethod can-install-entire-family?
    ((_port <gtk-port>) duim-family (x-family <byte-string>))
 (declare (dylan-results (can-install? <boolean>)))
  (ignoring "can-install-entire-family?")
  nil)

(defmethod scaleable-font-name-at-size
    ((font-name <byte-string>) (point-size <integer>)
     (horiz-dpi <integer>) (vertical-dpi <integer>))
 (declare (dylan-results (font-name <integer>)))
  (not-yet-implemented "scaleable-font-name-at-size"))

(defmethod do-text-style-mapping
    ((_port <gtk-port>) (text-style <standard-text-style>) character-set) (declare (dylan-modifiers sealed))
 (declare (dylan-results (font <gtk-font>)))
  (ignore character-set)
  (let ((table (port-font-mapping-table _port))))
  (multiple-value-bind (font found?) (gethash table text-style))
  (cond (found?
    font)
  (t
    (let ((size (cond ((instance? (text-style-size text-style) <integer>)
                 (text-style-size text-style))
               (t
                 (second (find-pair $gtk-logical-sizes (text-style-size text-style))))))))
    (let ((attributes "")))
    (cond ((eq (text-style-weight text-style) :|bold|)
      (setf attributes (concatenate attributes "bold "))))
    (cond ((eq (text-style-slant text-style) :|italic|)
      (setf attributes (concatenate attributes "italic "))))
    (let ((font-name (format-to-string "%s %s%d"
                         (second (find-pair $gtk-font-families (text-style-family text-style)))
                         attributes
                         size))))
    (duim-debug-message "do-text-style-mapping: %s" font-name)
    (let ((font-description (with-gdk-lock (pango-font-description-from-string font-name)))))
    (let ((font (make <gtk-font> :name font-name :description font-description))))
    (setf (aref table text-style) font)
    font)))

;--- This approach seems unnecessarily clumsy; we might as well just have
;--- 'do-text-style-mapping' do the table lookup directly itself.  We shouldn't
;--- need to cons up a whole new text-style object just to map the size.
(defmethod standardize-text-style
    ((_port <gtk-port>) (text-style <standard-text-style>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style <text-style>)))
  (apply standardize-text-style-size
        _port text-style $gtk-logical-sizes keys))


;/ Font metrics

(defmethod font-width
    ((text-style <text-style>) (_port <gtk-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (width <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font height ascent descent)
  width)

(defmethod font-height
    ((text-style <text-style>) (_port <gtk-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (height <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font width ascent descent)
  height)

(defmethod font-ascent
    ((text-style <text-style>) (_port <gtk-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (ascent <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font width height descent)
  ascent)

(defmethod font-descent
    ((text-style <text-style>) (_port <gtk-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (descent <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font width height ascent)
  descent)

(defmethod fixed-width-font?
    ((text-style <text-style>) (_port <gtk-port>) &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (fixed? <boolean>)))
  (ignoring "fixed-width-font?")
  nil)

(defmethod font-metrics
    ((text-style <text-style>) (_port <gtk-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed))
 (declare (dylan-results font
     (width <integer>) (height <integer>) (ascent <integer>) (descent <integer>)))
  (let ((font (apply text-style-mapping _port text-style keys))) (declare (dylan-type font <gtk-font>)))
  (gtk-font-metrics font _port))

(defun gtk-get-pango-context-from-port ((port <gtk-port>)) (declare (dylan-results (context <pangocontext>)))
  (let ((widget (mirror-widget (sheet-direct-mirror (first (sheet-children (first (port-displays port))))))))) (funcall ; YUCK!
  gtk-widget-get-pango-context widget))

(defmethod gtk-font-metrics
    ((font <gtk-font>) (pango-context <pangocontext>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (font <gtk-font>)
     (width <integer>) (height <integer>) (ascent <integer>) (descent <integer>)))
  (with-gdk-lock
    (let ((metrics (pango-context-get-metrics pango-context (%font-description font) (pango-language-get-default)))))
    (values font
           (round/ (pango-font-metrics-get-approximate-char-width metrics) $pango-scale)
           (round/ (+ (pango-font-metrics-get-ascent metrics) (pango-font-metrics-get-descent metrics)) $pango-scale)
           (round/ (pango-font-metrics-get-ascent metrics) $pango-scale)
           (round/ (pango-font-metrics-get-descent metrics) $pango-scale))))

(defmethod gtk-font-metrics
    ((font <gtk-font>) (_port <gtk-port>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (font <gtk-font>)
     (width <integer>) (height <integer>) (ascent <integer>) (descent <integer>)))
  (with-gdk-lock
    (let ((pango-context (gtk-get-pango-context-from-port _port))))
    (gtk-font-metrics font pango-context)))


;/ Text measurement

(defmethod text-size
    ((_port <gtk-port>) (char <character>)
     &key (text-style <text-style> $default-text-style)
          :start _start :end _end (do-newlines? nil) (do-tabs? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (largest-x <integer>) (largest-y <integer>)
     (cursor-x <integer>) (cursor-y <integer>) (baseline <integer>)))
  (ignore _start _end do-newlines? do-tabs?)
  (let ((string (make <string> :size 1 :fill char))))
  (text-size _port string :text-style text-style))

;---*** What do we do about Unicode strings?
(defmethod text-size
    ((_port <gtk-port>) (string <string>)
     &key (text-style <text-style> $default-text-style)
          :start _start :end _end (do-newlines? nil) (do-tabs? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (largest-x <integer>) (largest-y <integer>)
     (cursor-x <integer>) (cursor-y <integer>) (baseline <integer>)))
  (let ((length (size string))) (declare (dylan-type length <integer>)))
  (let ((_start (or _start 0))) (declare (dylan-type _start <integer>)))
  (let ((_end (or _end length))) (declare (dylan-type _end <integer>)))
  (multiple-value-bind ((font <gtk-font>) width height ascent descent) (font-metrics text-style _port))
  (ignore width height)
  (local (local-method measure-string
            ((font <gtk-font>) (string <string>)
             (_start <integer>) (_end <integer>))
         (declare (dylan-results (x1 <integer>) (y1 <integer>)
             (x2 <integer>) (y2 <integer>)))
          (with-gdk-lock
            (let ((layout (pango-layout-new (gtk-get-pango-context-from-port _port)))))
            (pango-layout-set-font-description layout (%font-description font))
            (pango-layout-set-text layout
                                  (copy-sequence string :start _start :end _end)
                                  (- _end _start))
            (with-stack-structure rectangle :: <pangorectangle>
              (pango-layout-get-pixel-extents layout (null-pointer <pangorectangle>) rectangle)
              (values (pango-rectangle-x rectangle) (pango-rectangle-y rectangle)
                     (+ (pango-rectangle-x rectangle) (pango-rectangle-width rectangle))
                     (+ (pango-rectangle-y rectangle) (pango-rectangle-height rectangle)))))))
  (dylan-case
    (and do-tabs? do-newlines?) =>
      (next-method)                ; the slow case...
    do-tabs? =>
      (let ((tab-width (* width 8))) (declare (dylan-type tab-width <integer>)))
      (let ((last-x 0)) (declare (dylan-type last-x <integer>)))
      (let ((last-y 0)) (declare (dylan-type last-y <integer>)))
      (let ((s _start)) (declare (dylan-type s <integer>)))
      (block return
        (loop while t do
          (let ((e (or (position string #\Tab :start s :end _end) _end))))
          (multiple-value-bind (x1 y1 x2 y2) (measure-string font string s e))
          (ignore x1)
          (cond ((equal e _end)
            (setf last-x (+ last-x x2)))
          (t
            (setf last-x (* (floor/ (+ (+ last-x x2) tab-width) tab-width) tab-width))))
          (max! last-y (- y2 y1))
          (setf s (min (+ e 1) _end))
          (when (equal e _end)
            (return last-x last-y last-x last-y ascent))))
    do-newlines? =>
      (let ((largest-x 0)) (declare (dylan-type largest-x <integer>)))
      (let ((largest-y 0)) (declare (dylan-type largest-y <integer>)))
      (let ((last-x 0)) (declare (dylan-type last-x <integer>)))
      (let ((last-y 0)) (declare (dylan-type last-y <integer>)))
      (let ((s _start)) (declare (dylan-type s <integer>)))
      (block return
        (loop while t do
          (let ((e (or (position string #\Newline :start s :end _end) _end))))
          (multiple-value-bind (x1 y1 x2 y2) (measure-string font string s e))
          (ignore x1)
          (max! largest-x x2)
          (setf last-x x2)
          (inc! largest-y (- y2 y1))
          (setf last-y y2)
          (setf s (min (+ e 1) _end))
          (when (equal e _end)
            (return largest-x largest-y last-x last-y ascent))))
    otherwise =>
      (multiple-value-bind (x1 y1 x2 y2) (measure-string font string _start _end))
      (ignore x1)
      (values x2 (- y2 y1) x2 (- y2 y1) ascent)))






