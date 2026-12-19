;;; Module:       windows-viewer
;;; Author:       Andy Armstrong
;;; Synopsis:     Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defclass <viewer-options> (<object>) ((dylan-slot
  constant slot viewer-show-invisible? :: <boolean> = nil)))

(define-frame <windows-viewer> <simple-frame>
  constant slot viewer-options :: (equal <viewer-options> (make <viewer-options>))
  constant slot viewer-hook-dll :: <hmodule> ,
    :required-init-keyword :hook-dll
  pane (viewer-tree-control frame)
    (make <tree-control>
         :roots (vector $desktop-window)
         :depth 1
         :label-key window-name
         :children-predicate window-has-children?
         :children-generator (curry viewer-window-children frame)
         :always-show-selection? t
         :value-changed-callback
           (lambda ((gadget <tree-control>))
             (note-selected-window frame (gadget-value gadget))))
  pane (viewer-info frame)
    (make <text-editor>
         :text-style (make <text-style> :family :|fix|)
         :read-only? t)
  pane (viewer-styles frame)
    (make <text-editor>
         :text-style (make <text-style> :family :|fix|)
         :read-only? t)
  pane (messages-pane frame)
    (make <messages-pane>
         :hook-dll (viewer-hook-dll frame))
  pane (viewer-window-properties frame)
    (make <tab-control>
         :pages (vector (make <tab-control-page>
                            :label "General"
                            :child (viewer-info frame))
                       (make <tab-control-page>
                            :label "Styles"
                            :child (viewer-styles frame))
                       (make <tab-control-page>
                            :label "Messages"
                            :child (messages-pane frame))))
  (layout frame)
    (make <row-splitter>
         :ratios (vector 1 4)
         :children (vector (viewer-tree-control frame)
                          (viewer-window-properties frame)))
  (command-table frame)
    *windows-viewer-command-table*
  (status-bar frame)
    (make <status-bar>)
  (input-focus frame)
    (viewer-tree-control frame)
  keyword (equal :title $application)
  keyword (equal :width 800)
  keyword (equal :height 700))

(defmethod handle-event
    ((frame <windows-viewer>) (event <frame-created-event>)) (declare (dylan-results))
  (next-method)
  (update-window-info frame $desktop-window))

(defmethod refresh-windows-viewer
    ((frame <windows-viewer>)) (declare (dylan-results))
  (let ((tree (viewer-tree-control frame))))
  (let ((handle (gadget-value tree))))
  (update-gadget tree)
  (and handle (note-selected-window frame handle)))

(defmethod about-windows-viewer
    ((frame <windows-viewer>)) (declare (dylan-results))
  (let ((message (format-to-string "%s %s
%s
"
                       $application $version
                       $copyright))))
  (notify-user message :owner frame))

(defmethod start-windows-viewer () (declare (dylan-results))
  (let ((hook-dll nil)) (declare (dylan-type hook-dll (false-or <hmodule>))))
  (block
    (setf hook-dll (loadlibrary $dll-name))
    (create-hook-thread)
    (start-frame (make <windows-viewer> :hook-dll hook-dll))
  (dylan-cleanup
    (uninstall-windows-hooks)
    (and hook-dll (freelibrary hook-dll)))))

(defmethod viewer-window-children
    ((frame <windows-viewer>) (handle <hwnd>))
 (declare (dylan-results (children <sequence>)))
  (let ((all-children (window-children handle))))
  (let ((show-invisible? (viewer-show-invisible? (viewer-options frame)))))
  (let ((children (make <stretchy-object-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
  (loop for child :: <hwnd> in all-children do
    (cond ((or show-invisible? (iswindowvisible child))
      (add! children child))))
  children)

(defmethod note-selected-window
    ((frame <windows-viewer>) (handle <hwnd>)) (declare (dylan-results))
  (update-window-info frame handle)
  (update-window-styles frame handle))


;/ Window information

(defmethod update-window-info
    ((frame <windows-viewer>) (handle <hwnd>)) (declare (dylan-results))
  (let ((stream (make <string-stream> :direction :|output|))))
  (print-window-info stream handle)
  (let ((info (stream-contents stream))))
  (setf (gadget-text (viewer-info frame)) info)
  (setf (pane-handle (messages-pane frame)) handle))

(defmethod print-window-info
    ((stream <stream>) (handle <hwnd>)) (declare (dylan-results))
  (multiple-value-bind (style extstyle) (window-styles handle))
  (format stream "Label:      %=
"
         (or (window-label handle) ""))
  (format stream "Handle:     %s
"
         (number-to-hex-string (pointer-address handle)))
  (format stream "Type:       %s
"
         (window-class-description handle))
  (format stream "Id:         %s
"
         (number-to-hex-string (window-id handle)))
  (format stream "Enabled?:   %s
"
         (cond ((iswindowenabled handle) "yes") (t "no")))
  (format stream "Visible?:   %s
"
         (dylan-case
           (isiconic handle) => "minimized"
           (iswindowvisible handle) => "yes"
           otherwise => "no"))
  (format stream "Maximized?: %s
"
         (cond ((iszoomed handle) "yes") (t "no")))
  (multiple-value-bind (left top right bottom) (get-window-edges handle))
  (format stream "Geometry:   %dx%d at %d,%d
"
         (- right left) (- bottom top) left top)
  (multiple-value-bind (left top right bottom) (get-client-edges handle))
  (format stream "Client:     %dx%d at %d,%d
"
         (- right left) (- bottom top) left top)
  (format stream "
")
  (let ((owner (window-owner handle))))
  (let ((parent (window-parent handle))))
  (let ((next-window (window-next-window handle))))
  (let ((previous-window (window-previous-window handle))))
  (let ((top-child (window-top-child handle))))
  (format stream "Owner:      %s
"
         (cond (owner (window-name owner)) (t "")))
  (format stream "Parent:     %s
"
         (cond (parent (window-name parent)) (t "")))
  (format stream "Previous:   %s
"
         (cond (previous-window (window-name previous-window)) (t "")))
  (format stream "Next:       %s
"
         (cond (next-window (window-name next-window)) (t "")))
  (format stream "Top child:  %s
"
         (cond (top-child (window-name top-child)) (t ""))))


;/ Window styles

(defmethod update-window-styles
    ((frame <windows-viewer>) (handle <hwnd>)) (declare (dylan-results))
  (let ((stream (make <string-stream> :direction :|output|))))
  (print-window-styles stream handle)
  (let ((styles (stream-contents stream))))
  (setf (gadget-text (viewer-styles frame)) styles)
  (setf (pane-handle (messages-pane frame)) handle))

(defmethod print-window-styles
    ((stream <stream>) (handle <hwnd>)) (declare (dylan-results))
  (local
    (local-method value-label
        (value) (declare (dylan-results (label <string>)))
      (dylan-select value
        nil => "No"
        t => "Yes"
        <string> => value
        otherwise => (format-to-string "%s" value)))

    (local-method name-and-value-maximums
        ((names-and-values <sequence>))
     (declare (dylan-results (max-name <integer>) (max-value <integer>)))
      (let ((max-name 0)) (declare (dylan-type max-name <integer>)))
      (let ((max-value 0)) (declare (dylan-type max-value <integer>)))
      (loop for i :: <integer> from 0 below names-and-values . size by 2 do
        (let ((name (aref names-and-values i))))
        (let ((value (aref names-and-values (+ i 1)))))
        (setf max-name (max max-name (size name)))
        (setf max-value (max max-value (size (value-label value)))))
      (values max-name max-value))

    (local-method print-names-and-values
        ((title1 <string>) (names-and-values1 <sequence>)
         (title2 <string>) (names-and-values2 <sequence>)
         (title3 <string>) (names-and-values3 <sequence>))
     (declare (dylan-results))
      (let ((inner-spacing 2)))
      (let ((outer-spacing 3)))
      (let ((size1 (size names-and-values1))) (declare (dylan-type size1 <integer>)))
      (let ((size2 (size names-and-values2))) (declare (dylan-type size2 <integer>)))
      (let ((size3 (size names-and-values3))) (declare (dylan-type size3 <integer>)))
      (multiple-value-bind (max-name1 max-value1) (name-and-value-maximums names-and-values1))
      (multiple-value-bind (max-name2 max-value2) (name-and-value-maximums names-and-values2))
      (multiple-value-bind (max-name3 max-value3) (name-and-value-maximums names-and-values3))
      (let ((column1 0)) (declare (dylan-type column1 <integer>)))
      (let ((column2 (+ (+ column1 (max (size title1) (+ (+ max-name1 max-value1) inner-spacing))) outer-spacing))) (declare (dylan-type column2 <integer>)))
      (let ((column3 (+ (+ column2 (max (size title2) (+ (+ max-name2 max-value2) inner-spacing))) outer-spacing))) (declare (dylan-type column3 <integer>)))
      (let ((column4 (+ (+ column3 (max (size title3) (+ (+ max-name3 max-value3) inner-spacing))) outer-spacing))) (declare (dylan-type column4 <integer>)))
      (let ((spaces (make <byte-string> :size column4 :fill #\Space))))
      (let ((total-size (max size1 size2 size3))) (declare (dylan-type total-size <integer>)))
      (write stream title1)
      (write stream spaces :end (- (- column2 column1) (size title1)))
      (write stream title2)
      (cond ((> size3 0)
        (write stream spaces :end (- (- column3 column2) (size title2)))
        (write stream title3)))
      (new-line stream)
      (loop for i :: <integer> from 0 below total-size by 2 do
        (let ((last-column 0)) (declare (dylan-type last-column <integer>)))
        (cond ((< (+ i 1) size1)
          (let ((name1 (aref names-and-values1 i))))
          (let ((value1 (aref names-and-values1 (+ i 1)))))
          (let ((value1-label (value-label value1))))
          (write stream name1)
          (write stream spaces :end (+ (- max-name1 (size name1)) inner-spacing))
          (write stream value1-label)
          (setf last-column (+ (+ max-name1 (size value1-label)) inner-spacing))))
        (cond ((< (+ i 1) size2)
          (write stream spaces :end (- column2 last-column))
          (let ((name2 (aref names-and-values2 i))))
          (let ((value2 (aref names-and-values2 (+ i 1)))))
          (let ((value2-label (value-label value2))))
          (write stream name2)
          (write stream spaces :end (+ (- max-name2 (size name2)) inner-spacing))
          (write stream value2-label)
          (setf last-column (+ (+ (+ column2 max-name2) (size value2-label)) inner-spacing))))
        (cond ((< (+ i 1) size3)
          (write stream spaces :end (- column3 last-column))
          (let ((name3 (aref names-and-values3 i))))
          (let ((value3 (aref names-and-values3 (+ i 1)))))
          (let ((value3-label (value-label value3))))
          (write stream name3)
          (write stream spaces :end (+ (- max-name3 (size name3)) inner-spacing))
          (write stream " ")
          (write stream value3-label)))
        (new-line stream))))
  (format stream "Label:    %=
"
         (or (window-label handle) ""))
  (format stream "Handle:   %s
"
         (number-to-hex-string (pointer-address handle)))
  (format stream "Type:     %s
"
         (window-class-description handle))
  (format stream "Class:    %s
"
         (window-class-name handle))
  (format stream "
")
  (multiple-value-bind (style ext-style) (window-raw-styles handle))
  (let ((title1 (format-to-string "Styles: [%s]"
                       (number-to-hex-string style)))))
  (let ((title2 (format-to-string "Extended styles: [%s]"
                       (number-to-hex-string ext-style)))))
  (let ((title3 (format-to-string "%s styles:"
                       (window-class-name handle)))))
  (print-names-and-values
    title1 (window-styles handle)
     title2 (window-extended-styles handle)
     title3 (window-class-styles handle)))
