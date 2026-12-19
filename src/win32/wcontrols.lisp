;;; Module:    win32-duim
;;; Synopsis:  Win32 common controls
;;; Author:    Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some magic Win32 constants

;---*** All of the following should be computed
(defconstant $progress-bar-min-width 50 (declare (dylan-type $progress-bar-min-width <integer>)))
(defconstant $progress-bar-height 18 (declare (dylan-type $progress-bar-height <integer>)))

(defconstant $tab-control-border 2 (declare (dylan-type $tab-control-border <integer>)))   ; in dialog units

(defconstant $slider-page-size 4 (declare (dylan-type $slider-page-size <integer>)))
(defconstant $slider-min-length 50 (declare (dylan-type $slider-min-length <integer>)))  ; in pixels
(defconstant $slider-min-breadth 30 (declare (dylan-type $slider-min-breadth <integer>)))  ; in pixels

(defconstant $list-view-minimum-visible-lines 3 (declare (dylan-type $list-view-minimum-visible-lines <integer>)))
(defconstant $list-view-default-visible-lines 10 (declare (dylan-type $list-view-default-visible-lines <integer>)))
(defconstant $list-view-extra-height 2 (declare (dylan-type $list-view-extra-height <integer>)))

(defconstant $tree-view-minimum-visible-lines 3 (declare (dylan-type $tree-view-minimum-visible-lines <integer>)))
(defconstant $tree-view-default-visible-lines 10 (declare (dylan-type $tree-view-default-visible-lines <integer>)))
(defconstant $tree-view-extra-height 2 (declare (dylan-type $tree-view-extra-height <integer>)))

(defconstant $status-bar-border 1 (declare (dylan-type $status-bar-border <integer>)))   ; in pixels
(defconstant $status-bar-spacing 4 (declare (dylan-type $status-bar-spacing <integer>)))   ; in pixels

(defconstant $spin-box-spacing 0 (declare (dylan-type $spin-box-spacing <integer>)))
(defconstant $up-down-control-width 12 (declare (dylan-type $up-down-control-width <integer>)))


;/ Win32 common controls

(defconstant $kernel32 "KERNEL32")
(defconstant $createactctx "CreateActCtxA")
(defconstant $activateactctx "ActivateActCtx")

;---*** NOTE: Be sure to change this whenever the DLL name is changed (e.g., when released)
(defconstant $me "DXWDUIM")

(defmethod initialize-common-controls
    ((_port <win32-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (%common-controls-initialized? _port)
    (let ((kernel32 (getmodulehandle $kernel32))) (declare (dylan-type kernel32 <hmodule>)))
    (cond ((not (null-handle? kernel32))
      (let ((fcreateactctx (getprocaddress kernel32 $createactctx))) (declare (dylan-type fcreateactctx <c-function-pointer>)))
      (let ((factivateactctx (getprocaddress kernel32 $activateactctx))) (declare (dylan-type factivateactctx <c-function-pointer>)))
      ; If support for activation contexts is present, establish and activate a context
      ; which enables the use of Windows XP visual styles in common controls using the
      ; manifest embedded as a resource in the DUIM DLL...
      (cond ((and (not (null-pointer? fcreateactctx)) (not (null-pointer? factivateactctx)))
        (with-stack-structure act :: <pactctx>
          (with-stack-structure modulename :: <lpstr> :size (+ $max-path 1)
            (getmodulefilename (null-handle <hmodule>) modulename $max-path)
            (setf (cbsize-value act) (safe-size-of <actctx>))
            (setf (dwflags-value act) (logior $actctx-flag-resource-name-valid
                                        $actctx-flag-hmodule-valid))
            (setf (lpsource-value act) modulename)
            (setf (lpresourcename-value act) (makeintresource 2))
            (setf (hmodule-value act) (getmodulehandle $me))
            (let ((hactctx (createactctx fcreateactctx act))) (declare (dylan-type hactctx <handle>)))
            (cond ((not (null-handle? hactctx))
              (funcall ;---*** Should we save the activation handle & cookie and deactivate on exit?
              activateactctx factivateactctx hactctx)))))))))
    (initcommoncontrols)
    (setf (%common-controls-initialized? _port) t)))

(defclass <win32-control-mixin> (<win32-gadget-mixin>) () (declare (dylan-modifiers open abstract)))

(defmethod do-make-mirror
    ((_port <win32-port>) (gadget <win32-control-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <window-mirror>)))
  (initialize-common-controls _port)
  (next-method))


;/ Progress controls

(defclass <win32-progress-bar>
    (<win32-control-mixin>
     <progress-bar>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <progress-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-progress-bar> nil))

(define-domain make sealed singleton (<win32-progress-bar>))
(define-domain initialize sealed <win32-progress-bar>)

(defmethod make-gadget-control
    ((gadget <win32-progress-bar>)
     (parent <hwnd>)
     (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     $progress-class
                     ""
                     options
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (PROGRESS_CLASS)" handle)
  handle)

(defmethod note-mirror-created
    ((gadget <win32-progress-bar>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-progress-bar gadget))

(defmethod do-compose-space
    ((gadget <win32-progress-bar>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  (let ((height $progress-bar-height)))
  (let ((min-width $progress-bar-min-width)))
  (let ((width (max min-width (or width 0)))))
  (make <space-requirement>
       :width width :min-width min-width :max-width $fill
       :height height))

#|
//---*** Why does this method not work?
define sealed method do-compose-space
    (gadget :: <win32-progress-bar>, #key width, height)
 => (space-requirement :: <space-requirement>)
  let min-width  = $progress-bar-min-width;
  let max-width  = $fill;
  // Status bars look nice if they have the same height as a text field
  let min-height = $progress-bar-min-height;
  let max-height = $fill;
  let width  = constrain-size(width  | min-width,  min-width,  max-width);
  let height = constrain-size(height | $progress-bar-height, min-height, max-height);
  make(<space-requirement>,
       width:  width,  min-width:  min-width,  max-width:  max-width,
       height: height, min-height: height,     max-height: height)
end method do-compose-space;
|#

(defmethod update-progress-bar
    ((gadget <win32-progress-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror gadget))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((_port (port gadget))))
    (let ((value (gadget-value gadget))))
    (let ((progress-range (gadget-value-range gadget))))
    (let ((first-value (aref progress-range 0))))
    (let ((range-increment (cond ((<= (size progress-range) 1) 1) (t (- (aref progress-range 1) first-value))))))
    (let ((pos (floor/ (- value first-value) range-increment))))
    (let ((min-value 0)))
    (let ((max-value (max min-value (- (size progress-range) 1)))))
    (sendmessage handle $pbm-setrange 0 (makelparam min-value max-value))
    (sendmessage handle $pbm-setpos pos 0)))

(defmethod note-gadget-value-changed
    ((gadget <win32-progress-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-progress-bar gadget))


;/ Sliders

(defclass <win32-slider>
    (<win32-control-mixin>
     <slider>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <slider>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-slider> nil))

(define-domain make sealed singleton (<win32-slider>))
(define-domain initialize sealed <win32-slider>)

(defmethod make-gadget-control
    ((gadget <win32-slider>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((ticks? (slider-tick-marks gadget))))
  (let ((handle (createwindowex (gadget-extended-options gadget :default-border? nil)
                     $trackbar-class
                     ""
                     (%logior options
                             (cond ((sheet-tab-stop? gadget) (%logior $ws-group $ws-tabstop)) (t 0))
                             (dylan-select gadget-orientation (gadget)
                               :|horizontal| => $tbs-horz
                               :|vertical| => $tbs-vert)
                             (cond (ticks? $tbs-autoticks) (t 0)))
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (TRACKBAR_CLASS)" handle)
  handle)

(defmethod note-mirror-created
    ((gadget <win32-slider>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-slider-mirror gadget))

(defmethod do-compose-space
    ((gadget <win32-slider>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  (dylan-select gadget-orientation (gadget)
    :|horizontal| =>
      (let ((min-width $slider-min-length)))
      (let ((min-height $slider-min-breadth)))
      (let ((width (constrain-size (or width min-width) min-width $fill))))
      (make <space-requirement>
           :width width :height min-height
           :min-width min-width :min-height min-height
           :max-width $fill :max-height min-height)
    :|vertical| =>
      (let ((min-width $slider-min-breadth)))
      (let ((min-height $slider-min-length)))
      (let ((height (constrain-size (or height min-height) min-height $fill))))
      (make <space-requirement>
           :width min-width :height height
           :min-width min-width :min-height min-height
           :max-width min-width :max-height $fill)))

;--- Maybe this should be in DUIM-Gadgets?
(defmethod range-gadget-adjusted-contents
    ((gadget <range-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <integer>) (min <integer>) (max <integer>)))
  (let ((value (gadget-value gadget))))
  (let ((value-range (gadget-value-range gadget))))
  (let ((first-value (aref value-range 0))))
  (let ((range-increment (cond ((<= (size value-range) 1) 1) (t (- (aref value-range 1) first-value))))))
  (let ((pos (floor/ (- value first-value) range-increment))))
  (let ((min 0)))
  (let ((max (- (size value-range) 1))))
  (values pos min max))

(defmethod update-slider-mirror
    ((gadget <win32-slider>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle gadget))) (declare (dylan-type handle (false-or <hwnd>))))
  (when handle
    (multiple-value-bind (pos min max) (range-gadget-adjusted-contents gadget))
    (sendmessage handle $tbm-setrange $true (makelong min max))
    (sendmessage handle $tbm-setpos $true pos)
    (let ((tick-marks (slider-tick-marks gadget))))
    (when tick-marks
      (sendmessage handle $tbm-setticfreq tick-marks pos))))

(defmethod note-gadget-value-changed
    ((gadget <win32-slider>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-slider-mirror gadget))

(defmethod note-gadget-value-range-changed
    ((gadget <win32-slider>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-slider-mirror gadget))

(defmethod handle-scrolling
    ((gadget <win32-slider>)
     (scroll-code <integer>) (position <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (block return
    (let ((value-range (gadget-value-range gadget))))
    (dylan-select scroll-code
      $tb-thumbtrack =>
        (multiple-value-bind (min-pos max-pos) (values 0 (- (size value-range) 1)))
        (when (and (>= position min-pos) (<= position max-pos))
          (distribute-value-changing-callback gadget (aref value-range position)))
      $tb-thumbposition =>
        (multiple-value-bind (min-pos max-pos) (values 0 (- (size value-range) 1)))
        (when (and (>= position min-pos) (<= position max-pos))
          (distribute-value-changed-callback gadget (aref value-range position)))
      $tb-pageup =>
        (handle-slider-increment gadget (- $slider-page-size))
      $tb-pagedown =>
        (handle-slider-increment gadget $slider-page-size)
      $tb-lineup =>
        (handle-slider-increment gadget -1)
      $tb-linedown =>
        (handle-slider-increment gadget 1)
      $tb-bottom =>
        (let ((position (- (size value-range) 1))))
        (distribute-value-changed-callback gadget (aref value-range position))
      $tb-top =>
        (let ((position 0)))
        (distribute-value-changed-callback gadget (aref value-range position))
      otherwise =>
        (return nil))
    t))

(defmethod handle-slider-increment
    ((gadget <win32-slider>) (increment <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((old-value (gadget-value gadget))))
  (let ((value-range (gadget-value-range gadget))))
  (let ((pos (position value-range old-value :test =))))
  (let ((last-pos (- (size value-range) 1))))
  (let ((pos (max 0 (min (+ pos increment) last-pos)))))
  (when (not (equal pos last-pos))
    (let ((value (aref value-range pos))))
    (distribute-value-changed-callback gadget value)))


;/ Tool bars

;---*** Someday we should do these for real!

(defclass <win32-tool-bar>
    (<tool-bar> <single-child-wrapping-pane>) ((dylan-slot
  ;--- The way we do this separator stuff is just loathsome...
  sealed slot tool-bar-decoration :: <sheet>) (dylan-slot
  sealed slot %separator :: false-or (<separator>) = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <tool-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-tool-bar> nil))

(define-domain make sealed singleton (<win32-tool-bar>))
(define-domain initialize sealed <win32-tool-bar>)

(defmethod initialize
    ((gadget <win32-tool-bar>) &key :frame-manager framem) (declare (dylan-results))
  (next-method)
  (let ((framem (or framem (port-default-frame-manager (default-port))))))
  (with-frame-manager framem
    (setf (%separator gadget) (make <separator>))
    (setf (tool-bar-decoration gadget)
      (vertically :spacing 2
           (%separator gadget)
           gadget))))

; When we map a tool-bar, we also map its enclosing decoration.
; This manages to avoid an infinite loop because Silica is careful
; not to map any sheet that is already mapped.
(defmethod note-sheet-mapped ((gadget <win32-tool-bar>)) (declare (dylan-results))
  (next-method)
  (when (sheet-direct-mirror (%separator gadget))
    (setf (sheet-mapped? (tool-bar-decoration gadget)) t)))

; Ditto, for unmapping
(defmethod note-sheet-unmapped ((gadget <win32-tool-bar>)) (declare (dylan-results))
  (next-method)
  (when (sheet-direct-mirror (%separator gadget))
    (setf (sheet-mapped? (tool-bar-decoration gadget)) nil)))


;/ Status bars

(defclass <win32-status-bar>
    (<win32-control-mixin>
     <status-bar>
     <row-layout>) ((dylan-slot
  sealed slot status-bar-simple? :: <boolean> = nil ,
    :setter %simple?-setter) (dylan-slot
  slot status-bar-simple-text :: <string> = "") (dylan-slot
  keyword :border = $status-bar-border) (dylan-slot
  keyword :spacing = $status-bar-spacing) (dylan-slot
  keyword :y-alignment = :|center|)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <status-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-status-bar> nil))

(define-domain make sealed singleton (<win32-status-bar>))
(define-domain initialize sealed <win32-status-bar>)

(defmethod make-gadget-control
    ((gadget <win32-status-bar>)
     (parent <hwnd>)
     (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (createwindowex (gadget-extended-options gadget :default-border? nil)
                     $statusclassname
                     ""
                     (%logior options $sbars-sizegrip)
                     0 0 0 0
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (STATUSCLASSNAME)" handle)
  handle)

(defmethod do-compose-space
    ((gadget <win32-status-bar>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  ; We want a little extra width to keep the final field from being
  ; obscured by the resize grip
  (let ((extra-width (getsystemmetrics $sm-cxvscroll))) (declare (dylan-type extra-width <integer>)))
  (let ((space-req (next-method gadget
                              :width (and width (- width extra-width))
                              :height height))))
  (space-requirement+ gadget space-req
                     :width extra-width :min-width extra-width :max-width extra-width))

;---*** We should be more careful that the height is set up right, taking
;---*** into account borders etc.
(defmethod do-allocate-space
    ((gadget <win32-status-bar>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((extra-width (getsystemmetrics $sm-cxvscroll))) (declare (dylan-type extra-width <integer>)))
  (funcall ; Do the usual allocation on the child sheets, but don't let them
  ; use the extra space we need for the resize grip
  next-method gadget (- width extra-width) height)
  (let ((handle (window-handle gadget))))
  (let ((children (sheet-children gadget))))
  ; The idea here is to allocate a new part at the end if the final
  ; field is not a label, otherwise we stretch out the final label
  (let ((final-child (last children))))
  (let ((final-label? (instance? final-child <label>))))
  (let ((n-children (size children))) (declare (dylan-type n-children <integer>)))
  (let ((n-parts (+ n-children (cond (final-label? 0) (t 1))))) (declare (dylan-type n-parts <integer>)))
  (with-stack-structure widths :: <c-unsigned-int*> :element-count n-parts
    (let ((min-height 0)) (declare (dylan-type min-height <integer>)))
    (let ((final-x 0)) (declare (dylan-type final-x <integer>)))
    (duim-debug-message "Laying out %=:" gadget)
    (loop for i :: <integer> from 0 below n-children ,
         child in children do
      (multiple-value-bind (left top right bottom) (sheet-device-edges child))
      (ignore left)
      (setf min-height (max min-height (- bottom top)))
      (setf final-x right)
      (duim-debug-message "  part %d has right edge at %d" i right)
      (setf (pointer-value widths :index i) right))
    (setf (funcall ; Allocate a little extra space so the size grip doesn't
    ; overlap the final part
    pointer-value widths :index (- n-parts 1)) (+ final-x extra-width))
    (inc! min-height (* $status-bar-border 2))
    (duim-debug-message "  fixed height %d" min-height)
    (sendmessage handle $sb-setminheight min-height 0)
    (sendmessage handle $sb-setparts n-parts (pointer-address widths)))
  (cond (final-label?
    ; If the last child needs the extra space, extend it
    (multiple-value-bind (w h) (sheet-size final-child))
    (set-sheet-size final-child (+ w extra-width) h))
  (t
    (funcall ; Otherwise, ensure the part that holds the size grip has no border
    sendmessage handle $sb-settext
                (%logior (- n-parts 1) $sbt-noborders)
                (pointer-address $empty-c-string))))
  ; Remove the borders for the non-label parts
  (loop for i :: <integer> from 0 below n-children ,
       child in children do
    (unless (instance? child <label>)
      (sendmessage handle $sb-settext
                  (%logior i $sbt-noborders)
                  (pointer-address $empty-c-string)))))

(defclass <status-label-mirror> (<win32-mirror>) ((dylan-slot
  sealed slot status-label-status-bar :: <status-bar> ,
    :required-init-keyword :status-bar) (dylan-slot
  sealed slot status-label-part-number :: <integer> ,
    :required-init-keyword :part-number)))

(defmethod make-sheet-mirror
    ((status-bar <win32-status-bar>) (gadget <win32-label>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <status-label-mirror>)))
  (let ((children (sheet-children status-bar))))
  (let ((part-number (or (position children gadget)
      (error "Gadget %= not a direct child of status bar %="
              gadget status-bar)))))
  (make <status-label-mirror>
       :sheet gadget
       :status-bar status-bar
       :part-number part-number))

(defmethod update-mirror-label
    ((gadget <win32-label>) (mirror <status-label-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((status-bar (status-label-status-bar mirror))))
  (let ((primary-label (status-bar-label-pane status-bar))))
  (let ((label (cond ((and (status-bar-simple? status-bar) (equal gadget primary-label))
        (status-bar-simple-text status-bar))
      (t
        (defaulted-gadget-label gadget))))))
  (let ((label (cond ((instance? label <string>) label) (t "")))) (declare (dylan-type label <string>)))
  (let ((handle (window-handle status-bar))))
  (let ((part-number (status-label-part-number mirror))))
  (with-c-string (equal c-string label)
    (sendmessage handle $sb-settext
                (%logior part-number 0)
                (pointer-address c-string))
    (updatewindow handle)))


;/ Simple status bars

;--- Note that this protocol isn't part of DUIM, it is just used
;--- to show the documentation for the currently highlighted menu.
(defmethod status-bar-simple?-setter
    ((simple? <boolean>) (gadget <win32-status-bar>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (simple? <boolean>)))
  (when (not (equal (status-bar-simple? gadget) simple?))
(setf (%simple? #|---*** This doesn't work, so let's just fix up the label by hand
    let handle = window-handle(gadget);
    duim-debug-message("Making %= simple status bar %=", gadget, simple?);
    SendMessage(handle, $SB-SIMPLE, if (simple?) $true else $false end, 0);
|#
    gadget) simple?)
    (funcall ;--- The following code is just a hack because the $SB-SIMPLE stuff
    ;--- doesn't work (why?)
    update-status-bar-label gadget))
  simple?)

(defmethod status-bar-simple-label-setter
    ((label <string>) (gadget <win32-status-bar>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (label <string>)))
  (let ((handle (window-handle gadget))))
  (setf (%simple? gadget) t)
  (setf (status-bar-simple-text gadget) label)
(funcall #|---*** The simple label code doesn't work for some reason
  with-c-string (c-string = label)
    duim-debug-message("Setting simple label for %= to '%s'", gadget, label);
    SendMessage(handle, $WM-SETTEXT, 255, pointer-address(c-string));
    UpdateWindow(handle)
  end;
|#
  //--- The following code is just a hack because the $SB-SIMPLE stuff
  //--- doesn't seem to work (why?)
  update-status-bar-label gadget)
  label)

;---*** This shouldn't be needed if we could get $SB-SIMPLE to work
(defun update-status-bar-label
    ((gadget <win32-status-bar>)) (declare (dylan-results))
  (let ((label (status-bar-label-pane gadget))))
  (let ((mirror (and label (sheet-direct-mirror label)))))
  (and mirror (update-mirror-label label mirror)))

(defmethod frame-status-bar-simple?-setter
    ((simple? <boolean>) (frame <frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (simple? <boolean>)))
  (let ((status-bar (frame-status-bar frame))))
  (when status-bar
    (setf (status-bar-simple? status-bar) simple?))
  simple?)

; Note: this is open to allow methods to be added for OLE support
(defgeneric update-frame-documentation
    ((frame <frame>) (documentation (false-or <string>))) (declare (dylan-modifiers open))) (=>)

(defmethod update-frame-documentation
    ((frame <frame>) (documentation (false-or <string>))) (declare (dylan-results))
  (let ((status-bar (frame-status-bar frame))))
  (when status-bar
    (cond (documentation
      (setf (status-bar-simple-label status-bar) (or documentation "")))
    (t
      (setf (status-bar-simple? status-bar) nil)))))


;/ Tab controls

; Tab controls are unusual among mirrored gadgets in that they can have as
; children ordinary DUIM sheets.
;--- For now, proper repainting of tab control pages only works if each page
;--- is mirrored; this is mostly OK because, e.g., <drawing-pane> is mirrored.
;--- Consider parenting the pages into a drawing pane to fix this?
(defclass <win32-tab-control>
    (<win32-control-mixin>
     <win32-layout-gadget-mixin>
     <tab-control>
     <single-child-composite-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <tab-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-tab-control> nil))

(define-domain make sealed singleton (<win32-tab-control>))
(define-domain initialize sealed <win32-tab-control>)

(defmethod initialize
    ((pane <win32-tab-control>) &key :frame-manager framem) (declare (dylan-modifiers sealed))
  (next-method)
  (let ((pages (tab-control-pages pane))))
  (setf (sheet-child pane) (make <stack-layout> :children pages))
  (tab-control-map-page pane))

(defmethod make-gadget-control
    ((gadget <win32-tab-control>)
     (parent <hwnd>)
     (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     $wc-tabcontrol
                     ""
                     (funcall ;---*** Add $TCS-BOTTOM if 'tab-control-tabs-position' is #"bottom"
                     %logior options
                             (cond ((sheet-tab-stop? gadget) (%logior $ws-group $ws-tabstop)) (t 0)))
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (WC_TABCONTROL)" handle)
  handle)

(defmethod note-mirror-created
    ((pane <win32-tab-control>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (create-tab-control-pages pane mirror))

(defmethod create-tab-control-pages
    ((pane <win32-tab-control>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (let ((labels (tab-control-labels pane))))
  (with-stack-structure item :: <lptc-itema>
    (loop for page-number :: <integer> from 0 below size (labels) ,
         label in labels do
      (setf (mask-value item) $tcif-text)
      (with-c-string (equal c-string label)
        (setf (psztext-value item) c-string)
        (sendmessage handle $tcm-insertitem page-number
                    (pointer-address item)))))
  (update-selected-tab pane mirror))

(defmethod update-selected-tab
    ((pane <win32-tab-control>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (let ((page (tab-control-current-page pane))))
  (let ((index (position (tab-control-pages pane) page))))
  (when index
    (sendmessage handle $tcm-setcursel index 0)))

(defmethod note-pages-changed
    ((pane <win32-tab-control>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (let ((old-page (tab-control-mapped-page pane))))
  (let ((new-page (tab-control-current-page pane))))
  (let ((swap-page? (not (eq old-page new-page)))))
  (when (and swap-page? old-page)
    (setf (sheet-withdrawn? old-page) t))
  (let ((stack (sheet-child pane))) (declare (dylan-type stack <stack-layout>)))
  (setf (sheet-children stack) (tab-control-pages pane))
  (funcall ;---*** This is surely too aggressive, but seems to be needed
  ;---*** to get things layed out right
  invalidate-space-requirements stack)
  (when (sheet-attached? stack)
    (relayout-parent stack)
    (funcall ;---*** Can this be removed if we fix 'set-sheet-edges'?
    update-all-mirror-positions stack))
  (when mirror
    (let ((handle (window-handle mirror))))
    (sendmessage handle $tcm-deleteallitems 0 0)
    (create-tab-control-pages pane mirror))
  (and swap-page? (tab-control-map-page pane)))

(defmethod tab-control-mapped-page
    ((pane <win32-tab-control>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (page (false-or <sheet>))))
  (let ((stack (sheet-child pane))) (declare (dylan-type stack <stack-layout>)))
  (stack-layout-mapped-page stack))

(defmethod tab-control-map-page
    ((pane <win32-tab-control>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((new-page (tab-control-current-page pane))))
  (let ((stack (sheet-child pane))) (declare (dylan-type stack <stack-layout>)))
  (setf (stack-layout-mapped-page stack) new-page)
  (when (and new-page (sheet-mapped? new-page))
    ; If nothing has the focus, try to set the focus now
    (when (equal (getfocus) $null-hwnd)
      (let ((frame (sheet-frame new-page))))
      (let ((focus (or (page-initial-focus new-page) (find-child-for-focus pane)))))
      (and frame (setf (frame-input-focus frame) focus)))))

(defmethod note-gadget-value-changed
    ((pane <win32-tab-control>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror pane))))
  (and mirror (update-selected-tab pane mirror))
  (tab-control-map-page pane))

(defmethod do-compose-space
    ((pane <win32-tab-control>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  (multiple-value-bind (tabs-width tabs-height) (tab-control-tabs-size pane))
  (ignore tabs-height)
  (multiple-value-bind (extra-width extra-height) (tab-control-extra-space pane :width width :height height))
  (let ((layout-width (and width (- width extra-width)))))
  (let ((layout-height (and height (- height extra-height)))))
  (let ((stack (sheet-child pane))) (declare (dylan-type stack <stack-layout>)))
  (let ((space-req (compose-space stack :width layout-width :height layout-height))))
  (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components (or stack pane) space-req))
  (let ((min-width (max (+ w- extra-width) tabs-width))))
  (let ((max-width $fill)))       ; was 'min(w+ + extra-width, min-width)'
  (let ((min-height (+ h- extra-height))))
  (let ((max-height $fill)))       ; was 'min(h+ + extra-height, min-height)'
  (let ((best-width (constrain-size (+ w extra-width) min-width max-width))))
  (let ((best-height (constrain-size (+ h extra-height) min-height max-height))))
  (make <space-requirement>
       :width best-width :min-width min-width :max-width max-width
       :height best-height :min-height min-height :max-height max-height))

(defmethod tab-control-tabs-size
    ((pane <win32-tab-control>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((handle (window-handle pane))))
  ; We get the right and bottom coordinates of the right-most tab
  ; to work out the width and height of the whole set.
  (with-stack-structure rect :: <lprect>
    (let ((last-index (- (size (tab-control-pages pane)) 1))))
    (sendmessage handle $tcm-getitemrect last-index (pointer-address rect))
    (let ((width (right-value rect))))
    (let ((height (bottom-value rect))))
    (values width height)))

(defmethod tab-control-extra-space
    ((pane <win32-tab-control>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((framem (frame-manager pane))))
  (let ((handle (window-handle pane))))
  (let ((border*2 (* (win32-dialog-x-pixels framem $tab-control-border) 2))))
  (with-stack-structure rect :: <lprect>
    (setf width (or width 100))
    (setf height (or height 100))
    (setf (left-value rect) 0)
    (setf (top-value rect) 0)
    (setf (right-value rect) width)
    (setf (bottom-value rect) height)
    (sendmessage handle $tcm-adjustrect $true (pointer-address rect))
    (let ((extra-width (- (- (right-value rect) (left-value rect)) width))))
    (let ((extra-height (- (- (bottom-value rect) (top-value rect)) height))))
    (values (+ extra-width border*2) (+ extra-height border*2))))

(defmethod do-allocate-space
    ((pane <win32-tab-control>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((stack (sheet-child pane))) (declare (dylan-type stack <stack-layout>)))
  (multiple-value-bind (left top right bottom) (tab-control-child-edges pane width height))
  (let ((available-width (- right left))))
  (let ((available-height (- bottom top))))
  (let ((space-req (compose-space stack :width available-width :height available-height))))
  (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components stack space-req))
  (set-sheet-edges stack left top (+ left w) (+ top h)))

(defmethod tab-control-child-edges
    ((pane <win32-tab-control>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (let ((framem (frame-manager pane))))
  (let ((handle (window-handle pane))))
  (let ((border (win32-dialog-x-pixels framem $tab-control-border))))
  (with-stack-structure rect :: <lprect>
    (setf (left-value rect) 0)
    (setf (top-value rect) 0)
    (setf (right-value rect) width)
    (setf (bottom-value rect) height)
    (sendmessage handle $tcm-adjustrect $false (pointer-address rect))
    (let ((left (+ (left-value rect) border))))
    (let ((top (+ (top-value rect) border))))
    (let ((right (- (right-value rect) border))))
    (let ((bottom (- (bottom-value rect) border))))
    (values left top right bottom)))

(defmethod handle-notify
    ((pane <win32-tab-control>) (mirror <window-mirror>)
     (wparam <wparam-type>) (lparam <lparam-type>)
     (id <integer>) (code <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore wparam lparam)
  (dylan-select code
    $ttn-needtext =>
      (let ((ttt (make <lptooltiptext> :address lparam))))
      ;---*** How do we know how big the text buffer is?  Also how do
      ;---*** we know which tab is being queried?
      nil
    $tcn-selchange =>
      (let ((handle (window-handle mirror))))
      (let ((page-number (sendmessage handle $tcm-getcursel 0 0))))
      (duim-debug-message "Selected tab page %d in %=" page-number pane)
      (let ((page (aref (tab-control-pages pane) page-number))))
      (setf (gadget-value pane :do-callback? t) (funcall (gadget-value-key pane) page))
      t
    $tcn-keydown =>
      (when (gadget-key-press-callback pane)
        (let ((keydown (make <lptc-keydown> :address lparam))) (declare (dylan-type keydown <lptc-keydown>)))
        (let ((vkey (wvkey-value keydown))) (declare (dylan-type vkey <integer>)))
        (let ((keysym (virtual-key->keysym vkey))))
        (distribute-key-press-callback pane keysym)
        t)
    otherwise =>
      (next-method)))


;/ Up-down controls

(defclass <win32-up-down-control>
    (<win32-control-mixin>
     <oriented-gadget-mixin>
     <range-gadget-mixin>
     <basic-value-gadget>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-up-down-control>))
(define-domain initialize sealed <win32-up-down-control>)

(defmethod make-gadget-control
    ((gadget <win32-up-down-control>)
     (parent <hwnd>)
     (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((horizontal? (eq (gadget-orientation gadget) :|horizontal|))))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     $updown-class
                     ""
                     (%logior $uds-arrowkeys $uds-wrap $uds-autobuddy
                             (cond (horizontal? $uds-horz) (t 0))
                             options)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (UPDOWN_CLASS)" handle)
  handle)

(defmethod update-gadget-mirror
    ((gadget <win32-up-down-control>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (multiple-value-bind (pos min max) (range-gadget-adjusted-contents gadget))
  (sendmessage handle $udm-setrange 0 (makelong max min))
  (sendmessage handle $udm-setpos 0 pos))

(defmethod note-mirror-created
    ((gadget <win32-up-down-control>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-gadget-mirror gadget mirror))

(defmethod do-compose-space
    ((gadget <win32-up-down-control>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  (funcall ;--- We may want to do something smarter than this!
  default-space-requirement gadget :width width :height height))

(defmethod handle-scrolling
    ((gadget <win32-up-down-control>)
     (scroll-code <integer>) (position <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((handle (window-handle gadget))))
  (let ((value-range (gadget-value-range gadget))))
  (let ((value (sendmessage handle $udm-getpos 0 0))))
  (let ((position (loword value))))
  (let ((error (hiword value))))
  (funcall ;---*** This always returns 1, are we doing something wrong?
  ; unless (zero?(error)) report-error("UDM_GETPOS", error: error) end;
  distribute-value-changed-callback gadget (aref value-range position))
  t)


;/ Spin boxes

; Wraps up a text field and an up-down control
(defclass <win32-spin-box>
    (<spin-box>
     <single-child-wrapping-pane>) ((dylan-slot
  sealed slot %text-field :: <text-field>) (dylan-slot
  sealed slot %up-down-control :: <win32-up-down-control>)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <spin-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-spin-box> nil))

(define-domain make sealed singleton (<win32-spin-box>))
(define-domain initialize sealed <win32-spin-box>)

(defmethod initialize
    ((gadget <win32-spin-box>)
     &key documentation
          width min-width max-width height min-height max-height) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((enabled? (gadget-enabled? gadget))))
  (let ((text-field (make <text-field>
           ; Pass along the space requirement to the text field
           :width (and width (- width $up-down-control-width))
           :min-width (and min-width (- min-width $up-down-control-width))
           :max-width (and max-width (- max-width $up-down-control-width))
           :height height :min-height min-height :max-height max-height
           ; Pass along the documentation to the text field, too
           :documentation documentation
           ;---*** Need to handle value-changed and activate callbacks
           :enabled? enabled?))))
  (let ((up-down-control (make <win32-up-down-control>
           :orientation :|vertical|
           :enabled? enabled?
           :width $up-down-control-width :fixed-width? t
           ; We equalize the heights of the up-down control and the text field
           ; in the layout below, so ensure the up-down control is smaller
           :height 1 :fixed-height? t
           :value-changed-callback
             (lambda (up-down-control)
               (let ((value (gadget-value up-down-control))))
               (setf (gadget-selection gadget :do-callback? t) (vector value)))))))
  (setf (%up-down-control gadget) up-down-control)
  (setf (%text-field gadget) text-field)
  (next-method)
  (update-win32-spin-box gadget)
  (setf (sheet-child gadget)
    (horizontally :x-spacing $spin-box-spacing
                     :fixed-height? t :equalize-heights? t
         text-field
         up-down-control)))

(defmethod update-win32-spin-box
    ((gadget <win32-spin-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((value (gadget-value gadget))))
  (let ((n-items (size (gadget-items gadget)))))
  (let ((selection (gadget-selection gadget))))
  (let ((up-down-control (%up-down-control gadget))))
  (setf (gadget-value-range up-down-control) (range :from 0 :below n-items))
  (setf (gadget-value up-down-control) (and (not (empty? selection)) (aref selection 0)))
  (setf (gadget-value (%text-field gadget)) (gadget-label gadget)))

(defmethod note-gadget-selection-changed
    ((gadget <win32-spin-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-win32-spin-box gadget))

(defmethod note-gadget-enabled
    (client (gadget <win32-spin-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (gadget-enabled? (%up-down-control gadget)) t)
  (setf (gadget-enabled? (%text-field gadget)) t))

(defmethod note-gadget-disabled
    (client (gadget <win32-spin-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (gadget-enabled? (%up-down-control gadget)) nil)
  (setf (gadget-enabled? (%text-field gadget)) nil))


;/ List and table controls

; On Windows, list and table controls are implemented using the
; same underlying Windows common control, the List View
(defclass <win32-list-view-mixin>
    (<win32-subclassed-gadget-mixin>
     <win32-control-mixin>
     <collection-gadget>) ((dylan-slot
  sealed constant slot %items :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  ; These next three are for maintaining the List View's image list
  sealed constant slot %icons :: <object-table> = make (<table>)) (dylan-slot
  sealed slot %small-icons :: false-or (<himagelist>) = nil) (dylan-slot
  sealed slot %large-icons :: false-or (<himagelist>) = nil) (dylan-slot
  sealed slot %always-show-selection? :: <boolean> = nil ,
    :init-keyword :always-show-selection?)))

(defmethod make-gadget-control
    ((pane <win32-list-view-mixin>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  ;--- Nothing in the world seems to get list controls to obey
  ;--- $LVM-SETCOLUMN to set the column width, so just make the
  ;--- control very wide initially.  Layout will fix it up.
  (when (and (and (and (equal x 0) (equal y 0)) (equal width 100)) (equal height 100))
    (setf width 1000))
  (let ((handle (createwindowex (gadget-extended-options pane)
                     $wc-listview
                     ""
                     (win32-list-view-options pane options)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindow (List View)" handle)
  (sendmessage handle $lvm-setcolumnwidth -1 $lvscw-autosize)
  handle)

(defgeneric win32-list-view-options
    ((pane <win32-list-view-mixin>) (options <options-type>)))
 (=> options :: <options-type>)

(defmethod destroy-mirror
    ((_port <win32-port>) (pane <win32-list-view-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (%small-icons pane)
    (imagelist-destroy (%small-icons pane))
    (setf (%small-icons pane) nil))
  (when (%large-icons pane)
    (imagelist-destroy (%large-icons pane))
    (setf (%large-icons pane) nil))
  (release-images (%icons pane))
  (setf (funcall ; Unmirrored list views always have no items, we only make them
  ; when they are mirrored.  Clearing them here reduces confusion when
  ; we later try to mirror this same gadget again.
  size (%items pane)) 0)
  (next-method))

; Build the items for the first time when the sheet is fully attached
(defmethod note-sheet-attached
    ((pane <win32-list-view-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (note-gadget-items-changed pane)
  (note-gadget-selection-changed pane))

(defmethod update-gadget
    ((pane <win32-list-view-mixin>)) (declare (dylan-results))
  (funcall ; No, we don't call 'next-method' here!
  update-list-view-items pane :force? t))

(defmethod note-gadget-items-changed
    ((pane <win32-list-view-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-list-view-items pane :force? nil))

(defmethod update-list-view-items
    ((pane <win32-list-view-mixin>) &key (force? nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((items (%items pane))))
    (let ((objects (gadget-items pane))))
    (let ((test (gadget-test pane))))
    ; The existing size is given by 'n-items', the new size by 'n-objects'
    (let ((n-items (size items))) (declare (dylan-type n-items <integer>)))
    (let ((n-objects (size objects))) (declare (dylan-type n-objects <integer>)))
    (let ((selection (choose (rcurry < n-objects) (gadget-selection pane)))))
    (dylan-case
      (or (equal n-objects n-items)
      (and (> n-objects n-items) (<= n-objects (* n-items 1.25)))) =>
        ; Adding either zero or a few more items
        ; The idea of the following code is to insert just enough
        ; new items -- preferably in the right place -- to make the
        ; set of items as long as the set of objects, then update
        ; the remaining items in place as needed.  This makes it
        ; pretty fast to insert just a few new items into any
        ; part of a much larger set of items.
        (let ((delta (- n-objects n-items))) (declare (dylan-type delta <integer>)))
        (loop for object in objects ,
             index :: <integer> from 0 do
          ; If the new and the existing objects are the same,
          ; no need to do anything -- except if we are forcibly
          ; updating in order to get new labels, e.g.
          (when (or (or force?
                (>= index n-items))
                (not (test object (item-object (aref items index)))))
            ;--- Do we really need to make a new item?
            (let ((item (make-item pane object))))
            (cond ((equal delta 0)
              (setf (aref ; If we've inserted the right number of new items,
              ; we can now just update the remaining ones in place
              items index) item)
              (do-update-item pane handle item index :message $lvm-setitem))
            (t
              (funcall ; Otherwise, insert a new item and count it off
              insert-at! items item index)
              (do-update-item pane handle item index :message $lvm-insertitem)
              (inc! n-items)
              (dec! delta)))))
      (and (< n-objects n-items) (>= n-objects (* n-items 0.75))) =>
        ; Removing a few items
        ; The analog of the insertion case, except that we delete
        ; just enough items and fix the remaining ones in place
        (let ((delta (- n-items n-objects))) (declare (dylan-type delta <integer>)))
        (loop for index :: <integer> from 0 below n-objects do
          (let ((object (aref objects index))))
          (when (or (or force?
                (>= index n-items))
                (not (test object (item-object (aref items index)))))
            (cond ((equal delta 0)
              (let ((item (make-item pane object))))
              (setf (aref items index) item)
              (do-update-item pane handle item index :message $lvm-setitem))
            (t
              (remove-at! items index)
              (sendmessage handle $lvm-deleteitem index 0)
              (dec! index)
              (dec! n-items)
              (dec! delta)))))
      otherwise =>
        (setf (funcall ; Major change, just do everything from scratch
        size items) 0)
        (with-busy-cursor pane
          (with-delayed-drawing handle
            (sendmessage handle $lvm-deleteallitems 0 0)
            (sendmessage handle $lvm-setitemcount n-objects 0)
            (loop for object in objects ,
                 index :: <integer> from 0 do
              (let ((item (make-item pane object))))
              (add! items item)
              (do-update-item pane handle item index :message $lvm-insertitem)))))
    ; Restore the old selection
    ;--- Note that we have to do it this way instead of just calling
    ;--- 'note-gadget-selection-changed' because the calls to 'update-item'
    ;--- above somehow manage to get us into the $LVN-ITEMCHANGED part of
    ;--- 'handle-notify', which in turn removes each updated item from the
    ;--- selection (because 'update-item' starts each item as unselected)
    ;--- The following now gets done in the front-end
    #| gadget-selection(pane, do-callback?: #f) := selection |#
  ))

(defmethod note-gadget-selection-changed
    ((pane <win32-list-view-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror pane))))
  (when (values ~* (and port-did-it?* mirror))
    (let ((handle (window-handle mirror))))
    (let ((selection (gadget-selection pane))))
    (let ((n-items (size (%items pane)))) (declare (dylan-type n-items <integer>)))
    (let ((first-item nil)))
    ;--- Surely there's a faster way to do this?
    ;--- Does this happen when we click, or just when we set 'gadget-selection'?
    (with-stack-structure lvitem :: <lplv-item>
      (setf (mask-value lvitem) $lvif-state)
      (setf (isubitem-value lvitem) 0)
      (setf (statemask-value lvitem) $lvis-selected)
      (loop for index :: <integer> from 0 below n-items do
        (let ((selected? (member? index selection))))
        (when selected? (setf first-item index))
        (setf (iitem-value lvitem) index)
        (setf (state-value lvitem) (cond (selected? $lvis-selected) (t 0)))
        (sendmessage handle $lvm-setitem 0 (pointer-address lvitem))))
    (when (and first-item (gadget-keep-selection-visible? pane))
      (sendmessage handle $lvm-ensurevisible first-item 0))))

(defmethod handle-control-message
    ((pane <win32-list-view-mixin>) (message <message-type>)
     (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (maybe-handle-keyboard-interrupt pane message wparam)
  (dylan-select message
    ; When we get a WM_COMMAND, it's probably for something like a menu
    ; selection in a pop-up menu parented into the control or for accelerators
    ; typed  while the focus is within the control.  Handle it.
    ;---*** We need a coherent theory about what to do here
    $wm-command =>
      (handle-wm-command pane wparam lparam)
    otherwise =>
      nil))

(defmethod handle-notify
    ((pane <win32-list-view-mixin>) (mirror <window-mirror>)
     (wparam <wparam-type>) (lparam <lparam-type>)
     (id <integer>) (code <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore wparam)
  (dylan-select code
    $lvn-itemchanged =>
      (let ((nmlistview (make <lpnm-listview> :address lparam))) (declare (dylan-type nmlistview <lpnm-listview>)))
      (let ((index (iitem-value nmlistview))) (declare (dylan-type index <integer>)))
      (let ((changed (uchanged-value nmlistview))) (declare (dylan-type changed <unsigned-int>)))
      (let ((old-state (uoldstate-value nmlistview))) (declare (dylan-type old-state <unsigned-int>)))
      (let ((new-state (unewstate-value nmlistview))) (declare (dylan-type new-state <unsigned-int>)))
      (when (not (zero? (logand changed $lvif-state)))
        (dynamic-bind (equal *port-did-it?* t)
          (dylan-select gadget-selection-mode (pane)
            :|none| =>
              nil
            :|single| =>
              ; NB: single-selection gadgets can never deselect everything
              ; We look at the old state of $LVIS-SELECTED because we might
              ; get a state change for $LVIS-FOCUSED, etc.
              (when (and (not (zero? (logand new-state $lvis-selected)))
                    (zero? (logand old-state $lvis-selected)))
                (let ((selection (vector index))))
                (setf (funcall ;--- Was: 'distribute-selection-changed-callback(pane, selection)'
                gadget-selection pane :do-callback? t) selection))
            :|multiple| =>
              (let ((old-selection (gadget-selection pane))))
              (let ((new-selection (dylan-case
                    (and (not (zero? (logand new-state $lvis-selected)))
                    (zero? (logand old-state $lvis-selected))) =>
                      (funcall ;--- If 'note-gadget-selection-changed' bound *port-did-it?*
                      ;--- and this code checked, we might not need to use 'add-new!'
                      add-new! old-selection index)
                    (and (zero? (logand new-state $lvis-selected))
                    (not (zero? (logand old-state $lvis-selected)))) =>
                      (remove old-selection index)
                    otherwise =>
                      old-selection))))
              (when (not (equal new-selection old-selection))
                (setf (funcall ;--- Was: 'distribute-selection-changed-callback(pane, selection)'
                gadget-selection pane :do-callback? t) new-selection)))))
      t
    $nm-dblclk =>
      ; The selection is already set when we get here
      (unless (empty? (gadget-selection pane))
        (activate-win32-gadget pane))
      t
    $nm-rclick =>
      ; The selection is already set when we get here
      (when (gadget-popup-menu-callback pane)
        (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
        (multiple-value-bind (x y) (pointer-position-within-window handle))
        (let ((target nil)))
        ; Check to see if the user clicked within one of the items.  If so,
        ; that's the target, otherwise the target is #f (i.e., background)
        (with-stack-structure hit :: <lplv-hittestinfo>
          (let ((point (pt-value hit))) (declare (dylan-type point <lppoint>)))
          (setf (x-value point) x)
          (setf (y-value point) y)
          (let ((index (sendmessage handle $lvm-hittest 0 (pointer-address hit)))))
          (when (and (>= index 0)
                (not (zero? (logand (flags-value hit) $lvht-onitem))))
            (setf target (aref (gadget-items pane) index))))
        (distribute-popup-menu-callback pane target :x x :y y)
        t)
    $lvn-keydown =>
      (when (gadget-key-press-callback pane)
        (let ((keydown (make <lplv-keydown> :address lparam))) (declare (dylan-type keydown <lplv-keydown>)))
        (let ((vkey (wvkey-value keydown))) (declare (dylan-type vkey <integer>)))
        (let ((keysym (virtual-key->keysym vkey))))
        (distribute-key-press-callback pane keysym)
        t)
    otherwise =>
      (next-method)))


;/ List controls

(defclass <win32-list-control>
    (<win32-list-view-mixin>
     <list-control>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <list-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-list-control> nil))

(define-domain make sealed singleton (<win32-list-control>))
(define-domain initialize sealed <win32-list-control>)

(define-domain gadget-selection-mode sealed <win32-list-control>)
(define-domain gadget-items sealed <win32-list-control>)
(define-domain gadget-items-setter sealed <sequence> , <win32-list-control>)
(define-domain gadget-selection sealed <win32-list-control>)
(define-domain gadget-selection-setter sealed <sequence> , <win32-list-control>)

(defmethod make-gadget-control
    ((pane <win32-list-control>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (next-method))) (declare (dylan-type handle <hwnd>)))
  (when (list-control-icon-function pane)
    (setf (%large-icons pane) (make-image-list $sm-cxicon $sm-cyicon))
    (setf (%small-icons pane) (make-image-list $sm-cxsmicon $sm-cysmicon))
    (sendmessage handle $lvm-setimagelist $lvsil-normal (pointer-address (%large-icons pane)))
    (sendmessage handle $lvm-setimagelist $lvsil-small (pointer-address (%small-icons pane))))
  ; There seems to be no way to get List Views in their list view
  ; _not_ to ellipsize their labels after only a few characters,
  ; so use a single-column details view
  (with-stack-structure lvcol :: <lplv-column>
    (setf (mask-value lvcol) (%logior $lvcf-fmt $lvcf-subitem $lvcf-text $lvcf-width))
    (setf (isubitem-value lvcol) 0)
    (setf (psztext-value lvcol) $null-string)
    (setf (cchtextmax-value lvcol) 0)
    (setf (cx-value lvcol) 100)
    (setf (fmt-value lvcol) $lvcfmt-left)
    (funcall #| lvcol.fmt-value     := select (gadget-alignment(pane))
                                #"left"   => $LVCFMT-LEFT;
                                #"right"  => $LVCFMT-RIGHT;
                                #"center" => $LVCFMT-CENTER;
                              end; |#
    sendmessage handle $lvm-insertcolumn 0 (pointer-address lvcol)))
  handle)

(defmethod win32-list-view-options
    ((pane <win32-list-control>) (options <options-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (options <options-type>)))
  (%logior options
          ; Note that $WS-EX-CLIENTEDGE subsumes $WS-BORDER
          (cond ((sheet-tab-stop? pane) (%logior $ws-group $ws-tabstop)) (t 0))
          (dylan-select list-control-view (pane)
            :|list| => $lvs-report
            :|small-icon| => $lvs-smallicon
            :|large-icon| => $lvs-icon)
          $lvs-nocolumnheader          ; because we use the report view...
          #|--- For some reason, turning off scroll bars breaks things...
          select (gadget-scroll-bars(pane))
            #f, #"none" => $LVS-NOSCROLL;
            otherwise   => 0;
          end, |#
          (dylan-select gadget-selection-mode (pane)
            :|single| => $lvs-singlesel
            otherwise => 0)
          (cond ((%always-show-selection? pane) $lvs-showselalways) (t 0))))

(defmethod do-compose-space
    ((pane <win32-list-control>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((icon-height (cond ((list-control-icon-function pane)
        (cond ((eq (list-control-view pane) :|large-icon|)
          (getsystemmetrics $sm-cyicon))
        (t
          (getsystemmetrics $sm-cysmicon))))
      (t
        0)))))
  (compose-space-for-list-box pane
                             :width width :height height
                             :default-lines $list-view-default-visible-lines
                             :minimum-lines $list-view-minimum-visible-lines
                             :extra-height $list-view-extra-height
                             :extra-lines 1
                             :icon-height icon-height))

(defmethod set-mirror-edges
    ((_port <win32-port>) (pane <win32-list-control>) (mirror <window-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  ; Ensure that the single column width takes the full width of the window
  (let ((text-style (get-default-text-style _port pane))))
  (let ((char-width (font-width text-style _port))))
  (with-stack-structure lvcol :: <lplv-column>
    (setf (mask-value lvcol) (%logior $lvcf-width $lvcf-fmt))
    (setf (cx-value lvcol) (- (- right left) char-width))      (setf (fmt-value ; avoid hscroll bar...
    lvcol) $lvcfmt-left)
    (funcall #| lvcol.fmt-value  := select (gadget-alignment(pane))
                             #"left"   => $LVCFMT-LEFT;
                             #"right"  => $LVCFMT-RIGHT;
                             #"center" => $LVCFMT-CENTER;
                           end; |#
    sendmessage handle $lvm-setcolumn 0 (pointer-address lvcol))))

(defmethod list-control-view-setter
    ((view <list-control-view>) (pane <win32-list-control>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (view <list-control-view>)))
  (next-method)
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((old-style (getwindowlong handle $gwl-style))))
    (let ((new-style (%logior (%logand old-style (%lognot $lvs-typemask))
                            (dylan-select view
                              :|list| => $lvs-report
                              :|small-icon| => $lvs-smallicon
                              :|large-icon| => $lvs-icon)))))
    (setwindowlong handle $gwl-style new-style))
  view)


(defclass <win32-list-item> (<list-item>) ((dylan-slot
  sealed slot %list :: false-or (<list-control>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-list-item>))
(define-domain initialize sealed <win32-list-item>)

(defmethod do-make-item
    ((pane <win32-list-control>) (class (eql <list-item>)) &key object) (declare (dylan-modifiers sealed))
 (declare (dylan-results (item <win32-list-item>)))
  (make <win32-list-item> :object object))

(defmethod do-find-item
    ((pane <win32-list-control>) object &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <win32-list-item>))))
  (let ((key (gadget-value-key pane))))
  (let ((test (gadget-test pane))))
  (let ((the-key (key object))))
  (block return
    (loop for item :: <win32-list-item> in pane . %items do
      (when (test (key (item-object item)) the-key)
        (return item)))
    nil))

(defmethod do-add-item
    ((pane <win32-list-control>) (item <win32-list-item>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((items (%items pane))))
    (let ((index (or (and after (position items after)) (size items)))))
    (insert-at! items item index)
    (setf (%list item) pane)
    (do-update-item pane handle item index :message $lvm-insertitem)
    (when after
      (note-gadget-selection-changed pane))))

(defmethod do-update-item
    ((pane <win32-list-control>) (handle <hwnd>) (item <win32-list-item>) index
     &key (message $lvm-setitem) (label $unsupplied) (icon $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((index (or index (- (size (%items pane)) 1)))) (declare (dylan-type index <integer>)))
  (let ((label-function (gadget-label-key pane))))
  (let ((icon-function (list-control-icon-function pane))))
  (let ((object (item-object item))))
  (let ((label (cond ((supplied? label) label)
      (t (or (and label-function (label-function object)) ""))))))
  (multiple-value-bind (small-icon large-icon) (cond ((supplied? icon) (values icon icon))
      (icon-function (icon-function object))
      (t (values nil nil))))
  (with-stack-structure lvitem :: <lplv-item>
    (setf (mask-value lvitem)
      (%logior (cond (label $lvif-text) (t 0))
                 (cond ((or small-icon large-icon) $lvif-image) (t 0))
                 $lvif-state))
    (setf (iitem-value lvitem) index)
    (setf (isubitem-value lvitem) 0)
    (setf (state-value lvitem) 0)
    (setf (statemask-value lvitem) $lvis-selected)
    (when label
      (setf (psztext-value lvitem) label)
      (setf (cchtextmax-value lvitem) (size label)))
    (when (or small-icon large-icon)
      (dylan-case
        (not small-icon) => (setf small-icon large-icon)
        (not large-icon) => (setf large-icon small-icon))
      (let ((small-index (find-image small-icon (%icons pane) (%small-icons pane)))))
      (let ((large-index (find-image large-icon (%icons pane) (%large-icons pane)))))
      (assert (eq small-index large-index)
             "Small and large icons must have the same index")
      (setf (iimage-value lvitem) small-index))
    (sendmessage handle message 0 (pointer-address lvitem))))

(defmethod do-remove-item
    ((pane <win32-list-control>) (item <win32-list-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((items (%items pane))))
    (let ((index (position items item))))
    (when index
      (remove-at! items index)
      (sendmessage handle $lvm-deleteitem index 0))
    (setf (%list item) nil)
    (note-gadget-selection-changed pane)))

(defmethod item-label-setter
    ((label (false-or <string>)) (item <win32-list-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (let ((pane (%list item))))
  (let ((mirror (and pane (sheet-direct-mirror pane)))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((index (position (%items pane) item))))
    (do-update-item pane handle item index
                   :message $lvm-setitem :label label))
  label)

(defmethod item-icon-setter
    ((icon (false-or <image>)) (item <win32-list-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (let ((pane (%list item))))
  (let ((mirror (and pane (sheet-direct-mirror pane)))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((index (position (%items pane) item))))
    (do-update-item pane handle item index
                   :message $lvm-setitem :icon icon))
  icon)


;/ Table controls

(defclass <win32-table-control>
    (<win32-list-view-mixin>
     <table-control>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <table-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-table-control> nil))

(define-domain make sealed singleton (<win32-table-control>))
(define-domain initialize sealed <win32-table-control>)

(define-domain gadget-selection-mode sealed <win32-table-control>)
(define-domain gadget-items sealed <win32-table-control>)
(define-domain gadget-items-setter sealed <sequence> , <win32-table-control>)
(define-domain gadget-selection sealed <win32-table-control>)
(define-domain gadget-selection-setter sealed <sequence> , <win32-table-control>)

(defmethod make-gadget-control
    ((pane <win32-table-control>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (next-method))) (declare (dylan-type handle <hwnd>)))
  (when (table-control-icon-function pane)
    (setf (%large-icons pane) (make-image-list $sm-cxicon $sm-cyicon))
    (setf (%small-icons pane) (make-image-list $sm-cxsmicon $sm-cysmicon))
    (sendmessage handle $lvm-setimagelist $lvsil-normal (pointer-address (%large-icons pane)))
    (sendmessage handle $lvm-setimagelist $lvsil-small (pointer-address (%small-icons pane))))
  ; Now add the columns
  (with-stack-structure lvcol :: <lplv-column>
    (setf (mask-value lvcol) (%logior $lvcf-fmt $lvcf-subitem $lvcf-text $lvcf-width))
    (loop for i :: <integer> from 0 ,
         column :: <table-column> in table-control-columns (pane) do
      (setf (isubitem-value lvcol) i)
      (setf (psztext-value lvcol) (table-column-heading column))
      (setf (cchtextmax-value lvcol) (size (table-column-heading column)))
      (setf (cx-value lvcol) (table-column-width column))
      (setf (fmt-value lvcol) (dylan-select table-column-alignment (column)
                                  :|left| => $lvcfmt-left
                                  :|right| => $lvcfmt-right
                                  :|center| => $lvcfmt-center))
      (sendmessage handle $lvm-insertcolumn i (pointer-address lvcol))))
  (sendmessage handle $lvm-setextendedlistviewstyle $lvs-ex-fullrowselect $lvs-ex-fullrowselect)
  handle)

(defmethod win32-list-view-options
    ((pane <win32-table-control>) (options <options-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (options <options-type>)))
  (%logior options
          ; Note that $WS-EX-CLIENTEDGE subsumes $WS-BORDER
          (cond ((sheet-tab-stop? pane) (%logior $ws-group $ws-tabstop)) (t 0))
          (dylan-select table-control-view (pane)
            :|table| => $lvs-report
            :|list| => $lvs-list
            :|small-icon| => $lvs-smallicon
            :|large-icon| => $lvs-icon)
          #|--- For some reason, turning off scroll bars breaks things...
          select (gadget-scroll-bars(pane))
            #f, #"none" => $LVS-NOSCROLL;
            otherwise   => 0;
          end, |#
          (dylan-select gadget-selection-mode (pane)
            :|single| => $lvs-singlesel
            otherwise => 0)
          (cond ((%always-show-selection? pane) $lvs-showselalways) (t 0))))

(defmethod do-compose-space
    ((pane <win32-table-control>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((icon-height (cond ((table-control-icon-function pane)
        (cond ((eq (table-control-view pane) :|large-icon|)
          (getsystemmetrics $sm-cyicon))
        (t
          (getsystemmetrics $sm-cysmicon))))
      (t
        0)))))
  (let ((extra-height (cond ((eq (table-control-view pane) :|table|)
        (+ $list-view-extra-height (* (getsystemmetrics $sm-cyhscroll) 2)))
      (t
        $list-view-extra-height)))))
  (compose-space-for-list-box pane
                             :width width :height height
                             :default-lines $list-view-default-visible-lines
                             :minimum-lines $list-view-minimum-visible-lines
                             :extra-height extra-height
                             :extra-lines 1
                             :icon-height icon-height))

(defmethod table-control-view-setter
    ((view <table-control-view>) (pane <win32-table-control>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (view <table-control-view>)))
  (next-method)
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((old-style (getwindowlong handle $gwl-style))))
    (let ((new-style (%logior (%logand old-style (%lognot $lvs-typemask))
                            (dylan-select view
                              :|table| => $lvs-report
                              :|list| => $lvs-list
                              :|small-icon| => $lvs-smallicon
                              :|large-icon| => $lvs-icon)))))
    (setwindowlong handle $gwl-style new-style))
  view)


(defmethod handle-notify
    ((pane <win32-table-control>) (mirror <window-mirror>)
     (wparam <wparam-type>) (lparam <lparam-type>)
     (id <integer>) (code <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore wparam)
  (dylan-select code
    $lvn-columnclick =>
      (let ((nmlistview (make <lpnm-listview> :address lparam))) (declare (dylan-type nmlistview <lpnm-listview>)))
      (let ((column (isubitem-value nmlistview))) (declare (dylan-type column <integer>)))
      (let ((column (aref (table-control-columns pane) column))))
      (when (table-column-callback column)
        (distribute-column-click-callback pane column))
      t
    otherwise =>
      (next-method)))


(defclass <win32-table-item> (<table-item>) ((dylan-slot
  sealed slot %table :: false-or (<table-control>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-table-item>))
(define-domain initialize sealed <win32-table-item>)

(defmethod do-make-item
    ((pane <win32-table-control>) (class (eql <table-item>)) &key object) (declare (dylan-modifiers sealed))
 (declare (dylan-results (item <win32-table-item>)))
  (make <win32-table-item> :object object))

(defmethod do-find-item
    ((pane <win32-table-control>) object &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <win32-table-item>))))
  (let ((key (gadget-value-key pane))))
  (let ((test (gadget-test pane))))
  (let ((the-key (key object))))
  (block return
    (loop for item :: <win32-table-item> in pane . %items do
      (when (test (key (item-object item)) the-key)
        (return item)))
    nil))

(defmethod do-add-item
    ((pane <win32-table-control>) (item <win32-table-item>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((items (%items pane))))
    (let ((index (or (and after (position items after)) (size items)))))
    (insert-at! items item index)
    (setf (%table item) pane)
    (do-update-item pane handle item index :message $lvm-insertitem)
    (when after
      (note-gadget-selection-changed pane))))

(defmethod do-update-item
    ((pane <win32-table-control>) (handle <hwnd>) (item <win32-table-item>) index
     &key (message $lvm-setitem) (label $unsupplied) (icon $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((index (or index (- (size (%items pane)) 1)))) (declare (dylan-type index <integer>)))
  (let ((columns (table-control-columns pane))))
  (let ((column (aref columns 0))) (declare (dylan-type column <table-column>)))
  (let ((generator (table-column-generator column))))
  (let ((icon-function (table-control-icon-function pane))))
  (let ((object (item-object item))))
  (let ((label (cond ((supplied? label) label)
      (t (gadget-item-label pane (generator object)))))))
  (multiple-value-bind (small-icon large-icon) (cond ((supplied? icon) (values icon icon))
      (icon-function (icon-function object))
      (t (values nil nil))))
  (with-stack-structure lvitem :: <lplv-item>
    (setf (mask-value ; First insert the "main" item
    lvitem)
      (%logior (cond (label $lvif-text) (t 0))
                 (cond ((or small-icon large-icon) $lvif-image) (t 0))
                 $lvif-state))
    (setf (iitem-value lvitem) index)
    (setf (isubitem-value lvitem) 0)
    (setf (state-value lvitem) 0)
    (setf (statemask-value lvitem) $lvis-selected)
    (when label
      (setf (psztext-value lvitem) label)
      (setf (cchtextmax-value lvitem) (size label)))
    (when (or small-icon large-icon)
      (dylan-case
        (not small-icon) => (setf small-icon large-icon)
        (not large-icon) => (setf large-icon small-icon))
      (let ((small-index (find-image small-icon (%icons pane) (%small-icons pane)))))
      (let ((large-index (find-image large-icon (%icons pane) (%large-icons pane)))))
      (assert (eq small-index large-index)
             "Small and large icons must have the same index")
      (setf (iimage-value lvitem) small-index))
    (sendmessage handle message 0 (pointer-address lvitem))
    ; Now use LVM_SETITEM to insert the rest of the subitems
    (let ((n-columns (size columns))))
    (setf (mask-value lvitem) $lvif-text)
    (loop for i :: <integer> from 1 below n-columns do
      (let ((column (aref columns i))) (declare (dylan-type column <table-column>)))
      (let ((generator (table-column-generator column))))
      (let ((label (gadget-item-label pane (generator object)))))
      (setf (isubitem-value lvitem) i)
      (setf (psztext-value lvitem) label)
      (setf (cchtextmax-value lvitem) (size label))
      (sendmessage handle $lvm-setitem 0 (pointer-address lvitem)))))

(defmethod do-remove-item
    ((pane <win32-table-control>) (item <win32-table-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((items (%items pane))))
    (let ((index (position items item))))
    (when index
      (remove-at! items index)
      (sendmessage handle $lvm-deleteitem index 0))
    (setf (%table item) nil)
    (note-gadget-selection-changed pane)))

(defmethod item-label-setter
    ((label (false-or <string>)) (item <win32-table-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (let ((pane (%table item))))
  (let ((mirror (and pane (sheet-direct-mirror pane)))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((index (position (%items pane) item))))
    (do-update-item pane handle item index
                   :message $lvm-setitem :label label))
  label)

(defmethod item-icon-setter
    ((icon (false-or <image>)) (item <win32-table-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (let ((pane (%table item))))
  (let ((mirror (and pane (sheet-direct-mirror pane)))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((index (position (%items pane) item))))
    (do-update-item pane handle item index
                   :message $lvm-setitem :icon icon))
  icon)


(defmethod do-add-column
    ((pane <win32-table-control>) (column <table-column>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (with-stack-structure lvcol :: <lplv-column>
      (setf (mask-value lvcol) (%logior $lvcf-fmt $lvcf-subitem $lvcf-text $lvcf-width))
      (setf (isubitem-value lvcol) index)
      (setf (psztext-value lvcol) (table-column-heading column))
      (setf (cchtextmax-value lvcol) (size (table-column-heading column)))
      (setf (cx-value lvcol) (table-column-width column))
      (setf (fmt-value lvcol) (dylan-select table-column-alignment (column)
                                  :|left| => $lvcfmt-left
                                  :|right| => $lvcfmt-right
                                  :|center| => $lvcfmt-center))
      (sendmessage handle $lvm-insertcolumn index (pointer-address lvcol)))))

(defmethod do-remove-column
    ((pane <win32-table-control>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (let ((handle (window-handle mirror))))
  (sendmessage handle $lvm-deletecolumn index 0))


;/ Tree controls

(defclass <win32-tree-control>
    (<win32-subclassed-gadget-mixin>
     <win32-control-mixin>
     <tree-control>
     <leaf-pane>) ((dylan-slot
  sealed constant slot %nodes :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  ; These next two are for maintaining the Tree View's image list
  sealed constant slot %icons :: <object-table> = make (<table>)) (dylan-slot
  sealed slot %small-icons :: false-or (<himagelist>) = nil) (dylan-slot
  sealed constant slot %always-show-selection? :: <boolean> = nil ,
    :init-keyword :always-show-selection?) (dylan-slot
  ; Expand/contract nodes only when the little icon is clicked on,
  ; never when double clicking on a node
  sealed constant slot %use-buttons-only? :: <boolean> = t ,
    :init-keyword :use-buttons-only?)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <tree-control>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-tree-control> nil))

(define-domain make sealed singleton (<win32-tree-control>))
(define-domain initialize sealed <win32-tree-control>)

(define-domain gadget-selection-mode sealed <win32-tree-control>)
(define-domain gadget-items sealed <win32-tree-control>)
(define-domain gadget-items-setter sealed <sequence> , <win32-tree-control>)
(define-domain gadget-selection sealed <win32-tree-control>)
(define-domain gadget-selection-setter sealed <sequence> , <win32-tree-control>)

(defmethod make-gadget-control
    ((pane <win32-tree-control>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (createwindowex (gadget-extended-options pane)
                     $wc-treeview
                     ""
                     (win32-tree-view-options pane options)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindow (Tree View)" handle)
  (when (tree-control-icon-function pane)
    (setf (%small-icons pane) (make-image-list $sm-cxsmicon $sm-cysmicon))
    (sendmessage handle $tvm-setimagelist $tvsil-normal (pointer-address (%small-icons pane))))
  handle)

(defmethod win32-tree-view-options
    ((pane <win32-tree-control>) (options <options-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (options <options-type>)))
  (%logior options
          ; Note that $WS-EX-CLIENTEDGE subsumes $WS-BORDER
          (cond ((sheet-tab-stop? pane) (%logior $ws-group $ws-tabstop)) (t 0))
          (cond ((tree-control-show-buttons? pane) $tvs-hasbuttons) (t 0))
          (cond ((tree-control-show-edges? pane) $tvs-haslines) (t 0))
          (cond ((tree-control-show-root-edges? pane) $tvs-linesatroot) (t 0))
          (cond ((%always-show-selection? pane) $tvs-showselalways) (t 0))))

(defmethod destroy-mirror
    ((_port <win32-port>) (pane <win32-tree-control>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (%small-icons pane)
    (imagelist-destroy (%small-icons pane))
    (setf (%small-icons pane) nil))
  (release-images (%icons pane))
  (next-method))

(defmethod do-compose-space
    ((pane <win32-tree-control>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((icon-height (cond ((tree-control-icon-function pane)
        (getsystemmetrics $sm-cysmicon))
      (t
        0)))))
  (compose-space-for-list-box pane
                             :width width :height height
                             :default-lines $tree-view-default-visible-lines
                             :minimum-lines $tree-view-minimum-visible-lines
                             :extra-height $tree-view-extra-height
                             :extra-lines 1
                             :icon-height icon-height))

; Build the items for the first time when the sheet is fully attached
(defmethod note-sheet-attached
    ((pane <win32-tree-control>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (funcall ;--- Too bad we've lost the 'value:' initarg by the time we get here
  note-tree-control-roots-changed pane))

(defmethod note-gadget-selection-changed
    ((pane <win32-tree-control>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((selection (gadget-selection pane))))
    (let ((items (gadget-items pane))))
    (let ((nodes (%nodes pane))))
    ;--- We can only have single selection tree controls, unfortunately
    (let ((selected-index (and (not (empty? selection)) (aref selection 0)))))
    (let ((selected-node (and selected-index (aref nodes selected-index)))))
    (cond ((and selected-node (%handle selected-node))
      (let ((item-handle (%handle selected-node))))
      (sendmessage handle $tvm-selectitem $tvgn-caret (pointer-address item-handle))
      (unless *port-did-it?*
        (when (gadget-keep-selection-visible? pane)
          (sendmessage handle $tvm-ensurevisible 0 (pointer-address item-handle)))))
    (t
      (let ((item-handle (null-pointer <lptv-item>))))
      (sendmessage handle $tvm-selectitem $tvgn-caret (pointer-address item-handle))))
#|
    //--- Surely there's a faster way to do this?
    //--- Does this happen when we click, or just when we set 'gadget-selection'?
    with-stack-structure (tvitem :: <LPTV-ITEM>)
      tvitem.mask-value      := $TVIF-STATE;
      tvitem.stateMask-value := $TVIS-SELECTED;
      for (node :: <win32-tree-node> in pane.%nodes)
        let index = position(items, node-object(node));
        tvitem.hItem-value   := node.%handle;
        tvitem.state-value   := if (member?(index, selection)) $TVIS-SELECTED else 0 end;
        SendMessage(handle, $TVM-SETITEM, 0, pointer-address(tvitem))
      end
    end
|#
  ))

(defmethod note-tree-control-roots-changed
     ((pane <win32-tree-control>) &key (value $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-busy-cursor pane
    (next-method)
    (setf (gadget-selection pane) (vector))
    (setf (size (%nodes pane)) 0)
    (let ((mirror (sheet-direct-mirror pane))))
    (when mirror
      (let ((handle (window-handle mirror))))
      (with-delayed-drawing handle
        (sendmessage handle $tvm-deleteitem 0 (pointer-address $tvi-root))
        (let ((roots (tree-control-roots pane))))
        (let ((children-predicate (tree-control-children-predicate pane))))
        (let ((children-generator (tree-control-children-generator pane))))
        (local (local-method add-one (node object depth) (declare (dylan-results))
                (let ((child-node (make-node pane object))))
                (add-node pane node child-node :setting-roots? t)
                (when (and (> depth 0) (children-predicate object))
                  (loop for child in children-generator (object) do
                    (add-one child-node child (- depth 1)))
                  (setf (node-state child-node) :|expanded|)
                  (do-expand-node pane child-node))))
        (loop for root in roots do
          (duim-debug-message "Adding root object %= to tree %=" root pane)
          (add-one pane root (tree-control-initial-depth pane)))
        (let ((items (gadget-items pane))))
        ; Try to preserve the old value and selection
        (dylan-select gadget-selection-mode (pane)
          :|single| , :|multiple| =>
            (unless (empty? items)
              (let ((index (and (supplied? value) (position items value)))))
              (cond (index
                (setf (gadget-selection pane) (vector index)))
              (t
                (setf (gadget-selection pane) (vector 0)))))
          #| #"multiple" =>             //---*** doesn't work in Win32 Tree Views...
               let selection :: <stretchy-object-vector> = make(<stretchy-vector>);
               when (supplied?(value))
                 for (v in value)
                   let index = position(items, v);
                   when (index)
                     add!(selection, index)
                   end
                 end
               end;
               unless (empty?(selection))
                 gadget-selection(pane) := selection
               end; |#
          :|none| =>
            nil)))))


(defmethod handle-control-message
    ((pane <win32-tree-control>) (message <message-type>)
     (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (maybe-handle-keyboard-interrupt pane message wparam)
  (dylan-select message
    ; When we get a WM_COMMAND, it's probably for something like a menu
    ; selection in a pop-up menu parented into the control or for accelerators
    ; typed  while the focus is within the control.  Handle it.
    ;---*** We need a coherent theory about what to do here
    $wm-command =>
      (handle-wm-command pane wparam lparam)
    ; Normally in Windows, a double-click in a tree control will expand
    ; the node even if something else (e.g., "activate") will also happen.
    ; We stop that from happening unless (1) there are no expand/contract
    ; buttons, or (2) the user explicitly asked for the Windows behavior.
    $wm-lbuttondblclk =>
      (let ((mirror (sheet-direct-mirror pane))))
      (cond ((or (or (not mirror)
          (not (tree-control-show-buttons? pane)))
          (not (%use-buttons-only? pane)))
        nil)
      (t
        (multiple-value-bind (target x y on-item?) (force-tree-control-selection pane mirror))
        (ignore target x y)
        (when (and on-item? (not (empty? (gadget-selection pane))))
          (activate-win32-gadget pane))
        t))
    otherwise =>
      nil))

(defmethod handle-notify
    ((pane <win32-tree-control>) (mirror <window-mirror>)
     (wparam <wparam-type>) (lparam <lparam-type>)
     (id <integer>) (code <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore wparam)
  (dylan-select code
    ;---*** Hack for the moment to support both Unicode and ordinary events,
    ;---*** until we better understand the problem.
    $tvn-itemexpandinga , $tvn-itemexpandingw =>
      (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
      (multiple-value-bind (x y) (pointer-position-within-window handle))
      (let ((on-button? (or (or (not (tree-control-show-buttons? pane))     ; no buttons, OK to expand/contract
          (not (%use-buttons-only? pane)))            ; hacker says double-clicking is OK
          (with-stack-structure hit :: <lptv-hittestinfo>
              ; Otherwise, only expand/contract when user clicks on the button
              (let ((point (pt-value hit))) (declare (dylan-type point <lppoint>)))
              (setf (x-value point) x)
              (setf (y-value point) y)
              (let ((item-handle (make <htreeitem>
                       :address (sendmessage handle $tvm-hittest 0 (pointer-address hit))))) (declare (dylan-type item-handle <htreeitem>)))
              (and (not (null-pointer? item-handle))
              (not (zero? (logand (flags-value hit) $tvht-onitembutton)))))))))
      (when on-button?
        (let ((nmtreeview (make <lpnm-treeview> :address lparam))) (declare (dylan-type nmtreeview <lpnm-treeview>)))
        (let ((tvitem (itemnew-value nmtreeview))) (declare (dylan-type tvitem <lptv-item>)))
        (let ((action (action-value nmtreeview))))
        (let ((item-handle (hitem-value tvitem))) (declare (dylan-type item-handle <htreeitem>)))
        (let ((node (item-handle->tree-node pane item-handle))))
        (when node
          (dynamic-bind (equal *port-did-it?* t)
            (dylan-select action
              $tve-expand =>
                (expand-node pane node)
              $tve-collapse =>
                (contract-node pane node)
              $tve-toggle =>
                (cond ((eq (node-state node) :|expanded|)
                  (contract-node pane node))
                (t
                  (expand-node pane node)))
              $tve-collapsereset =>
                (contract-node pane node)
                (setf (node-children node) (vector)))
            (distribute-node-state-changed-callback pane node))))
      ; Don't let Windows expand/contract, because we've already done
      ; whatever it is that needs to be done
      t
    ;---*** Hack for the moment to support both Unicode and ordinary events,
    ;---*** until we better understand the problem.
    $tvn-selchangeda , $tvn-selchangedw =>
      (let ((nmtreeview (make <lpnm-treeview> :address lparam))) (declare (dylan-type nmtreeview <lpnm-treeview>)))
      (let ((old (itemold-value nmtreeview))) (declare (dylan-type old <lptv-item>)))
      (let ((new (itemnew-value nmtreeview))) (declare (dylan-type new <lptv-item>)))
      (let ((old-handle (hitem-value old))) (declare (dylan-type old-handle <htreeitem>)))
      (let ((new-handle (hitem-value new))) (declare (dylan-type new-handle <htreeitem>)))
      (let ((old-node (item-handle->tree-node pane old-handle))))
      (let ((new-node (item-handle->tree-node pane new-handle))))
      (let ((old-index (and old-node (position (gadget-items pane) (node-object old-node))))))
      (let ((new-index (and new-node (position (gadget-items pane) (node-object new-node))))))
      (dynamic-bind (equal *port-did-it?* t)
        (dylan-select gadget-selection-mode (pane)
          :|single| , :|multiple| =>
            (when new-index
              (let ((selection (vector new-index))))
              (setf (funcall ;--- Was: 'distribute-selection-changed-callback(pane, selection)'
              gadget-selection pane :do-callback? t) selection))
          #| #"multiple" =>     //---*** doesn't work in Win32 Tree Views...
               // This code intentionally copies the selection...
               let selection = if (old-index) remove(gadget-selection(pane), old-index)
                               else gadget-selection(pane) end;
               let selection = if (new-index) add!(selection, new-index)
                               else selection end;
               //--- Was: 'distribute-selection-changed-callback(pane, selection)'
               gadget-selection(pane, do-callback?: #t) := selection; |#
          :|none| =>
            nil))
      t
    $tvn-getdispinfo =>
      ;---*** Do we need to do this?
      t
    $nm-dblclk =>
      (multiple-value-bind (target x y on-item?) (force-tree-control-selection pane mirror))
      (ignore target x y)
      (when (and on-item? (not (empty? (gadget-selection pane))))
        (activate-win32-gadget pane))
      t
    $nm-rclick =>
      (multiple-value-bind (target x y on-item?) (force-tree-control-selection pane mirror))
      (when (and on-item? (gadget-popup-menu-callback pane))
        (distribute-popup-menu-callback pane target :x x :y y)
        t)
    $tvn-keydown =>
      (when (gadget-key-press-callback pane)
        (let ((keydown (make <lptv-keydown> :address lparam))) (declare (dylan-type keydown <lptv-keydown>)))
        (let ((vkey (wvkey-value keydown))) (declare (dylan-type vkey <integer>)))
        (let ((keysym (virtual-key->keysym vkey))))
        (distribute-key-press-callback pane keysym)
        t)
    otherwise =>
      (next-method)))

; For some notifications, Windows doesn't tell what got clicked on,
; so we have to do it ourselves
(defmethod force-tree-control-selection
    ((pane <win32-tree-control>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results target (x <integer>) (y <integer>) (on-item? <boolean>)))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (multiple-value-bind (x y) (pointer-position-within-window handle))
  (let ((target nil)))
  (let ((on-item? nil)))
  ; Check to see if the user clicked within one of the items.  If so,
  ; set the selection to that item.
  (with-stack-structure hit :: <lptv-hittestinfo>
    (let ((point (pt-value hit))) (declare (dylan-type point <lppoint>)))
    (setf (x-value point) x)
    (setf (y-value point) y)
    (let ((item-handle (make <htreeitem>
             :address (sendmessage handle $tvm-hittest 0 (pointer-address hit))))) (declare (dylan-type item-handle <htreeitem>)))
    (when (and (not (null-pointer? item-handle))
          (not (zero? (logand (flags-value hit) $tvht-onitem))))
      (let ((node (item-handle->tree-node pane item-handle))))
      (let ((index (and node (position (gadget-items pane) (node-object node))))))
      (setf on-item? t)
      (dynamic-bind (equal *port-did-it?* t)
        (dylan-select gadget-selection-mode (pane)
          :|single| , :|multiple| =>
            (when index
              (setf target (aref (gadget-items pane) index))
              (when (or (empty? (gadget-selection pane))      ; be robust...
                    (not (equal (aref (gadget-selection pane) 0) index)))
                (setf (funcall ;--- Was: 'distribute-selection-changed-callback(pane, selection)'
                gadget-selection pane :do-callback? t) (vector index))))
          #| #"multiple" =>     //---*** doesn't work in Win32 Tree Views...
               when (index)
                 target := gadget-items(pane)[index];
                 //--- Was: 'distribute-selection-changed-callback(pane, selection)'
                 gadget-selection(pane, do-callback?: #t) := vector(index)
               end; |#
          :|none| =>
            nil))))
  (values target x y on-item?))


(defclass <win32-tree-node> (<tree-node>) ((dylan-slot
  sealed slot %handle :: false-or (<htreeitem>) = nil) (dylan-slot
  sealed slot %tree :: false-or (<tree-control>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-tree-node>))
(define-domain initialize sealed <win32-tree-node>)

(defun item-handle->tree-node
    ((pane <win32-tree-control>) (item-handle <htreeitem>))
 (declare (dylan-results (node (false-or <tree-node>))))
  (unless (null-pointer? item-handle)
    (find-element (%nodes pane)
                 (lambda (node) (equal (%handle node) item-handle)))))

(defmethod do-make-node
    ((pane <win32-tree-control>) (class (eql <tree-node>)) &key object) (declare (dylan-modifiers sealed))
 (declare (dylan-results (item <win32-tree-node>)))
  (make <win32-tree-node>
       :object object))

(defmethod do-find-node
    ((pane <win32-tree-control>) object &key :node parent-node) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <win32-tree-node>))))
  (let ((key (gadget-value-key pane))))
  (let ((test (gadget-test pane))))
  (let ((the-key (key object))))
  (block return
    (loop for node :: <win32-tree-node> in pane . %nodes do
      (when (test (key (node-object node)) the-key)
        ; Is it a child of the requested node?
        (when (or (not parent-node) (member? node (node-children parent-node)))
          (return node))))
    nil))

(defmethod do-add-node
    ((pane <win32-tree-control>) parent (node <win32-tree-node>)
     &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (add! (%nodes pane) node)
    (setf (%tree node) pane)
    (let ((label-function (gadget-label-key pane))))
    (let ((icon-function (tree-control-icon-function pane))))
    (let ((object (node-object node))))
    (let ((label (or (and label-function (label-function object)) ""))))
    (multiple-value-bind (icon selected-icon) (cond (icon-function (icon-function object)) (t (values nil nil))))
    (setf selected-icon (or selected-icon icon))      ; a favor for our users
    (let ((has-children? (funcall (tree-control-children-predicate pane) object))))
    (let ((root-node? (not (instance? parent <tree-node>)))))
    (with-stack-structure tvinsert :: <lptv-insertstruct>
      (let ((tvitem (item-value tvinsert))) (declare (dylan-type tvitem <lptv-item>)))
      (setf (mask-value tvitem)
        (%logior (cond (label $tvif-text) (t 0))
                   (cond (icon $tvif-image) (t 0))
                   (cond (selected-icon $tvif-selectedimage) (t 0))
                   $tvif-state
                   $tvif-children))
      (setf (state-value tvitem) 0)
      (setf (statemask-value tvitem) $tvis-selected)
      (when label
        (setf (psztext-value tvitem) label)
        (setf (cchtextmax-value tvitem) (size label)))
      (when icon
        (setf (iimage-value tvitem) (find-image icon (%icons pane) (%small-icons pane))))
      (when selected-icon
        (setf (iselectedimage-value tvitem) (find-image selected-icon (%icons pane) (%small-icons pane))))
      (setf (cchildren-value tvitem) (cond (has-children? 1) (t 0)))
      (cond (root-node?
        (setf (hparent-value tvinsert) $tvi-root))
      (t
        (setf (hparent-value tvinsert) (%handle parent))))
      (cond (after
        (setf (hinsertafter-value tvinsert) (%handle after)))
      (t
        (setf (hinsertafter-value tvinsert) $tvi-last)))
      (duim-debug-message (concatenate 'string "Adding %s for object %= to tree %=:
"
                         "  [label %=, has-children? %=]")
                         (cond (root-node? "root") (t "node"))
                         object pane label has-children?)
      (let ((item-handle (make <htreeitem>
               :address (sendmessage handle $tvm-insertitem 0 (pointer-address tvinsert))))) (declare (dylan-type item-handle <htreeitem>)))
      (setf (%handle node) item-handle))))

(defmethod do-add-nodes
    ((pane <win32-tree-control>) parent (nodes <sequence>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((selected-nodes (gadget-selected-nodes pane))))
  (setf (gadget-selection pane) (vector))
  (loop for node in nodes do
    (add-node pane parent node :after after))
  (setf (gadget-selection pane) (compute-gadget-selection pane selected-nodes)))

(defmethod do-remove-node
    ((pane <win32-tree-control>) (node <win32-tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-direct-mirror pane))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((item-handle (%handle node))) (declare (dylan-type item-handle <htreeitem>)))
    (remove! (%nodes pane) node)
    (setf (%tree node) nil)
    (sendmessage handle $tvm-deleteitem 0 (pointer-address item-handle))))

(defmethod node-children-setter
    ((children <sequence>) (node <win32-tree-node>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (children <sequence>)))
  (let ((pane (%tree node))))
  (let ((mirror (and pane (sheet-direct-mirror pane)))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((old-children (node-children node))))
    (let ((selected-nodes (gadget-selected-nodes pane))))
    (setf (gadget-selection pane) (vector))
    (loop for old in old-children do
      (let ((item-handle (%handle old))) (declare (dylan-type item-handle <htreeitem>)))
      (remove! (%nodes pane) old)
      (sendmessage handle $tvm-deleteitem 0 (pointer-address item-handle)))
    (setf (size (node-children node)) 0)
    (loop for new in children do
      (add-node pane node new))
    (setf (gadget-selection pane) (compute-gadget-selection pane selected-nodes)))
  children)

(defmethod node-label-setter
    ((label (false-or <string>)) (node <win32-tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (let ((pane (%tree node))))
  (let ((mirror (and pane (sheet-direct-mirror pane)))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((item-handle (%handle node))) (declare (dylan-type item-handle <htreeitem>)))
    (with-stack-structure tvitem :: <lptv-item>
      (setf (mask-value tvitem) $tvif-text)
      (when label
        (setf (psztext-value tvitem) label)
        (setf (cchtextmax-value tvitem) (size label)))
      (sendmessage handle $tvm-setitem 0 (pointer-address tvitem))))
  label)

(defmethod node-icon-setter
    ((icon (false-or <image>)) (node <win32-tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (let ((pane (%tree node))))
  (let ((mirror (and pane (sheet-direct-mirror pane)))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (let ((item-handle (%handle node))) (declare (dylan-type item-handle <htreeitem>)))
    (with-stack-structure tvitem :: <lptv-item>
      (setf (mask-value tvitem) $tvif-image)
      (when icon
        (setf (iimage-value tvitem) (find-image icon (%icons pane) (%small-icons pane))))
      (sendmessage handle $tvm-setitem 0 (pointer-address tvitem))))
  icon)

(defmethod gadget-selected-nodes
    ((pane <win32-tree-control>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (nodes <sequence>)))
  (let ((nodes (make <stretchy-vector>))) (declare (dylan-type nodes <stretchy-object-vector>)))
  (let ((selection (gadget-selection pane))))
  (let ((items (gadget-items pane))))
  (loop for index :: <integer> in selection do
    (let ((object (aref items index))))
    (let ((node (find-node pane object))))
    (add! nodes (aref (%nodes pane) index)))
  nodes)

(defmethod compute-gadget-selection
    ((pane <win32-tree-control>) (selected-nodes <sequence>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection <sequence>)))
  (let ((new-selection (make <stretchy-vector>))) (declare (dylan-type new-selection <stretchy-object-vector>)))
  (let ((items (gadget-items pane))))
  (loop for node in selected-nodes do
    (let ((index (position items (node-object node)))))
    (when index
      (add! new-selection index)))
  new-selection)

(defmethod do-expand-node
    ((pane <win32-tree-control>) (node <win32-tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless *port-did-it?*
    (unless (empty? (node-children node))
      (let ((mirror (sheet-direct-mirror pane))))
      (when mirror
        (let ((handle (window-handle mirror))))
        (let ((item-handle (%handle node))) (declare (dylan-type item-handle <htreeitem>)))
        (duim-debug-message "Expanding node object %= for tree %="
                           (node-object node) pane)
        (sendmessage handle $tvm-expand $tve-expand (pointer-address item-handle))))))

(defmethod do-contract-node
    ((pane <win32-tree-control>) (node <win32-tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless *port-did-it?*
    (unless (empty? (node-children node))
      (let ((mirror (sheet-direct-mirror pane))))
      (when mirror
        (let ((handle (window-handle mirror))))
        (let ((item-handle (%handle node))) (declare (dylan-type item-handle <htreeitem>)))
        (duim-debug-message "Contracting node object %= for tree %="
                           (node-object node) pane)
        (sendmessage handle $tvm-expand $tve-collapse (pointer-address item-handle))))))

; The idea here is to add all the expanded node children first, then
; expand them all from the bottom up.  This code is a hybrid of the
; 'tree-control-expanded-objects-setter' and 'expand-node' methods on
; <tree-control>, but rearranged to minimize flicker during 'update-gadget'.
(defmethod tree-control-expanded-objects-setter
    ((objects <sequence>) (tree <win32-tree-control>) &key (depth 1))
 (declare (dylan-results (objects <sequence>)))
  (let ((children-predicate (tree-control-children-predicate tree))))
  (let ((children-generator (tree-control-children-generator tree))))
  (local (local-method add-one ((node <tree-node>)) (declare (dylan-results))
          (when (member? (node-object node) objects :test (gadget-test tree))
            (when (and (not (node-state node)) (children-predicate (node-object node)))
              (let ((objects (children-generator (node-object node)))))
              (let ((nodes (map-as <simple-vector>
                                 (lambda (object) (make-node tree object)) objects))))
              (do-add-nodes tree node nodes))
            (setf (node-state node) :|contracted|)
            (when (<= (node-generation node) depth)
              (do add-one (node-children node)))))
        (local-method expand-one ((node <tree-node>)) (declare (dylan-results))
          (when (member? (node-object node) objects :test (gadget-test tree))
            (when (<= (node-generation node) depth)
              (do expand-one (node-children node)))
            (when (eq (node-state node) :|contracted|)
              (setf (node-state node) :|expanded|)
              (do-expand-node tree node)))))
  (let ((root-nodes (tree-control-root-nodes tree))))
  (do add-one root-nodes)
  (do expand-one root-nodes)
  objects)


;/ A little bit of glue to the homegrown graph controls

(defmethod initialize-tree-control-icons
    ((port <win32-port>) (graph <graph-control-pane>)) (declare (dylan-results))
  (let ((expand-icon (with-output-to-pixmap (equal medium graph) :width 9 :height 9
        (with-drawing-options medium :brush $tree-control-gray
          (draw-rectangle medium 0 0 8 8 :filled? nil))
        (with-drawing-options medium :brush $tree-control-black
          (draw-line medium 2 4 7 4)
          (draw-line medium 4 2 4 7))))))
  (let ((contract-icon (with-output-to-pixmap (equal medium graph) :width 9 :height 9
        (with-drawing-options medium :brush $tree-control-gray
          (draw-rectangle medium 0 0 8 8 :filled? nil))
        (with-drawing-options medium :brush $tree-control-black
          (draw-line medium 2 4 7 4))))))
  (setf (tree-control-expand-icon graph) expand-icon)
  (setf (tree-control-contract-icon graph) contract-icon))


;/ Image lists utilities for List and Tree Views

;--- Note that we create a masked image list, but that 'find-image' is really
;--- not prepared to handle masked bitmaps in the <bitmap> case
(defun make-image-list
    ((width <integer>) (height <integer>)) (declare (dylan-results (image-list <himagelist>)))
  (let ((cx (getsystemmetrics width))) (declare (dylan-type cx <integer>)))
  (let ((cy (getsystemmetrics height))) (declare (dylan-type cy <integer>)))
  (check-result "ImageList-Create"
               (imagelist-create cx cy (%logior $ilc-color8 $ilc-mask) 8 8)))

; Interns the bitmap or icon into the image list, returning the index
(defmethod find-image
    ((bitmap <win32-bitmap>) (image-table <object-table>) (image-list <himagelist>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index <integer>)))
  (let ((index (gethash image-table bitmap))))
  (or index
  (progn
      ;--- We should either used ImageList-AddMasked or take a mask bitmap
      ;--- NB: Win32 SDK says to be sure to destroy the image...
      (let ((index (imagelist-add image-list (image-handle bitmap) (null-pointer <hbitmap>)))))
      (when (< index 0)
        (report-error "ImageList-Add (bitmap)"))
      (setf (gethash image-table bitmap) index)
      index)))

(defmethod find-image
    ((icon <win32-icon>) (image-table <object-table>) (image-list <himagelist>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index <integer>)))
  (let ((index (gethash image-table icon))))
  (or index
  (progn
      ;--- NB: Win32 SDK says to be sure to destroy the image...
      (let ((index (imagelist-addicon image-list (image-handle icon)))))
      (when (< index 0)
        (report-error "ImageList-Add (icon)"))
      (setf (gethash image-table icon) index)
      index)))

(defmethod find-image
    ((image <pattern>) (image-table <object-table>) (image-list <himagelist>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index <integer>)))
  (error "DUIM <pattern> objects are not yet supported in Windows controls"))

(defmethod release-images
    ((image-table <object-table>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
(funcall #|--- Can't do this, since someone else might be holding on to them!
  for (index keyed-by image in image-table)
    ignore(index);
    DeleteObject(image-handle(image))
  end;
|#
  remove-all-keys! image-table))


;/ Other gadgets

;--- Missing
;---  <splitters>

; Unattached Dylan comments
         ; this code intentionally copies the selection
                
