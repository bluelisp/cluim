;;; Module:    win32-duim
;;; Synopsis:  Win32 mirror implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 mirrors

;--- <HMENU> is a subclass of <HANDLE>, but not <HWND>.  Is that right?
(defconstant <hwnd/hmenu> (type-union <hwnd> <hmenu>))

(defclass <win32-mirror> (<mirror>) ((dylan-slot
  sealed slot mirror-sheet :: <sheet> ,
    :required-init-keyword :sheet)) (declare (dylan-modifiers open abstract)))

(defmethod window-handle
    ((mirror <win32-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handle (false-or <hwnd/hmenu>))))
  nil)

(defconstant $mirror-hwnd-table (make <table>) (declare (dylan-type $mirror-hwnd-table <object-table>)))
(defconstant $mirror-hmenu-table (make <table>) (declare (dylan-type $mirror-hmenu-table <object-table>)))

(defmethod window-mirror
    ((handle <hmenu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror (false-or <win32-mirror>))))
  (element $mirror-hmenu-table (pointer-address handle) :default nil))

(defmethod window-mirror
    ((handle <hwnd>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror (false-or <win32-mirror>))))
  (element $mirror-hwnd-table (pointer-address handle) :default nil))

(defmethod window-mirror-setter
    ((mirror <win32-mirror>) (handle <hmenu>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <win32-mirror>)))
  (setf (element $mirror-hmenu-table (pointer-address handle)) mirror))

(defmethod window-mirror-setter
    ((mirror <win32-mirror>) (handle <hwnd>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <win32-mirror>)))
  (setf (element $mirror-hwnd-table (pointer-address handle)) mirror))

(defmethod window-mirror-setter
    ((mirror (eql nil)) (handle <hmenu>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror (eql nil))))
  (remove-key! $mirror-hmenu-table (pointer-address handle))
  nil)

(defmethod window-mirror-setter
    ((mirror (eql nil)) (handle <hwnd>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (mirror (eql nil))))
  (remove-key! $mirror-hwnd-table (pointer-address handle))
  nil)

(defmethod initialize ((mirror <win32-mirror>) &key) (declare (dylan-results))
  (next-method)
  (setf (sheet-direct-mirror (mirror-sheet mirror)) mirror)
  (let ((handle (window-handle mirror))))
  (when handle
    (setf (window-mirror handle) mirror)))

(defmethod window-handle
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle (false-or <hwnd/hmenu>))))
  (let ((mirror (sheet-direct-mirror sheet))))
  (and mirror (window-handle mirror)))

(defmethod handle-sheet
    ((handle <hwnd/hmenu>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (sheet (false-or <mirrored-sheet-mixin>))))
  (let ((mirror (window-mirror handle))))
  (and mirror (mirror-sheet mirror)))


;/ Empty methods on non-window mirrors

(defmethod mirror-edges
    ((_port <win32-port>) (sheet <sheet>) (mirror <win32-mirror>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values 0 0 100 100)        ;--- kludge city
)

; The real methods are on more specific classes, such as <window-mirror>
(defmethod set-mirror-edges
    ((_port <win32-port>) (sheet <sheet>) (mirror <win32-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-results))
  nil)

; Ditto...
(defmethod map-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <win32-mirror>)) (declare (dylan-results))
  nil)

; Ditto...
(defmethod unmap-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <win32-mirror>)) (declare (dylan-results))
  nil)

; Ditto...
(defmethod destroy-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <win32-mirror>)) (declare (dylan-results))
  (setf (sheet-direct-mirror sheet) nil))


;/ Window class registration

; Names of "classes" (in Microsoft Windows terminology) for windows:
(defconstant $window-class-name "DUIM-top-level-window")
(defconstant $canvas-class-name "DUIM-drawing-pane")
(defconstant $simple-class-name "DUIM-simple-pane")
(defconstant $dialog-class-name "DUIM-dialog")

; Unique IDs of the above classes as returned by RegisterClass:
(defparameter $window-class-atom 0 (declare (dylan-type $window-class-atom <integer>)))
(defparameter $canvas-class-atom 0 (declare (dylan-type $canvas-class-atom <integer>)))
(defparameter $simple-class-atom 0 (declare (dylan-type $simple-class-atom <integer>)))
(defparameter $dialog-class-atom 0 (declare (dylan-type $dialog-class-atom <integer>)))


(defun register-window-classes ((_port <win32-port>)) (declare (dylan-results))
  (when (equal $window-class-atom 0)
    (setf $window-class-atom
      (register-window-class _port $window-class-name
                               :own-dc? t
                               :resource? t)))
  (when (equal $canvas-class-atom 0)
    (setf $canvas-class-atom
      (register-window-class _port $canvas-class-name
                               ;---*** Should be 'own-dc?: _port.%os-name == #"Windows-NT"'
                               :own-dc? t
                               :use-3d? nil)))
  (when (equal $simple-class-atom 0)
    (setf $simple-class-atom
      (register-window-class _port $simple-class-name
                               :own-dc? nil
                               :use-3d? nil)))
  (when (equal $dialog-class-atom 0)
    (setf $dialog-class-atom
      (register-window-class _port $dialog-class-name
                               :resource? t))))

(defun register-window-class
    ((_port <win32-port>) (name <string>)
     &key (resource? nil) (own-dc? nil) (use-3d? (%use-3d? _port)))
 (declare (dylan-results (class-id <integer>)))
  (with-stack-structure wc :: <pwndclass>
    (setf (lpszclassname-value ; Fill in window class structure with parameters that describe the
    ; main window.
    wc) name)             (setf (style-value ; name of window class
    wc) (%logior $cs-hredraw $cs-vredraw $cs-dblclks
                              (cond (own-dc? $cs-owndc) (t 0))))
    (setf (lpfnwndproc-value wc) wndproc)            (setf (cbclsextra-value ; Window Procedure
    wc) 0)                   (setf (cbwndextra-value ; No per-class extra data.
    wc) (cond (resource? $dlgwindowextra) (t 0)))
    (setf (hinstance-value wc) (application-instance-handle)) (setf (hicon-value ; owner
    wc) (loadicon $null-hinstance $idi-application))
    (setf (hcursor-value wc) (loadcursor $null-hinstance $idc-arrow))
    (setf (hbrbackground-value wc)
      (as <hbrush>
            (+ 1 (cond (use-3d? $color-3dface) (t $color-window)))))
    (setf (lpszmenuname-value wc) $null-string)      ; no menu yet
    (let ((class-id (registerclass wc))))
    (when (zero? class-id)                      (funcall ; register the window class
      report-error "RegisterClass"))
    class-id))


(defun unregister-window-classes () (declare (dylan-results))
  (when (not (equal $window-class-atom 0))
    (setf $window-class-atom
      (unregister-window-class $window-class-name)))
  (when (not (equal $canvas-class-atom 0))
    (setf $canvas-class-atom
      (unregister-window-class $canvas-class-name)))
  (when (not (equal $simple-class-atom 0))
    (setf $simple-class-atom
      (unregister-window-class $simple-class-name)))
  (when (not (equal $dialog-class-atom 0))
    (setf $dialog-class-atom
      (unregister-window-class $dialog-class-name))))

(defun unregister-window-class
    ((name <string>)) (declare (dylan-results (class-id (singleton 0))))
  (check-result "UnregisterClass"
               (unregisterclass name (application-instance-handle)))
  0)


(defmethod dialog-window?
    ((hwnd <hwnd>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (dialog-window? <boolean>)))
  (let ((window-class (getclasslong hwnd $gcw-atom))))
  (when (zero? window-class)
    (report-error "GetClassLong"))
  (equal window-class $dialog-class-atom))


;/ Mirror creation and destruction

(defclass <window-mirror> (<win32-mirror>) ((dylan-slot
  sealed slot window-handle :: <hwnd> ,
     :required-init-keyword :handle) (dylan-slot
  sealed slot %region :: <bounding-box> ,
    :required-init-keyword :region) (dylan-slot
  sealed slot %dc :: <hdc> = $null-hdc) (dylan-slot
  sealed slot %background-brush = nil) (dylan-slot
  ; Store the actual resource for the mirror if any
  sealed slot %mirror-resource :: false-or (<window-resource>) = nil ,
    :init-keyword :resource)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<window-mirror>))
(define-domain initialize sealed <window-mirror>)

; This is intentionally _not_ sealed
(defmethod do-make-mirror
    ((_port <win32-port>) (sheet <sheet>))
 (declare (dylan-results (mirror <win32-mirror>)))
  (ignore _port)
  (let ((parent (sheet-device-parent sheet))))
  (let ((resource-id (sheet-resource-id sheet))))
  (let ((mirror (cond ((and resource-id (%mirror-resource (sheet-direct-mirror parent)))
        (make-sheet-mirror-from-resource parent sheet resource-id))
      (t
        (make-sheet-mirror parent sheet))))))
  (note-mirror-created sheet mirror)
  mirror)

(defgeneric make-sheet-mirror
    ((parent <abstract-sheet>) (sheet <abstract-sheet>)))
 (=> mirror :: <win32-mirror>)

(defgeneric make-sheet-mirror-from-resource
    ((parent <abstract-sheet>) (sheet <abstract-sheet>)
     (resource-id <resource-id>)))
 (=> mirror :: <win32-mirror>)

(defgeneric note-mirror-created
    ((sheet <abstract-sheet>) (mirror <win32-mirror>))) (=>)

(defmethod note-mirror-created
    ((sheet <sheet>) (mirror <win32-mirror>)) (declare (dylan-results))
  nil)

(defmethod note-mirror-created
    ((sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-results))
  (let ((parent (sheet-parent sheet))))
  (and parent (lower-non-device-parents (port sheet) sheet)))

; Lower the mirror for any ancestor sheets that are considered
; siblings rather than parents. We have to lower them so that
; the 'virtual child' is higher in the z-order. Note that parent
; can be #f for certain fake gadgets like the combo box text field.
(defmethod lower-non-device-parents
    ((_port <win32-port>) (sheet <sheet>)) (declare (dylan-results))
  (let ((device-parent (sheet-device-parent sheet))))
  (loop for ancestor = sheet-parent (sheet) then sheet-parent (ancestor) ,
       :while ancestor & ancestor ~== device-parent do
    (let ((mirror (sheet-direct-mirror ancestor))))
    (and mirror (lower-mirror _port ancestor mirror))))

(defmethod make-sheet-mirror
    ((parent <sheet>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <window-mirror>)))
  (multiple-value-bind (left top right bottom) (sheet-native-edges sheet))
  (let ((own-dc? (instance? sheet <permanent-medium-mixin>))))
  (let ((options (%logior $ws-child
              (dylan-case
                (and (sheet-tab-stop? sheet) (sheet-accepts-focus? sheet)) =>
                  (%logior $ws-group $ws-tabstop)
                otherwise =>
                  0)))))
  (let ((handle (createwindowex
        0                             ; Extended styles
         (cond (own-dc? $canvas-class-name) (t $simple-class-name))
         $null-string                  ; no title
         options                       ; Window style
         left                          ; x position
         top                           (- ; y position
         right left)                  (- ; width
         bottom top)                  (funcall ; height
         window-handle parent)         ; parent window
         $null-hmenu                   (funcall ; Use the window class menu
         application-instance-handle)
         $null-void))) (declare (dylan-type handle <hwnd>)))                   (funcall ; No data in our WM_CREATE
  check-result "CreateWindow" handle)
  (let ((mirror (make <window-mirror>
           :sheet sheet :handle handle
           :region (make-bounding-box left top right bottom)))))
  (when own-dc?
    (let ((background (get-default-background (port sheet) sheet))))
    (when (color? background)
      (multiple-value-bind (red green blue) (color-rgb background))
      (let ((color (rgb (truncate (* red $max-int-color))
              (truncate (* green $max-int-color))
              (truncate (* blue $max-int-color))))))
      (let ((hdc (get-dc mirror))))
      (setbkcolor hdc color)))
  (when (gadget? sheet)
    (let ((documentation (gadget-documentation sheet))))
    (and documentation (register-tooltip-for-sheet sheet documentation)))
  mirror)

(defmethod make-sheet-mirror-from-resource
    ((parent <sheet>) (sheet <sheet>) (resource-id <resource-id>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <window-mirror>)))
  (let ((_port (port sheet))))
  (let ((resource (lookup-control (%mirror-resource (sheet-mirror parent)) resource-id))) (declare (dylan-type resource <window-resource>)))
  (let ((handle (getdlgitem (window-handle parent) resource-id))) (declare (dylan-type handle <hwnd>)))
  (check-result "GetDlgItem" handle)
  (multiple-value-bind (x y) (window-position resource))
  (multiple-value-bind (width height) (window-size resource))
  (multiple-value-bind (x y) (win32-dialog-units->pixels _port x y))
  (multiple-value-bind (width height) (win32-dialog-units->pixels _port width height))
  (duim-debug-message "Sheet geometry %= from resource: %d x %d at %d, %d"
                     sheet width height x y)
  (initialize-sheet-geometry sheet x y width height)
  (initialize-sheet-from-resource sheet handle)
  (multiple-value-bind (left top right bottom) (sheet-native-edges sheet))
  (let ((mirror (make <window-mirror>
           :sheet sheet :handle handle
           :resource resource
           :region (make-bounding-box left top right bottom)))))
  (when (gadget? sheet)
    (let ((documentation (gadget-documentation sheet))))
    (and documentation (register-tooltip-for-sheet sheet documentation)))
  mirror)

; Methods for this function are intended to initialize sheet objects from
; the mirror that was created from a resource.  For example, the method
; on buttons might initialize 'gadget-label' and 'gadget-value'.
(defgeneric initialize-sheet-from-resource
    ((sheet <abstract-sheet>) (handle <hwnd>)) (declare (dylan-modifiers open))) (=>)

(defmethod initialize-sheet-from-resource
    ((sheet <sheet>) (handle <hwnd>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

; This is only ever called on mirrored sheets
(defmethod erase-background
    ((sheet <sheet>) (mirror <window-mirror>) (hdc <hdc>)) (declare (dylan-results))
  (let ((brush (mirror-background-brush sheet mirror))))
  (multiple-value-bind (width height) (sheet-size sheet))
  (let ((pen $null-hpen)) (declare (dylan-type pen <hpen>)))
  (funcall ;---*** Do we need to restore the DC afterwards?
  check-result "SelectObject (null pen)" (selectobject hdc pen))
  (check-result "SelectObject (brush)" (selectobject hdc brush))
  (funcall ;--- '+ 1' because Windows doesn't draw the lower-right of rectangles
  rectangle hdc 0 0 (+ width 1) (+ height 1)))

(defmethod mirror-background-brush
    ((sheet <sheet>) (mirror <window-mirror>))
 (declare (dylan-results (brush <hbrush>)))
  (or (%background-brush mirror)
  (progn
      (let ((background (get-default-background (port sheet) sheet))))
      (assert (color? background)
             "Non-color background %= not currently supported for sheet %="
             sheet background)
      (dylan-case
        (eq background $white) =>
          (setf (%background-brush mirror) $white-hbrush)
        (eq background $black) =>
          (setf (%background-brush mirror) $black-hbrush)
        otherwise =>
          (let ((color (%color->native-color background))))
          (setf (%background-brush mirror)
            (check-result "CreateSolidBrush" (createsolidbrush color)))))))

(defmethod destroy-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((background-brush (%background-brush mirror))))
  (when background-brush
    (let ((background-brush background-brush)) (declare (dylan-type background-brush <hbrush>)))
    (check-result "DeleteObject" (deleteobject background-brush))
    (setf (%background-brush mirror) nil))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  ; For our own subclassed windows, this will get us a WM_DESTROY
  (unless (null-handle? handle)
    (destroywindow handle)       ; error-checking probably won't buy anything...
  )
  ; Note that top level sheets invoke 'note-mirror-destroyed' when
  ; a WM_DESTROY is issued, but non-top level sheets won't see that
  (unless (instance? sheet <top-level-sheet>)
    (note-mirror-destroyed sheet mirror))
  (setf (sheet-direct-mirror sheet) nil))

(defmethod note-mirror-destroyed
    ((sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (setf (window-mirror handle) nil)
  (setf (window-handle mirror) $null-hwnd))

; Cope with an embedded sheet being destroyed by its container,
; as happens with an OLE component
(defmethod note-mirror-destroyed
    ((sheet <win32-embedded-top-level-sheet>) (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (local (local-method note-destroyed ((sheet <sheet>))
          (let ((mirror (sheet-direct-mirror sheet))))
          (when (instance? mirror <win32-mirror>)
            (do-sheet-children note-destroyed sheet)
            (note-mirror-destroyed sheet mirror))))
  (do-sheet-children note-destroyed sheet)
  (next-method))

(defmethod note-mirror-destroyed
    ((gadget <win32-subclassed-gadget-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (when handle
    (funcall ; Need to remove the override command handler before disconnecting the
    ; handle from the mirror
    setwindowlong handle $gwl-wndproc (pointer-address (%old-wndproc gadget))))
  (next-method))


;/ Mirror DC handling

(defmethod get-dc
    ((mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (hdc <hdc>)))
  (let ((hdc (%dc mirror))) (declare (dylan-type hdc <hdc>)))
  (when (null-handle? hdc)
    (setf hdc (getdc (window-handle mirror)))
    (check-result "GetDC" hdc)
    (setf (%dc mirror) hdc))
  hdc)

(defmethod release-dc
    ((mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((hdc (%dc mirror))) (declare (dylan-type hdc <hdc>)))
  (unless (null-handle? hdc)
    (let ((handle (window-handle mirror))))
    (unless (zero? (releasedc handle hdc))
      (setf (%dc ; For CS_OWNDC windows, 'ReleaseDC' is a no-op.  Invalidate
      ; the drawing state only if we actually released the DC.
      ; Note that we need the DC in order to invalidate the cached info,
      ; so we do a local get and release here.
      mirror) $null-hdc)          ; force 'get-DC' to really call GetDC
      (let ((hdc (get-dc mirror))) (declare (dylan-type hdc <hdc>))) ; now really get a DC
      (let ((medium (sheet-medium (mirror-sheet mirror)))))
      (when medium
        (setf (medium-drawing-state-cache medium) 0))
      (funcall ; Note that mustn't invalidate this slot until AFTER we've decached
      ; the drawing state.  Otherwise decaching will cause GetDC to be
      ; called without a corresponding ReleaseDC, which is a Bad Thing.
      releasedc handle hdc)
      (setf (%dc mirror) $null-hdc))))

; No-op method, since it appears this can get called on menu mirrors
(defmethod release-dc
    ((mirror <win32-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

(defmethod repaint-sheet-with-dc
    ((sheet <sheet>) (hdc <hdc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (sheet-handles-repaint? sheet)
    (let ((mirror (sheet-mirror sheet))) (declare (dylan-type mirror <window-mirror>)))
    (let ((old-hdc (%dc mirror))))
    (let ((parent (find-sheet-with-medium sheet))))
    (let ((medium (sheet-medium parent))))
    (block
      (setf (%dc mirror) hdc)
      (setf (medium-drawing-state-cache medium) 0)
      (funcall ;---*** Should first fill the background with the appropriate color
      ;---*** if not using the default.
      ; Not going through 'repaint-sheet' because we don't want it to
      ; do the children.  Most of what it does is not relevant here anyway.
      handle-repaint sheet medium (sheet-region sheet))
    (dylan-cleanup
      (setf (medium-drawing-state-cache medium) 0)
      (setf (%dc mirror) old-hdc)))))

; Draw sheet and its children into the given DC, scaled and offset.
(defun repaint-in-dc-recursive
    ((sheet <basic-sheet>) (hdc <hdc>)
     (x-scale <real>) (y-scale <real>)
     (x-offset <real>) (y-offset <real>)) (declare (dylan-results))
  (duim-debug-message "  repaint-in-dc-recursive(%=,,,,%=,%=)
"
                     sheet x-offset y-offset)
  (cond ((and (sheet-handles-repaint? sheet)
      (instance? sheet <sheet-with-medium-mixin>))
    ; Use the sheet's 'handle-repaint' method
    (let ((medium (sheet-medium sheet))))
    (let ((xform (cond ((and (equal x-scale 1) (equal y-scale 1))
          (funcall ; Special case hack because 'make-translation-transform' is always
          ; available, but 'make-transform' only works if the optional
          ; 'duim-extended-geometry' library is loaded.  Don't require the
          ; caller to 'use duim-extended-geometry' unless scaling is needed.
          make-translation-transform x-offset y-offset))
        (t
          (make-transform x-scale 0 0 y-scale x-offset y-offset))))))
    (with-transform medium xform
      (repaint-sheet-with-dc sheet hdc)))
#|
  // Not useful until we figure out how to do the coordinate transformation.
  // Might need to use w/ModifyWorldTransform                   ???
  // Or maybe draw into a bit map that can be pasted into the proper place?
  elseif (instance?(sheet, <win32-gadget-mixin>))
    // This may be a Windows control that we can ask Windows to draw.
    let handle = window-handle(sheet);
    when (handle)
      let drawn? = zero?(SendMessage(handle, $WM-PAINT, pointer-address(hDC), 0));
      duim-debug-message("  WM_PAINT %s\n",
                         if(drawn?) "OK" else "not handled" end);
    end;
|#
  )
  (loop for child :: <basic-sheet> in sheet-children (sheet) do
    (multiple-value-bind (x y) (sheet-position child))
    (repaint-in-dc-recursive child hdc
                            x-scale y-scale
                            (+ (* x x-scale) x-offset) (+ (* y y-scale) y-offset))))


;/ Mirror manipulation

; For non-top-level sheets, we just show the window
(defmethod map-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (showwindow handle $sw-shownormal)   (funcall ; no status code for this
  ; Sends WM_PAINT message and returns status
  check-result "UpdateWindow" (updatewindow handle)))

(defmethod unmap-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (showwindow handle $sw-hide)          ; no status code for this
)

(defmethod raise-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)
     &key (activate? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore activate?)
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (check-result "SetWindowPos ($HWND-TOP)"
               (setwindowpos handle $hwnd-top 0 0 0 0
                            (%logior $swp-nomove $swp-nosize))))

(defmethod lower-mirror
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (check-result "SetWindowPos ($HWND-BOTTOM)"
               (setwindowpos handle $hwnd-bottom 0 0 0 0
                            (%logior $swp-nomove $swp-nosize))))

(defmethod mirror-visible?
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (visible? <boolean>)))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (iswindowvisible handle))


;/ Window mirrors

(defmethod mirror-edges
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (box-edges (%region mirror)))

(defmethod set-mirror-edges
    ((_port <win32-port>) (sheet <sheet>) (mirror <window-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (setf (%region mirror) (set-box-edges (%region mirror) left top right bottom))
  (duim-debug-message "Setting mirror edges for %= to %d x %d at %d,%d"
                     sheet (- right left) (- bottom top) left top)
  ; Just change the size and position without doing anything else
  (let ((flags (%logior $swp-noactivate $swp-nozorder))))
  (funcall ; Note that using 'MoveWindow(handle, left, top, right, bottom, #f)'
  ; would send a WM_SIZE message, which would cause redundant overhead
  ; at best, or infinite recursion at worst.
  check-result "SetWindowPos"
               (setwindowpos handle $null-hwnd
                            left top (- right left) (- bottom top) flags)))

; Returns the position of the sheet in "absolute" (screen) coordinates
(defmethod sheet-screen-position
    ((_port <win32-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind ((mirror <window-mirror>) (transform <transform>)) (cond ((sheet-direct-mirror sheet)
        (values (sheet-direct-mirror sheet) $identity-transform))
      (t
        (let ((parent (sheet-device-parent sheet))))
        (let ((transform (sheet-delta-transform sheet parent))))
        (values (sheet-direct-mirror parent) transform))))
  ; Get the position of the sheet in its mirrored parent's coordinates
  (multiple-value-bind (x y) (transform-position transform 0 0))
  (client-to-screen-position mirror x y))

(defmethod client-to-screen-position
    ((mirror <window-mirror>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (screen-x <integer>) (screen-y <integer>)))
  (with-stack-structure point :: <lppoint>
    (setf (x-value point) x)
    (setf (y-value point) y)
    (clienttoscreen (window-handle mirror) point)
    (values (x-value point) (y-value point))))

(defmethod screen-to-client-position
    ((mirror <window-mirror>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (client-x <integer>) (client-y <integer>)))
  (with-stack-structure point :: <lppoint>
    (setf (x-value point) x)
    (setf (y-value point) y)
    (screentoclient (window-handle mirror) point)
    (values (x-value point) (y-value point))))


;/ Win32 panes

(defclass <win32-pane-mixin>
    (<standard-input-mixin>
     <mirrored-sheet-mixin>) () (declare (dylan-modifiers open abstract)))

; Returns #t, meaning that the port will take care of repainting mirrors
(defmethod port-handles-repaint?
    ((_port <win32-port>) (sheet <mirrored-sheet-mixin>))
 (declare (dylan-results (true? <boolean>)))
  t)


(defmethod do-with-atomic-redisplay
    ((sheet <win32-pane-mixin>) (continuation <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (let ((handle (window-handle sheet))))
  (cond (handle
    (with-delayed-drawing handle
      (continuation sheet)))
  (t
    (continuation sheet))))


;/ Port defaults

(defmethod port-default-foreground
    ((_port <win32-port>) (sheet <sheet>))
 (declare (dylan-results (foreground (false-or <ink>))))
  (%native-color->color (getsyscolor $color-windowtext)))

; Most sheets should show up with the standard 3d "gray" background...
(defmethod port-default-background
    ((_port <win32-port>) (sheet <sheet>))
 (declare (dylan-results (background (false-or <ink>))))
  (%native-color->color (getsyscolor (cond ((%use-3d? _port) $color-3dface) (t $color-window)))))

; ...but drawing panes should defaultly have a "white" background
(defmethod port-default-background
    ((_port <win32-port>) (sheet <drawing-pane>))
 (declare (dylan-results (background (false-or <ink>))))
  (%native-color->color (getsyscolor $color-window)))

; Viewports try to take their background from their child
(defmethod port-default-background
    ((_port <win32-port>) (sheet <viewport>))
 (declare (dylan-results (background (false-or <ink>))))
  (let ((child (sheet-child sheet))))
  (cond (child
    (port-default-background _port child))
  (t
    (next-method))))

(defmethod port-default-background
    ((_port <win32-port>) (sheet <homegrown-control-mixin>))
 (declare (dylan-results (background (false-or <ink>))))
  (%native-color->color (getsyscolor $color-window)))

(defmethod port-default-background
    ((_port <win32-port>) (sheet <homegrown-control-layout-mixin>))
 (declare (dylan-results (background (false-or <ink>))))
  (%native-color->color (getsyscolor $color-window)))

; FYI, the normal size on Windows is 8-points
; We arrange to map this to something close to ANSI_VAR_FONT
(defconstant $win32-default-text-style (make <text-style>
           :family :|sans-serif| :weight :|normal|
           :slant :|roman| :size :|normal|))

; Note that this "default default" text style is _not_ the one that we use
; for gadgets.  There's another method for that on <win32-gadget-mixin>.
(defmethod port-default-text-style
    ((_port <win32-port>) (sheet <sheet>))
 (declare (dylan-results (text-style (false-or <text-style>))))
  $win32-default-text-style)
