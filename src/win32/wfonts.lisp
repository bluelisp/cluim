;;; Module:    win32-duim
;;; Synopsis:  Win32 font mapping implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 font management

(defclass <win32-font> (<object>) ((dylan-slot
  sealed slot %font-handle :: <hfont> ,
    :required-init-keyword :handle) (dylan-slot
  sealed slot %font-text-style :: false-or (<standard-text-style>) = nil ,
    :init-keyword :text-style) (dylan-slot
  sealed slot %font-height :: <integer> = 0) (dylan-slot
  sealed slot %font-width :: <integer> = 0) (dylan-slot
  sealed slot %font-max-width :: <integer> = 0) (dylan-slot
  sealed slot %font-ascent :: <integer> = 0) (dylan-slot
  sealed slot %font-descent :: <integer> = 0)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-font>))
(define-domain initialize sealed <win32-font>)

; ---*** hughg, 1999/08/02: The element-type of the face-name return value
; is meant to be <TCHAR>, which is "A WCHAR if UNICODE is defined, a CHAR
; otherwise.", but I'm not sure how to handle that.  The size must be less
; than $LF-FACESIZE, to allow the C string size, including NULL terminator,
; to be no more than $LF-FACESIZE.
(defmethod font-components-from-text-style
    ((_port <win32-port>) (text-style <standard-text-style>) character-set) (declare (dylan-modifiers sealed))
 (declare (dylan-results (height <integer>)
     (width <integer>)
     (escapement <integer>)
     (orientation <integer>)
     (weight <integer>)
     (italic <integer>)
     (underline <integer>)
     (strikeout <integer>)
     (charset <integer>)
     (output-precision <integer>)
     (clip-precision <integer>)
     (quality <integer>)
     (pitch-and-family <integer>)
     (face-name <string>)))
  (multiple-value-bind (family name weight slant _size underline? strikeout?) (text-style-components text-style))
  (cond (name
    (when (> (size name) (- $lf-facesize 1))
      (setf name (copy-sequence name :end (- $lf-facesize 1)))))
  (t
    (setf name "")))
  (let ((charset
    (dylan-select character-set
      nil => $default-charset
      ;--- Are these reasonable values for the character set?
      :|ANSI| , :|ISO-Latin-1| , :|Windows| , :|ASCII| => $ansi-charset
      :|OEM| , :|PC| => $oem-charset
      :|symbol| => $symbol-charset
      ;--- Later, add support for non-Latin character sets
      otherwise => $default-charset))))
  (let ((weight (dylan-select weight
        ; Standard values:
        :|normal| => 400
        :|bold| => 700
        ; Other values, following Windows terminology:
        :|thin| => 100
        :|extra-light| => 200
        :|light| => 300
        :|medium| => 500
        :|demibold| => 600
        :|extra-bold| => 800
        :|black| => 900
        otherwise => 400))))
  (let ((pitch-and-family (dylan-select family
        :|fix| => (logior $fixed-pitch $ff-modern)
        :|serif| => (logior $variable-pitch $ff-roman)
        :|sans-serif| => (logior $default-pitch $ff-swiss)
        :|symbol| => (setf charset $symbol-charset)
                         (logior $default-pitch $ff-dontcare)
        :|script| => (logior $default-pitch $ff-script)
        :|decorative| => (logior $default-pitch $ff-decorative)
        otherwise => (logior $default-pitch $ff-dontcare)))))
  (let ((italic (dylan-select slant
        :|roman| => 0
        :|italic| => 1
        :|oblique| => 1
        otherwise => 0))))
  (let ((height (- (round/ (* _size (win32-pixels-per-inch _port)) 72)))))
  (values height                ; height
         0                     ; width not specified
         0                     ; escapement (1/10 degree)
         0                     ; orientation (1/10 degree)
         weight                ; weight,
         italic                ; italic?
         (cond (underline? 1) (t 0))
         (cond (strikeout? 1) (t 0))
         charset               ; character set
         $out-tt-precis        ; criteria - use TrueType
         $clip-default-precis  ; clip precision
         $default-quality      ; quality
         pitch-and-family      ; pitch and family
         name)                  ; typeface name
)

(defmethod do-text-style-mapping
    ((_port <win32-port>) (text-style <standard-text-style>) character-set) (declare (dylan-modifiers sealed))
 (declare (dylan-results (font <win32-font>)))
  (let ((text-style (standardize-text-style _port text-style
                             :character-set character-set))))
  (let ((table (port-font-mapping-table _port))) (declare (dylan-type table <object-table>)))
  (let ((font (gethash table text-style))))
  (dylan-case
    font =>
      font
    (eq text-style $win32-default-gadget-text-style) =>
      (let ((hfont $gui-hfont)) (declare (dylan-type hfont <hfont>)))
      (let ((font (make <win32-font>
                      :handle hfont :text-style text-style))))
      (setf (gethash table text-style) font)
      font
    otherwise =>
      (multiple-value-bind (&rest font-components) (font-components-from-text-style _port text-style character-set))
      (let ((hfont (apply createfont font-components))) (declare (dylan-type hfont <hfont>)))
      (when (null-handle? hfont)
        (report-error "CreateFont")
        (setf hfont (pointer-cast <hfont> (getstockobject $ansi-fixed-font))))
      (let ((font (make <win32-font>
                      :handle hfont :text-style text-style))))
      (setf (gethash table text-style) font)
      font))

; Table of font sizes
;--- We should compute the numbers based on either device characteristics
;--- or some user option
(defconstant $win32-logical-sizes (vector (vector :|normal| 8)   ; put most common one first for efficiency
        (vector :|small| 7)
        (vector :|large| 10)
        (vector :|very-small| 6)
        (vector :|very-large| 12)
        (vector :|tiny| 5)
        (vector :|huge| 16)) (declare (dylan-type $win32-logical-sizes <simple-object-vector>)))

;--- This approach seems unnecessarily clumsy; we might as well just have
;--- 'do-text-style-mapping' do the table lookup directly itself.  We shouldn't
;--- need to cons up a whole new text-style object just to map the size.
(defmethod standardize-text-style
    ((_port <win32-port>) (text-style <standard-text-style>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style <text-style>)))
  (cond ((eq text-style $win32-default-gadget-text-style)
    text-style)
  (t
    (apply standardize-text-style-size
          _port text-style $win32-logical-sizes keys))))


;/ Font metrics

(defmethod font-width
    ((text-style <text-style>) (_port <win32-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (width <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font height ascent descent)
  width)

(defmethod font-height
    ((text-style <text-style>) (_port <win32-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (height <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font width ascent descent)
  height)

(defmethod font-ascent
    ((text-style <text-style>) (_port <win32-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (ascent <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font width height descent)
  ascent)

(defmethod font-descent
    ((text-style <text-style>) (_port <win32-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (descent <integer>)))
  (multiple-value-bind (font width height ascent descent) (apply font-metrics text-style _port keys))
  (ignore font width height ascent)
  descent)

(defmethod fixed-width-font?
    ((text-style <text-style>) (_port <win32-port>) &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (fixed? <boolean>)))
  (multiple-value-bind (font width) (font-metrics text-style _port :character-set character-set))
  (let ((maximum-width (%font-max-width font))))
  (equal width maximum-width))

(defmethod fixed-width-font?
    ((text-style <standard-text-style>) (_port <win32-port>) &key character-set) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (fixed? <boolean>)))
  (dylan-select text-style-family (text-style)
    :|fix| => t
    :|serif| => nil
    otherwise => (next-method)))

(defmethod font-metrics
    ((text-style <text-style>) (_port <win32-port>)
     &rest keys &key character-set) (declare (dylan-modifiers sealed))
 (declare (dylan-results font
     (width <integer>) (height <integer>) (ascent <integer>) (descent <integer>)))
  (let ((font (apply text-style-mapping _port text-style keys))) (declare (dylan-type font <win32-font>)))
  (windows-font-metrics font _port))

(defun windows-font-metrics
    ((font <win32-font>) (_port <win32-port>))
 (declare (dylan-results (font <win32-font>)
     (width <integer>) (height <integer>) (ascent <integer>) (descent <integer>)))
  (when (zero? (%font-height font))
    (let ((hdc (%memory-hdc _port))) (declare (dylan-type hdc <hdc>)))
    (let ((hfont (%font-handle font))) (declare (dylan-type hfont <hfont>)))
    (check-result "SelectObject font" (selectobject hdc hfont))
    (with-stack-structure ptm :: <lptextmetric>
      (check-result "GetTextMetrics" (gettextmetrics hdc ptm))
      (setf (%font-height font) (tmheight-value ptm))
      (setf (%font-width font) (tmavecharwidth-value ptm))
      (setf (%font-max-width font) (tmmaxcharwidth-value ptm))
      (setf (%font-ascent font) (tmascent-value ptm))
      (setf (%font-descent font) (tmdescent-value ptm))))
  (values font
         (%font-width font) (%font-height font) (%font-ascent font) (%font-descent font)))


;/ Fonts -> text styles

(defmethod make-text-style-from-font
    ((_port <win32-port>) (logfont <c-pointer>))
 (declare (dylan-results (text-style <text-style>)))
  (let ((logfont (pointer-cast <lplogfont> logfont))) (declare (dylan-type logfont <lplogfont>)))
  (let ((lffamily (logand (as <integer> (lfpitchandfamily-value logfont)) #x00F0))) (declare (dylan-type lffamily <integer>)))
  (let ((lfweight (lfweight-value logfont))) (declare (dylan-type lfweight <integer>)))
  (let ((lfitalic (as <integer> (lfitalic-value logfont)))) (declare (dylan-type lfitalic <integer>)))
  (let ((lfheight (lfheight-value logfont))) (declare (dylan-type lfheight <integer>)))
  (let ((lfunderline (as <integer> (lfunderline-value logfont)))) (declare (dylan-type lfunderline <integer>)))
  (let ((lfstrikeout (as <integer> (lfstrikeout-value logfont)))) (declare (dylan-type lfstrikeout <integer>)))
  (let ((lffacename (loop for null-position from 0 below ($lf-facesize - 1) ,
           :until lffacename-array (logfont , null-position) = #\Null do
        ; Just iterating, looking for the NULL terminator.
        ; If there isn't one (which would be an error), we'll stop at the
        ; $FL-FACESIZE limit anyway, thereby silently "fixing" the error.
      finally
        (cond ((eq null-position 0)
          "")
        (t
          (let ((lffacename (make <string> :size null-position :fill #\Space))) (declare (dylan-type lffacename <string>)))
          (loop for i from 0 below null-position do
            (setf (aref lffacename i) (pointer-value (lffacename-value logfont) :index i)))
          lffacename))))) (declare (dylan-type lffacename <string>)))
  (make-text-style-from-font-components
    _port lffamily lffacename lfweight lfitalic lfheight lfunderline
     lfstrikeout :logfont logfont))

(defmethod make-text-style-from-font
    ((_port <win32-port>) (hfont <hfont>))
 (declare (dylan-results (text-style <text-style>)))
  ; Since Windows provides no mapping from an HFONT to a LOGFONT,
  ; we have to go through GetTextMetrics instead
  (multiple-value-bind ((lffamily <integer>) (lfweight <integer>) (lfitalic <integer>)
       (lfheight <integer>) (lfunderline <integer>) (lfstrikeout <integer>)) (values 0 0 0 0 0 0))
  (let ((hdc (%memory-hdc _port))) (declare (dylan-type hdc <hdc>)))
  (check-result "SelectObject font" (selectobject hdc hfont))
  (with-stack-structure ptm :: <lptextmetric>
    (check-result "GetTextMetrics" (gettextmetrics hdc ptm))
    (setf lffamily (logand (as <integer> (tmpitchandfamily-value ptm)) #x00F0))
    (setf lfweight (tmweight-value ptm))
    (setf lfitalic (as <integer> (tmitalic-value ptm)))
    (setf lfheight (- (- (tmheight-value ptm) (tminternalleading-value ptm))))
    (setf lfunderline (as <integer> (tmunderlined-value ptm)))
    (setf lfstrikeout (as <integer> (tmstruckout-value ptm))))
  (let ((lffacename (with-stack-structure buffer :: <lptstr> :element-count $lf-facesize
        (check-result "GetTextFace" (gettextface hdc $lf-facesize buffer))
        (map-as <string> identity buffer)))) (declare (dylan-type lffacename <string>)))
  (make-text-style-from-font-components
    _port lffamily lffacename lfweight lfitalic lfheight lfunderline
     lfstrikeout :hfont hfont))

(defmethod make-text-style-from-font-components
    ((_port <win32-port>)
     (lffamily <integer>) (lffacename <string>) (lfweight <integer>)
     (lfitalic <integer>) (lfheight <integer>) (lfunderline <integer>)
     (lfstrikeout <integer>)
     &key hfont logfont)
 (declare (dylan-results (text-style <text-style>)))
  (block return
    (let ((family (dylan-select lffamily
          $ff-modern => :|fix|
          $ff-roman => :|serif|
          $ff-swiss => :|sans-serif|
          $ff-script => :|script|
          $ff-decorative => :|decorative|
          otherwise => :|fix|
#|
            let handle
              = case
                  hFont   => hFont;
                  logfont => null-handle(<HFONT>);      //---*** how to get a useful handle?
                end;
            // No family match, so return a device font
            return(make-device-font(_port, make(<win32-font>, handle: handle)));
|#
        ))))
    (let ((face-name (cond ((empty? lffacename) nil) (t lffacename)))))
    (let ((weight (dylan-select lfweight
          400 => :|normal|
          700 => :|bold|
          100 => :|thin|
          200 => :|extra-light|
          300 => :|light|
          500 => :|medium|
          600 => :|demibold|
          800 => :|extra-bold|
          900 => :|black|
          otherwise => :|normal|))))
    (let ((slant (cond ((zero? lfitalic) :|roman|) (t :|italic|)))))
    ; lfHeight = -round/(point-size * GetDeviceCaps(LOGPIXELSY), 72)
    ; You can figure out how to get point-size from that!
    (let ((point-size (round/ (* (- lfheight) 72) (win32-pixels-per-inch _port)))))
    (let ((logsize (progn
          (let ((i (find-key $win32-logical-sizes (lambda (x) (eq (aref x 1) point-size))))))
          (and i (aref (aref $win32-logical-sizes i) 0))))))
    (let ((underline? (not (zero? lfunderline)))))
    (let ((strikeout? (not (zero? lfstrikeout)))))
    (make-text-style family face-name weight slant (or logsize point-size)
                    :underline? underline? :strikeout? strikeout?)))

(defmethod make-text-style-from-name-and-size
    ((_port <win32-port>) (font-name <string>) (font-size <integer>))
 (declare (dylan-results (text-style (false-or <text-style>))))
  nil)


;/ Text measurement

(defmethod text-size
    ((_port <win32-port>) (char <character>)
     &key (text-style <text-style> $default-text-style)
          :start _start :end _end (do-newlines? nil) (do-tabs? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (largest-x <integer>) (largest-y <integer>)
     (cursor-x <integer>) (cursor-y <integer>) (baseline <integer>)))
  (ignore _start _end do-newlines?)
  ;---*** Should be using <C-unicode-string> when supported by following method
  (with-stack-structure c-string :: <c-string> :size 2 :fill char
    (text-size _port c-string :end 1 :text-style text-style)))

;---*** What do we do about Unicode strings?
(defmethod text-size
    ((_port <win32-port>) (string <string>)
     &key (text-style <text-style> $default-text-style)
          :start _start :end _end (do-newlines? nil) (do-tabs? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (largest-x <integer>) (largest-y <integer>)
     (cursor-x <integer>) (cursor-y <integer>) (baseline <integer>)))
  (let ((length (size string))) (declare (dylan-type length <integer>)))
  (let ((_start (or _start 0))) (declare (dylan-type _start <integer>)))
  (let ((_end (or _end length))) (declare (dylan-type _end <integer>)))
  (dylan-case
    do-tabs? =>
      (multiple-value-bind ((font <win32-font>) width height ascent descent) (font-metrics text-style _port))
      (ignore width height)
      (let ((hdc (%memory-hdc _port))) (declare (dylan-type hdc <hdc>)))
      (let ((hfont (%font-handle font))) (declare (dylan-type hfont <hfont>)))
      (check-result "SelectObject font" (selectobject hdc hfont))
      (let ((substring (cond ((and (equal _start 0) (equal _end length)) string)
          (t (copy-sequence string :start _start :end _end))))))
      (let ((width 0)) (declare (dylan-type width <integer>)))
      (let ((height 0)) (declare (dylan-type height <integer>)))
      (with-c-string (equal c-string substring)
        (let ((dword (gettabbedtextextent hdc c-string (- _end _start)
                                0 (null-pointer <lpint>)))))
        (setf width (loword dword))
        (setf height (hiword dword)))
      (let ((baseline (- height descent))))
      (values width height width height baseline)
    do-newlines? =>
      (next-method)
    otherwise =>
      (multiple-value-bind ((font <win32-font>) width height ascent descent) (font-metrics text-style _port))
      (ignore width height)
      (let ((hdc (%memory-hdc _port))) (declare (dylan-type hdc <hdc>)))
      (let ((hfont (%font-handle font))) (declare (dylan-type hfont <hfont>)))
      (check-result "SelectObject font" (selectobject hdc hfont))
      (let ((width 0)) (declare (dylan-type width <integer>)))
      (let ((height 0)) (declare (dylan-type height <integer>)))
      ;---*** It would be great if 'with-c-string' took start & end!
      (let ((substring (cond ((and (equal _start 0) (equal _end length)) string)
          (t (copy-sequence string :start _start :end _end))))))
      (with-c-string (equal c-string substring)
        (with-stack-structure lpsize :: <lpsize>
          (check-result "GetTextExtentPoint32"
                       (gettextextentpoint32 hdc c-string (- _end _start) lpsize))
          (setf width (cx-value lpsize))
          (setf height (cy-value lpsize))))
      (let ((baseline (- height descent))))
      (values width height width height baseline)))

; Unattached Dylan comments
 #| :: <unsigned-int> |#       //--- no useful FFI type for <DWORD>
          
