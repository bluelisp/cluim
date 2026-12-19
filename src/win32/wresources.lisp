;;; Module:    Win32-duim
;;; Synopsis:  Windows resource decoding
;;; Author:    Roman Budzianowski, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defun pointer+
    ((p <c-statically-typed-pointer>) (offset <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (p <c-statically-typed-pointer>)))
  (pointer-value-address p :index offset))

(defun pointer-address-16
    (p) (declare (dylan-modifiers inline)) (declare (dylan-results p-16))
  (%logand (%+ p 1) (as <machine-word> #xFFFFFFFE)))

(defun pointer-address-32
    (p) (declare (dylan-modifiers inline)) (declare (dylan-results p-32))
  (%logand (%+ p 3) (as <machine-word> #xFFFFFFFC)))


;/ Basic types and classes

(defconstant <raw-resource-id> <lptstr>)

(defconstant <resource-id> (type-union <raw-resource-id> <unsigned-int> <string>))

(defconstant <resource-type> (type-union <raw-resource-id> <unsigned-int> <string>))

; define constant $button-class     :: <integer> = #x0080;
; define constant $edit-class       :: <integer> = #x0081;
; define constant $static-class     :: <integer> = #x0082;
; define constant $list-box-class   :: <integer> = #x0083;
; define constant $scroll-bar-class :: <integer> = #x0084;
; define constant $combo-box-class  :: <integer> = #x0085;


;/ Basic protocols

(defgeneric resource-id
    ((resource <resource>))) (=> id :: <resource-id>)
(defgeneric resource-type
    ((resource <resource>))) (=> type :: <resource-type>)

(defclass <resource> (<object>) () (declare (dylan-modifiers abstract)))


(defgeneric window-position
    ((resource <window-resource>))) (=> x :: <integer> y :: <integer>)
(defgeneric window-size
    ((resource <window-resource>))) (=> w :: <integer> h :: <integer>)

(defclass <window-resource> (<resource>) () (declare (dylan-modifiers abstract)))


(defgeneric gadget-count
    ((resource <top-window-resource>))) (=> n :: <integer>)

(defclass <top-window-resource> (<window-resource>) () (declare (dylan-modifiers abstract)))


(defgeneric encode-resource
    ((resource (type-union <resource-type> <resource-id>)))) (=> id :: <raw-resource-id>)

(defgeneric decode-resource
    ((raw-id <raw-resource-id>))) (=> id :: (type-union <unsigned-int> <string>))

(defgeneric lookup-resource
    ((type <resource-type>) (id <resource-id>))) (=> resource :: <resource>)

(defgeneric lookup-control
    ((window <window-resource>) (id <resource-id>))) (=> resource :: <window-resource>)


;/ Decoding

(defmethod decode-resource
    ((raw-id <raw-resource-id>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (resource-id (type-union <unsigned-int> <string>))))
  (let ((value (pointer-address raw-id))))
  (cond ((zero? (%logand (as <machine-word> #xFFFF0000) value))
    (as <integer> value))
  (t
    (as <byte-string> raw-id))))


;/ Encoding

(defmethod encode-resource
    ((resource-id <unsigned-int>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (raw-id <raw-resource-id>)))
  (makeintresource resource-id))

(defmethod encode-resource
    ((resource-id <c-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (raw-id <raw-resource-id>)))
  (as <raw-resource-id> resource-id)            ; this should work
)

(defmethod encode-resource
    ((resource-id <c-unicode-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (raw-id <raw-resource-id>)))
  (as <raw-resource-id> resource-id)            ; this should work
)

(defmethod encode-resource
    ((resource-id <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (raw-id <raw-resource-id>)))
  (as <raw-resource-id> (as <c-string> resource-id)))


;/ Resource classes

(defclass <resource-wrapper>
    (<resource>) ((dylan-slot
  slot %resource :: <resource> ,
    :required-init-keyword :resource)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<resource-wrapper>))
(define-domain initialize sealed <resource-wrapper>)


(defclass <win32-resource>
    (<resource>) ((dylan-slot
  slot resource-handle :: <handle> ,
    :init-keyword :resource-handle) (dylan-slot
  slot resource-id :: <raw-resource-id> ,
    :init-keyword :resource-id) (dylan-slot
  slot resource-size :: <integer> ,
    :init-keyword :resource-size)) (declare (dylan-modifiers abstract)))

; Stand-in for a loaded resource so we can load it lazily...
(defclass <resource-description>
    (<win32-resource>) ((dylan-slot
  constant slot resource-type-value :: <resource-type> ,
    :required-init-keyword :resource-type)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<resource-description>))
(define-domain initialize sealed <resource-description>)

(defmethod resource-type
    ((resource <resource-description>)) (declare (dylan-results (resource-type <resource-type>)))
  (resource-type-value resource))


; A resource once it as been loaded into memory
(defclass <loaded-resource>
    (<win32-resource>) ((dylan-slot
  constant slot memory-handle :: <handle> ,
    :init-keyword :memory-handle)) (declare (dylan-modifiers abstract)))

(funcall ; Not actually used....
ignore memory-handle)

(defmethod initialize
    ((resource <loaded-resource>) &key resource-description)
  (next-method)
  (setf (resource-handle resource) (resource-handle resource-description))
  (setf (resource-id resource) (resource-id resource-description))
  (setf (resource-size resource) (resource-size resource-description)))

(defclass <pseudo-resource>
    (<win32-resource>) () (declare (dylan-modifiers abstract)))


(defclass <bitmap-resource>
    (<loaded-resource>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<bitmap-resource>))
(define-domain initialize sealed <bitmap-resource>)


(defclass <icon-resource>
    (<loaded-resource>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<icon-resource>))
(define-domain initialize sealed <icon-resource>)


(defclass <cursor-resource>
    (<loaded-resource>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<cursor-resource>))
(define-domain initialize sealed <cursor-resource>)


;/ Dialog resources

(defclass <dialog-resource>
    (<loaded-resource> <top-window-resource>) ((dylan-slot
  constant slot dialog-template :: <lpdlgtemplate> ,
    :required-init-keyword :template) (dylan-slot
  slot dialog-font-name :: <raw-resource-id> = encode-resource (0)) (dylan-slot
  slot dialog-font-size :: <integer> = 0) (dylan-slot
  constant slot dialog-children = make (<resource-table>))) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<dialog-resource>))
(define-domain initialize sealed <dialog-resource>)


(defmethod window-position
    ((dialog <dialog-resource>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (x <integer>) (y <integer>)))
  (values (x-value (dialog-template dialog)) (y-value (dialog-template dialog))))

(defmethod window-size
    ((dialog <dialog-resource>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (w <integer>) (h <integer>)))
  (values (cx-value (dialog-template dialog)) (cy-value (dialog-template dialog))))

(defmethod gadget-count
    ((dialog <dialog-resource>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (n <integer>)))
  (cdit-value (dialog-template dialog)))


(defgeneric register-child
    ((dialog <dialog-resource>) (child <window-resource>) (id <resource-id>))) (=>)

(defmethod register-child
    ((dialog <dialog-resource>) (child <control-resource>) (id <unsigned-int>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (aref (dialog-children dialog) (encode-resource id)) child))

(defmethod register-child
    ((dialog <dialog-resource>) (child <control-resource>) (id <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (aref (dialog-children dialog) (encode-resource id)) child))



;/ Control resources

(defclass <control-resource>
    (<pseudo-resource> <window-resource>) ((dylan-slot
  constant slot control-template :: <lpdlgitemtemplate> ,
    :required-init-keyword :template)) (declare (dylan-modifiers sealed)))

(defmethod initialize
    ((resource <control-resource>) &key)
  (next-method)
  (setf (resource-id resource) (encode-resource (id-value (control-template resource)))))

(define-domain make sealed singleton (<control-resource>))
(define-domain initialize sealed <control-resource>)


(defmethod window-position
    ((control <control-resource>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (x <integer>) (y <integer>)))
  (values (x-value (control-template control)) (y-value (control-template control))))

(defmethod window-size
    ((control <control-resource>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (w <integer>) (h <integer>)))
  (values (cx-value (control-template control)) (cy-value (control-template control))))


(defmethod get-resource-id
    ((control <control-resource>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (id <resource-id>)))
  (id-value (control-template control)))


;/ Toolbar resources

(defclass <toolbar-resource>
    (<loaded-resource> <window-resource>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<toolbar-resource>))
(define-domain initialize sealed <toolbar-resource>)


;/ Resource tables

(defclass <resource-table> (<table>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<resource-table>))
(define-domain initialize sealed <resource-table>)

(defmethod resource-equal
    ((id1 <raw-resource-id>) (id2 <raw-resource-id>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (equal? <boolean>)))
  (equal (pointer-address id1) (pointer-address id2)))

(defmethod resource-hash
    ((id <raw-resource-id>) (hash-state <hash-state>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results hash-value hash-state))
  (multiple-value-bind (value state) (object-hash (decode-resource id) hash-state))
  (values value state))

(defmethod table-protocol
    ((table <resource-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (test-function <function>) (hash-function <function>)))
  (values resource-equal resource-hash))


;/ Resource databases

(defclass <resource-database> (<object>) () (declare (dylan-modifiers abstract)))

(defgeneric processing-type
    ((database <resource-database>) (type <resource-type>)))

(defgeneric store-resource-name
    ((database <resource-database>) (name <resource-id>))) (=>)

(defgeneric store-resource-details
    ((database <resource-database>)
     (handle <handle>) (resource-size <integer>) (language-id <integer>))) (=>)


(defclass <win32-resource-database> (<resource-database>) ((dylan-slot
  constant slot %resources :: <resource-table> = make (<resource-table>)) (dylan-slot
  slot %module :: <handle>)) (declare (dylan-modifiers sealed))             ; the current instance handle
)

(define-domain make sealed singleton (<win32-resource-database>))
(define-domain initialize sealed <win32-resource-database>)


;/ Initializing resource databases

; The single resource database for the current application
(defparameter *resource-database* (make <win32-resource-database>) (declare (dylan-type *resource-database* <win32-resource-database>)))

; These are used for booting the application
(defparameter *current-database* nil (declare (dylan-modifiers thread)))
(defparameter *current-type* nil (declare (dylan-modifiers thread)))
(defparameter *current-type-table* nil (declare (dylan-modifiers thread)))
(defparameter *current-resource* nil (declare (dylan-modifiers thread)))

(defun load-default-resources
    () (declare (dylan-results (status <boolean>)))
  (let ((hinstance (application-instance-handle))))
  (setf (%module *resource-database*) hinstance)
  (enumerate-resources hinstance :database *resource-database*))

; Must be called with the four thread variables above bound...
(defmethod processing-type
    ((database <win32-resource-database>) (type <resource-type>)) (declare (dylan-modifiers sealed))
  (let ((raw-type (encode-resource type))))
  (let ((type-db (element (%resources database) raw-type :default :|not-found|))))
  (when (eq type-db :|not-found|)
    (setf type-db (make <resource-table>))
    (setf (aref (%resources database) raw-type) type-db))
  (setf *current-type* raw-type)
  (setf *current-type-table* type-db))


; Must be called with the four thread variables above bound...
(defmethod store-resource-name
    ((database <win32-resource-database>) (name <unsigned-int>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (store-new-resource database (encode-resource name)))

(defmethod store-resource-name
    ((database <win32-resource-database>) (name <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (store-new-resource database (encode-resource name)))

(defmethod store-resource-name
    ((database <win32-resource-database>) (name <raw-resource-id>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (store-new-resource database name))

(defmethod store-new-resource
    ((database <win32-resource-database>) (name <raw-resource-id>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((resource (make <resource-description>
                      :resource-id name
                      :resource-type *current-type*))))
  (let ((wrapper (make <resource-wrapper>
                      :resource resource))))
  (setf (aref *current-type-table* name) wrapper)
  (setf *current-resource* resource))


; Must be called with the four thread variables above bound...
(defmethod store-resource-details
    ((database <win32-resource-database>)
     (handle <handle>) (resource-size <integer>) (language-id <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (resource-handle *current-resource*) handle)
  (setf (resource-size *current-resource*) resource-size))

(defmethod enumerate-resources
    ((handle <hinstance>)
     &key (database (false-or <resource-database>) nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (success? <boolean>)))
  (assert (not (null-handle? handle)) "Invalid handle to resource module")
  (assert database "No database supplied")
  (dynamic-bind (equal *current-database* database)
                (equal *current-type* nil)
                (equal *current-type-table* nil)
                (equal *current-resource* nil)
    (let ((success? (enumresourcetypes handle enumrestypeproc 0))))
    success?))


(defmethod enumerate-resource-types
    ((hmodule <handle>)               (; module handle
     lptype <lptstr>)               (; address of resource type
     lparam <lparam-type>)) (declare (dylan-modifiers sealed))          (declare ; extra parameter, could be used for error checking
 (dylan-results (value <boolean>)))
  (unless (null-pointer? lptype)
    (processing-type *current-database* lptype)
    (funcall ; Find the names of all resources of type lpType
    enumresourcenames hmodule lptype enumresnameproc 0))
  t)

(define-callback enumrestypeproc :: <enumrestypeproc> = enumerate-resource-types)


(defmethod enumerate-resource-names
    ((hmodule <handle>)               (; module handle
     lptype <lpctstr>)              (; address of resource type
     lpname <lptstr>)               (; address of resource name
     lparam <lparam-type>)) (declare (dylan-modifiers sealed))          (declare ; extra parameter, could be used for error checking
 (dylan-results (value <boolean>)))
  (unless (null-pointer? lpname)
    (store-resource-name *current-database* lpname)
    (funcall ; Find the languages of all resources of type lpType and name lpName
    enumresourcelanguages hmodule lptype lpname enumreslangproc 0))
  t)

(define-callback enumresnameproc :: <enumresnameproc> = enumerate-resource-names)


(defmethod enumerate-resource-languages
    ((hmodule <handle>)               (; module handle
     lptype <lpctstr>)              (; address of resource type
     lpname <lpctstr>)              (; address of resource name
     wlang <integer>)              (; resource language
     lparam <lparam-type>)) (declare (dylan-modifiers sealed))          (declare ; extra parameter, could be used for error checking
 (dylan-results (value <boolean>)))
  (let ((hresinfo
    (findresourceex hmodule lptype lpname wlang))) (declare (dylan-type hresinfo <handle>)))
  (let ((resource-size (sizeofresource hmodule hresinfo))))
  (store-resource-details *current-database* hresinfo resource-size wlang)
  t)

(define-callback enumreslangproc :: <enumreslangproc> = enumerate-resource-languages)

;/ Resource lookup

(defconstant *grok-resource-table* (make <resource-table>) (declare (dylan-type *grok-resource-table* <resource-table>)))


(defmethod lookup-resource
    ((type <resource-type>) (id <unsigned-int>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (resource <resource>)))
  (let ((table (aref (%resources *resource-database*) type))))  ; doesn't have to be encoded
  (let ((wrapper (aref table (encode-resource id)))))
  (let ((resource (retrieve-resource (%resource wrapper) *resource-database*))))
  (setf (%resource wrapper) resource)
  resource)

(defmethod lookup-control
    ((dialog <dialog-resource>) (id <resource-id>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (resource <control-resource>)))
  (let ((control (element (dialog-children dialog) (encode-resource id) :default nil))))
  (or control
  (error "No such control id %=" id)))


(defmethod retrieve-resource
    ((resource <loaded-resource>) (database <win32-resource-database>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (resource <loaded-resource>)))
  resource)

(defmethod retrieve-resource
    ((resource <resource-description>) (database <win32-resource-database>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (resource <loaded-resource>)))
  (let ((grokker (element *grok-resource-table* (resource-type resource) :default nil))) (declare (dylan-type grokker (false-or <function>))))
  (cond (grokker
    (grokker resource (%module database)))
  (t
    (error "Resource of type %= not supported yet" (resource-type resource)))))


;/ Grokking of simple resources

;--- $RT-ACCELERATOR  not yet handled
;--- $RT-FONT         not yet handled
;--- $RT-FONTDIR      not yet handled
;--- $RT-MENU         not yet handled
;--- $RT-RCDATA       not yet handled
;--- $RT-STRING       not yet handled
;--- $RT-MESSAGETABLE not yet handled
;--- $RT-GROUP-CURSOR not yet handled
;--- $RT-GROUP-ICON   not yet handled
;--- $RT-VERSION      not yet handled

(defun grok-bitmap
    ((resource <resource-description>) (handle <handle>))
 (declare (dylan-results (bitmap <bitmap-resource>)))
  ; We already have the handle, but need to load the resource
  (let ((bitmap (loadbitmap handle (resource-id resource)))))
  (make <bitmap-resource>
       :resource-description resource
       :memory-handle bitmap))

(setf (aref *grok-resource-table* $rt-bitmap) grok-bitmap)

(defun grok-icon
    ((resource <resource-description>) (handle <handle>))
 (declare (dylan-results (icon <icon-resource>)))
  ; We already have the handle, but need to load the resource
  (let ((icon (loadicon handle (resource-id resource)))))
  (make <icon-resource>
       :resource-description resource
       :memory-handle icon))

(setf (aref *grok-resource-table* $rt-icon) grok-icon)

(defun grok-cursor
    ((resource <resource-description>) (handle <handle>))
 (declare (dylan-results (cursor <cursor-resource>)))
  ; We already have the handle, but need to load the resource
  (let ((cursor (loadcursor handle (resource-id resource)))))
  (make <cursor-resource>
       :resource-description resource
       :memory-handle cursor))

(setf (aref *grok-resource-table* $rt-cursor) grok-cursor)

(defconstant $dlg-template-size 18 (declare (dylan-type $dlg-template-size <integer>)))
(defconstant $item-template-size 18 (declare (dylan-type $item-template-size <integer>)))

(defun grok-dialog
    ((resource <resource-description>) (handle <handle>))
 (declare (dylan-results (dialog <dialog-resource>)))
  (let ((resource-address (pointer-address (loadresource handle (resource-handle resource))))))
  (let ((template (make <lpdlgtemplate> :address resource-address))) (declare (dylan-type template <lpdlgtemplate>)))
  (let ((dialog (make <dialog-resource>
                    :resource-description resource
                    :template template))))
  (let ((template-size 0)) (declare (dylan-type template-size <integer>)))
  (unless (null-pointer? template)
    (let ((offset $dlg-template-size)) (declare (dylan-type offset <integer>)))
    (let ((menu-test-pointer (make <lpword> :address (%+ resource-address offset)))) (declare (dylan-type menu-test-pointer <lpword>)))
    (multiple-value-bind (menu-resource-id menu-resource-id-size) (grok-resource-id menu-test-pointer))
    (setf offset (+ offset menu-resource-id-size))
    (let ((class-test-pointer (make <lpword> :address (%+ resource-address offset)))) (declare (dylan-type class-test-pointer <lpword>)))
    (multiple-value-bind (class-resource-id class-resource-id-size) (grok-resource-id class-test-pointer))
    (setf offset (+ offset class-resource-id-size))
    (let ((title-string-pointer (make <c-void*> :address (%+ resource-address offset)))) (declare (dylan-type title-string-pointer <c-void*>)))
    (multiple-value-bind (title-string title-size) (grok-resource-string title-string-pointer))
    (setf offset (+ offset title-size))
    (let ((font-resource-size 0)) (declare (dylan-type font-resource-size <integer>)))
    (when (not (equal (logand (style-value template) $ds-setfont) 0))
      (let ((font-size-pointer (make <lpword> :address (%+ resource-address offset)))) (declare (dylan-type font-size-pointer <lpword>)))
      (setf offset (+ offset (size-of <word>)))
      (setf (dialog-font-size dialog) (pointer-value font-size-pointer))
      (let ((font-name-pointer (pointer+ font-size-pointer 1))) (declare (dylan-type font-name-pointer <c-pointer>)))
      (multiple-value-bind (font-name font-name-size) (grok-resource-string font-name-pointer))
      (setf (dialog-font-name dialog) (encode-resource font-name))
      (setf offset (+ offset font-name-size)))
    (let ((addr (%+ resource-address offset))))
    (loop for i :: <integer> from 1 below template . cdit-value ,
         item = make (<lpdlgitemtemplate> , :address pointer-address-32 (addr))
           then make (<lpdlgitemtemplate> , :address pointer-address-32 (addr)) do
      (multiple-value-bind (item-size control-resource) (grok-item-template item))
      (register-child dialog control-resource (get-resource-id control-resource))
      (setf addr (%+ (pointer-address item) item-size))
    finally
      (equal (let item-size control-resource)
        (grok-item-template item)))
      (register-child dialog control-resource (get-resource-id control-resource))
      (setf addr (%+ (pointer-address item) item-size))
      (setf template-size (as <integer> (%- addr resource-address)))))
  (assert (equal (resource-size dialog) template-size)
         "Incorrect dialog resource size retrieved")
  dialog
end function grok-dialog

(setf (aref *grok-resource-table* $rt-dialog) grok-dialog)

(defmethod grok-item-template
    ((template <lpdlgitemtemplate>))
 (declare (dylan-results (resource-size <integer>) (resource <control-resource>)))
  (let ((control (make <control-resource>
                     :template template))))
  (let ((class-test-pointer (make <lpword> :address (%+ (pointer-address template) $item-template-size)))) (declare (dylan-type class-test-pointer <lpword>)))
  (multiple-value-bind (class-resource-id class-resource-id-size) (grok-resource-id class-test-pointer))
  (let ((text-address (%+ (pointer-address class-test-pointer) class-resource-id-size))))
  (let ((text-resource-pointer (make <lpword> :address (pointer-address-16 text-address)))) (declare (dylan-type text-resource-pointer <lpword>)))
  (multiple-value-bind (text-resource text-size) (grok-resource-id text-resource-pointer))
  (let ((creation-data-pointer (make <lpword> :address (%+ text-address text-size)))))
  (let ((data-size (grok-creation-data creation-data-pointer))))
  (let ((template-size (as <integer>             (funcall ; skip overflow check
         %- (%+ (pointer-address creation-data-pointer) data-size)
             (pointer-address template))))))
  (setf (resource-size control) template-size)
  (values template-size control))

(defmethod grok-resource-id
    ((p <lpword>))
 (declare (dylan-results (id (type-union <unsigned-int> <string>)) (resource-id-size <integer>)))
  (let ((word-pointer (as <lpword> p))))
  (let ((word-value (pointer-value word-pointer))))
  (dylan-case
    (equal word-value #x0000) =>
      (values 0 (size-of <word>))
    (equal word-value #xFFFF) =>
      (let ((id (pointer-value word-pointer :index 1))))
      (let ((sz (* 2 (size-of <word>)))))
      (values id sz)
    otherwise =>
      (grok-resource-string p)))

(defmethod grok-resource-string
    ((p <c-pointer>))
 (declare (dylan-results (string <string>) (resource-size <integer>)))
  (let ((resource-string (make <c-unicode-string> :address (pointer-address p)))) (declare (dylan-type resource-string <c-unicode-string>)))
  ;---*** (size(resource-string) + 1) * size-of(referenced-type(resource-string));
  (let ((resource-size (* (+ (size resource-string) 1) 2))) (declare (dylan-type resource-size <integer>)))
  (values resource-string resource-size))

(defmethod grok-creation-data
    ((p <lpword>))
 (declare (dylan-results (data-size <integer>)))
  (let ((data-value (as <integer> (pointer-value p)))) (declare (dylan-type data-value <integer>)))
  (cond ((equal data-value 0)
    (size-of <word>))
  (t
    (+ (size-of <word>) data-value))))


#|---*** Not ready for prime-time yet!

define constant $RT-TOOLBAR = MAKEINTRESOURCE(241);

define C-struct <CTOOLBARDATA>
  slot Version-value   :: <WORD>;
  slot Width-value     :: <WORD>;
  slot Height-value    :: <WORD>;
  slot ItemCount-value :: <WORD>;
  pointer-type-name: <LPDLGTEMPLATE>;
end C-struct <CTOOLBARDATA>;

struct CToolBarData
{
        WORD wVersion;
        WORD wWidth;
        WORD wHeight;
        WORD wItemCount;
        //WORD aItems[wItemCount]

        WORD* items()
                { return (WORD*)(this+1); }
};

*grok-resource-table*[$RT-TOOLBAR] := grok-toolbar;

|#
