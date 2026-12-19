;;; Module:       gtk-duim
;;; Synopsis:     GTK pixmap implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK pixmaps
; /*---*** Not doing pixmaps yet!

(defclass <gtk-pixmap> (<pixmap>) ((dylan-slot
  sealed slot %pixmap :: false-or (<cairosurface>) = nil ,
    :init-keyword :pixmap) (dylan-slot
  sealed slot %medium :: <gtk-medium> ,
    :required-init-keyword :medium)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<gtk-pixmap>))
(define-domain initialize sealed <gtk-pixmap>)

(defmethod do-make-pixmap
    ((_port <gtk-port>) (medium <gtk-medium>)
     (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (pixmap <gtk-pixmap>)))
  (make <gtk-pixmap> :medium medium :width width :height height))

#| ---*** Port me
define sealed method initialize
    (pixmap :: <gtk-pixmap>, #key width, height, medium) => ()
  next-method();
  let x-display = port(pixmap).%display;
  let x-screen  = x/ScreenOfDisplay(sheet-direct-mirror(display(medium)));
  let drawable  = medium-drawable(medium);
  let depth     = x/DefaultDepthOfScreen(x-screen);
  let x-pixmap  = gdk-pixmap-new(window, width, height, depth);
  let pixmap    = make(<xmeduim-pixmap>, port: port, x-pixmap: x-pixmap);
  //---*** Do we have to call 'gdk-pixmap-ref'???
  pixmap.%pixmap := x-pixmap
end method initialize;
|#

(defmethod destroy-pixmap
    ((pixmap <gtk-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((x-pixmap (%pixmap pixmap))))
  (setf (%pixmap pixmap) nil)
  (cairo-surface-destroy x-pixmap))

(defmethod port
    ((pixmap <gtk-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (port <gtk-port>)))
  (port (%medium pixmap)))

(defmethod pixmap-drawable
    ((pixmap <gtk-pixmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results drawable))
  pixmap)

#| ---*** Implement me

define sealed method image-width
    (pixmap :: <gtk-pixmap>) => (width :: <integer>)
  let x-display = port(pixmap).%display;
  let x-pixmap  = pixmap.%pixmap;
  let (success?, root, x, y, width, height, border, depth)
    = x/XGetGeometry(x-display, x-pixmap);
  ignore(success?, root, x, y, height, border, depth);
  width
end method image-width;

define sealed method image-height
    (pixmap :: <gtk-pixmap>) => (height :: <integer>)
  let x-display = port(pixmap).%display;
  let x-pixmap  = pixmap.%pixmap;
  let (success?, root, x, y, width, height, border, depth)
    = x/XGetGeometry(x-display, x-pixmap);
  ignore(success?, root, x, y, width, border, depth);
  height
end method image-height;

define sealed method image-depth
    (pixmap :: <gtk-pixmap>) => (depth :: <integer>)
  let x-display = port(pixmap).%display;
  let x-pixmap  = pixmap.%pixmap;
  let (success?, root, x, y, width, height, border, depth)
    = x/XGetGeometry(x-display, x-pixmap);
  ignore(success?, root, x, y, width, height, border);
  depth
end method image-depth;
|#


/// GTK pixmap mediums

(defclass <gtk-pixmap-medium>
    (<gtk-medium>
     <basic-pixmap-medium>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<gtk-pixmap-medium>))
(define-domain initialize sealed <gtk-pixmap-medium>)

(defmethod make-pixmap-medium
    ((_port <gtk-port>) (sheet <sheet>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (medium <gtk-pixmap-medium>)))
  (with-sheet-medium (equal medium sheet)
    (let ((pixmap (do-make-pixmap _port medium width height))))
    (let ((medium (make <gtk-pixmap-medium>
                      :port _port
                      :sheet sheet
                      :pixmap pixmap))))
    (setf (medium-drawable medium) pixmap)
    medium))


;/ BitBlt

(defmethod do-copy-area
    ((from-medium <gtk-medium>) (from-x <integer>) (from-y <integer>)
     (width <integer>) (height <integer>)
     (to-medium <gtk-medium>) (to-x <integer>) (to-y <integer>)
     &key (function $boole-1)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (cond ((eq from-medium to-medium)
    (let ((gcontext (get-gcontext from-medium))))
    (let ((drawable (medium-drawable from-medium))))
    (let ((sheet (medium-sheet from-medium))))
    (let ((transform (sheet-device-transform sheet))))
    (with-device-coordinates transform from-x from-y to-x to-y
      (with-device-distances transform width height
        (with-stack-structure area :: <cairorectangleint>
          (setf (cairo-rectangle-int-x area) to-x)
          (setf (cairo-rectangle-int-y area) to-y)
          (setf (cairo-rectangle-int-width area) width)
          (setf (cairo-rectangle-int-height area) height)

          (gdk-cairo-rectangle gcontext area)
          (cairo-clip gcontext)
          (cairo-push-group gcontext)
          (cairo-set-source-surface gcontext
                                   drawable
                                   (as <double-float> (- from-x to-x))
                                   (as <double-float> (- from-y to-y)))
          (cairo-paint gcontext)
          (cairo-pop-group-to-source gcontext)
          (cairo-paint gcontext)
          (cairo-destroy gcontext)))))
  (t
    (let ((from-drawable (get-gcontext from-medium))))
    (let ((to-drawable (medium-drawable to-medium))))
    (let ((gcontext (get-gcontext to-medium))))
    (let ((from-sheet (medium-sheet from-medium))))
    (let ((from-transform (sheet-device-transform from-sheet))))
    (let ((to-sheet (medium-sheet to-medium))))
    (let ((to-transform (sheet-device-transform to-sheet))))
    (with-device-coordinates from-transform from-x from-y
      (with-device-coordinates to-transform to-x to-y
        (with-device-distances from-transform width height
          (with-stack-structure area :: <cairorectangleint>
            (setf (cairo-rectangle-int-x area) to-x)
            (setf (cairo-rectangle-int-y area) to-y)
            (setf (cairo-rectangle-int-width area) width)
            (setf (cairo-rectangle-int-height area) height)

            (gdk-cairo-rectangle gcontext area)
            (cairo-clip gcontext)
            (gdk-cairo-set-source-window gcontext
                                        to-drawable
                                        (as <double-float> from-x)
                                        (as <double-float> from-y))
            (cairo-paint gcontext)
            (cairo-destroy gcontext))))))))

#| ---*** Implement me
define sealed method do-copy-area
    (from-medium :: <gtk-medium>, from-x :: <integer>, from-y :: <integer>,
     width :: <integer>, height :: <integer>,
     to-medium :: <gtk-pixmap-medium>, to-x :: <integer>, to-y :: <integer>,
     #key function = $boole-1) => ()
  let from-transform = sheet-device-transform(medium-sheet(from-medium));
  let from-drawable  = medium-drawable(from-medium);
  let to-drawable    = medium-drawable(to-medium);
  with-device-coordinates (from-transform, from-x, from-y)
    with-device-distances (from-transform, width, height)
      gdk-window-copy-area(to-drawable, gcontext, to-x, to-y,
                           from-drawable, from-x, from-y, width, height)
    end
  end
end method do-copy-area;

define sealed method do-copy-area
    (from-medium :: <gtk-medium>, from-x :: <integer>, from-y :: <integer>,
     width :: <integer>, height :: <integer>,
     pixmap :: <gtk-pixmap>, to-x :: <integer>, to-y :: <integer>,
     #key function = $boole-1) => ()
  let from-transform = sheet-device-transform(medium-sheet(from-medium));
  let from-drawable  = medium-drawable(from-medium);
  let to-drawable    = pixmap.%pixmap;
  with-device-coordinates (from-transform, from-x, from-y)
    with-device-distances (from-transform, width, height)
      gdk-window-copy-area(to-drawable, gcontext, to-x, to-y,
                           from-drawable, from-x, from-y, width, height)
    end
  end
end method do-copy-area;

define sealed method do-copy-area
    (from-medium :: <gtk-pixmap-medium>, from-x :: <integer>, from-y :: <integer>,
     width :: <integer>, height :: <integer>,
     to-medium :: <gtk-medium>, to-x :: <integer>, to-y :: <integer>,
     #key function = $boole-1) => ()
  let to-transform  = sheet-device-transform(medium-sheet(to-medium));
  let from-drawable = medium-drawable(from-medium);
  let to-drawable   = medium-drawable(to-medium);
  with-device-coordinates (to-transform, to-x, to-y)
    gdk-window-copy-area(to-drawable, gcontext, to-x, to-y,
                         from-drawable, from-x, from-y, width, height)
  end
end method do-copy-area;

define sealed method do-copy-area
    (pixmap :: <gtk-pixmap>, from-x :: <integer>, from-y :: <integer>,
     width :: <integer>, height :: <integer>,
     to-medium :: <gtk-medium>, to-x :: <integer>, to-y :: <integer>,
     #key function = $boole-1) => ()
  let to-transform  = sheet-device-transform(medium-sheet(to-medium));
  let from-drawable = pixmap.%pixmap;
  let to-drawable   = medium-drawable(to-medium);
  with-device-coordinates (to-transform, to-x, to-y)
    gdk-window-copy-area(to-drawable, gcontext, to-x, to-y,
                         from-drawable, from-x, from-y, width, height)
  end
end method do-copy-area;

define sealed method do-copy-area
    (from-medium :: <gtk-pixmap-medium>, from-x :: <integer>, from-y :: <integer>,
     width :: <integer>, height :: <integer>,
     to-medium :: <gtk-pixmap-medium>, to-x :: <integer>, to-y :: <integer>,
     #key function = $boole-1) => ()
  let from-drawable = medium-drawable(from-medium);
  let to-drawable   = medium-drawable(to-medium);
  gdk-window-copy-area(to-drawable, gcontext, to-x, to-y,
                       from-drawable, from-x, from-y, width, height)
end method do-copy-area;

define sealed method do-copy-area
    (from-pixmap :: <gtk-pixmap>, from-x :: <integer>, from-y :: <integer>,
     width :: <integer>, height :: <integer>,
     to-pixmap :: <gtk-pixmap>, to-x :: <integer>, to-y :: <integer>,
     #key function = $boole-1) => ()
  let from-drawable = from-pixmap.%pixmap;
  let to-drawable   = to-pixmap.%pixmap;
  gdk-window-copy-area(to-drawable, gcontext, to-x, to-y,
                       from-drawable, from-x, from-y, width, height)
end method do-copy-area;
|#
