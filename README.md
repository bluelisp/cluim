# CLUIM: DUIM in Common Lisp

CLUIM is a translation of [DUIM](https://opendylan.org/hacker-guide/duim/index.html) (incl. Deuce)
from Dylan to Common Lisp.

![CLUIM demo launcher and example windows, including Tetris, Scribble, and Life](demo.png)

| ASDF system | Purpose |
| --- | --- |
| `cluim/core` | Headless CLOS protocols, geometry, drawing, layouts, commands, gadgets, frames, recording, formatting and presentations |
| `cluim` | Barium backend for X11 and Cairo; loading does not open a display |
| `cluim/examples` | Cookbook and standalone demo launcher, recording and presentation harnesses, and interactive gadget and presentation demos |
| `cluim/graphing`, `cluim/interface-builder`, `cluim/life`, `cluim/pente`, `cluim/reversi`, `cluim/scribble`, `cluim/tetris`, `cluim/tic-tac-toe` | Standalone portable examples |
| `cluim/deuce` | Headless editor buffers, points, undo, search, syntax tables, modes and file I/O |
| `cluim/editor` | Embeddable Deuce drawing pane, multiline text gadget and editor frame |
| `cluim/standalone-deuce` | Standalone editor with file, edit, buffer and mode menus |
| `cluim/benchmarks` | `cluim.benchmarks:run-drawing-benchmark`, recording by default |
| `cluim/translated-sources` | Static inventory of unfinished sources, not executable coverage |

`cluim/tests` combines translated upstream cases in `src/tests/core/` with
additional client contracts in `src/tests/contracts/`. The editor and Deuce
have separate test systems. `asdf:test-system` on `cluim` or `cluim/core`
runs portable tests, not the native checks below.

## Run the window

Install [Barium](https://www.cliki.net/barium) and its native dependencies as described in its
README. If ASDF cannot discover the checkout, set `BARIUM_DIR` to the directory containing
`barium.asd`. The launcher uses Quicklisp if loaded or installed under `~/quicklisp/`. Run from the
repository root with an X11 display:

```sh
sbcl --script src/examples/cookbook/run-example.lisp
ccl --batch --load src/examples/cookbook/run-example.lisp --eval '(ccl:quit)'
```

CCL 1.11 on Linux needs Quicklisp and Barium 0.4.3. The launcher builds a
private compatibility copy without changing the original checkout or Lisp
image. It prints the temporary directory, which can be removed after CCL
exits. Newer CCL versions with package-local nicknames load Barium directly.

In a REPL with this repository and Barium registered in ASDF:

```lisp
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "cluim/examples")
(cluim.examples:start-examples)
;; To open a specific demo:
(cluim.examples:run-simple-window)
(cluim.examples:run-gadget-demo)
(cluim.examples:run-presentation-demo)
(cluim:start-recording-examples)
(cluim.presentation-examples:start-examples)
```

`cluim.examples:start-examples` opens the **Examples** window with the cookbook
and standalone demos below **Update**. Double-click a row or select it and press
Enter. **Update** refreshes the list from the registry.

The gadget demo has Basic, Collections and Scrolling pages. It displays callback
values as you use buttons, sliders, text fields, lists, tables, trees, tabs and
scrollbars.

Portable buttons accept an `:icon` image alongside their `:label`; an image
can also be supplied as the label for an icon-only button. `:icon-spacing`
sets the gap in pixels (default 4), and `button-icon` and
`button-icon-spacing` can be updated after construction. Images are drawn at
their natural size and clipped to the button; `gadget-label-size` reports the
combined size. An icon-only button should still have meaningful application
help text.

Open **Inspector** in the **Examples** window to try compact buttons,
segmented choice, color swatches, and a scrolling inspector. From the
REPL, load `cluim/examples` and call `(cluim.examples:run-inspector-demo)`.
Pass `:width 190 :height 185` to try a short, narrow window.

```lisp
(make-instance 'cluim:push-button
               :appearance :compact
               :icon my-image
               :documentation "Reset appearance"
               :activate-callback (lambda (button)
                                    (declare (ignore button))
                                    (reset-appearance)))

(make-instance 'cluim:segmented-choice
               :items '(:small :medium :large)
               :value cluim:+gadget-mixed-value+
               :orientation :horizontal
               :value-changed-callback
               (lambda (choice) (apply-size (cluim:gadget-value choice))))
```

Compact buttons center their content by default. Set
`:content-alignment` to `:left`, `:center`, or `:right`, or change it with
`button-content-alignment`. The `:default` appearance keeps left alignment.
Explicit dimensions take precedence over measured content. To show help
on hover and keyboard focus, pass a label from the frame layout as
`:pointer-documentation` and give controls `:documentation` strings.
This is in-window help.

Install a theme with `:gadget-theme` on a sheet or frame, or replace it
with `(setf (gadget-theme object) theme)`. A sheet inherits from its nearest
ancestor with a theme, then its frame. A theme inherits missing keys from
the optional `:parent` given to `make-gadget-theme`, then the defaults
below. The constructor copies the `:metrics` and `:colors` property lists.
Read through `gadget-theme-metric` and `gadget-theme-color`. Set the
object's theme to `nil` to restore inheritance. An explicit button
foreground and background supply the normal state colors.

| Metric | Logical pixels |
| --- | ---: |
| `:padding-x`, `:padding-y` | 8, 4 |
| `:min-width`, `:min-height` | 28, 28 |
| `:icon-spacing`, `:corner-radius` | 4, 4 |
| `:separator-width`, `:focus-width` | 1, 2 |

| Theme color | Default RGB |
| --- | --- |
| `:surface`, `:foreground`, `:border` | `F0F3F7`, `18212E`, `808B99` |
| `:hover-surface`, `:pressed-surface` | `E5ECF6`, `DCE7FB` |
| `:selected-surface`, `:selected-indicator` | `D4E3FB`, `245BB4` |
| `:disabled-foreground`, `:disabled-surface` | `75808F`, `EBEDF0` |
| `:focus`, `:separator` | `245BB4`, `808B99` |

Images retain their intrinsic size. An icon designator can specialize
`resolve-gadget-icon` to choose an image for a scale and state. Buttons
pass `nil` for the optional target logical size. A true second return
value suppresses the built-in disabled mark when the image already
represents that state. An explicit `:icon-spacing` overrides the theme.

Segmented choices use the collection keys `:label-key`, `:value-key`
and `:test`. Use `:icon-key` and `:documentation-key` to extract optional
icons and descriptions. Tab enters the selected enabled segment or the
first enabled segment. Left and Right navigate horizontal groups, while
Up and Down navigate vertical groups. Home and End work in either
orientation. For a compact radio box, use both `:appearance :compact`
and `:button-style :push-button`. Existing radio and check boxes retain
their default appearance. Set `segmented-choice-item-enabled-p` with
the choice and an item value to disable a single segment.
`+gadget-no-selection+` represents an empty
selection even when `nil` is a legal item value. Both sentinels can be
assigned silently with `setf`. Replacing items retains a matching value.

`color-choice` accepts a `:colors` sequence of CLUIM colors and optional
`:transparent`. It can display a current color outside the palette.
`:allow-transparent-p` and `:allow-custom-p` default to true. Use the
arrow keys to move within the palette and Space or Return to activate
the focused swatch or Custom action. A user selection calls the changed
callback once when the color changes. To open the same dialog directly:

```lisp
(multiple-value-bind (color accepted-p)
    (cluim:choose-color :owner frame :initial-color cluim:+black+
                        :allow-transparent-p t)
  (when accepted-p (apply-color color)))
```

The dialog accepts `#RRGGBB` and `#RRGGBBAA` with alpha last. Hex entry
quantizes to 8 bits per component. Alpha remains valid when
`:allow-transparent-p` is false. Cancel and window close return two
`nil` values. Any accepted color, including `:transparent`, returns
true as its second value.

```lisp
(make-instance 'cluim:slider
               :appearance :compact :label "Opacity" :value-range '(0 1) :increment 1/100
               :value 3/4
               :value-formatter (lambda (value) (format nil "~D%" (round (* 100 value))))
               :value-changing-callback
               (lambda (slider) (preview-opacity (cluim:gadget-value slider)))
               :value-changed-callback
               (lambda (slider) (commit-opacity (cluim:gadget-value slider))))
```

A thumb drag publishes each distinct normalized preview after updating
the value. Release commits once if the value differs from the start.
Escape and interaction loss restore the starting value and publish the
restoration as a preview. Track clicks, wheel steps, and keyboard steps
commit directly. A silent value assignment during a drag ends capture
and installs the requested value without a preview or commit. Keep
history in the client and record it in the commit callback.
`cancel-gadget-interaction` returns true when it cancels an active
interaction and can be called again safely.

`ensure-sheet-visible` reveals a sheet through its containing viewports
and returns true when an offset changed. Keyboard focus calls it with a
2-pixel margin. Wheel input bubbles to a surrounding viewport when the
control leaves it unhandled.

Barium viewport backgrounds follow the nearest explicit sheet style,
then the frame and port defaults. Translucent colors are composited over
the underlying solid. Patterns use the underlying solid for the native
background pixel. Barium uses the default screen's TrueColor masks, with
an opaque black fallback on other visual classes.

In Simple Window, use Help > About Example and File > Exit. Unimplemented
menu items are disabled. The presentation demo selects the frontmost applicable
record. Left-click an integer to increment it, or right-click and choose an
operation. Escape closes the presentation menu.

The original recording harness opens Graphics, Scrolling graphics, Scribble,
and Room for Graphics. It uses the same recording and replay operations as the
headless tests. The presentation harness launches the interactive selection
example. Applications can call blocking `accept` on a presentation pane from
the Barium event-loop thread. A matching click returns the object and its type,
Return accepts a supplied default, and Escape cancels.

To check that Simple Window paints and closes without interaction:

```sh
BARIUM_DIR=/path/to/barium CLUIM_SIMPLE_WINDOW=1 CLUIM_SMOKE=1 xvfb-run -a sbcl --script src/examples/cookbook/run-example.lisp
```

Run the portable suite without Barium or a display:

```sh
sbcl --non-interactive --eval '(require :asdf)' \
     --eval '(asdf:load-asd (truename "cluim.asd"))' \
     --eval '(asdf:test-system "cluim/core")'
ccl --batch --eval '(require :asdf)' \
    --eval '(asdf:load-asd (truename "cluim.asd"))' \
    --eval '(asdf:test-system "cluim/core")' --eval '(ccl:quit)'
```

## Run the standalone examples

Open these demos from the **Examples** window or pass an example name below to
the command-line launcher. Each ASDF system loads without opening a window
and also provides a REPL entry point.

```sh
BARIUM_DIR=/path/to/barium sbcl --script src/examples/run-example.lisp bar-chart
BARIUM_DIR=/path/to/barium CLUIM_EXAMPLE=life ccl --batch \
    --load src/examples/run-example.lisp --eval '(ccl:quit)'
```

| Example name | ASDF system and REPL entry point | Try it |
| --- | --- | --- |
| `bar-chart` | `cluim/graphing` · `(cluim.graphing:run-bar-chart)` | Click a bar to see its value. |
| `interface-builder` | `cluim/interface-builder` · `(cluim.interface-builder:start-interface-builder)` | Choose **New**, then **Add… → Column Layout**. Select the layout to add text fields or rows. Use **Properties** to edit the selection and **File → Save As…** to generate Common Lisp. |
| `life` | `cluim/life` · `(cluim.life:life)` | Click or drag to edit cells while stopped, or select a pattern. Use **Step** for one generation and **Play** to run continuously. |
| `pente` | `cluim/pente` · `(cluim.pente:play-pente)` | Alternate red and blue moves. Make five in a row or capture five pairs. |
| `reversi` | `cluim/reversi` · `(cluim.reversi:play-reversi)` | Click an empty square that brackets opposing pieces. Use **Options** to change players or piece shapes. |
| `scribble` | `cluim/scribble` · `(cluim.scribble:scribble)` | Drag with the left button to draw. Right-click and choose **Clear**, or use **File → Clear**. |
| `tetris` | `cluim/tetris` · `(cluim.tetris:main)` | Move with Left/Right, rotate with Up/Down, and drop with Space. |
| `tic-tac-toe` | `cluim/tic-tac-toe` · `(cluim.tic-tac-toe:play-tic-tac-toe)` | Click a square to play X against the computer. Choose **Options → Two Players** to play locally. |

Interface Builder previews the current layout in a second window and generates
a frame definition. Its class picker lists the gadgets available in the portable
CLUIM system. Life offers the built-in pattern library.

The native workflow check uses `xdotool` to open the Inspector and the
eight standalone demos from the **Examples** window and exercise them.

```sh
BARIUM_DIR=/path/to/barium xvfb-run -a -n 217 -s '-screen 0 1280x900x24' \
    sbcl --script src/tests/barium/examples-tests.lisp
```

## Run Deuce

Use the same Barium checkout and X11 setup as the cookbook. Omit the file
argument to start with an empty buffer.

```sh
BARIUM_DIR=/path/to/barium sbcl --script src/deuce/standalone/run-deuce.lisp notes.txt
BARIUM_DIR=/path/to/barium ccl --batch --load src/deuce/standalone/run-deuce.lisp --eval '(ccl:quit)' -- notes.txt
```

From a REPL:

```lisp
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "cluim")
(ql:quickload "cluim/standalone-deuce")
(cluim.standalone-deuce:start-deuce :pathname "notes.txt")
```

## Drawing benchmark

Load `cluim` and `cluim/benchmarks`, then call
`(cluim.benchmarks:start-drawing-benchmark)` to open the drawing benchmark.
`(cluim.benchmarks:run-drawing-benchmark)` runs it without a window and
uses a recording medium by default.

## File and directory dialogs

Run the cookbook launcher and double-click **Simple Dialog Examples**. Then
double-click **Open File…**, **Save File…**, or **Choose Directory…**. The
status bar shows the chosen path, the proposed save destination, or `NIL`
on cancellation.

```sh
BARIUM_DIR=/path/to/barium sbcl --script src/examples/cookbook/run-example.lisp
```

Call `cluim:choose-file` to open a file, or pass `:direction :output` for
a Save dialog. `cluim:choose-directory` accepts either the highlighted
directory or the one currently being browsed. Both return an absolute
namestring, or `nil` on cancellation. Pass a frame or sheet as `:owner` to
make the dialog modal to that application. With no owner, the chooser uses
the current frame when available and opens a standalone dialog otherwise.

`:default` takes a pathname or namestring. Save accepts `:default-type`
as an extension without a leading dot and asks before replacing an
existing file by default. Each `:filters` entry is a sequence containing
a label and one or more filename glob patterns, with `*` and `?` as
wildcards. The zero-based `:default-filter` selects the initial filter.
`choose-file` returns the selected filter's index as its second value, or
`nil` when the user chooses the built-in All Files option or cancels.
Barium 0.4.3 supports single selection.

```sh
BARIUM_DIR=/path/to/barium xvfb-run -a sbcl --script src/tests/barium/window-tests.lisp
```

## X11 clipboard

`cluim:with-clipboard` publishes copied text to X11. Synchronous reads return
text copied by this application while it still owns the selection. To read
foreign text from the Barium event thread without blocking it, call
`cluim.barium:request-system-clipboard-text` with a sheet and a callback
accepting `(success-p text)`. Arbitrary Lisp objects remain process-local.

## Geometry and utilities

`cluim/core` loads the original utility, geometry and extended geometry files
in each library's `.lid` order. Applications can use `cluim` or the narrower
`cluim.utilities`, `cluim.geometry` and `cluim.extended-geometry` interfaces.
They share symbols, so methods defined through either interface participate
in the same dispatch. The `duim-` package nicknames retain the Dylan names.

```lisp
(let* ((shift (cluim:make-translation-transform 10 20))
       (scale (cluim:make-scaling-transform 2 3))
       (mapping (cluim:compose-transforms shift scale)))
  (cluim:transform-position mapping 4 5))
```

This returns two values, 18 and 35. Implement `transform-components` to
supply a custom affine transform. General matrices use single floats;
integer translations retain integer offsets. Boxes use inclusive edge tests,
so touching boxes can intersect in a zero-area region. For a custom box,
provide `box-edges` and `set-box-edges`; inherited operations use those two
primitives. `fix-coordinate` truncates toward zero, while `fix-box` rounds
left/top down and right/bottom up before corner normalization.

The `ascii-` functions retain DUIM's ASCII comparisons instead of changing CL
string operations. The digit predicate accepts decimal digits in any radix
and letters only for radices 11 through 35. `string-a-or-an` signals an error
if a leading number cannot be pronounced rather than recursing indefinitely.
`internal-real-time-microseconds` converts the host clock to microseconds;
its resolution is implementation-dependent. Dynamic slot bindings unwind
on errors, but sharing the same object across threads requires synchronization.

## Translation conventions

- Use CLOS classes and mixins for Dylan classes. Protocols are exported generic
  functions and accessor pairs, not runtime objects or a compatibility macro.
  Virtual slots become generics; setters use `(setf accessor)`; type membership
  uses `typep`, not generated protocol predicates. Use `:after` initialization
  and `call-next-method` for cooperative methods.
- Use symbols naming classes with `make-instance`, and pass functions as
  `#'name` or closures, invoking callback values with `funcall`. Use `nil` for
  absent objects and false values, and retain multiple values where useful.
- Frames own sheet trees. `compose-space` returns preferred width and height;
  `allocate-space` stores bounds in window coordinates. A drawing pane paints in
  pane-local coordinates through a `medium`; a port owns the native window and
  translates platform events into paint and activation calls.
- `sheet-position` and `sheet-edges` are parent-relative; `sheet-bounds` is
  window-relative. `box-edges` returns four values. Retain the result of
  `set-box-edges`: moving an origin-only box can change its representation.
  `compose-transforms` applies the right operand first. A singular inverse
  signals `singular-transform`.
- Use CL `gethash` with key first, or `table-entry` with table first and
  `:default` for the DUIM contract. Both return a presence flag. Use
  `sequence-count` for a predicate, `sequence-position` with sequence first,
  and `duim-warn` for debug-hook warnings rather than redefining CL symbols.

## Backend capabilities and limits

| Service | Implementation and limits |
| --- | --- |
| Windows | One display and event loop per active Barium session. Open siblings on the same port from callbacks. The last close ends the loop. Create and dispose resources on the event-loop thread. |
| Input | Native canvas pointer and window key events, focus, command accelerators, menus and modal messages. Portable pointer capture is not a global X grab. |
| Drawing | Cairo figures, paths, transformed clipping, PNG images, pixmaps, area copies and Boolean compositing on ARGB32/RGB24 image surfaces. Boolean modes use geometric coverage independently of ink alpha, apply the operation to straight RGB channels, and preserve destination alpha. |
| Layout | Portable rows, columns, tables, stacks and viewports. Scrollbars own attached-sheet callbacks, inclusive ranges, dynamic enablement and native canvas input. |
| Desktop services | X11 clipboard text transfer and cursor changes. General frame-manager services remain open. Deuce draws its own caret. |

Use `formatting-table` to format a sequence of rows or columns and
`with-formatting-table` with `formatting-row`, `formatting-column` and
`formatting-cell` to record a table body.

Native scripts test independent windows, WM close, errors and relaunch,
pointer and keyboard delivery, paths, clipping, Boolean modes, pixmaps,
editor input and undo, text pixels, cookbook menus, and all gadget-demo pages.
These scripts complement, rather than replace, a manual X11 interaction pass.
The original software notices are in
[License.txt](License.txt), including the Gwydion Project at Carnegie Mellon University.
