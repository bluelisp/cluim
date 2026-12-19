(asdf:defsystem "cluim"
  :description "Common Lisp DUIM with a Barium backend"
  :depends-on ("cluim/core" (:version "barium" "0.4.3") "cl-ppcre")
  :serial t
  :pathname "src/barium/"
  :components ((:file "barium")
               (:file "native-menus")
               (:file "input")
               (:file "images")
               (:file "cairo")
               (:file "clipboard")
               (:file "file-chooser"))
  :in-order-to ((test-op (test-op "cluim/tests"))))

(asdf:defsystem "cluim/core"
  :description "Portable DUIM classes and protocols"
  :serial t
  :pathname "src/"
  :components ((:file "core/module")
               (:module "utilities" :serial t
                :components ((:file "library") (:file "module") (:file "native-stubs")
                             (:file "basic-macros") (:file "basic-defs") (:file "strings")
                             (:file "protocols")))
               (:module "geometry" :serial t
                :components ((:file "library") (:file "module") (:file "classes")
                             (:file "coordinates") (:file "transforms")
                             (:file "regions") (:file "boxes") (:file "box-arithmetic")
                             (:file "geometry")))
               (:module "dcs" :serial t
                :components ((:file "library") (:file "module") (:file "classes")
                             (:file "colors") (:file "palettes") (:file "stipples")
                             (:file "pens") (:file "brushes") (:file "images")
                             (:file "text-styles") (:file "styles")))
               (:module "sheets" :serial t
                :components ((:file "library") (:file "module") (:file "macros")
                             (:file "classes") (:file "sheets") (:file "geometry")
                             (:file "ports") (:file "mirrors") (:file "displays")
                             (:file "mediums") (:file "font-mapping")))
               (:file "graphics/figure-graphics")
               (:file "graphics/path-graphics")
               (:file "graphics/pixmaps")
               (:module "extended-geometry" :serial t
                :components ((:file "library") (:file "module") (:file "classes")
                             (:file "transforms") (:file "polygons") (:file "lines") (:file "rectangles")
                             (:file "ellipses") (:file "region-graphics")))
               (:file "commands/commands")
               (:file "commands/string-commands")
               (:file "sheets/caret")
               (:file "sheets/event-queue")
               (:file "sheets/events")
               (:file "sheets/gestures")
               (:file "sheets/clipboard")
               (:file "sheets/frame-managers")
               (:module "layouts" :serial t
                :components ((:file "library") (:file "module") (:file "space-reqs")
                             (:file "layout") (:file "panes") (:file "box-pane")
                             (:file "table-pane")))
               (:file "gadgets/gadget-mixins")
               (:file "gadgets/gadgets")
               (:file "gadgets/portable-gadgets")
               (:file "gadgets/text-gadgets")
               (:file "gadgets/collection-gadgets")
               (:file "gadgets/borders")
               (:file "gadgets/viewports")
               (:file "gadgets/scroll-bars")
               (:file "gadgets/scrollers")
               (:file "gadgets/tab-controls")
               (:file "gadgets/list-controls")
               (:file "gadgets/table-controls")
               (:file "gadgets/tree-controls")
               (:file "frames/classes")
               (:file "frames/events")
               (:file "frames/decorators")
               (:file "frames/frames")
               (:file "sheets/pointer")
               (:file "gadgets/button-box-panes")
               (:file "gadgets/segmented-choice")
               (:file "gadgets/menus")
               (:file "gadgets/menu-panes")
               (:file "frames/embedded-frames")
               (:file "frames/command-tables")
               (:file "frames/dialogs")
               (:file "gadgets/color-choice")
               (:file "frames/commands")
               (:file "frames/help")
               (:file "frames/standard-commands")
               (:file "frames/completer")
               (:file "frames/progress-notes")
               (:file "frames/contain")
               (:file "frames/debug")
               (:file "panes/border-panes")
               (:file "panes/dialogs")
               (:file "panes/spin-box-panes")
               (:module "recording" :serial t
                :components ((:file "recording-defs") (:file "recording-macros")
                             (:file "recording-classes") (:file "recording-sheets")
                             (:file "sequence-record") (:file "tree-record")
                             (:file "recording-medium") (:file "figure-recording")
                             (:file "gadget-record") (:file "tracking-pointer")))
               (:module "formatting" :serial t
                :components ((:file "formatting-defs") (:file "formatting-macros")
                             (:file "table-formatting") (:file "menu-formatting")
                             (:file "graph-formatting")))
               (:module "presentations" :serial t
                :components ((:file "presentation-defs") (:file "presentation-macros")
                             (:file "presentation-types") (:file "presentation-sheets")
                             (:file "presentation-records") (:file "presentation-translators")
                             (:file "accept") (:file "present"))))
  :in-order-to ((test-op (test-op "cluim/tests"))))

(asdf:defsystem "cluim/examples"
  :depends-on ("cluim" "cluim/recording-examples" "cluim/presentation-examples"
               "cluim/graphing" "cluim/interface-builder" "cluim/life" "cluim/pente"
               "cluim/reversi" "cluim/scribble" "cluim/tetris" "cluim/tic-tac-toe")
  :serial t
  :pathname "src/examples/cookbook/"
  :components ((:file "library") (:file "module") (:file "inspector-demo") (:file "harness")
               (:file "simple-window") (:file "event-tracer")
               (:file "simple-dialogs") (:file "smooth-graphics")
               (:file "group-boxes") (:file "clipboard") (:file "scribble")
               (:file "start-examples") (:file "gadget-demo")
               (:file "presentation-demo")))

(asdf:defsystem "cluim/recording-examples"
  :depends-on ("cluim/core")
  :components ((:file "src/recording/recording-tests")))

(asdf:defsystem "cluim/presentation-examples"
  :depends-on ("cluim/core")
  :components ((:file "src/presentations/presentation-tests")))

(asdf:defsystem "cluim/graphing"
  :depends-on ("cluim")
  :pathname "src/examples/graphing/"
  :serial t
  :components ((:file "library") (:file "module") (:file "bar-chart")))

(asdf:defsystem "cluim/interface-builder"
  :depends-on ("cluim")
  :pathname "src/examples/interface-builder/"
  :serial t
  :components ((:file "library") (:file "module") (:file "name-generator") (:file "classes")
               (:file "models") (:file "duim-backend") (:file "representation") (:file "properties")
               (:file "frame") (:file "commands") (:file "start")))

(asdf:defsystem "cluim/life"
  :depends-on ("cluim")
  :pathname "src/examples/life/"
  :serial t
  :components ((:file "library") (:file "util") (:file "logic") (:file "events")
               (:file "patterns") (:file "frame") (:file "display") (:file "life")))

(asdf:defsystem "cluim/pente"
  :depends-on ("cluim")
  :pathname "src/examples/pente/"
  :serial t
  :components ((:file "library") (:file "module") (:file "board") (:file "start")))

(asdf:defsystem "cluim/reversi"
  :depends-on ("cluim")
  :pathname "src/examples/reversi/"
  :serial t
  :components ((:file "library") (:file "module") (:file "game") (:file "algorithms")
               (:file "board") (:file "piece-shapes") (:file "saving") (:file "start-reversi")))

(asdf:defsystem "cluim/scribble"
  :depends-on ("cluim")
  :pathname "src/examples/scribble/"
  :serial t
  :components ((:file "library") (:file "scribble") (:file "run")))

(asdf:defsystem "cluim/tetris"
  :depends-on ("cluim")
  :pathname "src/examples/tetris/"
  :serial t
  :components ((:file "library") (:file "module") (:file "game") (:file "tetris-info")
               (:file "frame") (:file "tetris")))

(asdf:defsystem "cluim/tic-tac-toe"
  :depends-on ("cluim")
  :pathname "src/examples/tic-tac-toe/"
  :serial t
  :components ((:file "library") (:file "module") (:file "game") (:file "frame")
               (:file "start")))

(asdf:defsystem "cluim/tests"
  :depends-on ("cluim/core" "cluim/recording-examples")
  :pathname "src/tests/"
  :components ((:module "core" :serial t
                :components ((:file "utilities") (:file "test-port") (:file "classes")
                             (:file "geometry") (:file "regions") (:file "transforms")
                             (:file "graphics")
                             (:file "styles") (:file "events") (:file "gestures")
                             (:file "layouts") (:file "gadgets") (:file "scrolling") (:file "specification")
                             (:file "frames") (:file "commands") (:file "menus") (:file "dialogs")))
               (:module "contracts"
                :components ((:file "tests") (:file "utility-tests") (:file "transform-tests")
                             (:file "coordinate-tests") (:file "geometry-tests") (:file "extended-geometry-tests")
                             (:file "sheet-tests") (:file "layout-tests") (:file "command-tests") (:file "event-tests")
                             (:file "gadget-tests")
                             (:file "menu-tests") (:file "graphics-tests") (:file "portable-graphics-tests")
                             (:file "presentation-tests") (:file "frame-gadget-tests")
                             (:file "recording-tests") (:file "formatting-tests"))))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (uiop:symbol-call :cluim.reference-tests :run-string-tests)
             (uiop:symbol-call :cluim.reference-tests :run-test-port-tests)
             (uiop:symbol-call :cluim.reference-tests :run-style-tests)
             (uiop:symbol-call :cluim.reference-tests :run-event-tests)
             (uiop:symbol-call :cluim.reference-tests :run-gesture-tests)
             (uiop:symbol-call :cluim.reference-tests :run-layout-tests)
             (uiop:symbol-call :cluim.reference-tests :run-scrolling-tests)
             (uiop:symbol-call :cluim.reference-tests :run-specification-tests)
             (uiop:symbol-call :cluim.reference-tests :run-graphics-tests)
             (uiop:symbol-call :cluim.reference-tests :run-gadget-tests)
             (uiop:symbol-call :cluim.reference-tests :run-frame-tests)
             (uiop:symbol-call :cluim.reference-tests :run-upstream-command-tests)
             (uiop:symbol-call :cluim.reference-tests :run-upstream-menu-tests)
             (uiop:symbol-call :cluim.reference-tests :run-upstream-dialog-tests)
             (assert (plusp (uiop:symbol-call :cluim :sheet-child-count
                                              (uiop:symbol-call :cluim :run-recording-examples))))
             (dolist (package '(:cluim.reference-tests :cluim.extended-geometry-tests
                                :cluim.coordinate-tests :cluim.sheet-tests
                                :cluim.tests :cluim.utility-tests :cluim.transform-tests
                                :cluim.geometry-tests :cluim.layout-tests :cluim.command-tests
                                :cluim.event-tests :cluim.gadget-tests :cluim.menu-tests
                                :cluim.graphics-tests :cluim.portable-graphics-tests :cluim.presentation-tests
                                :cluim.frame-gadget-tests :cluim.recording-contract-tests
                                :cluim.formatting-contract-tests))
               (uiop:symbol-call package :run-tests))))

(asdf:defsystem "cluim/deuce"
  :pathname "src/deuce/"
  :serial t
  :components ((:file "library") (:file "macros") (:file "classes") (:file "lines")
               (:file "vector-storage") (:file "bps") (:file "nodes") (:file "sections")
               (:file "containers") (:file "vector-edits")
               (:file "undo") (:file "deletion") (:file "syntax")
               (:file "modes") (:file "motion") (:file "text-modes") (:file "language-modes")
               (:file "dylan-mode") (:file "xml-mode") (:file "browsing-buffers") (:file "buffers")
               (:file "editor") (:file "insertion") (:file "streams") (:file "search") (:file "commands")
               (:file "comtabs") (:file "history")
               (:file "isearch") (:file "keyboard-macros") (:file "bindings")
               (:file "mail") (:file "shell-mode"))
  :in-order-to ((test-op (test-op "cluim/deuce-tests"))))

(asdf:defsystem "cluim/deuce-tests"
  :depends-on ("cluim/deuce")
  :serial t
  :components ((:file "src/deuce/tests/library") (:file "src/deuce/tests/test-defs")
               (:file "src/tests/contracts/deuce-tests")
               (:file "src/deuce/tests/line-tests") (:file "src/deuce/tests/bp-tests")
               (:file "src/deuce/tests/node-tests") (:file "src/deuce/tests/section-tests")
               (:file "src/deuce/tests/buffer-tests") (:file "src/deuce/tests/history-tests")
               (:file "src/deuce/tests/motion-tests") (:file "src/deuce/tests/deletion-tests")
               (:file "src/deuce/tests/insertion-tests") (:file "src/deuce/tests/search-tests")
               (:file "src/deuce/tests/stream-tests") (:file "src/deuce/tests/syntax-tests")
               (:file "src/deuce/tests/deuce-tests"))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (uiop:symbol-call :cluim.deuce-tests :run-tests)))

(asdf:defsystem "cluim/editor"
  :depends-on ("cluim/core" "cluim/deuce")
  :pathname "src/deuce/duim/"
  :serial t
  :components ((:file "library") (:file "pane")
               (:file "graphics") (:file "events") (:file "gadget") (:file "frame") (:file "dialogs")
               (:file "simple-frame"))
  :in-order-to ((test-op (test-op "cluim/editor-tests"))))

(asdf:defsystem "cluim/editor-tests"
  :depends-on ("cluim/standalone-deuce")
  :components ((:file "src/tests/contracts/editor-tests"))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (uiop:symbol-call :cluim.editor-tests :run-tests)))

(asdf:defsystem "cluim/standalone-deuce"
  :description "Standalone Deuce editor on the selected CLUIM port"
  :depends-on ("cluim/editor")
  :pathname "src/deuce/standalone/"
  :serial t
  :components ((:file "library") (:file "frame") (:file "start"))
  :in-order-to ((test-op (test-op "cluim/editor-tests"))))

(asdf:defsystem "cluim/benchmarks"
  :depends-on ("cluim/core")
  :components ((:file "src/benchmarks/graphics/drawing"))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (multiple-value-bind (elapsed medium)
                 (uiop:symbol-call :cluim.benchmarks :run-drawing-benchmark :count 100)
               (assert (not (minusp elapsed)))
               (assert (= 100 (length (uiop:symbol-call :cluim :output-record-children
                                       (uiop:symbol-call :cluim :medium-output-history medium))))))))

(asdf:defsystem "cluim/translated-sources"
  :description "Inventory of imported DUIM sources, including ports in progress"
  :components
  (
   (:module "src/benchmarks/graphics"
    :components
    ((:static-file "harness.lisp")
     (:static-file "library.lisp")
     (:static-file "module.lisp")
     (:static-file "start-benchmarks.lisp")
     (:static-file "text.lisp")))
   (:module "src/commands"
    :components
    ((:static-file "library.lisp")
     (:static-file "module.lisp")))
   (:module "src/core"
    :components
    ((:static-file "library.lisp")))
   (:module "src/deuce"
    :components
    ((:static-file "boot.lisp")
     (:static-file "debug.lisp")
     (:static-file "defs.lisp")
     (:static-file "display.lisp")
     (:static-file "fonts.lisp")
     (:static-file "module.lisp")
     (:static-file "native-stubs.lisp")
     (:static-file "policy.lisp")
     (:static-file "presentations.lisp")
     (:static-file "source-control.lisp")
     (:static-file "strings.lisp")
     (:static-file "windows.lisp")))
   (:module "src/deuce/duim"
    :components
    ((:static-file "images.lisp")
     (:static-file "module.lisp")))
   (:module "src/deuce/standalone"
    :components
    ((:static-file "icons.lisp")))
   (:module "src/deuce/tests"
    :components
    ((:static-file "deuce-test-suite-app-lib.lisp")
     (:static-file "deuce-test-suite-app.lisp")))
   (:module "src/examples/helpmate"
    :components
    ((:static-file "helpmate.lisp")
     (:static-file "library.lisp")
     (:static-file "start-helping.lisp")))
   (:module "src/examples/interface-builder"
    :components ((:static-file "abstract.lisp")))
   (:module "src/formatting"
    :components
    ((:static-file "library.lisp")
     (:static-file "module.lisp")))
   (:module "src/frames"
    :components
    ((:static-file "library.lisp")
     (:static-file "module.lisp")))
   (:module "src/gadgets"
    :components
    ((:static-file "active-labels.lisp")
     (:static-file "graph-controls.lisp")
     (:static-file "library.lisp")
     (:static-file "module.lisp")
     (:static-file "splitters.lisp")))
   (:module "src/graphics"
    :components
    ((:static-file "library.lisp")
     (:static-file "module.lisp")))
   (:module "src/panes"
    :components
    ((:static-file "graph-control-panes.lisp")
     (:static-file "library.lisp")
     (:static-file "list-control-mixins.lisp")
     (:static-file "list-control-panes.lisp")
     (:static-file "module.lisp")
     (:static-file "progress-control-panes.lisp")
     (:static-file "simple-caret.lisp")
     (:static-file "splitter-panes.lisp")
     (:static-file "tab-control-panes.lisp")
     (:static-file "table-control-panes.lisp")
     (:static-file "tree-control-mixins.lisp")
     (:static-file "tree-control-panes.lisp")))
   (:module "src/presentations"
    :components
    ((:static-file "library.lisp")
     (:static-file "module.lisp")))
   (:module "src/recording"
    :components
    ((:static-file "library.lisp")
     (:static-file "module.lisp")
     (:static-file "path-recording.lisp")))
   (:module "src/tests/core"
    :components
    ((:static-file "duim-test-suite-app-lib.lisp")
     (:static-file "duim-test-suite-app.lisp")
     (:static-file "library.lisp")
     (:static-file "main-suite.lisp")
     (:static-file "module.lisp")))
   (:module "src/tests/gui"
    :components
    ((:static-file "borders.lisp")
     (:static-file "clipboard.lisp")
     (:static-file "colors.lisp")
     (:static-file "command-tables.lisp")
     (:static-file "comtab-surgery.lisp")
     (:static-file "cursors.lisp")
     (:static-file "dialogs.lisp")
     (:static-file "dynamic-layouts.lisp")
     (:static-file "frames.lisp")
     (:static-file "gadgets.lisp")
     (:static-file "graph-controls.lisp")
     (:static-file "graphics.lisp")
     (:static-file "harness.lisp")
     (:static-file "input-focus.lisp")
     (:static-file "keyboard.lisp")
     (:static-file "library.lisp")
     (:static-file "menus.lisp")
     (:static-file "module.lisp")
     (:static-file "random-rectangles.lisp")
     (:static-file "recording.lisp")
     (:static-file "scrolling.lisp")
     (:static-file "sheet-mapping.lisp")
     (:static-file "standard-dialogs.lisp")
     (:static-file "start-tests.lisp")
     (:static-file "tab-controls.lisp")))
   (:module "src/user"
    :components
    ((:static-file "library.lisp")
     (:static-file "module.lisp")))))
