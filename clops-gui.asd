;;; clops-gui is split into three layers:
;;;
;;;   clops-gui/core   events, windows, damage tracking, colours, Cairo drawing.
;;;                    No GTK, no GIR, no CFFI. Loads and runs (simulated
;;;                    windows) headless.
;;;   clops-gui/gtk4   the GTK4 backend: real windows, menus, dialogs, clipboard,
;;;                    the CFFI draw callback, key translation. Loads only when
;;;                    the GTK4 stack is available.
;;;   clops-gui/boxes  the box layout/render tree, built on the core only.
;;;
;;; The umbrella system "clops-gui" loads all three, so existing
;;; (ql:quickload :clops-gui) calls keep working.
;;;
;;; Layer rule for core: nothing under src/ that is loaded into clops-gui/core
;;; may reference the packages CL-GTK4, CL-GDK4, CL-GIR, CL-GIO, CL-GLIB, GOBJ,
;;; CFFI, SB-SYS, or BT. Anything that does lives in gui-window-gtk.lisp or
;;; gui-menu.lisp.

(defsystem "clops-gui"
  :version "0.1.0"
  :author "https://github.com/bigos"
  :license "PUBLIC DOMAIN"
  :description "GUI for clops in separate system (umbrella: core, gtk4 backend, boxes)"
  :pathname "."
  :depends-on (#:clops-gui/core
               #:clops-gui/gtk4
               #:clops-gui/boxes)
  :in-order-to ((test-op (test-op "clops-gui/tests"))))

(defsystem "clops-gui/core"
  :description "Toolkit-independent part of clops-gui (no GTK, no CFFI)"
  :depends-on (#:cl-cairo2
               #:defclass-std
               #:uiop)
  :pathname "src/"
  :serial t
  :components ((:file "bigos-macros")
               (:file "gui-color")
               (:file "gui-app")
               (:file "gui-window")
               (:file "gui-events")
               (:file "gui-drawing")))

(defsystem "clops-gui/gtk4"
  :description "GTK4 backend for clops-gui"
  :depends-on (#:clops-gui/core
               #:cl-gtk4
               #:cl-gdk4
               #:cl-glib
               #:cl-gio
               #:cffi
               #:bordeaux-threads
               #:defclass-std
               #:serapeum)
  :pathname "src/"
  :serial t
  :components ((:file "gui-menu")
               (:file "gui-window-gtk")))

(defsystem "clops-gui/boxes"
  :description "Box layout and rendering tree on top of clops-gui/core"
  :depends-on (#:clops-gui/core
               #:alexandria
               #:cl-cairo2
               #:defclass-std
               #:serapeum)
  :pathname "src/"
  :components ((:file "boxes")))

(asdf:defsystem "clops-gui/tests"
  :description "Test suite for clops-gui"
  :depends-on (#:clops-gui/core
               #:clops-gui/boxes
               #:clops-gui/gtk4
               #:fiveam)
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "clops-gui-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :clops-gui-tests :run-the-tests)))
```[cite: 1, 3, 18]

<FollowUp label="Want to check if any other files in src/ have unused dependencies or exports?" query="Check src/ files for unused dependencies, leftover exports, or inconsistent declarations."/>
;;; clops-gui is split into three layers:
;;;
;;;   clops-gui/core   events, windows, damage tracking, colours, Cairo drawing.
;;;                    No GTK, no GIR, no CFFI. Loads and runs (simulated
;;;                    windows) headless.
;;;   clops-gui/gtk4   the GTK4 backend: real windows, menus, dialogs, clipboard,
;;;                    the CFFI draw callback, key translation. Loads only when
;;;                    the GTK4 stack is available.
;;;   clops-gui/boxes  the box layout/render tree, built on the core only.
;;;
;;; The umbrella system "clops-gui" loads all three, so existing
;;; (ql:quickload :clops-gui) calls keep working.
;;;
;;; Layer rule for core: nothing under src/ that is loaded into clops-gui/core
;;; may reference the packages CL-GTK4, CL-GDK4, CL-GIR, CL-GIO, CL-GLIB, GOBJ,
;;; CFFI, SB-SYS, or BT. Anything that does lives in gui-window-gtk.lisp or
;;; gui-menu.lisp.

(defsystem "clops-gui"
  :version "0.1.0"
  :author "https://github.com/bigos"
  :license "PUBLIC DOMAIN"
  :description "GUI for clops in separate system (umbrella: core, gtk4 backend, boxes)"
  :pathname "."
  :depends-on (#:clops-gui/core
               #:clops-gui/gtk4
               #:clops-gui/boxes)
  :in-order-to ((test-op (test-op "clops-gui/tests"))))

(defsystem "clops-gui/core"
  :description "Toolkit-independent part of clops-gui (no GTK, no CFFI)"
  :depends-on (#:cl-cairo2
               #:defclass-std
               #:uiop)
  :pathname "src/"
  :serial t
  :components ((:file "bigos-macros")
               (:file "gui-color")
               (:file "gui-app")
               (:file "gui-window")
               (:file "gui-events")
               (:file "gui-drawing")))

(defsystem "clops-gui/gtk4"
  :description "GTK4 backend for clops-gui"
  :depends-on (#:clops-gui/core
               #:cl-gtk4
               #:cl-gdk4
               #:cl-glib
               #:cl-gio
               #:cffi
               #:bordeaux-threads
               #:defclass-std
               #:serapeum)
  :pathname "src/"
  :serial t
  :components ((:file "gui-menu")
               (:file "gui-window-gtk")))

(defsystem "clops-gui/boxes"
  :description "Box layout and rendering tree on top of clops-gui/core"
  :depends-on (#:clops-gui/core
               #:alexandria
               #:cl-cairo2
               #:defclass-std
               #:serapeum)
  :pathname "src/"
  :components ((:file "boxes")))

(asdf:defsystem "clops-gui/tests"
  :description "Test suite for clops-gui"
  :depends-on (#:clops-gui/core
               #:clops-gui/boxes
               #:clops-gui/gtk4
               #:fiveam)
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "clops-gui-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :clops-gui-tests :run-the-tests)))
