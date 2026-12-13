;;; clops-gui is split into three layers:
;;;
;;;   clops-gui/core   events, windows, damage tracking, colours, Cairo drawing.
;;;                    No GTK: loads and runs (simulated windows) headless.
;;;   clops-gui/gtk4   the GTK4 backend: real windows, menus, dialogs, clipboard.
;;;   clops-gui/boxes  the box layout/render tree, built on the core only.
;;;
;;; The umbrella system "clops-gui" loads all three, so existing
;;; (ql:quickload :clops-gui) calls keep working. Depend on a single layer when
;;; you do not need the others, e.g. tests that only use simulated windows
;;; can depend on clops-gui/core and clops-gui/boxes.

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
  :description "Toolkit-independent part of clops-gui"
  :depends-on (#:cl-cairo2
               #:defclass-std
               #:uiop)
  :pathname "src/"
  :serial t
  :components ((:file "bigos-macros")
               (:file "gui-damage")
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
               #:cffi
               #:bordeaux-threads
               #:defclass-std)
  :pathname "src/"
  :serial t
  :components ((:file "gui-menu")
               (:file "gui-window-gtk")))

(defsystem "clops-gui/boxes"
  :description "Box layout and rendering tree on top of clops-gui/core"
  :depends-on (#:clops-gui/core
               #:alexandria
               #:cl-cairo2
               #:defclass-std)
  :pathname "src/"
  :components ((:file "boxes")))

;;; ----------------- test --------------------------
(asdf:defsystem "clops-gui/tests"
  :depends-on (#:clops-gui #:fiveam)
  :pathname "tests/"
  :serial T
  :components ((:file "package")
               (:file "clops-gui-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :clops-gui-tests :run-the-tests)))
