(defsystem "clops-gui"
  :version "0.0.1"
  :author "Jacek Podkanski <https://github.com/bigos>"
  :license "PUBLIC DOMAIN"
  :homepage "https://github.com/bigos/clops-gui"
  :depends-on (#:cl-gobject-introspection
               #:cl-glib
               #:cl-cairo2
               #:serapeum
               #:defclass-std
               #:bordeaux-threads)
  :pathname "src/"
  :serial t
  :components ((:file "gui-color")
               (:file "gui-app")
               (:file "gui-window")
               (:file "gui-drawing")
               (:file "gui-events")
               (:file "gui-menu")
               (:file "gui-window-gtk"))
  :in-order-to ((test-op (test-op "clops-gui/tests")))
  :description "GTK4 wrapper for clops")

(defsystem "clops-gui/boxes"
  :version "0.0.1"
  :author "Jacek Podkanski <https://github.com/bigos>"
  :license "PUBLIC DOMAIN"
  :homepage "https://github.com/bigos/clops-gui"
  :depends-on (#:clops-gui
               #:cl-cairo2
               #:serapeum
               #:defclass-std)
  :pathname "src/"
  :serial t
  :components ((:file "bigos-macros")
               (:file "boxes"))
  :description "Boxes layout engine for clops-gui")

(defsystem "clops-gui/tests"
  :description "Tests for clops-gui"
  :depends-on (#:clops-gui
               #:clops-gui/boxes
               #:fiveam)
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "clops-gui-tests"))
  :perform (test-op (op c)
            (unless (uiop:symbol-call :clops-gui-tests '#:run-the-tests)
              (error "clops-gui tests failed"))))
