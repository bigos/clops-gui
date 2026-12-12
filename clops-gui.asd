(defsystem "clops-gui"
  :version "0.0.4"
  :author "https://github.com/bigos"
  :license "PUBLIC DOMAIN"
  :depends-on (#:cl-gtk4
               #:cl-gdk4
               #:cl-glib
               #:cl-cairo2
               #:cffi
               #:alexandria
               #:uiop
               #:serapeum
               #:defclass-std)
  :serial T
  :components ((:module "src"
                :components
                ((:file "gui-color")
                 (:file "gui-app")        ; Moved up to break the cycle
                 (:file "gui-window")     ; Moved up
                 (:file "gui-drawing")
                 (:file "gui-events")
                 (:file "gui-menu")
                 (:file "gui-window-gtk"))))
  :in-order-to ((test-op (test-op "clops-gui/tests")))
  :description "Core GTK4/Cairo GUI runtime for clops")

;;; ----------------- boxes -------------------------
(defsystem "clops-gui/boxes"
  :version "0.0.4"
  :author "https://github.com/bigos"
  :license "PUBLIC DOMAIN"
  :depends-on (#:clops-gui
               #:cl-cairo2
               #:alexandria
               #:serapeum
               #:defclass-std)
  :serial T
  :components ((:module "src"
                :components
                ((:file "bigos-macros")
                 (:file "boxes"))))
  :description "Box layout and character-node rendering for clops-gui")

;;; ----------------- test --------------------------
(asdf:defsystem "clops-gui/tests"
  :depends-on (#:clops-gui #:clops-gui/boxes #:fiveam)
  :pathname "tests/"
  :serial T
  :components ((:file "package")
               (:file "clops-gui-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :clops-gui-tests :run-the-tests)))
