(defsystem "clops-gui"
  :version "0.0.3"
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
               #:bordeaux-threads
               #:defclass-std)
  :serial T
  :components ((:module "src"
                :components
                ((:file "bigos-macros")
                 (:file "gui-color")
                 (:file "gui-app")        ; Moved up to break the cycle
                 (:file "gui-window")     ; Moved up
                 (:file "gui-drawing")
                 (:file "gui-events")
                 (:file "gui-menu")
                 (:file "gui-window-gtk")
                 (:file "boxes"))))
  :in-order-to ((test-op (test-op "clops-gui/tests")))
  :description "GUI for clops in separate system")

;;; ----------------- test --------------------------
(asdf:defsystem "clops-gui/tests"
  :depends-on (#:clops-gui #:fiveam)
  :pathname "tests/"
  :serial T
  :components ((:file "package")
               (:file "clops-gui-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :clops-gui-tests :run-the-tests)))
