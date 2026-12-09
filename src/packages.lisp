(defpackage #:gui-app
  (:use #:cl)
  (:import-from :serapeum
                #:~>)
  (:import-from :defclass-std
                #:defclass/std)
  (:export
   #:*client*
   #:*lisp-app*
   #:all-windows
   #:client
   #:client-cancel-open
   #:client-cancel-save
   #:client-draw
   #:client-menu-bar
   #:client-open-file
   #:client-process-event
   #:client-save-file
   #:current-focus
   #:current-focus-window
   #:current-motion
   #:current-motion-window-p
   #:gtk4-app
   #:make-lisp-app
   #:mouse-button-held-p
   #:mouse-button-pressed
   #:mouse-button-released
   #:mouse-buttons
   #:mouse-buttons-clear
   #:mouse-coordinates
   #:mouse-motion-enter
   #:mouse-motion-leave
   #:window-get
   #:window-remove
   #:windows))
