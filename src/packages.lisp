(defpackage #:gui-menu
  (:use #:cl)
  (:export
   #:build-items
   #:build-menu
   #:prepare-item-bool
   #:prepare-item-radio
   #:prepare-item-simple
   #:prepare-radio-action
   #:prepare-section
   #:prepare-submenu))

(defpackage #:gui-app
  (:use #:cl)
  (:import-from :serapeum
                #:~>)
  (:import-from :defclass-std
                #:defclass/std)
  (:export
   #:*lisp-app*
   #:all-windows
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

(defpackage #:gui-window
  (:use #:cl)
  (:import-from :serapeum
                #:~>)
  (:import-from :defclass-std
                #:defclass/std)
  (:export
   #:add-child
   #:all-widgets
   #:children
   #:dimensions
   #:gir-window
   #:gir-menu-bar
   #:gir-canvas
   #:lisp-window
   #:redraw-canvas
   #:steal-focus
   #:window-hkey
   #:window-resize))

(defpackage #:gui-window-gtk
  (:use #:cl)
  (:import-from :serapeum
                #:~>)
  (:import-from :defclass-std
                #:defclass/std)
  (:export
   #:*client-fn-menu-bar*
   #:*initial-title*
   #:*initial-window-height*
   #:*initial-window-width*
   #:*timeout-period*
   #:*client-fn-open-file*
   #:*client-fn-cancel-open-file*
   #:*client-fn-save-file*
   #:*client-fn-cancel-save-file*
   #:close-all-windows-and-quit
   #:present-about-dialog
   #:present-file-open-dialog
   #:present-file-save-dialog
   #:window-main
   #:window-creation-from-menu
   #:window-creation-from-simulation))

(defpackage #:gui-events
  (:use #:cl)
  (:import-from :serapeum
                #:~>)
  (:import-from :defclass-std
                #:defclass/std)
  (:export
   #:*client-fn-process-event*
   #:de-focus-enter
   #:de-focus-leave
   #:de-key-pressed
   #:de-key-released
   #:de-menu-bool
   #:de-menu-radio
   #:de-menu-simple
   #:de-motion
   #:de-motion-enter
   #:de-motion-leave
   #:de-pressed
   #:de-released
   #:de-resize
   #:de-scroll
   #:de-timeout))

(defpackage #:gui-drawing
  (:use #:cl)
  (:export
   #:%draw-func
   #:*client-fn-draw-objects*
   #:simulate-draw-func))

(defpackage #:gui-color
  (:use #:cl)
  (:export
   #:clear-rgba-cache
   #:rgba-for-color
   #:set-rgba))

(defpackage #:bigos-macros
  (:use #:cl)
  (:import-from :defclass-std #:defclass/std)
  (:export #:decft
           #:once-only
           #:with-base-defclass
           #:with-gensyms))

(defpackage #:boxes
  (:use #:cl)
  (:import-from :serapeum
                #:~>
                #:@)
  (:import-from :bigos-macros
                #:decft
                #:with-base-defclass)
  (:import-from :defclass-std
                #:defclass/std)
  (:export
   #:*default-line-height*
   #:*model*
   #:absolute-coordinates
   #:add-child
   #:add-children
   #:bchar
   #:box
   #:boxes-window
   #:children
   #:coordinates
   #:coordinates-absolute
   #:coordinates-relative
   #:font-color
   #:font-face
   #:font-slant
   #:font-size
   #:font-weight
   #:grow
   #:height
   #:main
   #:make-coordinates-absolute
   #:make-coordinates-relative
   #:make-model
   #:make-node
   #:make-node-auto
   #:make-node-down
   #:make-node-left
   #:make-node-right
   #:make-node-up
   #:model
   #:mouse-over-p
   #:mouse-position
   #:node
   #:node-character
   #:node-down
   #:node-horizontal
   #:node-left
   #:node-right
   #:node-text
   #:node-up
   #:node-vertical
   #:parent
   #:render
   #:render-frame
   #:split-text-into-lines
   #:string-in-width
   #:width
   #:wrap
   #:x
   #:y))
