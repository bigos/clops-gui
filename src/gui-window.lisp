(defpackage #:gui-window
  (:use #:cl)
  (:import-from :serapeum #:~>)
  (:import-from :defclass-std #:defclass/std)
  (:import-from :gui-app #:window-hkey)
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
   #:window-resize))

(in-package #:gui-window)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defclass/std lisp-window ()
  ((gir-window  :type (or gir::object-instance keyword null)
                :documentation "Either gir window, keyword used in test drawing, or nil")
   (gir-menu-bar :type (or gir::object-instance null)
                 :documentation "Either gir menu or null")
   (gir-canvas :type (or gir::object-instance null)
               :documentation "Either gir canvas or null")
   (dimensions  :documentation "Cons with width and height of resized window")
   (children    :documentation "List of widgets whose parent is the window")
   (all-widgets :std (make-hash-table)
                :documentation "All generations of widgets that eventually lead to the window")))

;;; ========================== window manipulation =============================
(defmethod redraw-canvas ((window lisp-window) &optional log)
  (etypecase (gir-window window)
    (null
     nil)
    (keyword
     (let ((sim-win (and gui-app:*lisp-app*
                         (gui-app:window-get gui-app:*lisp-app* (gir-window window)))))
       (unless sim-win
         (error "No simulated window registered for key ~S" (gir-window window)))
       ;; Use uiop:symbol-call to avoid a compile-time circular dependency
       (uiop:symbol-call :gui-drawing :simulate-draw-func sim-win log)))
    (t
     (let ((canvas (or (gir-canvas window)
                       (serapeum:~> window gir-window gtk4:widget-first-child gtk4:widget-first-child))))
       (when canvas
         (gtk4:widget-queue-draw canvas))))))

(defmethod window-resize (w h win)
  (let ((app-win (or (and gui-app:*lisp-app*
                          (gui-app:window-get gui-app:*lisp-app* win))
                     (and (typep win 'lisp-window) win))))
    (when app-win
      (setf (dimensions app-win) (cons w h)))))

;;; Implement the generic function from GUI-APP
(defmethod window-hkey ((window gir::object-instance))
  (cffi:pointer-address (gir::this-of window)))

(defmethod window-hkey ((window symbol))
  "This form is only used in simulated drawing, but not in gtk4"
  window)

(defmethod window-hkey ((window lisp-window))
  (window-hkey (gir-window window)))

;;; after handling menu action we need to steal focus if we do not want the menu to keep the annoying focus
(defmethod steal-focus ((lisp-window lisp-window))
  (when (gir-window lisp-window)
    (setf (gtk4:root-focus (gir-window lisp-window)) nil)
    (setf (gtk4:root-focus (gir-window lisp-window)) (gir-window lisp-window))))
