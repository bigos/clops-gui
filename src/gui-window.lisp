(defpackage #:gui-window
  (:use #:cl)
  (:import-from :serapeum #:~>)
  (:import-from :defclass-std #:defclass/std)
  (:import-from :gui-app #:window-hkey)
  (:export
   #:active-damage-rects
   #:add-child
   #:all-widgets
   #:children
   #:clear-damage
   #:damage-rects
   #:dimensions
   #:flush-damage
   #:gir-window
   #:gir-menu-bar
   #:gir-canvas
   #:has-pending-damage-p
   #:lisp-window
   #:note-damage
   #:note-full-damage
   #:pending-damage
   #:redraw-canvas
   #:steal-focus
   #:window-resize))

(in-package #:gui-window)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defclass/std lisp-window ()
  ((gir-window          :type (or gir::object-instance keyword null)
                        :documentation "Either gir window, keyword used in test drawing, or nil")
   (gir-menu-bar        :type (or gir::object-instance null)
                        :documentation "Either gir menu or null")
   (gir-canvas          :type (or gir::object-instance null)
                        :documentation "Either gir canvas or null")
   (dimensions          :documentation "Cons with width and height of resized window")
   (children            :documentation "List of widgets whose parent is the window")
   (all-widgets         :std (make-hash-table)
                        :documentation "All generations of widgets that eventually lead to the window")
   (damage-rects        :std '()
                        :documentation "Queued normalized damage rects awaiting flush")
   (active-damage-rects :std '()
                        :documentation "Normalized damage rects active during the current draw pass")))

(defun %gtk4-fn (name)
  (let* ((pkg (or (find-package :gtk4)
                  (error "GTK4 package is not loaded yet")))
         (sym (or (find-symbol (string name) pkg)
                  (error "GTK4:~A is not defined yet" name))))
    (fdefinition sym)))

(defun %gtk4-setf-fn (name)
  (let* ((pkg (or (find-package :gtk4)
                  (error "GTK4 package is not loaded yet")))
         (sym (or (find-symbol (string name) pkg)
                  (error "GTK4:~A is not defined yet" name))))
    (fdefinition `(setf ,sym))))

(defun %gtk4-widget-first-child (widget)
  (when widget
    (funcall (%gtk4-fn "WIDGET-FIRST-CHILD") widget)))

(defun %gtk4-widget-queue-draw (widget)
  (funcall (%gtk4-fn "WIDGET-QUEUE-DRAW") widget))

(defun %gtk4-root-focus (root)
  (funcall (%gtk4-fn "ROOT-FOCUS") root))

(defun (setf %gtk4-root-focus) (value root)
  (funcall (%gtk4-setf-fn "ROOT-FOCUS") value root))

(defun %gtk4-widget-focusable-p (widget)
  (funcall (%gtk4-fn "WIDGET-FOCUSABLE-P") widget))

(defun (setf %gtk4-widget-focusable-p) (value widget)
  (funcall (%gtk4-setf-fn "WIDGET-FOCUSABLE-P") value widget))

(defun %gtk4-widget-grab-focus (widget)
  (funcall (%gtk4-fn "WIDGET-GRAB-FOCUS") widget))

;;; ========================== window manipulation =============================
(defun %normalize-damage-rect (rect)
  "Normalize RECT (a plist (:x ... :y ... :w ... :h ...) or list (x y w h))
into a plist (:x X :y Y :w W :h H) with numeric values, or return NIL if invalid."
  (cond
    ((and (listp rect) (keywordp (car rect)) (getf rect :x))
     (let ((x (getf rect :x))
           (y (getf rect :y))
           (w (getf rect :w))
           (h (getf rect :h)))
       (when (and (realp x) (realp y) (realp w) (realp h)
                  (> w 0) (> h 0))
         (list :x x :y y :w w :h h))))
    ((and (listp rect) (= (length rect) 4))
     (destructuring-bind (x y w h) rect
       (when (and (realp x) (realp y) (realp w) (realp h)
                  (> w 0) (> h 0))
         (list :x x :y y :w w :h h))))
    (t nil)))

(defun %normalize-damage-rects (damage-rects)
  (when damage-rects
    (loop for r in damage-rects
          for norm = (%normalize-damage-rect r)
          when norm collect norm)))

(defun note-damage (window damage)
  "Queue one damage rect or a list of damage rects on WINDOW."
  (check-type window lisp-window)
  (let* ((items (if (and (listp damage)
                         (or (keywordp (car damage))
                             (and (= (length damage) 4)
                                  (every #'realp damage))))
                    (list damage)
                    damage))
         (new-rects (%normalize-damage-rects items)))
    (when new-rects
      (setf (damage-rects window)
            (append (damage-rects window) new-rects)))
    (damage-rects window)))

(defun note-full-damage (window width height)
  "Queue a full-canvas damage rect (0, 0, WIDTH, HEIGHT) on WINDOW."
  (check-type window lisp-window)
  (note-damage window (list :x 0 :y 0 :w width :h height)))

(defun has-pending-damage-p (window)
  "Return T if WINDOW has queued damage rects waiting to be flushed."
  (check-type window lisp-window)
  (not (null (damage-rects window))))

(defun pending-damage (window)
  "Return a fresh list of queued damage rects for WINDOW."
  (check-type window lisp-window)
  (copy-list (damage-rects window)))

(defun clear-damage (window)
  "Clear queued damage rects for WINDOW."
  (check-type window lisp-window)
  (setf (damage-rects window) '())
  nil)

(defun flush-damage (window &optional log)
  "Consume queued damage rects on WINDOW, expose them as ACTIVE-DAMAGE-RECTS
during REDRAW-CANVAS, and restore previous active rects afterward."
  (check-type window lisp-window)
  (let ((rects (damage-rects window))
        (prev-active (active-damage-rects window)))
    (setf (damage-rects window) '())
    (unwind-protect
         (progn
           (when rects
             (setf (active-damage-rects window) rects))
           (if rects
               (redraw-canvas window log :damage-rects rects)
               (redraw-canvas window log)))
      (setf (active-damage-rects window) prev-active))))

(defmethod redraw-canvas ((window lisp-window) &optional log &key damage-rects)
  (let ((rects (%normalize-damage-rects damage-rects)))
    (etypecase (gir-window window)
      (null
       nil)
      (keyword
       (let ((sim-win (and gui-app:*lisp-app*
                           (gui-app:window-get gui-app:*lisp-app* (gir-window window)))))
         (unless sim-win
           (error "No simulated window registered for key ~S" (gir-window window)))
         ;; Use uiop:symbol-call to avoid a compile-time circular dependency.
         ;; Pass rects when present while keeping 2-arg compatibility.
         (if rects
             (uiop:symbol-call :gui-drawing :simulate-draw-func sim-win log :damage-rects rects)
             (uiop:symbol-call :gui-drawing :simulate-draw-func sim-win log))))
      (t
       (let ((canvas (or (gir-canvas window)
                         (serapeum:~>> (gir-window window)
                                        %gtk4-widget-first-child
                                        %gtk4-widget-first-child)))
             (prev-active (active-damage-rects window)))
         (when canvas
           (unwind-protect
                (progn
                  (when rects
                    (setf (active-damage-rects window) rects))
                  (%gtk4-widget-queue-draw canvas))
             (setf (active-damage-rects window) prev-active))))))))

(defmethod window-resize (w h win)
  (let ((app-win (and gui-app:*lisp-app*
                      (gui-app:window-get gui-app:*lisp-app* win))))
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
  (let* ((win (gir-window lisp-window))
         (canvas (and win
                      (or (gir-canvas lisp-window)
                          (serapeum:~>> win
                                         %gtk4-widget-first-child
                                         %gtk4-widget-first-child)))))
    (when win
      (setf (%gtk4-root-focus win) nil)
      (if canvas
          (progn
            (unless (%gtk4-widget-focusable-p canvas)
              (setf (%gtk4-widget-focusable-p canvas) t))
            (%gtk4-widget-grab-focus canvas))
          (setf (%gtk4-root-focus win) win)))))
