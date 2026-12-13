(defpackage #:gui-window
  (:use #:cl)
  (:import-from :defclass-std #:defclass/std)
  (:import-from :gui-app #:window-hkey)
  (:export
   #:active-damage-rects
   #:clear-damage
   #:damage-rects
   #:dimensions
   #:flush-damage
   #:gir-window
   #:gir-menu-bar
   #:gir-canvas
   #:has-pending-damage-p
   #:lisp-window
   #:lisp-window-p
   #:note-damage
   #:note-full-damage
   #:pending-damage
   #:redraw-canvas
   #:redraw-canvas-real
   #:steal-focus
   #:window-resize))

(in-package #:gui-window)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defclass/std lisp-window ()
  ((gir-window
    ;; No :type here. The value is either a GIR window object (real GTK),
    ;; a keyword used by the simulated drawing path, or NIL. Declaring the
    ;; type as (OR GIR::OBJECT-INSTANCE KEYWORD NULL) would force CL-GIR to
    ;; be present at class-definition time and would stop clops-gui/core
    ;; from loading headlessly.
    :documentation "A GIR window, a keyword used in test drawing, or NIL.")
   (gir-menu-bar
    :documentation "A GIR menu bar object, or NIL.")
   (gir-canvas
    :documentation "A GIR canvas object, or NIL.")
   (dimensions
    :documentation "Cons with width and height of resized window")
   (damage-rects :std '()
                 :documentation "Queued normalized damage rects awaiting flush")
   (active-damage-rects :std '()
                        :documentation "Normalized damage rects active during the current draw pass")))

(defun lisp-window-p (thing)
  "Return T if THING is a LISP-WINDOW instance."
  (typep thing 'lisp-window))

(defgeneric steal-focus (lisp-window)
  (:documentation "Move input focus to LISP-WINDOW when supported by the backend."))

;;; ========================== window manipulation =============================
(defun %call-gui-drawing (fn-name &rest args)
  (apply #'uiop:symbol-call :gui-drawing fn-name args))

(defun note-damage (window damage)
  "Queue one damage rect or a list of damage rects on WINDOW."
  (check-type window lisp-window)
  (let* ((single (%call-gui-drawing :normalize-damage-rect damage))
         (new-rects (if single
                        (list single)
                        (%call-gui-drawing :normalize-damage-rects damage))))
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

;;; The real-GTK branch of REDRAW-CANVAS delegates to
;;; GUI-WINDOW-GTK:REDRAW-CANVAS-REAL via UIOP:SYMBOL-CALL. The GTK-specific
;;; work (looking up the canvas, calling GTK4:WIDGET-QUEUE-DRAW) lives there,
;;; so this file has no GTK4 references and clops-gui/core loads headlessly.
(defmethod redraw-canvas ((window lisp-window) &optional log &key damage-rects)
  (let ((rects (%call-gui-drawing :normalize-damage-rects damage-rects)))
    (etypecase (gir-window window)
      (null
       nil)
      (keyword
       (let ((sim-win (and gui-app:*lisp-app*
                           (gui-app:window-get gui-app:*lisp-app* (gir-window window)))))
         (unless sim-win
           (error "No simulated window registered for key ~S" (gir-window window)))
         (if rects
             (uiop:symbol-call :gui-drawing :simulate-draw-func sim-win log :damage-rects rects)
             (uiop:symbol-call :gui-drawing :simulate-draw-func sim-win log))))
      (t
       (uiop:symbol-call :gui-window-gtk :redraw-canvas-real window rects)))))

(defmethod window-resize (w h win)
  (let ((app-win (and gui-app:*lisp-app*
                      (gui-app:window-get gui-app:*lisp-app* win))))
    (when app-win
      (setf (dimensions app-win) (cons w h)))))

;;; Implement the abstract generic from GUI-APP for the non-GIR cases.
;;; The method for GIR::OBJECT-INSTANCE lives in GUI-WINDOW-GTK.
(defmethod window-hkey ((window symbol))
  "This form is only used in simulated drawing, but not in gtk4"
  window)

(defmethod window-hkey ((window lisp-window))
  (window-hkey (gir-window window)))
