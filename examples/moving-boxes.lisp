(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;;; Example moving-boxes

;; (ql:quickload :clops-gui)
;; (load "~/Programming/Lisp/clops-gui/examples/moving-boxes.lisp")
;; (moving-boxes:main)

(defpackage #:moving-boxes
  (:use #:cl)
  (:import-from :boxes
                :boxes-window
                :width
                :height)
  (:export #:main
           #:experimental-run
           #:experiment-init
           #:init))

(in-package #:moving-boxes)

;;; === state ==================================================================
(defstruct box-state
  (x 100 :type real)
  (y 100 :type real)
  (w 100 :type real)
  (h 100 :type real)
  (mouse-position nil))

(defvar *model* nil "The box state holding coordinates, size, and mouse position.")
(defvar *dragging-p* nil "True when the user is actively dragging the box.")
(defvar *drag-offset-x* 0 "X offset between mouse and box top-left corner.")
(defvar *drag-offset-y* 0 "Y offset between mouse and box top-left corner.")

(defun %gio-make-menu ()
  (let* ((req (symbol-function (find-symbol "REQUIRE-NAMESPACE" :gir)))
         (gio (funcall req "Gio" "2.0")))
    (funcall (gir:nget gio "Menu" "new"))))

(defun init ()
  (setf *model* (make-box-state)
        *dragging-p* nil
        *drag-offset-x* 0
        *drag-offset-y* 0
        gui-app:*client*
        (make-instance 'gui-app:client
                       :process-event 'moving-boxes::process-gtk-event
                       :draw          'moving-boxes::draw-window
                       :menu-bar      'moving-boxes::menu-bar)
        gui-window-gtk:*initial-window-width*  600
        gui-window-gtk:*initial-window-height* 400
        gui-window-gtk:*initial-title*         "Moving Boxes")
  *model*)

(defun point-in-box-p (x y)
  "Returns T if the mouse coordinates X, Y are inside the current box."
  (when *model*
    (let ((bx (box-state-x *model*))
          (by (box-state-y *model*))
          (bw (box-state-w *model*))
          (bh (box-state-h *model*)))
      (and (>= x bx)
           (<= x (+ bx bw))
           (>= y by)
           (<= y (+ by bh))))))

;;; === draw window ============================================================
(defun %render-moving-boxes-scene ()
  (cairo:set-source-rgb 0.2 0.2 0.2)
  (cairo:paint)

  (when *model*
    (let* ((x (box-state-x *model*))
           (y (box-state-y *model*))
           (w (box-state-w *model*))
           (h (box-state-h *model*)))

      (gui-color:set-rgba "red")
      (cairo:rectangle x y w h)
      (cairo:fill-path)

      (gui-color:set-rgba "white")
      (cairo:set-line-width 2)
      (cairo:rectangle x y w h)
      (cairo:stroke)

      (gui-color:set-rgba "white")
      (cairo:select-font-face "Ubuntu Mono" :normal :bold)
      (cairo:set-font-size 20)
      (cairo:move-to (+ x 10) (+ y 30))
      (cairo:show-text "Drag me!"))))

(defmethod draw-window ((window boxes-window))
  (declare (ignore window))
  (%render-moving-boxes-scene))

(defmethod draw-window ((window gui-window:lisp-window))
  (declare (ignore window))
  (%render-moving-boxes-scene))

;;; === events =================================================================
(defvar *sim-boxes-window* nil)

(defmethod process-gtk-event ((lisp-window gui-window:lisp-window) event args)
  (case event
    (:timeout
     nil)

    ((:motion :motion-enter)
     (destructuring-bind (x y) args
       (when *model*
         (setf (box-state-mouse-position *model*) (cons x y))
         (when *dragging-p*
           (setf (box-state-x *model*) (- x *drag-offset-x*)
                 (box-state-y *model*) (- y *drag-offset-y*))))))

    (:motion-leave
     (when *model*
       (setf (box-state-mouse-position *model*) nil)))

    (:pressed
     (destructuring-bind (button x y) args
       (gui-app:mouse-button-pressed button)
       (when (and (= button 1) (point-in-box-p x y))
         (setf *dragging-p* t
               *drag-offset-x* (- x (box-state-x *model*))
               *drag-offset-y* (- y (box-state-y *model*))))))

    (:released
     (destructuring-bind (button _x _y) args
       (declare (ignore _x _y))
       (gui-app:mouse-button-released button)
       (when (= button 1)
         (setf *dragging-p* nil))))

    (:scroll
     (destructuring-bind (dx dy) args
       (declare (ignore dx))
       (when *model*
         (let ((delta (round (* dy 10))))
           (setf (box-state-w *model*) (max 20 (+ (box-state-w *model*) delta))
                 (box-state-h *model*) (max 20 (+ (box-state-h *model*) delta)))))))

    (:menu-simple
     (destructuring-bind (menu-item) args
       (cond ((string= menu-item "reset")
              (when *model*
                (setf (box-state-x *model*) 100
                      (box-state-y *model*) 100
                      (box-state-w *model*) 100
                      (box-state-h *model*) 100)))
             ((string= menu-item "quit")
              (gui-window-gtk:close-all-windows-and-quit)))))

    (:resize
     (destructuring-bind (new-width new-height) args
       (gui-window:window-resize new-width new-height lisp-window)
       (when *sim-boxes-window*
         (setf (width *sim-boxes-window*) new-width
               (height *sim-boxes-window*) new-height))))

    (:key-pressed
     (destructuring-bind (_entered key-name _key-code _mods) args
       (declare (ignore _entered _key-code _mods))
       (cond
         ((string= key-name "Escape")
          (gui-window-gtk:close-all-windows-and-quit))
         ((string= key-name "r")
          (when *model*
            (setf (box-state-x *model*) 100
                  (box-state-y *model*) 100
                  (box-state-w *model*) 100
                  (box-state-h *model*) 100))))))

    (otherwise
     nil))

  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === menu bar ===============================================================
(defun menu-bar (app lisp-window)
  (let ((menu (%gio-make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "Box"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Reset" "reset")
        (gui-menu:prepare-item-simple lisp-window app menu "Quit" "quit")))))
    menu))

;;; === main & simulation ======================================================
(defun main ()
  (init)
  (gui-window-gtk:window-main
   (make-instance 'boxes-window
                  :width  gui-window-gtk:*initial-window-width*
                  :height gui-window-gtk:*initial-window-height*)))
(defun experiment-init ()
  (init)
  (let* ((w gui-window-gtk:*initial-window-width*)
         (h gui-window-gtk:*initial-window-height*)
         (experimental-window
           (make-instance 'gui-window:lisp-window
                          :dimensions (cons w h))))
    (setf *sim-boxes-window* (make-instance 'boxes-window :width w :height h)
          gui-app:*lisp-app* (gui-app:make-lisp-app nil))
    (gui-window-gtk:window-creation-from-simulation :testing experimental-window)
    experimental-window))

(defun experimental-run ()
  (let ((window (experiment-init)))
    (setf (box-state-x *model*) 100
          (box-state-y *model*) 100
          (box-state-w *model*) 100
          (box-state-h *model*) 100)
    (process-gtk-event window :resize '(800 600))
    (process-gtk-event window :pressed '(1 150 150))
    (process-gtk-event window :motion '(200 200))
    (process-gtk-event window :released '(1 200 200))
    (process-gtk-event window :scroll '(0 1))
    (values (box-state-x *model*)
            (box-state-y *model*)
            (box-state-w *model*)
            (box-state-h *model*))))
