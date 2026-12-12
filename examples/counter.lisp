(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;;; Example counter

;; (load "~/Programming/Lisp/clops-gui/examples/counter.lisp")

(defpackage #:counter
  (:use #:cl)
  (:import-from :boxes
                :width
                :height
                :boxes-window)
  (:export #:counter-state
           #:counter-value
           #:make-counter-state
           #:increment-counter
           #:decrement-counter
           #:reset-counter
           #:init
           #:main
           #:draw-window
           #:process-gtk-event
           #:experiment-init
           #:experimental-run))

(in-package #:counter)

;;; === state ==================================================================
(defclass counter-state ()
  ((value :initarg :value
          :initform 0
          :accessor counter-value)))

(defun make-counter-state (&optional (initial-value 0))
  (make-instance 'counter-state :value initial-value))

(defvar *counter* nil)

(defmethod increment-counter ((state counter-state) &optional (step 1))
  (incf (counter-value state) step))

(defmethod decrement-counter ((state counter-state) &optional (step 1))
  (decf (counter-value state) step))

(defmethod reset-counter ((state counter-state) &optional (value 0))
  (setf (counter-value state) value))

;;; === draw window ============================================================
(defparameter *btn-minus* '(:x 140 :y 195 :w 80 :h 42 :label "-"))
(defparameter *btn-plus*  '(:x 260 :y 195 :w 80 :h 42 :label "+"))

(defun point-in-rect-p (px py rect)
  (let ((x (getf rect :x))
        (y (getf rect :y))
        (w (getf rect :w))
        (h (getf rect :h)))
    (and (<= x px (+ x w))
         (<= y py (+ y h)))))

(defun draw-centered-label (str x y font-size &optional (color "black"))
  (gui-color:set-rgba color)
  (cairo:select-font-face "Ubuntu Mono" :normal :normal)
  (cairo:set-font-size font-size)
  (multiple-value-bind (xb yb text-width text-height)
      (cairo:text-extents str)
    (declare (ignore xb yb text-height))
    (cairo:move-to (- x (/ text-width 2.0)) y)
    (cairo:show-text str)))

(defun draw-button (rect)
  (let ((x (getf rect :x))
        (y (getf rect :y))
        (w (getf rect :w))
        (h (getf rect :h))
        (label (getf rect :label)))
    (gui-color:set-rgba "#e0e0e0")
    (cairo:rectangle x y w h)
    (cairo:fill-path)
    (gui-color:set-rgba "#666666")
    (cairo:set-line-width 1.5)
    (cairo:rectangle x y w h)
    (cairo:stroke)
    (draw-centered-label label (+ x (/ w 2.0)) (+ y 28.0) 22 "black")))

(defvar *sim-boxes-window* nil)

(defun %render-counter-scene (w h)
  (let ((val (if *counter* (counter-value *counter*) 0)))
    (cairo:set-source-rgb 0.94 0.94 0.94)
    (cairo:paint)

    (draw-centered-label (format nil "~D" val)
                         (/ w 2.0)
                         (* h 0.42)
                         64
                         "black")

    (draw-button *btn-minus*)
    (draw-button *btn-plus*)

    (draw-centered-label "[Up/Right]: +1  |  [Down/Left]: -1  |  [r]: Reset"
                         (/ w 2.0)
                         (* h 0.85)
                         12
                         "#444444")))

(defmethod draw-window ((window boxes-window))
  (let* ((dims (gui-window:dimensions window))
         (w (or (width window)
                (car dims)
                gui-window-gtk:*initial-window-width*))
         (h (or (height window)
                (cdr dims)
                gui-window-gtk:*initial-window-height*)))
    (%render-counter-scene w h)))

(defmethod draw-window ((window gui-window:lisp-window))
  (let* ((dims (gui-window:dimensions window))
         (w (or (car dims)
                (and *sim-boxes-window* (width *sim-boxes-window*))
                gui-window-gtk:*initial-window-width*))
         (h (or (cdr dims)
                (and *sim-boxes-window* (height *sim-boxes-window*))
                gui-window-gtk:*initial-window-height*)))
    (%render-counter-scene w h)))

;;; === events =================================================================
(defun handle-counter-key (state key-name)
  (when state
    (cond ((member key-name '("+" "KP_Add" "Up" "Right" "=") :test #'string=)
           (increment-counter state))
          ((member key-name '("-" "KP_Subtract" "Down" "Left") :test #'string=)
           (decrement-counter state))
          ((string= key-name "r")
           (reset-counter state))
          (t
           nil))))

(defmethod process-gtk-event ((lisp-window gui-window:lisp-window) event args)
  (case event
    (:timeout
     nil)
    ((:motion :motion-enter)
     (destructuring-bind (x y) args
       (gui-app:mouse-motion-enter lisp-window x y)))
    (:motion-leave
     (gui-app:mouse-motion-leave))
    (:focus-enter
     nil)
    (:focus-leave
     nil)
    (:pressed
     (destructuring-bind (button x y) args
       (gui-app:mouse-button-pressed button)
       (when (and *counter* (= button 1))
         (cond ((point-in-rect-p x y *btn-plus*)
                (increment-counter *counter*))
               ((point-in-rect-p x y *btn-minus*)
                (decrement-counter *counter*))))))
    (:released
     (destructuring-bind (button _x _y) args
       (declare (ignore _x _y))
       (gui-app:mouse-button-released button)))
    (:scroll
     (destructuring-bind (_dx dy) args
       (declare (ignore _dx))
       (when *counter*
         (cond ((> dy 0) (increment-counter *counter*))
               ((< dy 0) (decrement-counter *counter*))))))
    (:resize
     (destructuring-bind (new-width new-height) args
       (gui-window:window-resize new-width new-height lisp-window)
       (when *sim-boxes-window*
         (setf (width *sim-boxes-window*) new-width
               (height *sim-boxes-window*) new-height))))
    (:key-pressed
     (destructuring-bind (_entered key-name _key-code _mods) args
       (declare (ignore _entered _key-code _mods))
       (handle-counter-key *counter* key-name)))
    (:menu-simple
     (destructuring-bind (menu-item) args
       (cond ((string= menu-item "reset")
              (when *counter* (reset-counter *counter*)))
             ((string= menu-item "quit")
              (gui-window-gtk:close-all-windows-and-quit)))))
    (otherwise
     nil))

  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

(defmethod process-gtk-event ((lisp-window boxes-window) event args)
  (case event
    (:timeout
     nil)
    ((:motion :motion-enter)
     ;; args: (x y)
     (destructuring-bind (x y) args
       (gui-app:mouse-motion-enter lisp-window x y)))
    (:motion-leave
     (gui-app:mouse-motion-leave))
    (:focus-enter
     nil)
    (:focus-leave
     ;; GUI-WINDOW-GTK:WINDOW-FOCUS-LEFT already cleared *LISP-APP*'s focus
     ;; and mouse buttons before dispatching this event; the client only
     ;; consumes the notification and does not clear again.
     nil)
    (:pressed
     ;; args: (button x y)
     (destructuring-bind (button x y) args
       (gui-app:mouse-button-pressed button)
       (when (and *counter* (= button 1))
         (cond ((point-in-rect-p x y *btn-plus*)
                (increment-counter *counter*))
               ((point-in-rect-p x y *btn-minus*)
                (decrement-counter *counter*))))))
    (:released
     ;; args: (button x y)
     (destructuring-bind (button _x _y) args
       (declare (ignore _x _y))
       (gui-app:mouse-button-released button)))
    (:scroll
     ;; args: (dx dy)
     (destructuring-bind (_dx dy) args
       (declare (ignore _dx))
       (when *counter*
         (cond ((> dy 0) (increment-counter *counter*))
               ((< dy 0) (decrement-counter *counter*))))))
    (:resize
     ;; args: (new-width new-height)
     (destructuring-bind (new-width new-height) args
       (gui-window:window-resize new-width new-height lisp-window)
       (setf (width lisp-window) new-width
             (height lisp-window) new-height)))
    (:key-pressed
     ;; args: (entered key-name key-code mods)
     (destructuring-bind (_entered key-name _key-code _mods) args
       (declare (ignore _entered _key-code _mods))
       (handle-counter-key *counter* key-name)))
    (:menu-simple
     ;; args: (menu-item)
     (destructuring-bind (menu-item) args
       (cond ((string= menu-item "reset")
              (when *counter* (reset-counter *counter*)))
             ((string= menu-item "quit")
              (gui-window-gtk:close-all-windows-and-quit)))))
    (otherwise
     nil))

  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === main & simulation ======================================================
(defun %gio-make-menu ()
  (let* ((req (symbol-function (find-symbol "REQUIRE-NAMESPACE" :gir)))
         (gio (funcall req "Gio" "2.0")))
    (funcall (gir:nget gio "Menu" "new"))))

(defun menu-bar (app lisp-window)
  (let ((menu (%gio-make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "Counter"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Reset" "reset")
        (gui-menu:prepare-item-simple lisp-window app menu "Quit" "quit")))))
    menu))

(defun init (&optional (initial-value 0))
  (setf gui-app:*client*
        (make-instance 'gui-app:client
                       :process-event 'counter::process-gtk-event
                       :draw          'counter::draw-window
                       :menu-bar      'counter::menu-bar)
        gui-window-gtk:*initial-window-width*  480
        gui-window-gtk:*initial-window-height* 320
        gui-window-gtk:*initial-title*         "Counter"
        *counter*                              (make-counter-state initial-value)))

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
    (process-gtk-event window :resize '(400 300))
    (process-gtk-event window :key-pressed '("" "Up" 111 nil))
    (process-gtk-event window :key-pressed '("" "Up" 111 nil))
    (process-gtk-event window :key-pressed '("" "Down" 116 nil))
    (process-gtk-event window :key-pressed '("r" "r" 27 nil))
    (counter-value *counter*)))
