(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;;; Example cursors

;; (ql:quickload :clops-gui)
;; (load "~/Programming/Lisp/clops-gui/examples/cursors.lisp")
;; (cursors:main)

(defpackage #:cursors
  (:use #:cl)
  (:import-from :boxes
                :boxes-window
                :width
                :height)
  (:export #:main
           #:init
           #:experiment-init
           #:experimental-run
           #:draw-window
           #:process-gtk-event
           #:current-cursor-name
           #:next-cursor
           #:previous-cursor))

(in-package #:cursors)

;;; === cursor list & state ====================================================
(defparameter *cursor-names*
  #("none"
    "default"
    "context-menu"
    "help"
    "pointer"
    "progress"
    "wait"
    "cell"
    "crosshair"
    "text"
    "vertical-text"
    "alias"
    "copy"
    "move"
    "no-drop"
    "not-allowed"
    "grab"
    "grabbing"
    "all-scroll"
    "col-resize"
    "row-resize"
    "n-resize"
    "e-resize"
    "s-resize"
    "w-resize"
    "ne-resize"
    "nw-resize"
    "se-resize"
    "sw-resize"
    "ew-resize"
    "ns-resize"
    "nesw-resize"
    "nwse-resize"
    "zoom-in"
    "zoom-out"))

(defvar *cursor-index* (or (position "default" *cursor-names* :test #'string=) 0))
(defvar *last-gtk-cursor* nil)

(defun current-cursor-name ()
  (if (and *cursor-names* (plusp (length *cursor-names*)))
      (aref *cursor-names* (mod *cursor-index* (length *cursor-names*)))
      "default"))

(defun set-cursor-by-name (name)
  (let ((idx (position name *cursor-names* :test #'string=)))
    (when idx
      (setf *cursor-index* idx)
      (current-cursor-name))))

(defun next-cursor ()
  (let ((len (length *cursor-names*)))
    (setf *cursor-index* (mod (1+ *cursor-index*) len))
    (current-cursor-name)))

(defun previous-cursor ()
  (let ((len (length *cursor-names*)))
    (setf *cursor-index* (mod (1- *cursor-index*) len))
    (current-cursor-name)))

;;; === GDK4 cursor binding ====================================================
(cffi:define-foreign-library libgdk4
  (:unix (:or "libgdk-4.so.0" "libgdk-4.so"))
  (t (:default "libgdk-4")))

(defun %ensure-gdk4-loaded ()
  (unless (cffi:foreign-library-loaded-p 'libgdk4)
    (ignore-errors (cffi:load-foreign-library 'libgdk4))))

(cffi:defcfun ("gdk_cursor_new_from_name" %gdk-cursor-new-from-name) :pointer
  (name :string)
  (fallback :pointer))

(defun %make-cursor-from-name (name)
  (%ensure-gdk4-loaded)
  (let ((gir-pkg (find-package :gir))
        (gdk-pkg (find-package :gdk)))
    (cond
      ((and gir-pkg gdk-pkg
            (let* ((ns-sym (find-symbol "*NS*" gdk-pkg))
                   (ns (and ns-sym (boundp ns-sym) (symbol-value ns-sym)))
                   (nget-fn (find-symbol "NGET" gir-pkg))
                   (ctor-fn (find-symbol "CURSOR-NEW-FROM-NAME" gdk-pkg)))
              (cond
                ((and ctor-fn (fboundp ctor-fn))
                 (funcall ctor-fn name nil))
                ((and ns nget-fn (fboundp nget-fn))
                 (let ((cursor-type (ignore-errors (funcall nget-fn ns "Cursor"))))
                   (when cursor-type
                     (let ((new-fn (find-symbol "NEW-FROM-NAME" gir-pkg)))
                       (when (and new-fn (fboundp new-fn))
                         (ignore-errors (funcall new-fn cursor-type name nil)))))))))))
      (t
       (handler-case
           (%gdk-cursor-new-from-name name (cffi:null-pointer))
         (error ()
           (cffi:null-pointer)))))))

(defun %target-widget (lisp-window)
  (or (gui-window:gir-canvas lisp-window)
      (let ((win (gui-window:gir-window lisp-window)))
        (and win (not (keywordp win)) win))))

(defun apply-cursor-to-window (lisp-window)
  "Create a GdkCursor via gdk_cursor_new_from_name and apply it when a real
GTK4/GIR widget is attached. Safe in headless simulation."
  (let* ((name (current-cursor-name))
         (widget (%target-widget lisp-window)))
    (when (and widget
               (not (keywordp widget))
               (find-package :gtk4))
      (let ((cursor (%make-cursor-from-name name)))
        (setf *last-gtk-cursor* cursor)
        (let ((set-name-fn (find-symbol "WIDGET-SET-CURSOR-FROM-NAME" :gtk4))
              (set-cursor-fn (find-symbol "WIDGET-SET-CURSOR" :gtk4)))
          (cond
            ((and set-cursor-fn (fboundp set-cursor-fn)
                  (typep cursor 'gir::object-instance))
             (funcall set-cursor-fn widget cursor))
            ((and set-cursor-fn (fboundp set-cursor-fn)
                  (cffi:pointerp cursor)
                  (not (cffi:null-pointer-p cursor))
                  (find-package :gobj)
                  (find-package :gdk))
             (let ((ptr-obj-fn (find-symbol "POINTER-OBJECT" :gobj))
                   (cursor-cls (find-symbol "CURSOR" :gdk)))
               (when (and ptr-obj-fn cursor-cls (fboundp ptr-obj-fn))
                 (funcall set-cursor-fn
                          widget
                          (funcall ptr-obj-fn cursor cursor-cls)))))
            ((and set-name-fn (fboundp set-name-fn))
             (funcall set-name-fn widget name))))))))

;;; === buttons & drawing ======================================================
(defparameter *btn-prev* '(:x 110 :y 195 :w 120 :h 42 :label "Previous"))
(defparameter *btn-next* '(:x 250 :y 195 :w 120 :h 42 :label "Next"))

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
    (draw-centered-label label (+ x (/ w 2.0)) (+ y 27.0) 18 "black")))

(defmethod draw-window ((window boxes-window))
  (let* ((w (or (width window)
                (car (gui-window:dimensions window))
                gui-window-gtk:*initial-window-width*))
         (h (or (height window)
                (cdr (gui-window:dimensions window))
                gui-window-gtk:*initial-window-height*))
         (name (current-cursor-name)))
    (cairo:set-source-rgb 0.94 0.94 0.94)
    (cairo:paint)

    (draw-centered-label (format nil "Cursor: ~A (~D/~D)"
                                 name
                                 (1+ *cursor-index*)
                                 (length *cursor-names*))
                         (/ w 2.0)
                         (* h 0.42)
                         28
                         "black")

    (draw-button *btn-prev*)
    (draw-button *btn-next*)

    (draw-centered-label "[p / Left]: Previous  |  [n / Right]: Next  |  [r]: default"
                         (/ w 2.0)
                         (* h 0.85)
                         12
                         "#444444")))

;;; === events =================================================================
(defun handle-cursor-key (lisp-window key-name)
  (cond ((member key-name '("p" "Left" "KP_Left") :test #'string=)
         (previous-cursor)
         (apply-cursor-to-window lisp-window))
        ((member key-name '("n" "Right" "KP_Right") :test #'string=)
         (next-cursor)
         (apply-cursor-to-window lisp-window))
        ((string= key-name "r")
         (set-cursor-by-name "default")
         (apply-cursor-to-window lisp-window))
        ((string= key-name "Escape")
         (gui-window-gtk:close-all-windows-and-quit))
        (t nil)))

(defmethod process-gtk-event ((lisp-window boxes-window) event args)
  (case event
    (:timeout nil)
    ((:motion :motion-enter)
     (destructuring-bind (x y) args
       (gui-app:mouse-motion-enter lisp-window x y)))
    (:motion-leave
     (gui-app:mouse-motion-leave))
    (:focus-enter nil)
    (:focus-leave nil)
    (:pressed
     (destructuring-bind (button x y) args
       (gui-app:mouse-button-pressed button)
       (when (= button 1)
         (cond ((point-in-rect-p x y *btn-prev*)
                (previous-cursor)
                (apply-cursor-to-window lisp-window))
               ((point-in-rect-p x y *btn-next*)
                (next-cursor)
                (apply-cursor-to-window lisp-window))))))
    (:released
     (destructuring-bind (button _x _y) args
       (declare (ignore _x _y))
       (gui-app:mouse-button-released button)))
    (:resize
     (destructuring-bind (new-width new-height) args
       (gui-window:window-resize new-width new-height lisp-window)
       (setf (width lisp-window) new-width
             (height lisp-window) new-height)))
    (:key-pressed
     (destructuring-bind (_entered key-name _key-code _mods) args
       (declare (ignore _entered _key-code _mods))
       (handle-cursor-key lisp-window key-name)))
    (:menu-simple
     (destructuring-bind (menu-item) args
       (cond ((string= menu-item "previous")
              (previous-cursor)
              (apply-cursor-to-window lisp-window))
             ((string= menu-item "next")
              (next-cursor)
              (apply-cursor-to-window lisp-window))
             ((string= menu-item "reset")
              (set-cursor-by-name "default")
              (apply-cursor-to-window lisp-window))
             ((string= menu-item "quit")
              (gui-window-gtk:close-all-windows-and-quit)))))
    (otherwise nil))

  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === main & simulation ======================================================
(defun menu-bar (app lisp-window)
  (let ((menu (gio:make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "Cursors"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Previous" "previous")
        (gui-menu:prepare-item-simple lisp-window app menu "Next" "next")
        (gui-menu:prepare-item-simple lisp-window app menu "Reset (default)" "reset")
        (gui-menu:prepare-item-simple lisp-window app menu "Quit" "quit")))))
    menu))

(defun init ()
  (setf *cursor-index* (or (position "default" *cursor-names* :test #'string=) 0)
        *last-gtk-cursor* nil
        gui-app:*client*
        (make-instance 'gui-app:client
                       :process-event 'cursors::process-gtk-event
                       :draw          'cursors::draw-window
                       :menu-bar      'cursors::menu-bar)
        gui-window-gtk:*initial-window-width*  480
        gui-window-gtk:*initial-window-height* 320
        gui-window-gtk:*initial-title*         "Cursors"))

(defun main ()
  (init)
  (gui-window-gtk:window-main
   (make-instance 'boxes-window
                  :width  gui-window-gtk:*initial-window-width*
                  :height gui-window-gtk:*initial-window-height*)))

(defun experiment-init ()
  (init)
  (let ((experimental-window
          (make-instance 'boxes-window
                         :width  gui-window-gtk:*initial-window-width*
                         :height gui-window-gtk:*initial-window-height*)))
    (setf gui-app:*lisp-app* (gui-app:make-lisp-app nil))
    (gui-window-gtk:window-creation-from-simulation :testing experimental-window)
    experimental-window))

(defun experimental-run ()
  (let ((window (experiment-init)))
    (set-cursor-by-name "none")
    (process-gtk-event window :key-pressed '("" "p" 33 nil))
    (let ((wrapped-prev (current-cursor-name)))
      (process-gtk-event window :key-pressed '("" "Right" 114 nil))
      (let ((wrapped-next (current-cursor-name)))
        (process-gtk-event window :key-pressed '("r" "r" 27 nil))
        (process-gtk-event window :pressed '(1 300 215))
        (values wrapped-prev wrapped-next (current-cursor-name))))))
