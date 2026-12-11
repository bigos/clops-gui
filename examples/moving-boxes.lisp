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
(defvar *model* nil "The boxes model holding the box coordinates and size.")
(defvar *dragging-p* nil "True when the user is actively dragging the box.")
(defvar *drag-offset-x* 0 "X offset between mouse and box top-left corner.")
(defvar *drag-offset-y* 0 "Y offset between mouse and box top-left corner.")

(defun init ()
  ;; Create a fresh boxes model
  (setf *model* (boxes:make-model)
        *dragging-p* nil
        *drag-offset-x* 0
        *drag-offset-y* 0
        ;; Set up the GUI client
        gui-app:*client*
        (make-instance 'gui-app:client
                       :process-event 'moving-boxes::process-gtk-event
                       :draw          'moving-boxes::draw-window
                       :menu-bar      'moving-boxes::menu-bar)
        ;; Window defaults
        gui-window-gtk:*initial-window-width*  600
        gui-window-gtk:*initial-window-height* 400
        gui-window-gtk:*initial-title*         "Moving Boxes")
  *model*)

(defun point-in-box-p (x y)
  "Returns T if the mouse coordinates X, Y are inside the current box."
  (when *model*
    (let ((bx (boxes:bbx *model*))
          (by (boxes:bby *model*))
          (bw (boxes:grw *model*))
          (bh (boxes:grh *model*)))
      (and (>= x bx)
           (<= x (+ bx bw))
           (>= y by)
           (<= y (+ by bh))))))

;;; === draw window ============================================================
(defmethod draw-window ((window boxes-window))
  (declare (ignore window))
  (cairo:set-source-rgb 0.2 0.2 0.2) ; Dark background
  (cairo:paint)

  ;; Draw the main box
  (when *model*
    (let* ((x (boxes:bbx *model*))
           (y (boxes:bby *model*))
           (w (boxes:grw *model*))
           (h (boxes:grh *model*)))

      ;; Draw a red rectangle
      (gui-color:set-rgba "red")
      (cairo:rectangle x y w h)
      (cairo:fill-path)

      ;; Draw a white border
      (gui-color:set-rgba "white")
      (cairo:set-line-width 2)
      (cairo:rectangle x y w h)
      (cairo:stroke)

      ;; Draw some text in the middle
      (gui-color:set-rgba "white")
      (cairo:select-font-face "Ubuntu Mono" :normal :bold)
      (cairo:set-font-size 20)
      (cairo:move-to (+ x 10) (+ y 30))
      (cairo:show-text "Drag me!"))))

;;; === events =================================================================
(defmethod process-gtk-event ((lisp-window boxes-window) event args)
  (case event
    (:timeout
     nil)

    ((:motion :motion-enter)
     ;; args: (x y)
     (destructuring-bind (x y) args
       (when *model*
         (setf (boxes:mouse-position *model*) (cons x y))
         ;; If we are dragging, update the box position using the drag offset
         (when *dragging-p*
           (setf (boxes:bbx *model*) (- x *drag-offset-x*)
                 (boxes:bby *model*) (- y *drag-offset-y*))))))

    (:motion-leave
     (when *model*
       (setf (boxes:mouse-position *model*) nil)))

    (:pressed
     ;; args: (button x y)
     (destructuring-bind (button x y) args
       (gui-app:mouse-button-pressed button)
       (when (and (= button 1) (point-in-box-p x y))
         ;; Record the offset between the mouse and the top-left of the box
         (setf *dragging-p* t
               *drag-offset-x* (- x (boxes:bbx *model*))
               *drag-offset-y* (- y (boxes:bby *model*))))))

    (:released
     ;; args: (button x y)
     (destructuring-bind (button _x _y) args
       (declare (ignore _x _y))
       (gui-app:mouse-button-released button)
       (when (= button 1)
         (setf *dragging-p* nil))))

    (:scroll
     ;; args: (dx dy)
     (destructuring-bind (dx dy) args
       (declare (ignore dx))
       (when *model*
         ;; Scroll up to grow, scroll down to shrink (clamped to min 20x20)
         (let ((delta (round (* dy 10))))
           (setf (boxes:grw *model*) (max 20 (+ (boxes:grw *model*) delta))
                 (boxes:grh *model*) (max 20 (+ (boxes:grh *model*) delta)))))))

    (:menu-simple
     ;; args: (menu-item)
     (destructuring-bind (menu-item) args
       (cond ((string= menu-item "reset")
              (when *model*
                (setf (boxes:bbx *model*) 100
                      (boxes:bby *model*) 100
                      (boxes:grw *model*) 100
                      (boxes:grh *model*) 100)))
             ((string= menu-item "quit")
              (gui-window-gtk:close-all-windows-and-quit)))))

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
       (cond
         ((string= key-name "Escape")
          (gui-window-gtk:close-all-windows-and-quit))
         ((string= key-name "r")
          ;; Reset the box position
          (when *model*
            (setf (boxes:bbx *model*) 100
                  (boxes:bby *model*) 100
                  (boxes:grw *model*) 100
                  (boxes:grh *model*) 100))))))

    (otherwise
     nil))

  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === menu bar ===============================================================
(defun menu-bar (app lisp-window)
  (let ((menu (gio:make-menu)))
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
  (let ((experimental-window
          (make-instance 'boxes-window
                         :width  gui-window-gtk:*initial-window-width*
                         :height gui-window-gtk:*initial-window-height*)))
    (setf gui-app:*lisp-app* (gui-app:make-lisp-app nil))
    (gui-window-gtk:window-creation-from-simulation :testing experimental-window)
    experimental-window))

(defun experimental-run ()
  (let ((window (experiment-init)))
    (setf (boxes:bbx *model*) 100
          (boxes:bby *model*) 100
          (boxes:grw *model*) 100
          (boxes:grh *model*) 100)
    ;; 1. Resize window
    (process-gtk-event window :resize '(800 600))

    ;; 2. Simulate a mouse press on the box (at 150, 150, inside the 100x100 box at 100,100)
    (process-gtk-event window :pressed '(1 150 150))

    ;; 3. Simulate a mouse drag to move the box to (200, 200)
    (process-gtk-event window :motion '(200 200))

    ;; 4. Release the mouse
    (process-gtk-event window :released '(1 200 200))

    ;; 5. Scroll to grow the box
    (process-gtk-event window :scroll '(0 1))

    ;; Return the final position and size
    (values (boxes:bbx *model*)
            (boxes:bby *model*)
            (boxes:grw *model*)
            (boxes:grh *model*))))
