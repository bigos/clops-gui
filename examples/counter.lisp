(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;;; Example counter
;;;; A minimal counter: click the "+" or "-" box (or press the + / - keys) to
;;;; change the displayed number. Which box was clicked is decided with the
;;;; boxes hit-testing (MOUSE-OVER-P), using the mouse position kept in
;;;; boxes:*model*.

;; (load "~/Programming/Lisp/clops-gui/examples/counter.lisp")

(ql:quickload :clops-gui :silent t)

(defpackage #:counter
  (:use #:cl)
  (:import-from :boxes
                :*model*
                :model
                :mouse-over-p
                :mouse-position
                :make-coordinates-relative
                :absolute-coordinates
                :node-text
                :render
                :text
                :width
                :height
                :boxes-window)
  (:export #:init
           #:main
           #:draw-window
           #:process-gtk-event
           #:experiment-init
           #:experimental-run))

(in-package #:counter)

;;; === model ==================================================================
(defclass counter-model (model)
  ((counter-value :initform 0
                  :accessor counter-value
                  :documentation "The current count.")))

;;; === node tree ==============================================================
;; The three boxes are created once and reused. ABSOLUTE-COORDINATES is called
;; on each so MOUSE-OVER-P can hit-test them; RENDER recomputes them each frame.
(defparameter *minus-node* nil "The '-' button box.")
(defparameter *plus-node*  nil "The '+' button box.")
(defparameter *count-node* nil "The box showing the current count.")

(defparameter *button-size* 80)
(defparameter *button-y* 120)

(defun make-counter-button (x label color)
  (make-instance 'node-text
                 :coordinates-relative (make-coordinates-relative x *button-y*)
                 :width *button-size*
                 :height *button-size*
                 :color color
                 :text label))

(defun build-nodes ()
  (setf *minus-node* (make-counter-button 50 "-" "salmon")
        *count-node* (make-instance 'node-text
                                    :coordinates-relative
                                    (make-coordinates-relative 140 *button-y*)
                                    :width 120
                                    :height *button-size*
                                    :color "white"
                                    :text "0")
        *plus-node*  (make-counter-button 270 "+" "lightgreen"))
  (dolist (node (list *minus-node* *count-node* *plus-node*))
    (absolute-coordinates node))
  (values))

;;; === draw window ============================================================
(defun show-text (x y size str &optional (color "black"))
  (gui-color:set-rgba color)
  (cairo:select-font-face "Ubuntu Mono" :normal :normal)
  (cairo:set-font-size size)
  (cairo:move-to x y)
  (cairo:show-text str))

(defmethod draw-window ((window boxes-window))
  (let ((cv 0.9))
    (cairo:set-source-rgb cv cv cv)
    (cairo:paint))

  (show-text 10 30 18 "Click + or - (or press the + / - keys)")

  (setf (text *count-node*) (format nil "~D" (counter-value *model*)))
  (dolist (node (list *minus-node* *count-node* *plus-node*))
    (render node)))

;;; === events =================================================================
(defun handle-click (button)
  "Adjust the counter when BUTTON 1 lands on the + or - box."
  (when (and button (= button 1))
    (cond ((mouse-over-p *plus-node*)  (incf (counter-value *model*)))
          ((mouse-over-p *minus-node*) (decf (counter-value *model*))))))

(defun handle-key (key-name)
  "Adjust the counter from the keyboard."
  (cond ((member key-name '("plus" "equal" "KP_Add") :test #'equal)
         (incf (counter-value *model*)))
        ((member key-name '("minus" "KP_Subtract") :test #'equal)
         (decf (counter-value *model*)))))

(defmethod process-gtk-event ((lisp-window boxes-window) event &rest args)
  (case event
    (:timeout
     nil)
    ((:motion :motion-enter)
     (destructuring-bind ((x y)) args
       (setf (mouse-position *model*) (cons x y))
       (gui-app:mouse-motion-enter lisp-window x y)))
    (:motion-leave
     (setf (mouse-position *model*) nil)
     (gui-app:mouse-motion-leave))
    (:focus-enter
     nil)
    ;; The library has already cleared focus and held buttons before telling the
    ;; client, so there is nothing to reset here.
    (:focus-leave
     nil)
    (:pressed
     (destructuring-bind ((button x y)) args
       (gui-app:mouse-button-pressed button)
       (setf (mouse-position *model*) (cons x y))
       (handle-click button)))
    (:released
     (destructuring-bind ((button x y)) args
       (declare (ignore x y))
       (gui-app:mouse-button-released button)))
    (:scroll
     nil)
    (:resize
     (destructuring-bind ((width height)) args
       (gui-window:window-resize width height lisp-window)
       (setf (width lisp-window) width
             (height lisp-window) height)))
    (:key-pressed
     (destructuring-bind ((entered key-name key-code mods)) args
       (declare (ignore entered key-code mods))
       (handle-key key-name)))
    (:menu-simple
     (destructuring-bind ((menu-item)) args
       (cond
         ((equal menu-item "quit")
          (gui-window-gtk:close-all-windows-and-quit))
         ((equal menu-item "about")
          (gui-window-gtk:present-about-dialog (about-data)))
         (t
          (warn "not handled menu-item ~S" menu-item)))))
    (otherwise
     (warn "not handled event ~S ~S" event args)))

  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === menu ===================================================================
(defun about-data ()
  (list :program-name "Counter"
        :comments "A minimal clops-gui counter example."
        :authors '("bigos")
        :website "https://github.com/bigos/clops-gui"
        :license "Public Domain"
        :logo-icon-name "dialog-information"
        :system-information "clops-gui + cl-gtk4 + cl-cairo2"))

(defun menu-bar (app lisp-window)
  (let ((menu (gio:make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "File"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Quit" "quit"))))
     (gui-menu:prepare-submenu
      "Help"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "About" "about")))))
    menu))

;;; === main ===================================================================
(defun init ()
  (setf gui-drawing:*client-fn-draw-objects*  'counter::draw-window
        gui-window-gtk:*client-fn-menu-bar*    'counter::menu-bar
        gui-events:*client-fn-process-event*   'counter::process-gtk-event
        gui-window-gtk:*initial-window-width*  400
        gui-window-gtk:*initial-window-height* 300
        gui-window-gtk:*initial-title*         "Counter"
        *model*                                (make-instance 'counter-model))
  (build-nodes))

(defun main ()
  (format t "counter main~%")
  (init)
  (gui-window-gtk:window-main
   (make-instance 'boxes-window
                  :width  gui-window-gtk:*initial-window-width*
                  :height gui-window-gtk:*initial-window-height*)))

;;; === headless simulation ====================================================
(defun experiment-init ()
  (init)
  (let ((experimental-window
          (make-instance 'boxes-window
                         :width  gui-window-gtk:*initial-window-width*
                         :height gui-window-gtk:*initial-window-height*)))
    (setf gui-app:*lisp-app* (gui-app:make-lisp-app nil))
    (setf (gui-window:gir-window experimental-window) :testing)
    (gui-window-gtk:window-creation-from-simulation :testing experimental-window)
    experimental-window))

(defun experimental-run ()
  "Drive the counter headlessly with simulated events and return the final count."
  (let ((window (experiment-init)))
    (process-gtk-event window :resize '(400 300))
    ;; the "+" box spans x 270-350, the "-" box x 50-130, both at y 120-200
    (process-gtk-event window :pressed '(1 300 150))  ; + -> 1
    (process-gtk-event window :pressed '(1 300 150))  ; + -> 2
    (process-gtk-event window :pressed '(1 80 150))   ; - -> 1
    (format t "final count ~D~%" (counter-value *model*))
    (counter-value *model*)))
