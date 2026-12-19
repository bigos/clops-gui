(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;;; Example boxes-inspector

;; (ql:quickload :clops-gui)
;; (load "~/Programming/Lisp/clops-gui/examples/boxes-inspector.lisp")
;; (boxes-inspector:main)

(defpackage #:boxes-inspector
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
           #:process-gtk-event))

(in-package #:boxes-inspector)

;;; === state ==================================================================
(defvar *root* nil)
(defvar *nodes* nil)
(defvar *selected-index* 0)
(defvar *wrap-mode* 'truncate)

(defun build-tree ()
  (let* ((root (boxes:make-node-down 24 24 0 0 "gainsboro"))
         (header (boxes:make-node-right 0 0 0 0 "light steel blue"))
         (title (make-instance 'boxes:node-text
                               :width 360
                               :height 36
                               :color "white"
                               :text "Boxes Tree Inspector"
                               :wrap 'truncate))
         (badge (make-instance 'boxes:node-character
                               :width 44
                               :height 36
                               :color "khaki"
                               :bchar #\B))
         (body (boxes:make-node-right 0 0 0 0 "white"))
         (col-a (boxes:make-node-down 0 0 0 0 "light blue"))
         (col-b (boxes:make-node-down 0 0 0 0 "light green"))
         (card-1 (make-instance 'boxes:node-text
                                :width 210
                                :height 60
                                :color "light yellow"
                                :text "Left card: hover or click to cycle selection."
                                :wrap *wrap-mode*))
         (card-2 (make-instance 'boxes:node-text
                                :width 210
                                :height 60
                                :color "pink"
                                :text "Right card: press w to toggle wrap/truncate."
                                :wrap *wrap-mode*)))
    (boxes:add-children header (list title badge))
    (boxes:add-children col-a (list card-1))
    (boxes:add-children col-b (list card-2))
    (boxes:add-children body (list col-a col-b))
    (boxes:add-children root (list header body))
    (setf *root* root
          *nodes* (list title badge card-1 card-2))))

(defun sync-wrap-mode ()
  (dolist (n *nodes*)
    (when (typep n 'boxes:node-text)
      (setf (boxes:wrap n) *wrap-mode*)
      (when (eq *wrap-mode* 'boxes:wrap)
        (boxes::update-wrapped-height n))))
  (when *root*
    (boxes:grow *root*)))

(defun init ()
  (setf boxes:*model* (boxes:make-model)
        *selected-index* 0
        *wrap-mode* 'truncate)
  (build-tree)
  (setf gui-app:*client*
        (make-instance 'gui-app:client
                       :process-event 'boxes-inspector::process-gtk-event
                       :draw          'boxes-inspector::draw-window
                       :menu-bar      'boxes-inspector::menu-bar)
        gui-window-gtk:*initial-window-width*  640
        gui-window-gtk:*initial-window-height* 360
        gui-window-gtk:*initial-title*         "Boxes Inspector"))

;;; === draw ===================================================================
(defmethod draw-window ((window boxes-window))
  (declare (ignore window))
  (cairo:set-source-rgb 0.95 0.95 0.95)
  (cairo:paint)
  (when *root*
    (boxes:render *root*)
    (let ((selected (nth (mod *selected-index* (length *nodes*)) *nodes*)))
      (when selected
        (boxes:render-frame selected))))
  (gui-color:set-rgba "#333333")
  (cairo:select-font-face "Ubuntu Mono" :normal :normal)
  (cairo:set-font-size 13)
  (cairo:move-to 24 330)
  (cairo:show-text
   (format nil "[Tab/n]: next  [w]: wrap=~A  [r]: reset  [Esc]: quit" *wrap-mode*)))

;;; === events =================================================================
(defun %hit-test-index (x y)
  (setf (boxes:mouse-position boxes:*model*) (cons x y))
  (loop for node in *nodes*
        for idx from 0
        when (boxes:under-mouse-p node)
          return idx))

(defmethod process-gtk-event ((lisp-window boxes-window) event args)
  (case event
    ((:motion :motion-enter)
     (destructuring-bind (x y) args
       (gui-app:mouse-motion-enter lisp-window x y)
       (when boxes:*model*
         (setf (boxes:mouse-position boxes:*model*) (cons x y)))))
    (:motion-leave
     (gui-app:mouse-motion-leave)
     (when boxes:*model*
       (setf (boxes:mouse-position boxes:*model*) nil)))
    (:pressed
     (destructuring-bind (button x y) args
       (gui-app:mouse-button-pressed button)
       (when (= button 1)
         (let ((hit (%hit-test-index x y)))
           (when hit
             (setf *selected-index* hit))))))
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
       (cond
         ((string= key-name "Escape")
          (gui-window-gtk:close-all-windows-and-quit))
         ((member key-name '("Tab" "n" "Right") :test #'string=)
          (when *nodes*
            (setf *selected-index* (mod (1+ *selected-index*) (length *nodes*)))))
         ((string= key-name "w")
          (setf *wrap-mode* (if (eq *wrap-mode* 'truncate) 'boxes:wrap 'truncate))
          (sync-wrap-mode))
         ((string= key-name "r")
          (init)))))
    (:menu-simple
     (destructuring-bind (menu-item) args
       (cond ((string= menu-item "reset") (init))
             ((string= menu-item "quit") (gui-window-gtk:close-all-windows-and-quit)))))
    (otherwise nil))
  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === menu & entrypoints =====================================================
(defun menu-bar (app lisp-window)
  (let ((menu (gio:make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "Inspector"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Reset" "reset")
        (gui-menu:prepare-item-simple lisp-window app menu "Quit" "quit")))))
    menu))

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
    (process-gtk-event window :key-pressed '("" "n" 57 nil))
    (process-gtk-event window :key-pressed '("w" "w" 25 nil))
    (values *selected-index* *wrap-mode*)))
