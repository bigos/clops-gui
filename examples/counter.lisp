(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;;; Example moving-boxes

;; (load "~/Programming/Lisp/clops-gui/examples/moving-boxes.lisp")

(ql:quickload :clops-gui :silent t)

(defpackage #:moving-boxes
  (:use #:cl)
  (:import-from :boxes
                :*model*
                :make-coordinates-relative
                :make-coordinates-absolute
                :make-model
                :make-node
                :make-node-left
                :make-node-right
                :make-node-up
                :make-node-down
                :make-node-auto
                :add-children
                :node-text
                :node-character
                :bbx
                :bby
                :grw
                :grh
                :tbw
                :mouse-position
                :text
                :wrap
                :width
                :height
                :render
                :update-wrapped-height
                :boxes-window)
  (:export #:init
           #:main
           #:draw-window
           #:process-gtk-event
           #:experiment-init
           #:experimental-run))

(in-package #:moving-boxes)

;;; === helpers ================================================================
(defun window-snap-shot (lisp-window)
  (warn "== screen shot ~S" lisp-window)
  (gui-drawing:simulate-draw-func lisp-window))

(defun show-my-text (x y font-size str &optional (color "black"))
  (gui-color:set-rgba color)
  (boxes::apply-default-text-font boxes::*default-font-face* font-size)
  (cairo:move-to x y)
  (cairo:show-text str))

(defun text-size (text text-size)
  (boxes::apply-default-text-font boxes::*default-font-face* text-size)
  (multiple-value-bind (xb yb width height)
      (handler-bind
          ((alexandria:simple-style-warning
             (lambda (warning)
               (when (alexandria:starts-with-subseq
                      "bare references to struct types are deprecated."
                      (simple-condition-format-control warning))
                 (muffle-warning warning)))))
        (cairo:text-extents (format nil "~A" text)))
    (list :xb xb :yb yb :width width :height height)))

(defun sample-text-content ()
  (let ((candidates (list (merge-pathnames "README.org"
                                         (asdf:system-source-directory :clops-gui))
                          (merge-pathnames "clops-gui.asd"
                                         (asdf:system-source-directory :clops-gui))
                          (merge-pathnames ".bashrc" (user-homedir-pathname)))))
    (or (loop for path in candidates
              when (and path (probe-file path))
                return (alexandria:read-file-into-string path))
        "(defun demo () :ok)")))

(defun add-children-text (world text-string)
  (let ((text-container (make-node 20
                                   340
                                   (- (width world) 20 20)
                                   (- (height world) 360) "yellow")))
    (add-children text-container
                  (let* ((fsize 18)
                         (margin-horizontal 0)
                         (margin-vertical 0)
                         (text-data (text-size "ly()" fsize))
                         (twidth (max 1 (floor (/ (getf text-data :width) 4))))
                         (theight (max 1 (getf text-data :height)))
                         (bwidth twidth)
                         (bheight theight))
                    (loop for last-char = nil then c
                          for row = 0 then (if (eql last-char #\Newline) (1+ row) row)
                          for col = 0 then (if (eql last-char #\Newline) 0 (1+ col))
                          for relx = (+ margin-horizontal
                                        (ceiling (* col (1+ twidth))))
                          for rely = (+ margin-vertical
                                        (ceiling (* row (1+ theight))))
                          for c across text-string
                          unless (let ((max-x-coord (+ relx bwidth))
                                       (max-y-coord (+ rely bheight)))
                                   (or (>= max-x-coord (- (width text-container) 10))
                                       (>= max-y-coord (height text-container))))
                            collect (make-instance 'node-character
                                                   :bchar c
                                                   :font-size fsize
                                                   :coordinates-relative
                                                   (make-coordinates-relative relx rely)
                                                   :width bwidth
                                                   :height bheight
                                                   :color "pink"))))))

;;; === draw window ============================================================
(defmethod draw-window ((window boxes-window))
  (let ((cv 0.9))
    (cairo:set-source-rgb cv cv cv)
    (cairo:paint))

  (show-my-text 10 30 15 "Please code something")

  (let* ((world (make-node 0 0 (width window) (height window) "#cccccc88"))
         (wrapped-node (make-instance 'node-text
                                      :coordinates-relative (make-coordinates-relative 10 50)
                                      :width (tbw *model*)
                                      :height 30
                                      :color "white"
                                      :wrap 'wrap
                                      :text "Wrapping the second text is more challenging.")))
    (update-wrapped-height wrapped-node)

    (add-children world
                  (list
                   (add-children (make-node (bbx *model*)
                                            (bby *model*)
                                            50 50 "purple")
                                 (list
                                  (make-node 10 10 25 25 "violet")))
                   (add-children (make-node-right 20 80 100 100 "black")
                                 (list
                                  (make-node-auto 20 30 "red")
                                  (make-node-auto (grw *model*) (grh *model*) "green")
                                  (make-node-auto 40 30 "blue")))
                   (add-children (make-node-left 220 80 100 100 "black")
                                 (list
                                  (make-node-auto 20 30 "red")
                                  (make-node-auto (grw *model*) (grh *model*) "green")
                                  (make-node-auto 40 30 "blue")))
                   (add-children (make-node-down 20 220 101 101 "grey")
                                 (list
                                  (make-node-auto 30 20 "red")
                                  (make-node-auto (grw *model*) (grh *model*) "green")
                                  (make-node-auto 30 40 "blue")))
                   (add-children (make-node-up 220 220 101 101 "grey")
                                 (list
                                  (make-node-auto 30 20 "red")
                                  (make-node-auto (grw *model*) (grh *model*) "green")
                                  (make-node-auto 30 40 "blue")))
                   (add-children (make-node (floor (/ (width world) 2))
                                            50
                                            (- (floor (/ (width world) 2)) 20)
                                            280
                                            "mediumseagreen")
                                 (list
                                  (make-instance 'node-text
                                                 :coordinates-relative (make-coordinates-relative 10 10)
                                                 :width (tbw *model*)
                                                 :height 30
                                                 :color "yellow"
                                                 :wrap 'truncate
                                                 :text "Trimming the first text was easy.")
                                  wrapped-node))
                   (add-children-text world (sample-text-content))))

    (boxes:absolute-coordinates world)
    (render world)))

;;; === events =================================================================
(defmethod move-b1 ((model boxes::model) direction)
  (cond ((equal direction "Left")
         (decf (bbx model) 5))
        ((equal direction "Right")
         (incf (bbx model) 5))
        ((equal direction "q")
         (decf (grw model) 5))
        ((equal direction "w")
         (incf (grw model) 5))
        ((equal direction "b")
         (decf (grh model) 5))
        ((equal direction "h")
         (incf (grh model) 5))
        ((equal direction "a")
         (decf (tbw model) 5))
        ((equal direction "s")
         (incf (tbw model) 5))
        (t
         (warn "un-handled key ~S" direction))))

(defmethod process-gtk-event ((lisp-window boxes-window) event &rest args)
  (unless (member event '(:timeout :motion))
    (warn "event ~S ~S" event args))

  (case event
    (:timeout
     nil)
    ((:motion :motion-enter)
     (destructuring-bind ((x y)) args
       (when *model*
         (setf (mouse-position *model*) (cons x y)))
       (gui-app:mouse-motion-enter lisp-window x y)))
    (:motion-leave
     (when *model*
       (setf (mouse-position *model*) nil))
     (gui-app:mouse-motion-leave))
    (:focus-enter
     nil)
    (:focus-leave
     (gui-window-gtk::window-focus-left lisp-window))
    (:pressed
     (destructuring-bind ((button x y)) args
       (declare (ignore x y))
       (gui-app:mouse-button-pressed button)))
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
       (warn "key pressed ~S~%" (list entered key-name key-code mods))
       (when (equal key-name "Pause")
         (window-snap-shot lisp-window))
       (move-b1 *model* key-name)))
    (:menu-simple
     (destructuring-bind ((menu-item)) args
       (warn "pressed menu item ~a" menu-item)
       (cond
         ((equal menu-item "quit")
          (gui-window-gtk:close-all-windows-and-quit))
         (t
          (warn "not handled menu-item ~S" menu-item)))))
    (otherwise
     (warn "not handled event ~S ~S" event args)))

  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === main ===================================================================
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

(defun init ()
  (setf gui-drawing:*client-fn-draw-objects*  'moving-boxes::draw-window
        gui-window-gtk:*client-fn-menu-bar*    'moving-boxes::menu-bar
        gui-events:*client-fn-process-event*   'moving-boxes::process-gtk-event
        gui-window-gtk:*initial-window-width*  790
        gui-window-gtk:*initial-window-height* 750
        gui-window-gtk:*initial-title*         "Boxes"
        *model*                                (make-model)))

(defun main ()
  (format t "boxes main~%")
  (init)
  (gui-window-gtk:window-main
   (make-instance 'boxes-window
                  :width  gui-window-gtk:*initial-window-width*
                  :height gui-window-gtk:*initial-window-height*)))

;;; testing ==================================================================
(defun experiment-init ()
  (init)
  (let ((experimental-window
          (make-instance 'boxes-window
                         :width  gui-window-gtk:*initial-window-width*
                         :height gui-window-gtk:*initial-window-height*)))
    (setf gui-app:*lisp-app* (gui-app:make-lisp-app nil))
    (setf (gui-window::gir-window experimental-window) :testing)
    (gui-window-gtk:window-creation-from-simulation :testing experimental-window)
    experimental-window))

(defun experimental-run ()
  (let ((window (experiment-init)))
    (process-gtk-event window :resize '(400 500))
    (process-gtk-event window :timeout)
    (process-gtk-event window :resize '(500 600))
    (process-gtk-event window :key-pressed '("" "Right" 114 NIL))
    (dotimes (i 5)
      (declare (ignore i))
      (process-gtk-event window :key-pressed '("w" "w" 114 NIL)))
    (dotimes (i 7)
      (declare (ignore i))
      (process-gtk-event window :key-pressed '("h" "h" 114 NIL)))))
