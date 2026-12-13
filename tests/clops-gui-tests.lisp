(in-package #:clops-gui-tests)

;;; The example scripts are user-facing sample code, not ASDF components, so
;;; load them here to make their event-handling paths available to the
;;; end-to-end tests below. LOAD (rather than ASDF components) keeps examples/
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (asdf:system-relative-pathname :clops-gui "examples/counter.lisp"))
  (load (asdf:system-relative-pathname :clops-gui "examples/moving-boxes.lisp")))

(def-suite clops-gui-suite
  :description "Headless unit tests for clops-gui.")

(in-suite clops-gui-suite)

(defmacro with-cairo-context (&body body)
  "Run BODY with a live Cairo context on a small image surface, no window needed."
  (let ((surface (gensym "SURFACE"))
        (context (gensym "CONTEXT")))
    `(let* ((,surface (cairo:create-image-surface :argb32 200 100))
            (,context (cairo:create-context ,surface))
            (cairo:*context* ,context))
       (unwind-protect
            (progn ,@body)
         (cairo:destroy ,context)
         (cairo:destroy ,surface)))))

(defmacro with-time-limit ((seconds) &body body)
  "Run BODY, but fail the current test instead of hanging if it takes longer than
SECONDS. SBCL only."
  `(handler-case (sb-ext:with-timeout ,seconds ,@body)
     (sb-ext:timeout ()
       (fail "timed out after ~D seconds, probably an endless loop" ,seconds))))

(defmacro with-fresh-app (&body body)
  "Run BODY with a fresh LISP-APP bound to GUI-APP:*LISP-APP*."
  `(let ((gui-app:*lisp-app* (gui-app:make-lisp-app nil)))
     ,@body))

(defun make-temp-png (name width height)
  "Create a temporary PNG file in UIOP's temporary directory and return its pathname."
  (let ((path (merge-pathnames (format nil "~A.png" name)
                               (uiop:temporary-directory)))
        (surface (cairo:create-image-surface :argb32 width height)))
    (unwind-protect
         (progn
           (cairo:surface-write-to-png surface (uiop:native-namestring path))
           path)
      (cairo:destroy surface))))

(defun run-the-tests ()
  (run! 'clops-gui-suite))

;;; ========================= gui-color ========================================
(test gui-color-parsing-and-caching
  "Verify rgba-for-color parses valid colors, caches results, and errors on invalid names."
  (gui-color:clear-rgba-cache)
  (let ((first-rgba (gui-color:rgba-for-color "red")))
    (is (= 4 (length first-rgba)))
    (is (= 1.0 (first first-rgba)))
    (is (= 0.0 (second first-rgba)))
    (is (= 0.0 (third first-rgba)))
    ;; Second lookup should return the exact cached list object
    (is (eq first-rgba (gui-color:rgba-for-color "red"))))
  (gui-color:clear-rgba-cache)
  (signals error (gui-color:rgba-for-color "not-a-real-color-xyz")))

;;; ========================= gui-app & gui-window =============================
(test lisp-app-window-registration-and-mouse-state
  "Verify simulated window registration, lookup, removal, and mouse state tracking."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window)))
      (gui-window-gtk:window-creation-from-simulation :sim-win win)
      (is (eq win (gui-app:window-get gui-app:*lisp-app* :sim-win)))
      (is (gui-app:current-focus-window gui-app:*lisp-app* win))

      (gui-window:window-resize 640 480 win)
      (is (equal '(640 . 480) (gui-window:dimensions win)))

      (gui-app:mouse-motion-enter win 12 34)
      (is (equal '(12 . 34) (gui-app:mouse-coordinates gui-app:*lisp-app*)))
      (is (gui-app:current-motion-window-p gui-app:*lisp-app* win))

      (gui-app:mouse-button-pressed 1)
      (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))
      (gui-app:mouse-button-released 1)
      (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))

      (gui-app:mouse-motion-leave)
      (is (null (gui-app:mouse-coordinates gui-app:*lisp-app*)))

      (gui-app:window-remove gui-app:*lisp-app* :sim-win)
      (is (null (gui-app:window-get gui-app:*lisp-app* :sim-win))))))

;;; ========================= gui-app mouse buttons ============================
;;; The app tracks the SET of buttons currently held, most recent first.

(defun held-buttons ()
  "Held buttons in ascending order, so tests do not depend on press order."
  (sort (copy-list (gui-app:mouse-buttons gui-app:*lisp-app*)) #'<))

(defun button-held-p (button)
  (gui-app:mouse-button-held-p gui-app:*lisp-app* button))

(test mouse-button-initial-state
  "A fresh app has no held buttons."
  (with-fresh-app
    (is (null (gui-app:mouse-buttons gui-app:*lisp-app*)))
    (is-false (button-held-p 1))))

(test mouse-button-single-press-and-release
  "Each button can be pressed and released on its own."
  (with-fresh-app
    (dolist (b '(1 2 3))
      (gui-app:mouse-button-pressed b)
      (is (equal (list b) (held-buttons)))
      (is-true (button-held-p b))
      (gui-app:mouse-button-released b)
      (is (null (held-buttons)))
      (is-false (button-held-p b)))))

(test mouse-button-press-order-does-not-matter
  "The same buttons held in a different order give the same set."
  (with-fresh-app
    (gui-app:mouse-button-pressed 1)
    (gui-app:mouse-button-pressed 2)
    (let ((first-order (held-buttons)))
      (gui-app:mouse-buttons-clear)
      (gui-app:mouse-button-pressed 2)
      (gui-app:mouse-button-pressed 1)
      (is (equal first-order (held-buttons))))))

(test mouse-button-repeated-press-is-idempotent
  "Pressing a held button again does not pile up; one release clears it."
  (with-fresh-app
    (dotimes (i 3)
      (gui-app:mouse-button-pressed 3))
    (is (equal '(3) (held-buttons)))
    (gui-app:mouse-button-released 3)
    (is (null (held-buttons)))))

(test mouse-button-release-of-unheld-button-is-ignored
  "Releasing a button that is not held never changes the state or goes negative."
  (with-fresh-app
    (gui-app:mouse-button-released 1)
    (is (null (held-buttons)))

    (gui-app:mouse-button-pressed 2)
    (gui-app:mouse-button-released 3)
    (is (equal '(2) (held-buttons)))

    (gui-app:mouse-button-released 2)
    (gui-app:mouse-button-released 2)
    (is (null (held-buttons)))))

(test mouse-buttons-lists-most-recent-first
  "MOUSE-BUTTONS keeps the most recently pressed button at the front."
  (with-fresh-app
    (gui-app:mouse-button-pressed 1)
    (gui-app:mouse-button-pressed 2)
    (gui-app:mouse-button-pressed 3)
    (is (equal '(3 2 1) (gui-app:mouse-buttons gui-app:*lisp-app*)))))

(test mouse-buttons-clear-drops-all-held-buttons
  "MOUSE-BUTTONS-CLEAR resets the state when releases may have been missed."
  (with-fresh-app
    (gui-app:mouse-button-pressed 1)
    (gui-app:mouse-button-pressed 2)
    (gui-app:mouse-button-pressed 3)
    (gui-app:mouse-buttons-clear)
    (is (null (held-buttons)))))

(test under-mouse-p-guards-missing-or-partial-state
      "UNDER-MOUSE-P safely returns NIL when mouse position or box dimensions are missing."
      (let ((boxes:*model* (boxes:make-model))
            (box (boxes:make-node 10 20 30 40 "gray")))
        (setf (boxes:mouse-position boxes:*model*) nil)
        (is-false (boxes:under-mouse-p box))

        (setf (boxes:mouse-position boxes:*model*) '(nil . 30))
        (is-false (boxes:under-mouse-p box))

        (setf (boxes:mouse-position boxes:*model*) '(20 . nil))
        (is-false (boxes:under-mouse-p box))

        (setf (boxes:mouse-position boxes:*model*) '(20 . 30))
        (is-true (boxes:under-mouse-p box))

        (setf (boxes:width box) nil)
        (is-false (boxes:under-mouse-p box))))

;;; ========================= gui-window-gtk focus & input coordination ========
(test close-request-handler-removes-window-and-clears-damage
      "%HANDLE-WINDOW-CLOSE-REQUEST removes the window and clears queued/active damage."
      (with-fresh-app
          (let ((win (make-instance 'gui-window:lisp-window)))
            (gui-window-gtk:window-creation-from-simulation :close-win win)
            (setf (gui-app:current-focus gui-app:*lisp-app*) win)
            (gui-app:mouse-motion-enter win 10 20)
            (gui-window:note-damage win '(:x 1 :y 2 :w 3 :h 4))
            (setf (gui-window:active-damage-rects win) '((:x 5 :y 6 :w 7 :h 8)))

            (gui-window-gtk::%handle-window-close-request :close-win)

            (is (null (gui-app:window-get gui-app:*lisp-app* :close-win)))
            (is (null (gui-app:current-focus gui-app:*lisp-app*)))
            (is (null (gui-app:current-motion gui-app:*lisp-app*)))
            (is (null (gui-window:pending-damage win)))
            (is (null (gui-window:active-damage-rects win))))))

(test focus-leave-clears-held-buttons-and-focus
  "Losing focus drops held buttons and the focused window, then notifies the client."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window))
          (received nil)
          (buttons-seen-by-client :not-called))
      (let ((gui-app:*client*
              (make-instance 'gui-app:client
                             :process-event (lambda (w event args)
                                              (setf received (list w event args)
                                                    buttons-seen-by-client
                                                    (gui-app:mouse-buttons gui-app:*lisp-app*))))))
        (gui-window-gtk:window-creation-from-simulation :focus-win win)
        (is-true (gui-app:current-focus-window gui-app:*lisp-app* win))
        (gui-app:mouse-button-pressed 1)
        (gui-app:mouse-button-pressed 2)

        (gui-window-gtk::window-focus-left win)

        (is (null (gui-app:mouse-buttons gui-app:*lisp-app*)))
        (is (null (gui-app:current-focus gui-app:*lisp-app*)))
        (is-false (gui-app:current-focus-window gui-app:*lisp-app* win))
        ;; the client is told, and already sees the cleared state
        (is (equal (list win :focus-leave nil) received))
        (is (null buttons-seen-by-client))))))

(test focus-leave-without-held-buttons-is-harmless
  "Losing focus with nothing held still notifies the client and leaves no buttons."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window))
          (received nil))
      (let ((gui-app:*client*
              (make-instance 'gui-app:client
                             :process-event (lambda (w event args)
                                              (setf received (list w event args))))))
        (gui-window-gtk:window-creation-from-simulation :focus-win win)
        (gui-window-gtk::window-focus-left win)
        (is (null (gui-app:mouse-buttons gui-app:*lisp-app*)))
        (is (equal (list win :focus-leave nil) received))))))

(test set-current-focus-tracks-lisp-window
  "%SET-CURRENT-FOCUS updates and clears CURRENT-FOCUS using LISP-WINDOW."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window)))
      (gui-window-gtk:window-creation-from-simulation :set-focus-win win)
      (gui-window-gtk::%set-current-focus nil)
      (is-false (gui-app:current-focus-window gui-app:*lisp-app* win))
      (gui-window-gtk::%set-current-focus win)
      (is-true (gui-app:current-focus-window gui-app:*lisp-app* win))
      (is (eq win (gui-app:current-focus gui-app:*lisp-app*))))))

(test motion-helpers-update-app-state-before-client-dispatch
  "%NOTE-MOTION-ENTER, %NOTE-MOTION, and %NOTE-MOTION-LEAVE sync *LISP-APP* before notifying client."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window))
          (seen-events '())
          (coords-on-enter nil)
          (motion-win-on-enter nil)
          (coords-on-motion nil)
          (coords-on-leave nil)
          (motion-win-on-leave :not-set))
      (let ((gui-app:*client*
              (make-instance 'gui-app:client
                             :process-event (lambda (w event args)
                                              (push (list w event args) seen-events)
                                              (case event
                                                (:motion-enter
                                                 (setf coords-on-enter (gui-app:mouse-coordinates gui-app:*lisp-app*)
                                                       motion-win-on-enter
                                                       (gui-app:current-motion-window-p gui-app:*lisp-app* w)))
                                                (:motion
                                                 (setf coords-on-motion (gui-app:mouse-coordinates gui-app:*lisp-app*)))
                                                (:motion-leave
                                                 (setf coords-on-leave (gui-app:mouse-coordinates gui-app:*lisp-app*)
                                                       motion-win-on-leave
                                                       (gui-app:current-motion-window-p gui-app:*lisp-app* w))))))))
        (gui-window-gtk:window-creation-from-simulation :motion-win win)

        (gui-window-gtk::%note-motion-enter win 11 22)
        (is (equal '(11 . 22) coords-on-enter))
        (is-true motion-win-on-enter)
        (is (equal '(11 . 22) (gui-app:mouse-coordinates gui-app:*lisp-app*)))
        (is-true (gui-app:current-motion-window-p gui-app:*lisp-app* win))

        (gui-window-gtk::%note-motion win 33 44)
        (is (equal '(33 . 44) coords-on-motion))
        (is (equal '(33 . 44) (gui-app:mouse-coordinates gui-app:*lisp-app*)))
        (is-true (gui-app:current-motion-window-p gui-app:*lisp-app* win))

        (gui-window-gtk::%note-motion-leave win)
        (is (null coords-on-leave))
        (is-false motion-win-on-leave)
        (is (null (gui-app:mouse-coordinates gui-app:*lisp-app*)))
        (is-false (gui-app:current-motion-window-p gui-app:*lisp-app* win))

        (is (equal (list (list win :motion-leave nil)
                         (list win :motion '(33 44))
                         (list win :motion-enter '(11 22)))
                   seen-events))))))

(test button-helpers-update-app-state-before-client-dispatch
  "%NOTE-BUTTON-PRESSED and %NOTE-BUTTON-RELEASED sync held buttons before notifying client."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window))
          (seen-events '())
          (held-on-press nil)
          (held-on-release :not-set))
      (let ((gui-app:*client*
              (make-instance 'gui-app:client
                             :process-event (lambda (w event args)
                                              (push (list w event args) seen-events)
                                              (case event
                                                (:pressed
                                                 (setf held-on-press
                                                       (gui-app:mouse-button-held-p gui-app:*lisp-app* (first args))))
                                                (:released
                                                 (setf held-on-release
                                                       (gui-app:mouse-button-held-p gui-app:*lisp-app* (first args)))))))))
        (gui-window-gtk:window-creation-from-simulation :btn-win win)

        (gui-window-gtk::%note-button-pressed win 1 50 60)
        (is-true held-on-press)
        (is-true (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))

        (gui-window-gtk::%note-button-released win 1 50 60)
        (is-false held-on-release)
        (is-false (gui-app:mouse-button-held-p gui-app:*lisp-app* 1))

        (is (equal (list (list win :released '(1 50 60))
                         (list win :pressed '(1 50 60)))
                   seen-events))))))

;;; ========================= gui-events =======================================
(test gui-events-dispatches-to-client-hook
  "Verify gui-events helpers forward structured events to *client-process-event*."
  (let* ((received nil)
         (gui-app:*client*
           (make-instance 'gui-app:client
                          :process-event (lambda (win event args)
                                           (setf received (list win event args))))))
    (gui-events:de-motion :w1 10 20)
    (is (equal '(:w1 :motion (10 20)) received))

    (gui-events:de-pressed :w1 1 30 40)
    (is (equal '(:w1 :pressed (1 30 40)) received))

    (gui-events:de-resize :w1 800 600)
    (is (equal '(:w1 :resize (800 600)) received))))

;;; ========================= gui-menu =========================================
;;; %MENU-ITEM-P must recognize freshly created GIO MenuItems, whose gir
;;; wrapper object is not EQ to a fresh GIR:NGET result. The old implementation
;;; compared with EQ/EQUALP on the nget result and would return NIL here,
;;; which made BUILD-MENU error with "unexpected menu item or option".
(test menu-item-p-recognizes-real-menu-items
  "A real GIO MenuItem is recognized; arbitrary gir objects and non-gir values are not."
  (let ((item (gio:make-menu-item :label "Test" :detailed-action "app.test")))
    (is-true (gui-menu::%menu-item-p item))
    (is-false (gui-menu::%menu-item-p "not a gir object"))
    (is-false (gui-menu::%menu-item-p 42))
    (is-false (gui-menu::%menu-item-p nil))))

(test build-menu-accepts-real-menu-items-and-submenus
  "BUILD-MENU recognizes menu items, submenu descriptors, and errors on garbage."
  (let ((menu (gio:make-menu))
        (item (gio:make-menu-item :label "Test" :detailed-action "app.test")))
    ;; A real MenuItem is accepted
    (is-true (progn (gui-menu:build-menu menu item) t))
    ;; A submenu descriptor is accepted
    (is-true (progn (gui-menu:build-menu
                     menu
                     (gui-menu:prepare-submenu "Sub" item))
                    t))
    ;; Garbage is rejected
    (signals error (gui-menu:build-menu menu "not a menu item"))))

(test variant-bool-p-reads-boolean-variants
      "%VARIANT-BOOL-P returns T for boolean true variant and NIL for boolean false variant."
      (is-true (gui-menu::%variant-bool-p (glib:make-boolean-variant :value t)))
      (is-false (gui-menu::%variant-bool-p (glib:make-boolean-variant :value nil))))

;;; ========================= end-to-end client dispatch =======================
;;; The unit test above proves GUI-EVENTS sends flat args to its client hook.
;;; These tests prove real clients (counter's and moving-boxes's
;;; PROCESS-GTK-EVENT) consume them correctly.
;;;
;;; EXPERIMENTAL-RUN mutates several global specials, so bind and restore them
;;; to keep the tests composable with whatever runs before/after.
(defmacro with-counter-simulation (&body body)
  "Run BODY with COUNTER's global specials bound, then restore them."
  (let ((app     (gensym "APP"))
        (client  (gensym "CLIENT"))
        (width   (gensym "WIDTH"))
        (height  (gensym "HEIGHT"))
        (title   (gensym "TITLE"))
        (counter (gensym "COUNTER")))
    `(let ((,app     gui-app:*lisp-app*)
           (,client  gui-app:*client*)
           (,width   gui-window-gtk:*initial-window-width*)
           (,height  gui-window-gtk:*initial-window-height*)
           (,title   gui-window-gtk:*initial-title*)
           (,counter counter::*counter*))
       (unwind-protect
            (progn ,@body)
         (setf gui-app:*lisp-app*                     ,app
               gui-app:*client*                       ,client
               gui-window-gtk:*initial-window-width*  ,width
               gui-window-gtk:*initial-window-height* ,height
               gui-window-gtk:*initial-title*         ,title
               counter::*counter*                     ,counter)))))

(test counter-experimental-run-returns-zero
  "End-to-end: two increments, one decrement, one reset -> 0.
  Guards the flat-args contract between GUI-EVENTS and client handlers: any
  list-wrapped DESTRUCTURING-BIND in PROCESS-GTK-EVENT would error here."
  (with-counter-simulation
    (is (= 0 (counter:experimental-run)))))

(defmacro with-moving-boxes-simulation (&body body)
  "Run BODY with MOVING-BOXES's global specials bound, then restore them."
  (let ((app      (gensym "APP"))
        (client   (gensym "CLIENT"))
        (width    (gensym "WIDTH"))
        (height   (gensym "HEIGHT"))
        (title    (gensym "TITLE"))
        (model    (gensym "MODEL"))
        (dragging (gensym "DRAGGING"))
        (offset-x (gensym "OFFSET-X"))
        (offset-y (gensym "OFFSET-Y")))
    `(let ((,app      gui-app:*lisp-app*)
           (,client   gui-app:*client*)
           (,width    gui-window-gtk:*initial-window-width*)
           (,height   gui-window-gtk:*initial-window-height*)
           (,title    gui-window-gtk:*initial-title*)
           (,model    moving-boxes::*model*)
           (,dragging moving-boxes::*dragging-p*)
           (,offset-x moving-boxes::*drag-offset-x*)
           (,offset-y moving-boxes::*drag-offset-y*))
       (unwind-protect
            (progn ,@body)
         (setf gui-app:*lisp-app*                     ,app
               gui-app:*client*                       ,client
               gui-window-gtk:*initial-window-width*  ,width
               gui-window-gtk:*initial-window-height* ,height
               gui-window-gtk:*initial-title*         ,title
               moving-boxes::*model*                  ,model
               moving-boxes::*dragging-p*            ,dragging
               moving-boxes::*drag-offset-x*          ,offset-x
               moving-boxes::*drag-offset-y*          ,offset-y)))))

(test moving-boxes-experimental-run-moves-and-resizes-box
      "End-to-end: drag from (150, 150) to (200, 200) -> (150, 150), then scroll up -> 110x110."
      (with-moving-boxes-simulation
          (is (equal '(150 150 110 110)
                     (multiple-value-list (moving-boxes:experimental-run))))))

(test boxes-node-left-and-up-pack-from-trailing-edge
  "NODE-LEFT and NODE-UP position children from the right/bottom edge inward."
  (let* ((left-box (boxes:make-node-auto 0 0 "white"))
         (c1 (boxes:make-node-auto 30 10 "red"))
         (c2 (boxes:make-node-auto 50 20 "green")))
    (change-class left-box 'boxes:node-left)
    (boxes:add-children left-box (list c1 c2))
    ;; Total width = 80: c1 (first, width 30) sits at x = 50, c2 (last, width 50) sits at x = 0
    (is (= 80 (boxes:width left-box)))
    (is (= 20 (boxes:height left-box)))
    (is (= 50 (boxes:x (boxes:coordinates-relative c1))))
    (is (= 0 (boxes:x (boxes:coordinates-relative c2)))))

  (let* ((up-box (boxes:make-node-auto 0 0 "white"))
         (u1 (boxes:make-node-auto 20 15 "blue"))
         (u2 (boxes:make-node-auto 40 25 "yellow")))
    (change-class up-box 'boxes:node-up)
    (boxes:add-children up-box (list u1 u2))
    ;; Total height = 40: u1 (first, height 15) sits at y = 25, u2 (last, height 25) sits at y = 0
    (is (= 40 (boxes:width up-box)))
    (is (= 40 (boxes:height up-box)))
    (is (= 25 (boxes:y (boxes:coordinates-relative u1))))
    (is (= 0 (boxes:y (boxes:coordinates-relative u2))))))

;;; ========================= gui-drawing ======================================
(test simulate-draw-func-binds-cairo-context
  "Verify simulate-draw-func creates an active Cairo context and invokes draw hook."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window))
          (drawn-win nil)
          (had-context nil))
      (let ((gui-app:*client*
              (make-instance 'gui-app:client
                             :draw (lambda (w)
                                     (setf drawn-win w
                                           had-context (not (null cairo:*context*)))
                                     (gui-color:set-rgba "blue")))))
        (gui-window-gtk:window-creation-from-simulation :draw-win win)
        (gui-window:window-resize 200 100 win)
        (gui-window:redraw-canvas win)
        (is (eq win drawn-win))
        (is-true had-context)))))

(test png-surface-loading-caching-and-cleanup
  "LOAD-PNG-SURFACE, GET-PNG-SURFACE, WITH-PNG-SURFACE, and CLEAR-IMAGE-SURFACE-CACHE work cleanly."
  (gui-drawing:clear-image-surface-cache)
  (let ((png-path (make-temp-png "clops-gui-test-img" 24 16)))
    (unwind-protect
         (progn
           (gui-drawing:with-png-surface (surf png-path)
             (is (= 24 (cairo:image-surface-get-width surf)))
             (is (= 16 (cairo:image-surface-get-height surf))))

           (let ((cached-1 (gui-drawing:get-png-surface png-path))
                 (cached-2 (gui-drawing:get-png-surface (namestring png-path))))
             (is (eq cached-1 cached-2))
             (is (= 24 (cairo:image-surface-get-width cached-1)))
             (gui-drawing:clear-image-surface-cache)
             (is (not (eq cached-1 (gui-drawing:get-png-surface png-path))))
             (gui-drawing:clear-image-surface-cache)))
      (when (probe-file png-path)
        (delete-file png-path))))
  (signals error (gui-drawing:load-png-surface "/nonexistent/path/to/missing-image.png")))

(test draw-surface-and-with-clip-rect
  "DRAW-SURFACE and WITH-CLIP-RECT draw onto an active Cairo context with scaling, alpha, and clipping."
  (with-cairo-context
    (let ((png-path (make-temp-png "clops-gui-draw-surf" 12 8)))
      (unwind-protect
           (gui-drawing:with-png-surface (surf png-path)
             (is-true (progn (gui-drawing:draw-surface surf 10 20) t))
             (is-true (progn (gui-drawing:draw-surface surf 30 40 :width 48 :height 32 :alpha 0.5) t))
             (is-true (progn
                        (gui-drawing:with-clip-rect (5 5 50 50)
                          (gui-drawing:draw-surface surf 0 0))
                        t)))
        (when (probe-file png-path)
          (delete-file png-path))))))

;;; ========================= hardening guards =================================
(test string-in-width-checks-argument-types
  "STRING-IN-WIDTH rejects non-string text or non-real box widths."
  (with-cairo-context
    (signals type-error (boxes:string-in-width nil 100))
    (signals type-error (boxes:string-in-width 123 100))
    (signals type-error (boxes:string-in-width "abc" "100"))
    (signals type-error (boxes:string-in-width "abc" nil))))

(test window-remove-clears-focus-and-motion-when-active
  "Removing the focused or motion window clears those slots on LISP-APP."
  (with-fresh-app
    (let ((win1 (make-instance 'gui-window:lisp-window))
          (win2 (make-instance 'gui-window:lisp-window)))
      (gui-window-gtk:window-creation-from-simulation :win-1 win1)
      (gui-window-gtk:window-creation-from-simulation :win-2 win2)

      (setf (gui-app:current-focus gui-app:*lisp-app*) win1)
      (gui-app:mouse-motion-enter win1 15 25)
      (is-true (gui-app:current-focus-window gui-app:*lisp-app* win1))
      (is-true (gui-app:current-motion-window-p gui-app:*lisp-app* win1))

      (is-true (gui-app:window-remove gui-app:*lisp-app* win1))
      (is (null (gui-app:current-focus gui-app:*lisp-app*)))
      (is (null (gui-app:current-motion gui-app:*lisp-app*)))
      (is-false (gui-app:current-focus-window gui-app:*lisp-app* win1))
      (is-false (gui-app:current-motion-window-p gui-app:*lisp-app* win1))
      (is (null (gui-app:window-get gui-app:*lisp-app* :win-1)))
      (is (eq win2 (gui-app:window-get gui-app:*lisp-app* :win-2))))))

(test window-remove-accepts-lisp-window-and-handles-missing-key
  "WINDOW-REMOVE accepts a LISP-WINDOW instance and warns/returns NIL on unknown keys."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window)))
      (gui-window-gtk:window-creation-from-simulation :temp-win win)
      (is-true (gui-app:window-remove gui-app:*lisp-app* win))
      (is (null (gui-app:window-get gui-app:*lisp-app* :temp-win)))

      (handler-bind ((warning #'muffle-warning))
        (is (null (gui-app:window-remove gui-app:*lisp-app* :nonexistent-win)))))))

(test redraw-canvas-errors-on-unregistered-simulated-window
  "REDRAW-CANVAS signals an error if no simulated window matches the keyword key."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window :gir-window :missing-sim-win)))
      (signals error (gui-window:redraw-canvas win)))))

(test simulate-draw-func-requires-draw-hook-and-valid-window
  "SIMULATE-DRAW-FUNC checks window type and *CLIENT* draw hook."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window))
          (gui-app:*client* nil))
      (gui-window-gtk:window-creation-from-simulation :hook-win win)
      (signals type-error (gui-drawing:simulate-draw-func :not-a-lisp-window))
      (signals error (gui-drawing:simulate-draw-func win)))))

;;; ========================= boxes ============================================
(test boxes-layout-and-hit-testing
  "Verify node-right/node-down layout sizing, absolute coordinates, and mouse-over-p."
  (let* ((boxes:*model* (boxes:make-model))
         (row (boxes:make-node-right 10 20 0 0 "gray"))
         (c1 (boxes:make-node-down 0 0 40 30 "red"))
         (c2 (boxes:make-node-down 0 0 60 50 "green")))
    (boxes:add-children row (list c1 c2))
    (is (= 100 (boxes:width row)))
    (is (= 50 (boxes:height row)))
    (boxes:absolute-coordinates row)
    (boxes:absolute-coordinates c1)
    (boxes:absolute-coordinates c2)
    (is (= 10 (boxes:x (boxes:coordinates-absolute c1))))
    (is (= 50 (boxes:x (boxes:coordinates-absolute c2))))

    (setf (boxes:mouse-position boxes:*model*) '(60 . 30))
    (is-true (boxes:mouse-over-p c2))
    (is-false (boxes:mouse-over-p c1))
    (is-false (boxes:mouse-over-p row))))

(test node-right-layout-and-hit-testing
  "Verify node-right stacks children left-to-right and hits deepest hovered box."
  (let* ((boxes:*model* (boxes:make-model))
         (row (boxes:make-node-right 10 20 0 0 "gray"))
         (c1 (boxes:make-node-down 0 0 30 20 "red"))
         (c2 (boxes:make-node-down 0 0 50 40 "green"))
         (c3 (boxes:make-node-down 0 0 20 10 "blue")))
    (boxes:add-children row (list c1 c2 c3))
    (is (= 100 (boxes:width row)))
    (is (= 40 (boxes:height row)))
    (is (equal '(0 30 80)
               (mapcar (lambda (c) (boxes:x (boxes:coordinates-relative c)))
                       (list c1 c2 c3))))
    (boxes:absolute-coordinates row)
    (boxes:absolute-coordinates c1)
    (boxes:absolute-coordinates c2)
    (boxes:absolute-coordinates c3)
    (is (equal (list c1) (hovered-nodes 20 30 row c1 c2 c3)))
    (is (equal (list c2) (hovered-nodes 50 40 row c1 c2 c3)))
    (is (equal (list c3) (hovered-nodes 95 25 row c1 c2 c3)))
    ;; Below c3 inside row
    (is (equal (list row) (hovered-nodes 95 50 row c1 c2 c3)))
    (is (null (hovered-nodes 200 200 row c1 c2 c3)))))

(test node-down-layout-and-hit-testing
  "Verify node-down stacks children top-to-bottom and hits deepest hovered box."
  (let* ((boxes:*model* (boxes:make-model))
         (col (boxes:make-node-down 10 20 0 0 "gray"))
         (c1 (boxes:make-node-right 0 0 30 20 "red"))
         (c2 (boxes:make-node-right 0 0 50 40 "green"))
         (c3 (boxes:make-node-right 0 0 25 15 "blue")))
    (boxes:add-children col (list c1 c2 c3))
    (is (= 50 (boxes:width col)))
    (is (= 75 (boxes:height col)))
    (is (equal '(0 20 60)
               (mapcar (lambda (c) (boxes:y (boxes:coordinates-relative c)))
                       (list c1 c2 c3))))
    (boxes:absolute-coordinates col)
    (boxes:absolute-coordinates c1)
    (boxes:absolute-coordinates c2)
    (boxes:absolute-coordinates c3)
    (is (equal (list c1) (hovered-nodes 20 30 col c1 c2 c3)))
    (is (equal (list c2) (hovered-nodes 40 50 col c1 c2 c3)))
    (is (equal (list c3) (hovered-nodes 20 85 col c1 c2 c3)))
    ;; Right of c3 inside col
    (is (equal (list col) (hovered-nodes 40 85 col c1 c2 c3)))
    (is (null (hovered-nodes 200 200 col c1 c2 c3)))))

(test sum-children-dimension-handles-nil-dimensions
      "%SUM-CHILDREN-DIMENSION treats NIL child dimensions as 0."
      (let* ((row (boxes:make-node-right 0 0 0 0 "gray"))
             (c1 (boxes:make-node-auto nil 10 "red"))
             (c2 (boxes:make-node-auto 25 nil "green")))
        (boxes:add-children row (list c1 c2))
        (is (= 25 (boxes:width row)))
        (is (= 10 (boxes:height row)))))

;;; ========================= boxes string-in-width ============================
;;; STRING-IN-WIDTH returns (values text width height): the leading part of TEXT
;;; that fits in BOX-WIDTH minus a 16px margin, plus its measured size. Widths
;;; depend on the installed font, so these tests measure text with the same
;;; Cairo calls instead of hardcoding pixel values.
(defparameter *sample-text* "abcdefghijkl"
  "Letters only: spaces have no ink width, so prefixes of this text strictly widen.")

(defun measured-extents (text)
  "Ink size of TEXT in the font STRING-IN-WIDTH uses, as (width . height)."
  (cairo:select-font-face "Ubuntu Mono" :normal :normal)
  (cairo:set-font-size 20)
  (multiple-value-bind (xb yb width height)
      (handler-bind ((warning #'muffle-warning))
        (cairo:text-extents text))
    (declare (ignore xb yb))
    (cons width height)))

(defun measured-width (text)
  (car (measured-extents text)))

(defun box-width-admitting (text n)
  "A box width whose usable width (box width minus the 16px margin) lies strictly
between the widths of the first N and the first N+1 characters of TEXT, so that
exactly N characters fit."
  (let ((fits     (measured-width (subseq text 0 n)))
        (too-wide (measured-width (subseq text 0 (1+ n)))))
    (+ 16 (/ (+ fits too-wide) 2))))

(test string-in-width-returns-whole-text-when-it-fits
  "A box wider than the text returns all of it, with the size of the whole text."
  (with-cairo-context
    (multiple-value-bind (str width height)
        (boxes:string-in-width *sample-text* 10000)
      (is (string= *sample-text* str))
      (is (equal (measured-extents *sample-text*) (cons width height))))))

(test string-in-width-result-is-a-growing-prefix
  "Whatever the box width, the result is a non-empty prefix of the text, and a
wider box never returns less text than a narrower one."
  (with-cairo-context
    (let* ((widths  (loop for w from 0 to 400 by 10 collect w))
           (results (mapcar (lambda (w) (boxes:string-in-width *sample-text* w))
                            widths))
           (lengths (mapcar #'length results)))
      (is (every (lambda (n) (<= 1 n (length *sample-text*))) lengths))
      (is (every (lambda (s) (string= s (subseq *sample-text* 0 (length s))))
                 results))
      (is (apply #'<= lengths)))))

(test string-in-width-narrow-box-still-returns-a-character
  "When nothing fits, one character is still returned. RENDER-NODE-TEXT-WRAP
splits text into chunks of (length str), so a zero-length result would make it
loop forever."
  (with-cairo-context
    (dolist (box-width '(0 16))
      (is (string= "a" (boxes:string-in-width *sample-text* box-width))))))

(test string-in-width-truncates-to-longest-fitting-prefix
  "The truncated text fits in the box width minus the margin, and is the longest
prefix that does."
  (with-cairo-context
    (let* ((box-width (box-width-admitting *sample-text* 4))
           (usable    (- box-width 16)))
      (is (< (measured-width (subseq *sample-text* 0 4))
             usable
             (measured-width (subseq *sample-text* 0 5)))
          "test setup: the box must admit exactly four characters")
      (let ((str (boxes:string-in-width *sample-text* box-width)))
        (is (string= (subseq *sample-text* 0 4) str))
        (is (<= (measured-width str) usable))))))

(test string-in-width-reports-size-of-returned-string
  "The width and height returned describe the string that is returned."
  (with-cairo-context
    (multiple-value-bind (str width height)
        (boxes:string-in-width *sample-text*
                               (box-width-admitting *sample-text* 4))
      (is (equal (measured-extents str) (cons width height))))))

;; BUG #4 FIX: empty text now returns a real height (*DEFAULT-LINE-HEIGHT*)
;; instead of NIL, so the contract "HEIGHT is always usable" is asserted, not
;; left to each caller's defensive OR.
(test string-in-width-empty-text-returns-empty-string
  "Empty text gives an empty string (not NIL, so SHOW-TEXT has something to
draw), zero width, and a non-NIL height (*DEFAULT-LINE-HEIGHT*) so callers need
no NIL check."
  (with-cairo-context
    (multiple-value-bind (str width height)
        (boxes:string-in-width "" 200)
      (is (string= "" str))
      (is (eql 0 width))
      (is (eql boxes:*default-line-height* height)))))


;;; ========================= boxes text wrapping ==============================
;;; SPLIT-TEXT-INTO-LINES is pure string logic, so it is tested directly. The
;;; RENDER-NODE-TEXT-WRAP tests need a Cairo context and run under a time limit:
;;; the splitting loop used to never finish on empty text, and a regression
;;; should fail one test rather than hang the whole suite.
(test split-text-short-text-is-one-line
  "Text shorter than the line length stays on one line."
  (is (equal '("abc") (boxes:split-text-into-lines "abc" 10))))

(test split-text-exact-fit-has-no-trailing-empty-line
  "Text that fills its lines exactly gets no extra blank line at the end."
  (is (equal '("abc") (boxes:split-text-into-lines "abc" 3)))
  (is (equal '("abc" "def") (boxes:split-text-into-lines "abcdef" 3))))

(test split-text-remainder-goes-on-the-last-line
  "A shorter remainder becomes the last line."
  (is (equal '("abc" "def" "gh") (boxes:split-text-into-lines "abcdefgh" 3)))
  (is (equal '("a" "b" "c") (boxes:split-text-into-lines "abc" 1))))

(test split-text-empty-text-is-one-empty-line
  "Empty text still occupies a line, and does not loop."
  (is (equal '("") (boxes:split-text-into-lines "" 5))))

(test split-text-rejects-non-positive-line-length
  "A zero or negative line length is an error rather than an endless loop."
  (signals type-error (boxes:split-text-into-lines "abc" 0))
  (signals type-error (boxes:split-text-into-lines "abc" -1))
  (signals type-error (boxes:split-text-into-lines "" 0)))

(defun lines-well-formed-p (text line-length)
  "True when the lines reassemble to TEXT, all but the last are full, the last is
non-empty, and there are exactly as many lines as needed."
  (let ((lines (boxes:split-text-into-lines text line-length)))
    (and (string= text (apply #'concatenate 'string lines))
         (every (lambda (l) (= line-length (length l))) (butlast lines))
         (<= 1 (length (car (last lines))) line-length)
         (= (ceiling (length text) line-length) (length lines)))))

(test split-text-lines-are-well-formed
  "Reassembly, full lines and line count hold for many text and line lengths."
  (let ((bad (loop for text in '("a" "abc" "abcdef" "abcdefg" "abcdefghijkl")
                   append (loop for n in '(1 2 3 5 12 20)
                                unless (lines-well-formed-p text n)
                                  collect (list text n)))))
    (is (null bad) "badly split (text line-length) pairs: ~S" bad)))

(defun wrap-test-node (text width)
  "A node-text with absolute coordinates (0 0), ready for RENDER-NODE-TEXT-WRAP."
  (let ((node (make-instance 'boxes:node-text
                             :text text :width width :height 0 :color "gray")))
    (setf (boxes:coordinates-absolute node)
          (boxes:make-coordinates-absolute 0 0))
    node))

(test render-node-text-wrap-fitting-text-is-one-line-high
  "Text that fits on one line gives a node one line high, with no blank second line."
  (with-cairo-context
    (with-time-limit (3)
      (let ((node (wrap-test-node "abc" 10000)))
        (boxes::update-wrapped-height node)
        (is (= (+ 2 (cdr (measured-extents "abc")))
               (boxes:height node)))
        (boxes::render-node-text-wrap node)))))

(test render-node-text-wrap-height-matches-the-number-of-lines
  "Text that needs exactly two lines gives a node two lines high."
  (with-cairo-context
    (with-time-limit (3)
      (let ((node (wrap-test-node "abcdefgh"
                                  (box-width-admitting "abcdefgh" 4))))
        (boxes::update-wrapped-height node)
        (is (= (* 2 (+ 2 (cdr (measured-extents "abcd"))))
               (boxes:height node)))
        (boxes::render-node-text-wrap node)))))

(test render-node-text-wrap-empty-text-terminates
  "Empty text finishes, as one empty line at the default line height of 20."
  (with-cairo-context
    (with-time-limit (3)
      (let ((node (wrap-test-node "" 100)))
        (boxes::update-wrapped-height node)
        (is (= 22 (boxes:height node)))
        (boxes::render-node-text-wrap node)))))


;;; ========================= boxes node-left and node-up ======================
;;; node-left lays children out right to left: the first child sits at the right
;;; edge and each later child goes to its left. node-up is the vertical
;;; equivalent: the first child sits at the bottom and later children stack
;;; above it. ADD-CHILD places each child as it is added, using the container's
;;; declared size; GROW, which ADD-CHILDREN calls last, then resizes the
;;; container to its content and repositions every child.
(defun left-fixture ()
  "A node-left at (10 20) holding a 40x30 and a 60x50 child, with absolute
coordinates computed. Returns (values row c1 c2)."
  (let ((row (boxes:make-node-left 10 20 0 0 "gray"))
        (c1  (boxes:make-node-down 0 0 40 30 "red"))
        (c2  (boxes:make-node-down 0 0 60 50 "green")))
    (boxes:add-children row (list c1 c2))
    (boxes:absolute-coordinates row)
    (boxes:absolute-coordinates c1)
    (boxes:absolute-coordinates c2)
    (values row c1 c2)))

(defun hovered-nodes (x y &rest nodes)
  "The members of NODES that MOUSE-OVER-P reports for a mouse at (X . Y)."
  (setf (boxes:mouse-position boxes:*model*) (cons x y))
  (remove-if-not #'boxes:mouse-over-p nodes))

;;; ------------------------------- node-left ----------------------------------
(test node-left-layout-sizing-and-positions
  "Width is the sum of the children, height the tallest; the first child is rightmost."
  (multiple-value-bind (row c1 c2) (left-fixture)
    (is (= 100 (boxes:width row)))
    (is (= 50 (boxes:height row)))
    (is (= 60 (boxes:x (boxes:coordinates-relative c1))))
    (is (= 0  (boxes:x (boxes:coordinates-relative c2))))
    (is (= 0  (boxes:y (boxes:coordinates-relative c1))))
    (is (= 0  (boxes:y (boxes:coordinates-relative c2))))
    ;; absolute = the row's own position (10 20) plus the relative position
    (is (= 70 (boxes:x (boxes:coordinates-absolute c1))))
    (is (= 10 (boxes:x (boxes:coordinates-absolute c2))))
    (is (= 20 (boxes:y (boxes:coordinates-absolute c1))))
    (is (= 20 (boxes:y (boxes:coordinates-absolute c2))))))

(test node-left-three-children-accumulate-from-the-right
  "With three children each one lands to the left of everything added before it."
  (let ((row (boxes:make-node-left 0 0 0 0 "gray"))
        (c1  (boxes:make-node-down 0 0 10 5  "red"))
        (c2  (boxes:make-node-down 0 0 20 15 "green"))
        (c3  (boxes:make-node-down 0 0 30 10 "blue")))
    (boxes:add-children row (list c1 c2 c3))
    (is (= 60 (boxes:width row)))
    (is (= 15 (boxes:height row)))
    (is (equal '(50 30 0)
               (mapcar (lambda (c) (boxes:x (boxes:coordinates-relative c)))
                       (list c1 c2 c3))))))

(test node-left-add-child-places-children-from-the-right-edge
  "Without GROW, children are placed against the container's declared right edge."
  (let ((row (boxes:make-node-left 0 0 100 40 "gray"))
        (c1  (boxes:make-node-down 0 0 30 10 "red"))
        (c2  (boxes:make-node-down 0 0 20 10 "green"))
        (c3  (boxes:make-node-down 0 0 10 10 "blue")))
    (boxes:add-child row c1)
    (boxes:add-child row c2)
    (boxes:add-child row c3)
    (is (equal '(70 50 40)
               (mapcar (lambda (c) (boxes:x (boxes:coordinates-relative c)))
                       (list c1 c2 c3))))
    (is (eq row (boxes:parent c1)))
    (is (equal (list c1 c2 c3) (boxes:children row)))))

(test node-left-grow-shrinks-container-to-its-content
  "ADD-CHILDREN replaces the declared size and the provisional positions."
  (let ((row (boxes:make-node-left 0 0 100 40 "gray"))
        (c1  (boxes:make-node-down 0 0 30 10 "red"))
        (c2  (boxes:make-node-down 0 0 20 10 "green")))
    (boxes:add-children row (list c1 c2))
    (is (= 50 (boxes:width row)))
    (is (= 10 (boxes:height row)))
    (is (= 20 (boxes:x (boxes:coordinates-relative c1))))
    (is (= 0  (boxes:x (boxes:coordinates-relative c2))))))

(test node-left-hit-testing-picks-the-deepest-box
  "A point over a child hits the child; a point over bare container hits the container."
  (let ((boxes:*model* (boxes:make-model)))
    (multiple-value-bind (row c1 c2) (left-fixture)
      ;; c2 spans x 10-70, y 20-70; c1 spans x 70-110, y 20-50
      (is (equal (list c2)  (hovered-nodes 60 30 row c1 c2)))
      (is (equal (list c1)  (hovered-nodes 90 30 row c1 c2)))
      ;; below the shorter c1 but inside the row
      (is (equal (list row) (hovered-nodes 90 60 row c1 c2)))
      ;; outside everything
      (is (null (hovered-nodes 200 200 row c1 c2))))))

;;; -------------------------------- node-up -----------------------------------
(defun up-fixture ()
  "A node-up at (10 20) holding a 40x30 and a 60x50 child, with absolute
coordinates computed. Returns (values column c1 c2)."
  (let ((column (boxes:make-node-up 10 20 0 0 "gray"))
        (c1     (boxes:make-node-down 0 0 40 30 "red"))
        (c2     (boxes:make-node-down 0 0 60 50 "green")))
    (boxes:add-children column (list c1 c2))
    (boxes:absolute-coordinates column)
    (boxes:absolute-coordinates c1)
    (boxes:absolute-coordinates c2)
    (values column c1 c2)))

(test node-up-layout-sizing-and-positions
  "Height is the sum of the children, width the widest; the first child is at the bottom."
  (multiple-value-bind (column c1 c2) (up-fixture)
    (is (= 60 (boxes:width column)))
    (is (= 80 (boxes:height column)))
    (is (= 50 (boxes:y (boxes:coordinates-relative c1))))
    (is (= 0  (boxes:y (boxes:coordinates-relative c2))))
    (is (= 0  (boxes:x (boxes:coordinates-relative c1))))
    (is (= 0  (boxes:x (boxes:coordinates-relative c2))))
    ;; absolute = the column's own position (10 20) plus the relative position
    (is (= 10 (boxes:x (boxes:coordinates-absolute c1))))
    (is (= 10 (boxes:x (boxes:coordinates-absolute c2))))
    (is (= 70 (boxes:y (boxes:coordinates-absolute c1))))
    (is (= 20 (boxes:y (boxes:coordinates-absolute c2))))))

(test node-up-three-children-stack-from-the-bottom
  "With three children each one lands above everything added before it."
  (let ((column (boxes:make-node-up 0 0 0 0 "gray"))
        (c1     (boxes:make-node-down 0 0 5  10 "red"))
        (c2     (boxes:make-node-down 0 0 25 20 "green"))
        (c3     (boxes:make-node-down 0 0 15 30 "blue")))
    (boxes:add-children column (list c1 c2 c3))
    (is (= 25 (boxes:width column)))
    (is (= 60 (boxes:height column)))
    (is (equal '(50 30 0)
               (mapcar (lambda (c) (boxes:y (boxes:coordinates-relative c)))
                       (list c1 c2 c3))))))

(test node-up-add-child-places-children-from-the-bottom-edge
  "Without GROW, children are placed against the container's declared bottom edge."
  (let ((column (boxes:make-node-up 0 0 40 100 "gray"))
        (c1     (boxes:make-node-down 0 0 10 30 "red"))
        (c2     (boxes:make-node-down 0 0 10 20 "green"))
        (c3     (boxes:make-node-down 0 0 10 10 "blue")))
    (boxes:add-child column c1)
    (boxes:add-child column c2)
    (boxes:add-child column c3)
    (is (equal '(70 50 40)
               (mapcar (lambda (c) (boxes:y (boxes:coordinates-relative c)))
                       (list c1 c2 c3))))
    (is (eq column (boxes:parent c1)))
    (is (equal (list c1 c2 c3) (boxes:children column)))))

(test node-up-grow-shrinks-container-to-its-content
  "ADD-CHILDREN replaces the declared size and the provisional positions."
  (let ((column (boxes:make-node-up 0 0 40 100 "gray"))
        (c1     (boxes:make-node-down 0 0 10 30 "red"))
        (c2     (boxes:make-node-down 0 0 20 20 "green")))
    (boxes:add-children column (list c1 c2))
    (is (= 20 (boxes:width column)))
    (is (= 50 (boxes:height column)))
    (is (= 20 (boxes:y (boxes:coordinates-relative c1))))
    (is (= 0  (boxes:y (boxes:coordinates-relative c2))))))

(test node-up-hit-testing-picks-the-deepest-box
  "A point over a child hits the child; a point over bare container hits the container."
  (let ((boxes:*model* (boxes:make-model)))
    (multiple-value-bind (column c1 c2) (up-fixture)
      ;; c2 spans x 10-70, y 20-70; c1 spans x 10-50, y 70-100
      (is (equal (list c2)     (hovered-nodes 30 40 column c1 c2)))
      (is (equal (list c1)     (hovered-nodes 30 90 column c1 c2)))
      ;; right of the narrower c1 but inside the column
      (is (equal (list column) (hovered-nodes 60 90 column c1 c2)))
      ;; outside everything
      (is (null (hovered-nodes 200 200 column c1 c2))))))

;;; ------------------------- empty containers (all four) ----------------------
(test empty-containers-have-zero-size
  "A container with no children has width 0 and height 0, never NIL."
  (dolist (maker '(boxes:make-node-right boxes:make-node-left
                   boxes:make-node-down  boxes:make-node-up))
    (let ((box (funcall maker 5 5 10 10 "gray")))
      (boxes:add-children box '())
      (is (eql 0 (boxes:width box))
          "~S: width after adding no children is ~S" maker (boxes:width box))
      (is (eql 0 (boxes:height box))
          "~S: height after adding no children is ~S" maker (boxes:height box)))))

;;; ========================= gui-color additional tests =======================
(test set-rgba-applies-cached-color
  "SET-RGBA parses and applies a valid color without error."
  (with-cairo-context
    (gui-color:clear-rgba-cache)
    (is-true (progn (gui-color:set-rgba "blue") t))
    (is (not (null (gethash "blue" gui-color::*rgba-cache*))))))

;;; ========================= gui-window additional tests ======================
(test steal-focus-harmless-when-no-gir-window
  "STEAL-FOCUS is a safe no-op when GIR-WINDOW is NIL."
  (let ((win (make-instance 'gui-window:lisp-window :gir-window nil)))
    (is-true (progn (gui-window:steal-focus win) t))))

(test window-resize-ignores-unregistered-window
  "WINDOW-RESIZE does not error when the window is not registered in *LISP-APP*."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window)))
      (is-true (progn (gui-window:window-resize 320 240 win) t))
      (is (null (gui-window:dimensions win))))))

;;; ========================= gui-menu additional tests ========================
(test prepare-section-and-build-items
  "PREPARE-SECTION and BUILD-ITEMS construct valid GIO menu structures."
  (let* ((item (gio:make-menu-item :label "Open" :detailed-action "app.open"))
         (section-model (gui-menu:build-items item))
         (section (gui-menu:prepare-section "File" section-model)))
    (is-true (not (null section-model)))
    (is-true (not (null section)))))

(test prepare-item-radio-sets-action-and-target
  "PREPARE-ITEM-RADIO creates a menu item targeting the expected action."
  (let* ((menu (gio:make-menu))
         (item (gui-menu:prepare-item-radio nil nil menu "Fast" "speed" "fast")))
    (is-true (gui-menu::%menu-item-p item))))

;;; ========================= gui-window-gtk clipboard & focus =================
(test clipboard-helpers-safe-without-active-display
  "Clipboard helpers handle missing *LISP-APP* / active GTK display gracefully."
  (let ((gui-app:*lisp-app* nil)
        (received :not-called))
    (is (string= "hello" (gui-window-gtk:clipboard-set-text "hello")))
    (gui-window-gtk:clipboard-read-text (lambda (txt) (setf received txt)))
    (is (null received))))

(test window-creation-from-simulation-sets-lisp-window-focus
  "CURRENT-FOCUS stores the LISP-WINDOW instance, matching %SET-CURRENT-FOCUS."
  (with-fresh-app
    (let ((win (make-instance 'gui-window:lisp-window)))
      (gui-window-gtk:window-creation-from-simulation :sim-focus-obj win)
      (is (eq win (gui-app:current-focus gui-app:*lisp-app*)))
      (is-true (gui-app:current-focus-window gui-app:*lisp-app* win)))))

(test window-creation-from-menu-sets-lisp-window-focus
      "WINDOW-CREATION-FROM-MENU stores the LISP-WINDOW instance in CURRENT-FOCUS."
      (with-fresh-app
          (let ((win (make-instance 'gui-window:lisp-window)))
            (gui-window-gtk:window-creation-from-menu :menu-win nil win)
            (is (eq win (gui-app:current-focus gui-app:*lisp-app*)))
            (is-true (gui-app:current-focus-window gui-app:*lisp-app* win)))))

;;; ========================= boxes rendering & edge cases =====================
(test render-box-and-node-character-with-hover-frame
  "RENDER draws boxes and characters, including hover frame when hovered."
  (with-cairo-context
    (let* ((boxes:*model* (boxes:make-model))
           (box (boxes:make-node 10 10 50 40 "red"))
           (ch (make-instance 'boxes:node-character
                              :coordinates-relative (boxes:make-coordinates-relative 70 10)
                              :width 20
                              :height 20
                              :color "white"
                              :bchar #\A)))
      (setf (boxes:mouse-position boxes:*model*) '(20 . 20))
      (is-true (progn (boxes:render box) t))
      (is-true (progn (boxes:render ch) t)))))

(test render-node-text-truncate-and-wrap-modes
  "RENDER handles both :TRUNCATE and :WRAP modes and rejects unknown wrap modes."
  (with-cairo-context
    (let ((trunc-node (make-instance 'boxes:node-text
                                     :coordinates-relative (boxes:make-coordinates-relative 0 0)
                                     :width 120
                                     :height 30
                                     :color "white"
                                     :text "hello world"
                                     :wrap 'truncate))
          (wrap-node (make-instance 'boxes:node-text
                                    :coordinates-relative (boxes:make-coordinates-relative 0 40)
                                    :width 120
                                    :height 40
                                    :color "white"
                                    :text "hello world"
                                    :wrap 'boxes:wrap))
          (bad-node (make-instance 'boxes:node-text
                                   :coordinates-relative (boxes:make-coordinates-relative 0 80)
                                   :width 120
                                   :height 30
                                   :color "white"
                                   :text "hello"
                                   :wrap 'invalid-mode)))
      (is-true (progn (boxes:render trunc-node) t))
      (is-true (progn (boxes:render wrap-node) t))
      (signals error (boxes:render bad-node)))))

(test box-nil-model-hit-testing
  "MOUSE-OVER-P safely returns NIL when *MODEL* is NIL."
  (let ((boxes:*model* nil)
        (b (boxes:make-node 0 0 20 20 "gray")))
    (is-false (boxes:mouse-over-p b))))

;;; ========================= damage & partial redraw ========================
(test redraw-canvas-passes-normalized-damage-rects-in-simulation
  "REDRAW-CANVAS normalizes plist/list rects, drops invalid ones, and binds *LAST-DAMAGE-RECTS*."
  (with-fresh-app
    (let* ((win (make-instance 'gui-window:lisp-window))
           (seen-rects :not-set)
           (gui-app:*client*
             (make-instance 'gui-app:client
                            :draw (lambda (w)
                                    (declare (ignore w))
                                    (setf seen-rects gui-drawing:*last-damage-rects*)))))
      (gui-window-gtk:window-creation-from-simulation :dmg-win win)
      (gui-window:window-resize 200 100 win)

      ;; Full redraw leaves *last-damage-rects* NIL
      (gui-window:redraw-canvas win)
      (is (null seen-rects))

      ;; Mixed valid plist, valid 4-list, and invalid zero/negative rects
      (gui-window:redraw-canvas win nil
                                :damage-rects '((:x 10 :y 20 :w 30 :h 40)
                                                (5 6 15 25)
                                                (:x 0 :y 0 :w 0 :h 10)
                                                (-1 0 10 -5)))
      (is (equal '((:x 10 :y 20 :w 30 :h 40)
                   (:x 5 :y 6 :w 15 :h 25))
                 seen-rects))

      ;; When all supplied rects are invalid, falls back to full redraw (NIL)
      (gui-window:redraw-canvas win nil :damage-rects '((0 0 0 0)))
      (is (null seen-rects)))))

(test note-pending-clear-and-flush-damage-hooks
  "NOTE-DAMAGE queues valid rects, PENDING-DAMAGE copies them, CLEAR-DAMAGE resets,
  and FLUSH-DAMAGE consumes and dispatches them to REDRAW-CANVAS."
  (with-fresh-app
    (let* ((win (make-instance 'gui-window:lisp-window))
           (draw-log '())
           (gui-app:*client*
             (make-instance 'gui-app:client
                            :draw (lambda (w)
                                    (declare (ignore w))
                                    (push gui-drawing:*last-damage-rects* draw-log)))))
      (gui-window-gtk:window-creation-from-simulation :queue-win win)
      (gui-window:window-resize 200 100 win)

      ;; Single plist and single 4-tuple rect
      (gui-window:note-damage win '(:x 1 :y 2 :w 3 :h 4))
      (gui-window:note-damage win '(10 20 30 40))
      (is (equal '((:x 1 :y 2 :w 3 :h 4)
                   (:x 10 :y 20 :w 30 :h 40))
                 (gui-window:pending-damage win)))

      ;; CLEAR-DAMAGE empties queue without redrawing
      (gui-window:clear-damage win)
      (is (null (gui-window:pending-damage win)))
      (is (null draw-log))

      ;; Queue list of rects and FLUSH-DAMAGE consumes + passes them once
      (gui-window:note-damage win '((:x 2 :y 4 :w 8 :h 16)
                                    (20 30 40 50)))
      (gui-window:flush-damage win)
      (is (null (gui-window:pending-damage win)))
      (is (equal '(((:x 2 :y 4 :w 8 :h 16)
                    (:x 20 :y 30 :w 40 :h 50)))
                 draw-log))

      ;; Subsequent FLUSH-DAMAGE with empty queue does a full redraw (NIL rects)
      (gui-window:flush-damage win)
      (is (equal '(nil ((:x 2 :y 4 :w 8 :h 16)
                        (:x 20 :y 30 :w 40 :h 50)))
                 draw-log)))))

(test with-damage-clip-restricts-drawing-to-valid-rects
  "WITH-DAMAGE-CLIP clips Cairo output to valid damage rects on an active context
  and runs BODY untouched when no context or no valid rects are present."
  ;; Outside any Cairo context, BODY still executes cleanly
  (let ((ran-outside nil))
    (gui-drawing:with-damage-clip ('((:x 0 :y 0 :w 50 :h 50)))
      (setf ran-outside t))
    (is-true ran-outside))

  ;; Inside a Cairo context, only pixels inside the clipped damage rect are painted
  (with-cairo-context
    (gui-color:set-rgba "white")
    (cairo:rectangle 0 0 200 100)
    (cairo:fill-path)
    (gui-drawing:with-damage-clip ('((:x 10 :y 10 :w 20 :h 20)
                                     (:x 0 :y 0 :w 0 :h 50)))
      (gui-color:set-rgba "red")
      (cairo:rectangle 0 0 200 100)
      (cairo:fill-path))
    ;; Spot-check a point inside clip vs outside clip via surface pixels
    (let* ((surf (cairo:get-target cairo:*context*))
           (data (cairo:image-surface-get-data surf))
           (stride (cairo:image-surface-get-stride surf))
           (inside-idx (+ (* 15 stride) (* 15 4)))
           (outside-idx (+ (* 50 stride) (* 100 4))))
      ;; Inside (15, 15): red channel clearly elevated
      (is (> (aref data (+ inside-idx 2)) 128))
      ;; Outside (100, 50): stays near white
      (is (> (aref data outside-idx) 128))
      (is (> (aref data (+ outside-idx 1)) 128))
      (is (> (aref data (+ outside-idx 2)) 128)))))

(test damage-rect-helpers-exact-behavior
  "Verify normalize-damage-rect, normalize-damage-rects, expand-damage-rect,
  clamp-damage-rect, bounding-damage-rect, and active-damage-rects-for-window."
  (let ((r1 '(:x 10 :y 20 :w 30 :h 40))
        (r2 '(:x 25 :y 35 :w 20 :h 15)))
    ;; normalize-damage-rect
    (is (equal '(:x 10 :y 20 :w 30 :h 40)
               (gui-drawing:normalize-damage-rect r1)))
    (is (equal '(:x 10 :y 20 :w 30 :h 40)
               (gui-drawing:normalize-damage-rect '(10 20 30 40))))
    (is (equal '(:x 0 :y 20 :w 30 :h 40)
               (gui-drawing:normalize-damage-rect '(:x 0 :y 20 :w 30 :h 40))))
    (is-false (gui-drawing:normalize-damage-rect '(:y 20 :w 30 :h 40)))
    (is-false (gui-drawing:normalize-damage-rect '(:x 10 :y 20 :w 0 :h 40)))
    (is-false (gui-drawing:normalize-damage-rect '(:x 10 :y 20 :w 30 :h -5)))
    (is-false (gui-drawing:normalize-damage-rect '(10 20 0 40)))
    (is-false (gui-drawing:normalize-damage-rect '(1 2 3)))
    (is-false (gui-drawing:normalize-damage-rect nil))

    ;; normalize-damage-rects
    (is (equal '((:x 10 :y 20 :w 30 :h 40)
                 (:x 1 :y 2 :w 3 :h 4))
               (gui-drawing:normalize-damage-rects
                (list r1 '(:x 0 :y 0 :w -1 :h 10) '(1 2 3 4) nil))))
    (is-false (gui-drawing:normalize-damage-rects nil))
    (is-false (gui-drawing:normalize-damage-rects '((:x 0 :y 0 :w 0 :h 5))))

    ;; expand-damage-rect (symmetric default & distinct pad-x/pad-y & shrink-to-nil)
    (is (equal '(:x 6 :y 16 :w 38 :h 48)
               (gui-drawing:expand-damage-rect r1 4)))
    (is (equal '(:x 5 :y 18 :w 40 :h 44)
               (gui-drawing:expand-damage-rect r1 5 2)))
    (is (equal r1
               (gui-drawing:expand-damage-rect r1 0)))
    (is-false (gui-drawing:expand-damage-rect '(:x 10 :y 10 :w 6 :h 6) -10))
    (signals type-error (gui-drawing:expand-damage-rect r1 :bad))

    ;; clamp-damage-rect
    (is (equal '(:x 0 :y 10 :w 45 :h 50)
               (gui-drawing:clamp-damage-rect '(:x -5 :y 10 :w 50 :h 50) 100 100)))
    (is (equal '(:x 80 :y 80 :w 20 :h 20)
               (gui-drawing:clamp-damage-rect '(:x 80 :y 80 :w 50 :h 50) 100 100)))
    (is-false (gui-drawing:clamp-damage-rect '(:x 120 :y 10 :w 20 :h 20) 100 100))
    (is-false (gui-drawing:clamp-damage-rect '(:x 10 :y 120 :w 20 :h 20) 100 100))
    (is-false (gui-drawing:clamp-damage-rect '(:x 10 :y 10 :w 20 :h 20) 0 100))
    (signals type-error (gui-drawing:clamp-damage-rect r1 :bad 100))

    ;; bounding-damage-rect
    (is (equal '(:x 10 :y 20 :w 35 :h 40)
               (gui-drawing:bounding-damage-rect (list r1 r2))))
    (is (equal r1
               (gui-drawing:bounding-damage-rect (list r1))))
    (is-false (gui-drawing:bounding-damage-rect nil))

    ;; active-damage-rects-for-window
    (let ((win (make-instance 'gui-window:lisp-window
                              :active-damage-rects '((:x 2 :y 3 :w 4 :h 5))))
          (gui-drawing:*last-damage-rects* '((:x 9 :y 9 :w 9 :h 9))))
      (is (equal '((:x 2 :y 3 :w 4 :h 5))
                 (gui-drawing:active-damage-rects-for-window win)))
      (is (equal '((:x 9 :y 9 :w 9 :h 9))
                 (gui-drawing:active-damage-rects-for-window nil))))))

;;; ========================= gui-drawing damage lookup =======================
;;; Regression tests for the bug where ACTIVE-DAMAGE-RECTS-FOR-WINDOW used OR
;;; and so treated a window's empty ACTIVE-DAMAGE-RECTS ('() = full redraw) as
;;; "no value" and fell through to a stale *LAST-DAMAGE-RECTS* from a previous
;;; draw pass. Both callers (%DRAW-FUNC in the GTK path, SIMULATE-DRAW-FUNC in
;;; the headless path) had the same OR in their *LAST-DAMAGE-RECTS* bindings.

(test active-damage-rects-for-window-prefers-window-slot-even-when-empty
  "An empty ACTIVE-DAMAGE-RECTS on a window means full redraw, not stale fallback."
  (let ((win (make-instance 'gui-window:lisp-window))
        (gui-drawing:*last-damage-rects* '((:x 1 :y 2 :w 3 :h 4))))
    ;; Window with no active damage: must return '(), NOT the stale rects.
    (is (null (gui-drawing:active-damage-rects-for-window win)))
    ;; Window with explicit active damage: that value, not the stale rects.
    (setf (gui-window:active-damage-rects win) '((:x 7 :y 8 :w 9 :h 10)))
    (is (equal '((:x 7 :y 8 :w 9 :h 10))
               (gui-drawing:active-damage-rects-for-window win)))
    ;; No window: fall back to *LAST-DAMAGE-RECTS*.
    (is (equal '((:x 1 :y 2 :w 3 :h 4))
               (gui-drawing:active-damage-rects-for-window nil)))))

(test simulate-draw-func-full-redraw-ignores-stale-last-damage-rects
  "Simulating a draw on a window with no active damage passes NIL rects to the client,
even when *LAST-DAMAGE-RECTS* is bound to stale rects from a previous pass."
  (with-fresh-app
    (let* ((win (make-instance 'gui-window:lisp-window))
           (seen :not-called)
           (gui-app:*client*
             (make-instance 'gui-app:client
                            :draw (lambda (w)
                                    (declare (ignore w))
                                    (setf seen gui-drawing:*last-damage-rects*))))
           (gui-drawing:*last-damage-rects* '((:x 9 :y 9 :w 9 :h 9))))
      (gui-window-gtk:window-creation-from-simulation :stale-win win)
      (gui-window:window-resize 100 100 win)
      ;; No active damage on WIN, but a stale *LAST-DAMAGE-RECTS* is bound.
      ;; The draw must see NIL (full redraw), not the stale rects. With the
      ;; old OR-based code SEEN would be '((:x 9 :y 9 :w 9 :h 9)).
      (gui-drawing:simulate-draw-func win)
      (is (null seen)))))

;;; ========================== file dialog =====================================
(test file-dialog-nil-file-triggers-cancel
      "%FINISH-FILE-DIALOG-SELECTION calls ON-CANCEL when FILE is NIL."
      (let ((cancelled nil)
            (selected nil))
        (gui-window-gtk::%finish-file-dialog-selection
         nil
         (lambda (val) (setf selected val))
         (lambda (val) (setf cancelled val)))
        (is (null selected))
        (is (equal (gui-window-gtk::closed-value) cancelled))))

;;; ============================ ancestor coordinates ==========================
(test nested-hit-testing-updates-ancestor-coordinates
  "MOUSE-OVER-P / UNDER-MOUSE-P reflects ancestor position changes on nested boxes."
  (let* ((boxes:*model* (boxes:make-model))
         (root (boxes:make-node-right 10 20 100 100 "gray"))
         (mid (boxes:make-node-down 5 5 50 50 "blue"))
         (leaf (boxes:make-node 10 10 20 20 "red")))
    (boxes:add-child root mid)
    (boxes:add-child mid leaf)
    ;; ADD-CHILD sets relative coords to (0 . 0) for each single child;
    ;; initial leaf abs coords: (10 . 20), size 20x20 -> x 10..30, y 20..40.
    (setf (boxes:mouse-position boxes:*model*) '(15 . 25))
    (is-true (boxes:mouse-over-p leaf))

    ;; Move root without manually calling ABSOLUTE-COORDINATES on ancestors first
    (setf (boxes:coordinates-relative root) (boxes:make-coordinates-relative 100 200))
    ;; Old spot should no longer hit leaf; new spot (100..120, 200..220) should
    (is-false (boxes:mouse-over-p leaf))
    (setf (boxes:mouse-position boxes:*model*) '(110 . 210))
    (is-true (boxes:mouse-over-p leaf))))

(test render-nil-color-and-uncomputed-absolute-coordinates
  "RENDER handles NIL box color and computes coordinates-absolute automatically."
  (with-cairo-context
    (let ((txt (make-instance 'boxes:node-text
                              :coordinates-relative (boxes:make-coordinates-relative 10 20)
                              :width 120
                              :height 30
                              :color nil
                              :text "hi"
                              :wrap 'truncate))
          (ch (make-instance 'boxes:node-character
                             :coordinates-relative (boxes:make-coordinates-relative 15 25)
                             :width 20
                             :height 20
                             :color nil
                             :bchar #\X)))
      (is-true (progn (boxes:render txt) t))
      (is-true (progn (boxes:render ch) t))
      (is (= 10 (boxes:x (boxes:coordinates-absolute txt))))
      (is (= 25 (boxes:y (boxes:coordinates-absolute ch)))))))

(test nested-containers-grow-children-before-parent-sizes
      "GROW on a parent container grows child containers so outer dimensions reflect nested children."
      (let* ((outer (boxes:make-node-right 0 0 0 0 "gray"))
             (col1 (boxes:make-node-down 0 0 0 0 "red"))
             (col2 (boxes:make-node-down 0 0 0 0 "green"))
             (leaf1 (boxes:make-node-auto 20 15 "white"))
             (leaf2 (boxes:make-node-auto 20 25 "white"))
             (leaf3 (boxes:make-node-auto 35 10 "white")))
        (setf (boxes:children col1) (list leaf1 leaf2))
        (setf (boxes:parent leaf1) col1
              (boxes:parent leaf2) col1)
        (setf (boxes:children col2) (list leaf3))
        (setf (boxes:parent leaf3) col2)
        (boxes:add-children outer (list col1 col2))
        ;; col1 -> 20x40, col2 -> 35x10 => outer -> (20+35)x40 = 55x40
        (is (= 55 (boxes:width outer)))
        (is (= 40 (boxes:height outer)))))

(test render-frame-guards-missing-dimensions-and-coords
      "RENDER-FRAME safely skips drawing when width, height, or coordinates-absolute is missing."
      (with-cairo-context
          (let ((box (boxes:make-node 10 20 30 40 "gray")))
            (boxes:absolute-coordinates box)
            (is-true (progn (boxes:render-frame box) t))

            (setf (boxes:width box) nil)
            (is-true (progn (boxes:render-frame box) t))

            (setf (boxes:width box) 30
                  (boxes:height box) nil)
            (is-true (progn (boxes:render-frame box) t))

            (slot-makunbound box 'boxes:coordinates-absolute)
            (is-true (progn (boxes:render-frame box) t)))))
