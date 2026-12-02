(in-package #:clops-gui-tests)

(def-suite clops-gui-suite
  :description "Headless unit tests for clops-gui.")

(in-suite clops-gui-suite)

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
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app nil))
         (win (make-instance 'gui-window:lisp-window)))
    (gui-window-gtk:window-creation-from-simulation :sim-win win)
    (is (eq win (gui-app:window-get gui-app:*lisp-app* :sim-win)))
    (is (gui-app:current-focus-window gui-app:*lisp-app* win))

    (gui-window:window-resize 640 480 win)
    (is (equal '(640 . 480) (gui-window:dimensions win)))

    (gui-app:mouse-motion-enter win 12 34)
    (is (equal '(12 . 34) (gui-app:mouse-coordinates gui-app:*lisp-app*)))
    (is (gui-app:current-motion-window-p gui-app:*lisp-app* win))

    (gui-app:mouse-button-pressed 1)
    (is (= 1 (gui-app:mouse-button gui-app:*lisp-app*)))
    (gui-app:mouse-button-released 1)
    (is (= 0 (gui-app:mouse-button gui-app:*lisp-app*)))

    (gui-app:mouse-motion-leave)
    (is (null (gui-app:mouse-coordinates gui-app:*lisp-app*)))

    (gui-app:window-remove gui-app:*lisp-app* :sim-win)
    (is (null (gui-app:window-get gui-app:*lisp-app* :sim-win)))))

;;; ========================= gui-app mouse buttons ============================
;;; The app tracks the SET of buttons currently held, most recent first.
;;; MOUSE-BUTTON is the legacy numeric view: the sum of the held buttons.
(defmacro with-fresh-app (&body body)
  `(let ((gui-app:*lisp-app* (gui-app:make-lisp-app nil)))
     ,@body))

(defun held-buttons ()
  "Held buttons in ascending order, so tests do not depend on press order."
  (sort (copy-list (gui-app:mouse-buttons gui-app:*lisp-app*)) #'<))

(defun current-mouse-button ()
  (gui-app:mouse-button gui-app:*lisp-app*))

(defun button-held-p (button)
  (gui-app:mouse-button-held-p gui-app:*lisp-app* button))

(test mouse-button-initial-state
  "A fresh app has no held buttons."
  (with-fresh-app
    (is (null (gui-app:mouse-buttons gui-app:*lisp-app*)))
    (is (= 0 (current-mouse-button)))
    (is-false (button-held-p 1))))

(test mouse-button-single-press-and-release
  "Each button can be pressed and released on its own."
  (with-fresh-app
    (dolist (b '(1 2 3))
      (gui-app:mouse-button-pressed b)
      (is (equal (list b) (held-buttons)))
      (is-true (button-held-p b))
      (is (= b (current-mouse-button)))
      (gui-app:mouse-button-released b)
      (is (null (held-buttons)))
      (is-false (button-held-p b))
      (is (= 0 (current-mouse-button))))))

(test mouse-button-chord-tracks-each-button
  "Holding two buttons tracks both; releasing one leaves the other held."
  (with-fresh-app
    (gui-app:mouse-button-pressed 2)
    (gui-app:mouse-button-pressed 3)
    (is (equal '(2 3) (held-buttons)))
    (is (= 5 (current-mouse-button)))
    (gui-app:mouse-button-released 3)
    (is (equal '(2) (held-buttons)))
    (is-false (button-held-p 3))
    (is-true (button-held-p 2))
    (gui-app:mouse-button-released 2)
    (is (null (held-buttons)))))

(test mouse-button-primary-press-keeps-held-buttons
  "Pressing button 1 while button 2 is held must not forget button 2."
  (with-fresh-app
    (gui-app:mouse-button-pressed 2)
    (gui-app:mouse-button-pressed 1)
    (is (equal '(1 2) (held-buttons)))
    (gui-app:mouse-button-released 1)
    (is (equal '(2) (held-buttons)))
    (gui-app:mouse-button-released 2)
    (is (null (held-buttons)))
    (is (= 0 (current-mouse-button)))))

(test mouse-button-press-order-does-not-matter
  "The same buttons held in a different order give the same set."
  (with-fresh-app
    (gui-app:mouse-button-pressed 1)
    (gui-app:mouse-button-pressed 2)
    (let ((first-order (held-buttons)))
      (gui-app:mouse-buttons-clear)
      (gui-app:mouse-button-pressed 2)
      (gui-app:mouse-button-pressed 1)
      (is (equal first-order (held-buttons)))
      (is (= 3 (current-mouse-button))))))

(test mouse-button-repeated-press-is-idempotent
  "Pressing a held button again does not pile up; one release clears it."
  (with-fresh-app
    (dotimes (i 3)
      (gui-app:mouse-button-pressed 3))
    (is (equal '(3) (held-buttons)))
    (is (= 3 (current-mouse-button)))
    (gui-app:mouse-button-released 3)
    (is (null (held-buttons)))
    (is (= 0 (current-mouse-button)))))

(test mouse-button-release-of-unheld-button-is-ignored
  "Releasing a button that is not held never changes the state or goes negative."
  (with-fresh-app
    (gui-app:mouse-button-released 1)
    (is (null (held-buttons)))
    (is (= 0 (current-mouse-button)))

    (gui-app:mouse-button-pressed 2)
    (gui-app:mouse-button-released 3)
    (is (equal '(2) (held-buttons)))

    (gui-app:mouse-button-released 2)
    (gui-app:mouse-button-released 2)
    (is (null (held-buttons)))
    (is (= 0 (current-mouse-button)))))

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
    (is (null (held-buttons)))
    (is (= 0 (current-mouse-button)))))

;;; ========================= gui-window-gtk focus =============================
(test focus-leave-clears-held-buttons-and-focus
  "Losing focus drops held buttons and the focused window, then notifies the client."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app nil))
         (win (make-instance 'gui-window:lisp-window))
         (received nil)
         (buttons-seen-by-client :not-called)
         (gui-events:*client-fn-process-event*
           (lambda (w event args)
             (setf received (list w event args)
                   buttons-seen-by-client
                   (gui-app:mouse-buttons gui-app:*lisp-app*)))))
    (gui-window-gtk:window-creation-from-simulation :focus-win win)
    (is-true (gui-app:current-focus-window gui-app:*lisp-app* win))
    (gui-app:mouse-button-pressed 1)
    (gui-app:mouse-button-pressed 2)

    (gui-window-gtk::window-focus-left win)

    (is (null (gui-app:mouse-buttons gui-app:*lisp-app*)))
    (is (= 0 (gui-app:mouse-button gui-app:*lisp-app*)))
    (is (null (gui-app:current-focus gui-app:*lisp-app*)))
    (is-false (gui-app:current-focus-window gui-app:*lisp-app* win))
    ;; the client is told, and already sees the cleared state
    (is (equal (list win :focus-leave nil) received))
    (is (null buttons-seen-by-client))))

(test focus-leave-without-held-buttons-is-harmless
  "Losing focus with nothing held still notifies the client and leaves no buttons."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app nil))
         (win (make-instance 'gui-window:lisp-window))
         (received nil)
         (gui-events:*client-fn-process-event*
           (lambda (w event args)
             (setf received (list w event args)))))
    (gui-window-gtk:window-creation-from-simulation :focus-win win)
    (gui-window-gtk::window-focus-left win)
    (is (null (gui-app:mouse-buttons gui-app:*lisp-app*)))
    (is (equal (list win :focus-leave nil) received))))

;;; ========================= gui-events =======================================
(test gui-events-dispatches-to-client-hook
  "Verify gui-events helpers forward structured events to *client-fn-process-event*."
  (let* ((received nil)
         (gui-events:*client-fn-process-event*
           (lambda (win event args)
             (setf received (list win event args)))))
    (gui-events:de-motion :w1 10 20)
    (is (equal '(:w1 :motion (10 20)) received))

    (gui-events:de-pressed :w1 1 30 40)
    (is (equal '(:w1 :pressed (1 30 40)) received))

    (gui-events:de-resize :w1 800 600)
    (is (equal '(:w1 :resize (800 600)) received))))

;;; ========================= gui-drawing ======================================
(test simulate-draw-func-binds-cairo-context
  "Verify simulate-draw-func creates an active Cairo context and invokes draw hook."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app nil))
         (win (make-instance 'gui-window:lisp-window))
         (drawn-win nil)
         (had-context nil)
         (gui-drawing:*client-fn-draw-objects*
           (lambda (w)
             (setf drawn-win w
                   had-context (not (null cairo:*context*)))
             (gui-color:set-rgba "blue"))))
    (gui-window-gtk:window-creation-from-simulation :draw-win win)
    (gui-window:window-resize 200 100 win)
    (gui-window:redraw-canvas win)
    (is (eq win drawn-win))
    (is-true had-context)))

;;; ========================= boxes ============================================
(test boxes-layout-and-hit-testing
  "Verify node-right/node-down layout sizing, absolute coordinates, and mouse-over-p."
  (let* ((boxes:*model* (boxes::make-model))
         (row (boxes:make-node-right 10 20 0 0 "gray"))
         (c1 (boxes:make-node-down 0 0 40 30 "red"))
         (c2 (boxes:make-node-down 0 0 60 50 "green")))
    (boxes::add-children row (list c1 c2))
    (is (= 100 (boxes:width row)))
    (is (= 50 (boxes:height row)))
    (boxes:absolute-coordinates row)
    (boxes:absolute-coordinates c1)
    (boxes:absolute-coordinates c2)
    (is (= 10 (boxes:x (boxes::coordinates-absolute c1))))
    (is (= 50 (boxes:x (boxes::coordinates-absolute c2))))

    (setf (boxes::mouse-position boxes:*model*) '(60 . 30))
    (is-true (boxes:mouse-over-p c2))
    (is-false (boxes:mouse-over-p c1))
    (is-false (boxes:mouse-over-p row))))
