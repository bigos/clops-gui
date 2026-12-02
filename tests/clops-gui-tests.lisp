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

;;; ========================= boxes string-in-width ============================
;;; STRING-IN-WIDTH returns (values text width height): the leading part of TEXT
;;; that fits in BOX-WIDTH minus a 16px margin, plus its measured size. Widths
;;; depend on the installed font, so these tests measure text with the same
;;; Cairo calls instead of hardcoding pixel values.
(defparameter *sample-text* "abcdefghijkl"
  "Letters only: spaces have no ink width, so prefixes of this text strictly widen.")

(defmacro with-cairo-context (&body body)
  "Run BODY with a live Cairo context on a small image surface, no window needed."
  (let ((surface (gensym "SURFACE")))
    `(let* ((,surface (cairo:create-image-surface :argb32 200 100))
            (cairo:*context* (cairo:create-context ,surface)))
       ,@body)))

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
        (boxes::string-in-width *sample-text* 10000)
      (is (string= *sample-text* str))
      (is (equal (measured-extents *sample-text*) (cons width height))))))

(test string-in-width-result-is-a-growing-prefix
  "Whatever the box width, the result is a non-empty prefix of the text, and a
wider box never returns less text than a narrower one."
  (with-cairo-context
    (let* ((widths  (loop for w from 0 to 400 by 10 collect w))
           (results (mapcar (lambda (w) (boxes::string-in-width *sample-text* w))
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
      (is (string= "a" (boxes::string-in-width *sample-text* box-width))))))

;;; The next three tests describe the behavior we want. By my reading of the
;;; code they FAIL today: when the text overflows, the loop stops on the first
;;; prefix that is too wide and returns that prefix, paired with the size of the
;;; previous (fitting) prefix. An empty string probably returns NIL.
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
      (let ((str (boxes::string-in-width *sample-text* box-width)))
        (is (string= (subseq *sample-text* 0 4) str))
        (is (<= (measured-width str) usable))))))

(test string-in-width-reports-size-of-returned-string
  "The width and height returned describe the string that is returned."
  (with-cairo-context
    (multiple-value-bind (str width height)
        (boxes::string-in-width *sample-text*
                                (box-width-admitting *sample-text* 4))
      (is (equal (measured-extents str) (cons width height))))))

(test string-in-width-empty-text-returns-empty-string
  "Empty text gives an empty string, not NIL, so SHOW-TEXT has something to draw."
  (with-cairo-context
    (is (equal "" (boxes::string-in-width "" 200)))))

;;; ========================= boxes text wrapping ==============================
;;; SPLIT-TEXT-INTO-LINES is pure string logic, so it is tested directly. The
;;; RENDER-NODE-TEXT-WRAP tests need a Cairo context and run under a time limit:
;;; the splitting loop used to never finish on empty text, and a regression
;;; should fail one test rather than hang the whole suite.
(test split-text-short-text-is-one-line
  "Text shorter than the line length stays on one line."
  (is (equal '("abc") (boxes::split-text-into-lines "abc" 10))))

(test split-text-exact-fit-has-no-trailing-empty-line
  "Text that fills its lines exactly gets no extra blank line at the end."
  (is (equal '("abc") (boxes::split-text-into-lines "abc" 3)))
  (is (equal '("abc" "def") (boxes::split-text-into-lines "abcdef" 3))))

(test split-text-remainder-goes-on-the-last-line
  "A shorter remainder becomes the last line."
  (is (equal '("abc" "def" "gh") (boxes::split-text-into-lines "abcdefgh" 3)))
  (is (equal '("a" "b" "c") (boxes::split-text-into-lines "abc" 1))))

(test split-text-empty-text-is-one-empty-line
  "Empty text still occupies a line, and does not loop."
  (is (equal '("") (boxes::split-text-into-lines "" 5))))

(test split-text-rejects-non-positive-line-length
  "A zero or negative line length is an error rather than an endless loop."
  (signals type-error (boxes::split-text-into-lines "abc" 0))
  (signals type-error (boxes::split-text-into-lines "abc" -1))
  (signals type-error (boxes::split-text-into-lines "" 0)))

(defun lines-well-formed-p (text line-length)
  "True when the lines reassemble to TEXT, all but the last are full, the last is
non-empty, and there are exactly as many lines as needed."
  (let ((lines (boxes::split-text-into-lines text line-length)))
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

(defmacro with-time-limit ((seconds) &body body)
  "Run BODY, but fail the current test instead of hanging if it takes longer than
SECONDS. SBCL only."
  `(handler-case (sb-ext:with-timeout ,seconds ,@body)
     (sb-ext:timeout ()
       (fail "timed out after ~D seconds, probably an endless loop" ,seconds))))

(defun wrap-test-node (text width)
  "A node-text with absolute coordinates (0 0), ready for RENDER-NODE-TEXT-WRAP."
  (let ((node (make-instance 'boxes::node-text
                             :text text :width width :height 0 :color "gray")))
    (setf (boxes::coordinates-absolute node)
          (boxes::make-coordinates-absolute 0 0))
    node))

(test render-node-text-wrap-fitting-text-is-one-line-high
  "Text that fits on one line gives a node one line high, with no blank second line."
  (with-cairo-context
    (with-time-limit (3)
      (let ((node (wrap-test-node "abc" 10000)))
        (boxes::render-node-text-wrap node)
        (is (= (+ 2 (cdr (measured-extents "abc")))
               (boxes:height node)))))))

(test render-node-text-wrap-height-matches-the-number-of-lines
  "Text that needs exactly two lines gives a node two lines high."
  (with-cairo-context
    (with-time-limit (3)
      (let ((node (wrap-test-node "abcdefgh"
                                  (box-width-admitting "abcdefgh" 4))))
        (boxes::render-node-text-wrap node)
        (is (= (* 2 (+ 2 (cdr (measured-extents "abcd"))))
               (boxes:height node)))))))

(test render-node-text-wrap-empty-text-terminates
  "Empty text finishes, as one empty line at the default line height of 20."
  (with-cairo-context
    (with-time-limit (3)
      (let ((node (wrap-test-node "" 100)))
        (boxes::render-node-text-wrap node)
        (is (= 22 (boxes:height node)))))))
