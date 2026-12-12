(defpackage #:gui-drawing
  (:use #:cl)
  (:export
   #:%draw-func
   #:*image-surface-cache*
   #:*last-damage-rects*
   #:active-damage-rects-for-window
   #:bounding-damage-rect
   #:clamp-damage-rect
   #:clear-image-surface-cache
   #:draw-surface
   #:expand-damage-rect
   #:get-png-surface
   #:load-png-surface
   #:normalize-damage-rect
   #:normalize-damage-rects
   #:simulate-draw-func
   #:with-clip-rect
   #:with-damage-clip
   #:with-png-surface))

(in-package #:gui-drawing)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;; both %draw-func and simulate-draw-func create context on each call
;;; we need to investigate whether it is necessary only on
;;; the dimensions change or moving the window

(defparameter *last-damage-rects* nil
  "Most recent normalized damage rectangles active in drawing or simulation.")

;;; image surface loading & caching ============================================
(defparameter *image-surface-cache* (make-hash-table :test #'equal)
  "Cache mapping normalized PNG file paths to loaded Cairo image surfaces.")

(defun %normalize-image-path (path)
  (check-type path (or pathname string))
  (let ((resolved (or (probe-file path)
                      (error "Image file does not exist: ~S" path))))
    (uiop:native-namestring resolved)))

(defun load-png-surface (path)
  "Load a PNG image from PATH into a fresh Cairo image surface.
  Signals an error if PATH does not exist or Cairo fails to load a valid surface."
  (let* ((key (%normalize-image-path path))
         (surface (cairo:image-surface-create-from-png key)))
    (unless surface
      (error "Failed to create Cairo surface from PNG: ~S" key))
    surface))

(defun get-png-surface (path)
  "Return a cached Cairo image surface for PATH, loading it on first access."
  (let ((key (%normalize-image-path path)))
    (or (gethash key *image-surface-cache*)
        (setf (gethash key *image-surface-cache*)
              (load-png-surface key)))))

(defun clear-image-surface-cache ()
  "Destroy all cached Cairo image surfaces and clear *IMAGE-SURFACE-CACHE*."
  (maphash (lambda (_key surface)
             (declare (ignore _key))
             (when surface
               (cairo:destroy surface)))
           *image-surface-cache*)
  (clrhash *image-surface-cache*)
  nil)

(defmacro with-png-surface ((var path) &body body)
  "Bind VAR to a freshly loaded PNG surface for PATH and destroy it on exit."
  `(let ((,var (load-png-surface ,path)))
     (unwind-protect
          (progn ,@body)
       (when ,var
         (cairo:destroy ,var)))))

;;; damage rectangle helpers =================================================
(defun normalize-damage-rect (rect)
  "Normalize RECT (a plist (:x ... :y ... :w ... :h ...) or list (x y w h))
into (:x X :y Y :w W :h H) with numeric X, Y and positive W, H, or return NIL."
  (cond
    ((and (listp rect) (keywordp (car rect)) (getf rect :x))
     (let ((x (getf rect :x))
           (y (getf rect :y))
           (w (getf rect :w))
           (h (getf rect :h)))
       (when (and (realp x) (realp y) (realp w) (realp h)
                  (> w 0) (> h 0))
         (list :x x :y y :w w :h h))))
    ((and (listp rect) (= (length rect) 4) (every #'realp rect))
     (destructuring-bind (x y w h) rect
       (when (and (> w 0) (> h 0))
         (list :x x :y y :w w :h h))))
    (t nil)))

(defun normalize-damage-rects (rects)
  "Return a fresh list of normalized damage rect plists from RECTS."
  (loop for r in rects
        for norm = (normalize-damage-rect r)
        when norm collect norm))

(defun expand-damage-rect (rect pad-x &optional (pad-y pad-x))
  "Expand RECT outward by PAD-X horizontally and PAD-Y vertically while keeping W, H > 0."
  (check-type pad-x real)
  (check-type pad-y real)
  (let ((norm (normalize-damage-rect rect)))
    (when norm
      (let* ((x (- (getf norm :x) pad-x))
             (y (- (getf norm :y) pad-y))
             (w (+ (getf norm :w) (* 2 pad-x)))
             (h (+ (getf norm :h) (* 2 pad-y))))
        (when (and (> w 0) (> h 0))
          (list :x x :y y :w w :h h))))))

(defun clamp-damage-rect (rect max-w max-h)
  "Clip RECT to [0, MAX-W) x [0, MAX-H), returning a normalized rect or NIL if empty."
  (check-type max-w real)
  (check-type max-h real)
  (let ((norm (normalize-damage-rect rect)))
    (when (and norm (> max-w 0) (> max-h 0))
      (let* ((x0 (max 0 (getf norm :x)))
             (y0 (max 0 (getf norm :y)))
             (x1 (min max-w (+ (getf norm :x) (getf norm :w))))
             (y1 (min max-h (+ (getf norm :y) (getf norm :h))))
             (w (- x1 x0))
             (h (- y1 y0)))
        (when (and (> w 0) (> h 0))
          (list :x x0 :y y0 :w w :h h))))))

(defun bounding-damage-rect (rects)
  "Return a single (:x :y :w :h) rect enclosing all valid rects in RECTS, or NIL."
  (let ((valid (normalize-damage-rects rects)))
    (when valid
      (let ((min-x (loop for r in valid minimize (getf r :x)))
            (min-y (loop for r in valid minimize (getf r :y)))
            (max-x (loop for r in valid maximize (+ (getf r :x) (getf r :w))))
            (max-y (loop for r in valid maximize (+ (getf r :y) (getf r :h)))))
        (list :x min-x
              :y min-y
              :w (- max-x min-x)
              :h (- max-y min-y))))))

(defun active-damage-rects-for-window (lisp-window)
  "Return active damage rects for LISP-WINDOW if available, else *LAST-DAMAGE-RECTS*."
  (or (and lisp-window
           (uiop:symbol-call :gui-window :active-damage-rects lisp-window))
      *last-damage-rects*))

;;; drawing helpers ============================================================
(defmacro with-clip-rect ((x y width height) &body body)
  "Clip drawing in the current Cairo context to (X, Y, WIDTH, HEIGHT) for BODY."
  (let ((gx (gensym "X"))
        (gy (gensym "Y"))
        (gw (gensym "W"))
        (gh (gensym "H")))
    `(let ((,gx ,x)
           (,gy ,y)
           (,gw ,width)
           (,gh ,height))
       (cairo:save)
       (unwind-protect
            (progn
              (cairo:rectangle ,gx ,gy ,gw ,gh)
              (cairo:clip)
              ,@body)
         (cairo:restore)))))

(defun %apply-damage-rects-clip (damage-rects)
  "Add valid damage rectangles from DAMAGE-RECTS to the active Cairo path and clip to them.
Returns T if at least one clip rectangle was applied, or NIL otherwise."
  (let ((valid-rects (normalize-damage-rects damage-rects)))
    (when (and valid-rects cairo:*context*)
      (dolist (r valid-rects)
        (cairo:rectangle (getf r :x)
                         (getf r :y)
                         (getf r :w)
                         (getf r :h)))
      (cairo:clip)
      t)))

(defmacro with-damage-clip ((damage-rects) &body body)
  "If DAMAGE-RECTS contains valid rectangles and CAIRO:*CONTEXT* is active,
save Cairo state, clip to the union of DAMAGE-RECTS, run BODY, and restore state.
Otherwise run BODY directly without clipping."
  (let ((rects-sym (gensym "DAMAGE-RECTS"))
        (clipped-sym (gensym "CLIPPED-P")))
    `(let* ((,rects-sym ,damage-rects)
            (,clipped-sym (and ,rects-sym cairo:*context*)))
       (if ,clipped-sym
           (progn
             (cairo:save)
             (unwind-protect
                  (progn
                    (when (%apply-damage-rects-clip ,rects-sym)
                      ,@body))
               (cairo:restore)))
           (progn ,@body)))))

(defun draw-surface (surface x y &key width height alpha)
  "Draw SURFACE at (X, Y) in the current Cairo context.
  Optionally scales to WIDTH and HEIGHT, and applies ALPHA in [0.0, 1.0]."
  (check-type x real)
  (check-type y real)
  (when width (check-type width real))
  (when height (check-type height real))
  (when alpha (check-type alpha real))
  (unless cairo:*context*
    (error "No active CAIRO:*CONTEXT* for DRAW-SURFACE"))
  (let* ((src-w (cairo:image-surface-get-width surface))
         (src-h (cairo:image-surface-get-height surface))
         (sx (if (and width (plusp src-w)) (/ width src-w) 1.0))
         (sy (if (and height (plusp src-h)) (/ height src-h) 1.0)))
    (cairo:save)
    (unwind-protect
         (progn
           (cairo:translate x y)
           (unless (and (= sx 1.0) (= sy 1.0))
             (cairo:scale sx sy))
           (cairo:set-source-surface surface 0 0)
           (if alpha
               (cairo:paint-with-alpha alpha)
               (cairo:paint)))
      (cairo:restore))))

(defparameter *text-extents-fn* nil
  "Optional function of (text font-face font-size) returning (values xb yb width height).
When NIL, uses Cairo text extents on a live or temporary image-surface context.")

(defun measure-text (text &key (font-face "Ubuntu Mono") (font-size 18))
  "Return (values xb yb width height) for TEXT using *TEXT-EXTENTS-FN* or Cairo."
  (check-type text string)
  (if *text-extents-fn*
      (funcall *text-extents-fn* text font-face font-size)
      (flet ((compute ()
               (cairo:select-font-face font-face :normal :normal)
               (cairo:set-font-size font-size)
               (cairo:text-extents text)))
        (if cairo:*context*
            (compute)
            (let* ((surface (cairo:create-image-surface :argb32 1 1))
                   (ctx (cairo:create-context surface)))
              (unwind-protect
                   (let ((cairo:*context* ctx))
                     (compute))
                (cairo:destroy ctx)
                (cairo:destroy surface)))))))


;;; drawing callback ===========================================================
(cffi:defcallback %draw-func :void ((area :pointer)
                                    (cr :pointer)
                                    (width :int)
                                    (height :int)
                                    (data :pointer))
  (declare (ignore data))

  ;; create context
  (setf cairo:*context* (make-instance 'cairo:context
                                       :pointer cr
                                       :width width
                                       :height height
                                       :pixel-based-p nil))

  ;; call actual drawing - on the context's gtk4 canvas surface
  (let* ((drawing-area (gir:build-object-ptr (gir:nget gtk4:*ns* "DrawingArea") area))
         (root-window (gtk4:widget-root drawing-area))
         (lisp-window (and gui-app:*lisp-app*
                           root-window
                           (gui-app:window-get gui-app:*lisp-app* root-window)))
         (*last-damage-rects* (or (and lisp-window
                                       (uiop:symbol-call :gui-window :active-damage-rects lisp-window))
                                  *last-damage-rects*)))
    (when (and gui-app:*client* (gui-app:client-draw gui-app:*client*) lisp-window)
      (funcall (gui-app:client-draw gui-app:*client*) lisp-window))))

(defun simulate-draw-func (window &optional log &key damage-rects)
  (check-type window gui-window:lisp-window)
  (unless (and gui-app:*client* (gui-app:client-draw gui-app:*client*))
    (error "You forgot to set the draw function in the GUI client "))
  (let* ((dims (gui-window:dimensions window))
         (width (or (car dims) 150))
         (height (or (cdr dims) 100))
         (surface (cairo:create-image-surface :argb32 width height))
         (context (cairo:create-context surface))
         (*last-damage-rects* (or (normalize-damage-rects damage-rects)
                                  (active-damage-rects-for-window window))))
    (unwind-protect
         (let ((cairo:*context* context))
           (funcall (gui-app:client-draw gui-app:*client*) window)
           (when log
             (cairo:surface-write-to-png
              surface
              (if (pathnamep log)
                  log
                  (format nil "~A~A.png"
                          (uiop:temporary-directory)
                          log)))))
      (cairo:destroy context)
      (cairo:destroy surface))))
