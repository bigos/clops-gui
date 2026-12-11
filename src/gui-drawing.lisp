(defpackage #:gui-drawing
  (:use #:cl)
  (:export
   #:%draw-func
   #:*image-surface-cache*
   #:*last-damage-rects*
   #:clear-image-surface-cache
   #:draw-surface
   #:get-png-surface
   #:load-png-surface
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
  "Most recent normalized damage rectangles passed to SIMULATE-DRAW-FUNC in simulation.")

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

(defun %rect-plist-from-any (rect)
  "Return (:x X :y Y :w W :h H) if RECT is a valid plist or (x y w h) list with positive W and H."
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

(defun %apply-damage-rects-clip (damage-rects)
  "Add valid damage rectangles from DAMAGE-RECTS to the active Cairo path and clip to them.
Returns T if at least one clip rectangle was applied, or NIL otherwise."
  (let ((valid-rects (loop for r in damage-rects
                           for norm = (%rect-plist-from-any r)
                           when norm collect norm)))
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
                           (gui-app:window-get gui-app:*lisp-app* root-window))))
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
         (*last-damage-rects* damage-rects))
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
