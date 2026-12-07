(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:gui-drawing)

(defparameter *client-fn-draw-objects* nil)

;;; both %draw-func and simulate-draw-func create context on each call
;;; we need to investigate whether it is necessary only on
;;; the dimensions change or moving the window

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
    (when (and *client-fn-draw-objects* lisp-window)
      (funcall *client-fn-draw-objects* lisp-window))))

(defun simulate-draw-func (window &optional log)
  (check-type window gui-window:lisp-window)
  (when (null *client-fn-draw-objects*)
    (error "You forgot to declare drawing function in *client-fn-draw-objects* "))
  (let* ((dims (gui-window:dimensions window))
         (width (or (car dims) 150))
         (height (or (cdr dims) 100))
         (surface (cairo:create-image-surface :argb32 width height))
         (context (cairo:create-context surface)))
    (unwind-protect
         (let ((cairo:*context* context))
           (funcall *client-fn-draw-objects* window)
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
