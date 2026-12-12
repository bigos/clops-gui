(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defpackage #:boxes
  (:use #:cl)
  (:import-from :serapeum #:~> #:@)
  (:import-from :bigos-macros #:decft #:with-base-defclass)
  (:import-from :defclass-std #:defclass/std)
  (:export
   #:*default-line-height*
   #:*model*
   #:absolute-coordinates
   #:add-child
   #:add-children
   #:bbx
   #:bby
   #:bchar
   #:box
   #:boxes-window
   #:children
   #:coordinates
   #:coordinates-absolute
   #:coordinates-relative
   #:font-color
   #:font-face
   #:font-slant
   #:font-size
   #:font-weight
   #:grow
   #:grh
   #:grw
   #:height
   #:main
   #:make-coordinates-absolute
   #:make-coordinates-relative
   #:make-model
   #:make-node
   #:make-node-auto
   #:make-node-down
   #:make-node-left
   #:make-node-right
   #:make-node-up
   #:model
   #:mouse-over-p
   #:mouse-position
   #:node
   #:node-character
   #:node-down
   #:node-horizontal
   #:node-left
   #:node-right
   #:node-text
   #:node-up
   #:node-vertical
   #:parent
   #:render
   #:render-frame
   #:split-text-into-lines
   #:string-in-width
   #:width
   #:wrap
   #:x
   #:y
   #:under-mouse-p))

(in-package #:boxes)

;;; --- classes ----------------------------------------------------------------
(with-base-defclass coordinates () ((x :type integer) (y :type integer))
  coordinates-absolute
  coordinates-relative)

(defclass/std boxes-window (gui-window:lisp-window)
  ((width)
   (height)))
;;; and more classes in a separate file

(defclass/std box ()
  ((parent)
   (coordinates-relative :type coordinates-relative)
   (coordinates-absolute :type coordinates-absolute)
   (width)
   (height)
   (color)
   (children)))

(defclass/std node (box)
  ())

(defclass/std node-text (box)
  ((text)
   (wrap :std 'truncate :type symbol)))

(defclass/std node-character (box)
  ((bchar)
   (font-size :std 15)
   (font-color :std "black")
   (font-face :std *default-font-face*)
   (font-slant :std :normal)
   (font-weight :std :normal)))

(defclass/std node-horizontal (node)
  ())

(defclass/std node-vertical (node)
  ())

(defclass/std node-right (node-horizontal)
  ())

(defclass/std node-left (node-horizontal)
  ())

(defclass/std node-down (node-vertical)
  ())

(defclass/std node-up (node-vertical)
  ())

;;; !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

(defclass/std model ()
  ((bbx)
   (bby)
   (grw)
   (grh)
   (tbw)
   (mouse-position)))

;;; ========================== font defaults ===================================
(defparameter *default-font-face* "Ubuntu Mono")
(defparameter *default-font-size* 20)
(defparameter *default-line-height* 20)

(defparameter *model* nil)

(defun apply-default-text-font (&optional (face *default-font-face*)
                                          (size *default-font-size*))
  "Configure the current Cairo context with the default text font face and size."
  (cairo:select-font-face face :normal :normal)
  (cairo:set-font-size size))

;;; ========================== constructors ====================================
(defun make-model ()
  (make-instance 'model
                 :bbx 20
                 :bby 20
                 :grw 30
                 :grh 30
                 :tbw 60))

(defun make-coordinates-absolute (x y)
  (make-instance 'coordinates-absolute :x x :y y))

(defun make-coordinates-relative (x y)
  (make-instance 'coordinates-relative :x x :y y))

(defun make-node (x y width height color)
  (make-instance 'node
                 :coordinates-relative (make-coordinates-relative x y)
                 :width width
                 :height height
                 :color color))

(defun make-node-right (x y width height color)
  (make-instance 'node-right
                 :coordinates-relative (make-coordinates-relative x y)
                 :width width
                 :height height
                 :color color))

(defun make-node-left (x y width height color)
  (make-instance 'node-left
                 :coordinates-relative (make-coordinates-relative x y)
                 :width width
                 :height height
                 :color color))

(defun make-node-down (x y width height color)
  (make-instance 'node-down
                 :coordinates-relative (make-coordinates-relative x y)
                 :width width
                 :height height
                 :color color))

(defun make-node-up (x y width height color)
  (make-instance 'node-up
                 :coordinates-relative (make-coordinates-relative x y)
                 :width width
                 :height height
                 :color color))

(defun make-node-auto (width height color)
  (make-instance 'node
                 :width width
                 :height height
                 :color color))

;;; ========================== methods =========================================
(defun %ensure-absolute-coordinates (node)
  (when (slot-boundp node 'coordinates-relative)
    (absolute-coordinates node)))

(defun %fill-node-rect (node fill-height)
  (when (and (color node)
             (slot-boundp node 'coordinates-absolute)
             (realp (width node))
             (realp fill-height))
    (gui-color:set-rgba (color node))
    (cairo:rectangle (x (coordinates-absolute node))
                     (y (coordinates-absolute node))
                     (width node)
                     fill-height)
    (cairo:fill-path)))

(defmethod under-mouse-p :before ((node box))
  (when (slot-boundp node 'coordinates-relative)
    (absolute-coordinates node)))

(defmethod under-mouse-p ((node box))
  (let* ((pos (and *model* (mouse-position *model*)))
         (mpx (and (consp pos) (car pos)))
         (mpy (and (consp pos) (cdr pos)))
         (w (width node))
         (h (height node)))
    (when (and (realp mpx)
               (realp mpy)
               (realp w)
               (realp h)
               (slot-boundp node 'coordinates-absolute))
      (let ((acx (x (coordinates-absolute node)))
            (acy (y (coordinates-absolute node))))
        (and (realp acx)
             (realp acy)
             (<= acx mpx (+ acx w))
             (<= acy mpy (+ acy h)))))))

(defmethod mouse-over-p ((node box))
  (and (under-mouse-p node)
       (notany #'under-mouse-p (children node))))

(defmethod absolute-coordinates ((node box))
  (when (slot-boundp node 'coordinates-relative)
    (let ((p (parent node)))
      (when (and p (slot-boundp p 'coordinates-relative))
        (absolute-coordinates p))
      (let* ((rx (x (coordinates-relative node)))
             (ry (y (coordinates-relative node)))
             (parent-abs (and p
                              (slot-boundp p 'coordinates-absolute)
                              (coordinates-absolute p)))
             (px (if parent-abs (x parent-abs) 0))
             (py (if parent-abs (y parent-abs) 0)))
        (setf (coordinates-absolute node)
              (make-coordinates-absolute (+ rx px) (+ ry py)))))))

(defmethod render :before ((node box))
  (absolute-coordinates node))

(defmethod render ((node box))
  (when (color node)
    (gui-color:set-rgba (color node))
    (cairo:rectangle (x (coordinates-absolute node))
                     (y (coordinates-absolute node))
                     (width node)
                     (height node))
    (cairo:fill-path))
  ;; frame
  (when (mouse-over-p node)
    (render-frame node)))

(defmethod render :after ((node node))
  (loop for c in (children node)
        do (render c)))

(defun string-in-width (str box-width)
  "Return (values TEXT WIDTH HEIGHT): the longest leading part of STR whose width
  fits in BOX-WIDTH minus a 16px margin, and the measured size of that part.

  At least one character is returned when STR is non-empty, even if it does not
  fit, because RENDER-NODE-TEXT-WRAP splits text into chunks of the returned
  length and could never finish on an empty chunk. For an empty STR the result is
  (values \"\" 0 *DEFAULT-LINE-HEIGHT*): an empty string still occupies one line,
  so callers can use HEIGHT without a NIL check."
  (check-type str string)
  (check-type box-width real)
  (apply-default-text-font)
  (if (zerop (length str))
      ;; BUG #4 FIX: return a real height for the empty case, not NIL, so no
      ;; caller has to special-case it. Matches the one-line convention that
      ;; RENDER-NODE-TEXT-WRAP and UPDATE-WRAPPED-HEIGHT use elsewhere.
      (values "" 0 *default-line-height*)
      (flet ((extents (text)
               (multiple-value-bind (xb yb width height)
                   (handler-bind
                       ((alexandria:simple-style-warning
                          (lambda (warning)
                            (when (alexandria:starts-with-subseq
                                   "bare references to struct types are deprecated."
                                   (simple-condition-format-control warning))
                              (muffle-warning warning)))))
                     (cairo:text-extents text))
                 (declare (ignore xb yb))
                 (cons width height))))
        (let ((limit (- box-width 16))
              (best-length 0)
              (best-extents nil))
          (loop for i from 1 to (length str)
                for prefix = (subseq str 0 i)
                for wh = (extents prefix)
                do (when (and (plusp best-length) (> (car wh) limit))
                     (loop-finish))
                   (setf best-length i
                         best-extents wh))
          (values (subseq str 0 best-length)
                  (if best-extents (car best-extents) 0)
                  (and best-extents (cdr best-extents)))))))

(defun render-node-text-truncate (node)
  (%fill-node-rect node (height node))
  (multiple-value-bind (str width height)
      (string-in-width (text node) (width node))
    (declare (ignore width))
    (setf height (or height *default-line-height*))
    (cairo:move-to (x (coordinates-absolute node))
                   (+ height (y (coordinates-absolute node))))
    (gui-color:set-rgba "black")
    (cairo:show-text str)))

(defun split-text-into-lines (text line-length)
  "Split TEXT into consecutive chunks of LINE-LENGTH characters. Every chunk but
  the last is exactly LINE-LENGTH long; the last holds the remainder and is never
  empty, so text that fits exactly gets no trailing blank line. Empty TEXT gives
  one empty line, so a node still occupies a line. LINE-LENGTH must be a positive
  integer, which also rules out a zero step that would never finish."
  (check-type line-length (integer 1))
  (if (zerop (length text))
      (list "")
      (loop for start from 0 below (length text) by line-length
            collect (subseq text start (min (length text)
                                            (+ start line-length))))))

(defun wrapped-text-layout (text box-width)
  "Return (values LINES LINE-HEIGHT TOTAL-HEIGHT) for TEXT wrapped to BOX-WIDTH
  using the current Cairo font configuration. Does not mutate any node."
  (check-type text string)
  (check-type box-width real)
  (multiple-value-bind (sample line-width raw-height)
      (string-in-width text box-width)
    (declare (ignore line-width))
    ;; BUG #4 FIX: RAW-HEIGHT is always a positive integer now, so this OR is
    ;; defensive rather than load-bearing. Kept for the same reason as the OR
    ;; in RENDER-NODE-TEXT-TRUNCATE.
    (let* ((line-height (or raw-height *default-line-height*))
           (lines (split-text-into-lines text (max 1 (length sample))))
           (total-height (* (+ line-height 2) (length lines))))
      (values lines line-height total-height))))

(defmethod update-wrapped-height ((node node-text))
  "Compute and store the wrapped height for NODE from its current TEXT and WIDTH."
  (multiple-value-bind (lines line-height total-height)
      (wrapped-text-layout (text node) (width node))
    (declare (ignore lines line-height))
    (setf (height node) total-height)))

(defun render-node-text-wrap (node)
  (multiple-value-bind (text-fragments line-height computed-height)
      (wrapped-text-layout (text node) (width node))
    (let ((draw-height (or (height node) computed-height)))
      (gui-color:set-rgba (color node))
      (cairo:rectangle (x (coordinates-absolute node))
                       (y (coordinates-absolute node))
                       (width node)
                       draw-height)
      (cairo:fill-path)
      (loop for tf in text-fragments
            for line = 1 then (1+ line)
            do (cairo:move-to (x (coordinates-absolute node))
                              (+ (* line line-height) (y (coordinates-absolute node))))
               (gui-color:set-rgba "black")
               (cairo:show-text tf)))))

(defmethod render :before ((node node-text))
  (%ensure-absolute-coordinates node))

(defmethod render ((node node-text))
  ;; text
  (apply-default-text-font)

  (case (wrap node)
    (truncate
     (render-node-text-truncate node))
    (wrap
     (render-node-text-wrap node))
    (t (error "unhandled wrap ~s" (wrap node))))

  ;; frame
  (when (mouse-over-p node)
    (render-frame node)))

(defmethod render :before ((node node-character))
  (%ensure-absolute-coordinates node))

(defmethod render ((node node-character))
  (gui-color:set-rgba (color node))
  (cairo:rectangle (x (coordinates-absolute node))
                   (y (coordinates-absolute node))
                   (width node)
                   (height node))
  (cairo:fill-path)

  (cairo:select-font-face (font-face node) (font-slant node) (font-weight node))
  (cairo:set-font-size (font-size node))
  (cairo:move-to (x (coordinates-absolute node))
                 (+ (y (coordinates-absolute node))
                    (1+ (floor (* (/ 3 4) (font-size node))))))
  (gui-color:set-rgba (font-color node))
  (cairo:show-text (format nil "~A" (bchar node)))
  ;; frame
  (when (mouse-over-p node)
    (render-frame node)))

(defmethod render-frame ((node box))
  (cairo:set-line-width 2.5)

  (gui-color:set-rgba "blue")
  (cairo:move-to
   (x (coordinates-absolute node))
   (y (coordinates-absolute node)))
  (cairo:line-to
   (+ (width node) (x (coordinates-absolute node)))
   (y (coordinates-absolute node)))
  (cairo:line-to
   (+ (width node) (x (coordinates-absolute node)))
   (+ (height node) (y (coordinates-absolute node))))
  (cairo:stroke)

  (gui-color:set-rgba "red")
  (cairo:move-to
   (+ (width node) (x (coordinates-absolute node)))
   (+ (height node) (y (coordinates-absolute node))))
  (cairo:line-to
   (x (coordinates-absolute node))
   (+ (height node) (y (coordinates-absolute node))))
  (cairo:line-to
   (x (coordinates-absolute node))
   (y (coordinates-absolute node)))
  (cairo:stroke))

;;; ============================================================================
(defun %max-children-dimension (box dimension)
  (or (loop for c in (children box)
            maximize (or (funcall dimension c) 0))
      0))

(defun %pack-reverse-axis (children total-extent dimension make-coords)
  "Position CHILDREN from the trailing edge inward along an axis of TOTAL-EXTENT."
  (loop with used = 0
        for child in children
        for extent = (or (funcall dimension child) 0)
        do (incf used extent)
           (setf (coordinates-relative child)
                 (funcall make-coords (- total-extent used)))))

(defmethod grow ((box box))
  nil)

(defmethod grow ((box node-right))
  (setf (width box) (%sum-children-dimension box 'width)
        (height box) (%max-children-dimension box 'height)))

(defmethod grow ((box node-left))
  (let ((w (%sum-children-dimension box 'width))
        (h (%max-children-dimension box 'height)))
    (setf (width box) w
          (height box) h)
    (%pack-reverse-axis (children box)
                        w
                        #'width
                        (lambda (x) (make-coordinates-relative x 0)))))

(defmethod grow ((box node-down))
  (setf (width box) (%max-children-dimension box 'width)
        (height box) (%sum-children-dimension box 'height)))

(defmethod grow ((box node-up))
  (let ((w (%max-children-dimension box 'width))
        (h (%sum-children-dimension box 'height)))
    (setf (width box) w
          (height box) h)
    (%pack-reverse-axis (children box)
                        h
                        #'height
                        (lambda (y) (make-coordinates-relative 0 y)))))

;;; ============================================================================
(defun %sum-children-dimension (parent dimension)
  (loop for c in (children parent)
        summing (or (funcall dimension c) 0)))

(defmethod add-child :before ((parent box) (child box))
  (setf (parent child) parent))

(defmethod add-child ((parent box) (child box))
  (assert (slot-boundp child 'coordinates-relative) nil "coordinates-relative must be set"))

(defmethod add-child :after ((parent box) (child box))
  (setf (children parent) (append (children parent) (list child))))

(defmethod add-child ((parent node-right) (child box))
  (setf (coordinates-relative child)
        (make-coordinates-relative (%sum-children-dimension parent 'width)
                                   0)))

(defmethod add-child ((parent node-left) (child box))
  (let ((parent-w (or (width parent) 0))
        (used-w (%sum-children-dimension parent 'width))
        (child-w (or (width child) 0)))
    (setf (coordinates-relative child)
          (make-coordinates-relative (- parent-w used-w child-w) 0))))

(defmethod add-child ((parent node-down) (child box))
  (setf (coordinates-relative child)
        (make-coordinates-relative 0
                                   (%sum-children-dimension parent 'height))))

(defmethod add-child ((parent node-up) (child box))
  (let ((parent-h (or (height parent) 0))
        (used-h (%sum-children-dimension parent 'height))
        (child-h (or (height child) 0)))
    (setf (coordinates-relative child)
          (make-coordinates-relative 0 (- parent-h used-h child-h)))))

;;; ============================================================================
(defmethod add-children ((parent box) children)
  "Adds children. Returns parent."
  (loop for cx in children
        do (if (and (atom cx) cx) ; leaf node
               (add-child parent cx)
               (loop for c in cx
                     do (add-child parent c))))
  (grow parent)
  parent)

;;; --- inspectors -------------------------------------------------------------
(defun print-object-inner (obj stream)
  (print-unreadable-object (obj stream :type t :identity t)
    #+sbcl
    (format stream "~a"
            (loop for sl in (sb-mop:class-slots (class-of obj))
                  for slot-name = (sb-mop:slot-definition-name sl)
                  collect (cons slot-name
                                (if (slot-boundp obj slot-name)
                                    (format nil "~S" (slot-value obj slot-name))
                                    "---unbound---"))))
    #-sbcl
    (format stream "~S" (type-of obj))))

(defmethod print-object ((obj box) stream)
  (print-unreadable-object (obj stream :type t :identity t)
    (format stream "~a - ~S ~S"
            (color obj)
            (if (slot-boundp obj 'coordinates-absolute)
                (cons (x (coordinates-absolute obj))
                      (y (coordinates-absolute obj)))
                :unbound-absolute)
            (if (slot-boundp obj 'coordinates-relative)
                (cons (x (coordinates-relative obj))
                      (y (coordinates-relative obj)))
                :unbound-relative))))

(defmethod print-object ((obj node-character) stream)
  (print-unreadable-object (obj stream :type t :identity t)
    (format stream "~S" (bchar obj))))

(defmethod print-object ((obj coordinates) stream)
  (print-object-inner obj stream))
