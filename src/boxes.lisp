(declaim (optimize (speed 0) (safety 3) (debug 3)))

(defpackage #:boxes
  (:use #:cl)
  (:import-from :serapeum #:~>)
  (:import-from :defclass-std #:defclass/std)
  (:export
   #:*default-line-height*
   #:*model*
   #:absolute-coordinates
   #:add-child
   #:add-children
   #:bchar
   #:boxes-window
   #:children
   #:color
   #:coordinates-absolute
   #:coordinates-relative
   #:font-size
   #:grow
   #:height
   #:make-coordinates-absolute
   #:make-coordinates-relative
   #:make-model
   #:make-node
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
   #:node-left
   #:node-right
   #:node-text
   #:node-up
   #:parent
   #:render
   #:split-text-into-lines
   #:string-in-width
   #:text
   #:width
   #:wrap
   #:x
   #:y))

(in-package #:boxes)

(defparameter *default-line-height* 20)

(defclass/std model ()
  ((mouse-position :documentation "Cons with x and y coordinates of the mouse.")))

(defparameter *model* nil)

(defun make-model ()
  (make-instance 'model))

(defclass/std coordinates ()
  ((x :type number)
   (y :type number)))

(defclass/std coordinates-relative (coordinates)
  ())

(defclass/std coordinates-absolute (coordinates)
  ())

(defun make-coordinates-relative (x y)
  (make-instance 'coordinates-relative :x x :y y))

(defun make-coordinates-absolute (x y)
  (make-instance 'coordinates-absolute :x x :y y))

(defclass/std boxes-window ()
  ((width :type (or null real))
   (height :type (or null real))))

(defclass/std node ()
  ((coordinates-relative :type coordinates-relative)
   (coordinates-absolute :type coordinates-absolute)
   (width :type (or null real))
   (height :type (or null real))
   (color :type (or null string))
   (parent :type (or null node))
   (children :type list :std '())))

(defclass/std node-right (node) ())
(defclass/std node-left  (node) ())
(defclass/std node-down  (node) ())
(defclass/std node-up    (node) ())

(defclass/std node-character (node)
  ((bchar :type character)
   (font-size :type (or null number) :std 18)))

(defclass/std node-text (node)
  ((text :type string)
   (font-size :type (or null number) :std 18)
   (wrap :type (or null symbol) :std nil)))

(defun make-node (x y w h color &optional (class 'node))
  (make-instance class
                 :coordinates-relative (make-coordinates-relative x y)
                 :width w
                 :height h
                 :color color))

(defun make-node-right (x y w h color)
  (make-node x y w h color 'node-right))

(defun make-node-left (x y w h color)
  (make-node x y w h color 'node-left))

(defun make-node-down (x y w h color)
  (make-node x y w h color 'node-down))

(defun make-node-up (x y w h color)
  (make-node x y w h color 'node-up))

(defgeneric add-child (container child))
(defgeneric add-children (container children))
(defgeneric grow (container))
(defgeneric absolute-coordinates (node))
(defgeneric mouse-over-p (node))
(defgeneric render (node))

(defmethod add-child ((container node) (child node))
  (setf (parent child) container)
  (unless (slot-boundp child 'coordinates-relative)
    (setf (coordinates-relative child) (make-coordinates-relative 0 0)))
  (let ((cw (or (width container) 0))
        (ch (or (height container) 0))
        (w (or (width child) 0))
        (h (or (height child) 0)))
    (etypecase container
      (node-right
       (let ((x-acc (loop for c in (children container)
                          sum (or (width c) 0))))
         (setf (x (coordinates-relative child)) x-acc
               (y (coordinates-relative child)) 0)))
      (node-left
       (let ((right-used (loop for c in (children container)
                               sum (or (width c) 0))))
         (setf (x (coordinates-relative child)) (- cw right-used w)
               (y (coordinates-relative child)) 0)))
      (node-down
       (let ((y-acc (loop for c in (children container)
                          sum (or (height c) 0))))
         (setf (x (coordinates-relative child)) 0
               (y (coordinates-relative child)) y-acc)))
      (node-up
       (let ((bottom-used (loop for c in (children container)
                                sum (or (height c) 0))))
         (setf (x (coordinates-relative child)) 0
               (y (coordinates-relative child)) (- ch bottom-used h))))
      (node
       nil)))
  (setf (children container) (append (children container) (list child)))
  child)

(defmethod add-children ((container node) children-list)
  (dolist (ch children-list)
    (add-child container ch))
  (grow container)
  (children container))

(defmethod grow ((container node))
  (let ((kids (children container)))
    (etypecase container
      (node-right
       (let ((total-w (loop for c in kids sum (or (width c) 0)))
             (max-h   (loop for c in kids maximize (or (height c) 0))))
         (setf (width container) total-w
               (height container) max-h)
         (loop for c in kids
               for x = 0 then (+ x (or (width c) 0))
               do (setf (x (coordinates-relative c)) x
                        (y (coordinates-relative c)) 0))))
      (node-left
       (let ((total-w (loop for c in kids sum (or (width c) 0)))
             (max-h   (loop for c in kids maximize (or (height c) 0))))
         (setf (width container) total-w
               (height container) max-h)
         (loop for c in kids
               for right-used = 0 then (+ right-used (or (width c) 0))
               for w = (or (width c) 0)
               do (setf (x (coordinates-relative c)) (- total-w right-used w)
                        (y (coordinates-relative c)) 0))))
      (node-down
       (let ((max-w   (loop for c in kids maximize (or (width c) 0)))
             (total-h (loop for c in kids sum (or (height c) 0))))
         (setf (width container) max-w
               (height container) total-h)
         (loop for c in kids
               for y = 0 then (+ y (or (height c) 0))
               do (setf (x (coordinates-relative c)) 0
                        (y (coordinates-relative c)) y))))
      (node-up
       (let ((max-w   (loop for c in kids maximize (or (width c) 0)))
             (total-h (loop for c in kids sum (or (height c) 0))))
         (setf (width container) max-w
               (height container) total-h)
         (loop for c in kids
               for bottom-used = 0 then (+ bottom-used (or (height c) 0))
               for h = (or (height c) 0)
               do (setf (x (coordinates-relative c)) 0
                        (y (coordinates-relative c)) (- total-h bottom-used h)))))
      (node
       nil)))
  container)

(defmethod absolute-coordinates ((n node))
  (let* ((rel (if (slot-boundp n 'coordinates-relative)
                  (coordinates-relative n)
                  (make-coordinates-relative 0 0)))
         (rx (x rel))
         (ry (y rel))
         (p (parent n)))
    (multiple-value-bind (px py)
        (if p
            (let ((abs (if (slot-boundp p 'coordinates-absolute)
                           (coordinates-absolute p)
                           (absolute-coordinates p))))
              (values (x abs) (y abs)))
            (values 0 0))
      (let ((abs (make-coordinates-absolute (+ px rx) (+ py ry))))
        (setf (coordinates-absolute n) abs)
        abs))))

(defmethod mouse-over-p ((n node))
  (let ((pos (and *model* (mouse-position *model*))))
    (when (and pos
               (car pos)
               (cdr pos)
               (slot-boundp n 'coordinates-absolute)
               (width n)
               (height n))
      (let* ((mx (car pos))
             (my (cdr pos))
             (abs (coordinates-absolute n))
             (ax (x abs))
             (ay (y abs))
             (w (width n))
             (h (height n)))
        (and (<= ax mx (+ ax w))
             (<= ay my (+ ay h)))))))

(defun %muffle-cairo-warning (condition)
  (when (alexandria:starts-with-subseq
         "function returned with status ~a"
         (simple-condition-format-control condition))
    (muffle-warning condition)))

(defun string-in-width (text box-width)
  (check-type text string)
  (check-type box-width real)
  (if (zerop (length text))
      (values "" 0 *default-line-height*)
      (let ((usable-w (max 0 (- box-width 16))))
        (handler-bind ((simple-warning #'%muffle-cairo-warning))
          (cairo:select-font-face "Ubuntu Mono" :normal :normal)
          (cairo:set-font-size 20)
          (let* ((len (length text))
                 (best-n 1))
            (loop for n from 1 to len
                  for sub = (subseq text 0 n)
                  for w = (nth-value 2 (cairo:text-extents sub))
                  when (<= w usable-w)
                    do (setf best-n n))
            (let* ((chosen (subseq text 0 best-n)))
              (multiple-value-bind (xb yb w h)
                  (cairo:text-extents chosen)
                (declare (ignore xb yb))
                (values chosen w h))))))))

(defun split-text-into-lines (text line-length)
  (check-type text string)
  (check-type line-length (integer 1 *))
  (if (zerop (length text))
      (list "")
      (loop for start from 0 below (length text) by line-length
            collect (subseq text start (min (length text) (+ start line-length))))))

(defun update-wrapped-height (node)
  (let* ((lines (split-text-into-lines (text node)
                                       (max 1 (floor (/ (max 1 (- (or (width node) 20) 16)) 12)))))
         (line-h (+ 2 *default-line-height*)))
    (setf (height node) (* (length lines) line-h))))

(defun render-node-text-wrap (node)
  (let* ((abs (if (slot-boundp node 'coordinates-absolute)
                  (coordinates-absolute node)
                  (absolute-coordinates node)))
         (ax (x abs))
         (ay (y abs))
         (w (or (width node) 100))
         (line-len (max 1 (floor (/ (max 1 (- w 16)) 12))))
         (lines (split-text-into-lines (text node) line-len))
         (line-h (+ 2 *default-line-height*)))
    (when cairo:*context*
      (handler-bind ((simple-warning #'%muffle-cairo-warning))
        (cairo:select-font-face "Ubuntu Mono" :normal :normal)
        (cairo:set-font-size (or (font-size node) 18))
        (loop for line in lines
              for idx from 0
              do (cairo:move-to ax (+ ay (* (1+ idx) line-h) -4))
                 (cairo:show-text line))))))

(defmethod render ((n node))
  (let* ((abs (if (slot-boundp n 'coordinates-absolute)
                  (coordinates-absolute n)
                  (absolute-coordinates n)))
         (ax (x abs))
         (ay (y abs))
         (w (or (width n) 0))
         (h (or (height n) 0)))
    (when (and cairo:*context* (color n))
      (gui-color:set-rgba (color n))
      (cairo:rectangle ax ay w h)
      (cairo:fill-path))
    (when (and cairo:*context* (mouse-over-p n))
      (gui-color:set-rgba "black")
      (cairo:set-line-width 1.0)
      (cairo:rectangle ax ay w h)
      (cairo:stroke))
    (dolist (ch (children n))
      (render ch))))

(defmethod render ((n node-character))
  (let* ((abs (if (slot-boundp n 'coordinates-absolute)
                  (coordinates-absolute n)
                  (absolute-coordinates n)))
         (ax (x abs))
         (ay (y abs))
         (w (or (width n) 10))
         (h (or (height n) *default-line-height*)))
    (when (and cairo:*context* (color n))
      (gui-color:set-rgba (color n))
      (cairo:rectangle ax ay w h)
      (cairo:fill-path))
    (when cairo:*context*
      (handler-bind ((simple-warning #'%muffle-cairo-warning))
        (cairo:select-font-face "Ubuntu Mono" :normal :normal)
        (cairo:set-font-size (or (font-size n) 18))
        (gui-color:set-rgba "black")
        (cairo:move-to ax (+ ay h -4))
        (cairo:show-text (string (bchar n)))))
    (when (and cairo:*context* (mouse-over-p n))
      (gui-color:set-rgba "black")
      (cairo:set-line-width 1.0)
      (cairo:rectangle ax ay w h)
      (cairo:stroke))
    (dolist (ch (children n))
      (render ch))))

(defmethod render ((n node-text))
  (let* ((abs (if (slot-boundp n 'coordinates-absolute)
                  (coordinates-absolute n)
                  (absolute-coordinates n)))
         (ax (x abs))
         (ay (y abs))
         (w (or (width n) 100))
         (h (or (height n) *default-line-height*)))
    (when (and cairo:*context* (color n))
      (gui-color:set-rgba (color n))
      (cairo:rectangle ax ay w h)
      (cairo:fill-path))
    (case (wrap n)
      ((nil truncate)
       (when cairo:*context*
         (let ((shown (string-in-width (text n) w)))
           (handler-bind ((simple-warning #'%muffle-cairo-warning))
             (cairo:select-font-face "Ubuntu Mono" :normal :normal)
             (cairo:set-font-size (or (font-size n) 18))
             (gui-color:set-rgba "black")
             (cairo:move-to ax (+ ay h -4))
             (cairo:show-text shown)))))
      ((wrap boxes:wrap)
       (render-node-text-wrap n))
      (otherwise
       (error "Unknown wrap mode ~S on node-text" (wrap n))))
    (dolist (ch (children n))
      (render ch))))
