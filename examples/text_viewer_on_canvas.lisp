(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;;; Example text_viewer_on_canvas

;; (ql:quickload :clops-gui)
;; (load "~/Programming/Lisp/clops-gui/examples/text_viewer_on_canvas.lisp")
;; (text-viewer-on-canvas:main)

(defpackage #:text-viewer-on-canvas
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
           #:process-gtk-event
           #:open-file
           #:cancel-open-file
           #:load-text-string
           #:close-document
           #:select-all
           #:clear-selection
           #:copy-selection
           #:*viewer-model*))

(in-package #:text-viewer-on-canvas)

;;; === constants ==============================================================
(defparameter *font-face* "Ubuntu Mono")
(defparameter *font-size* 16)
(defparameter *status-height* 30)
(defparameter *padding-x* 10)
(defparameter *padding-y* 8)
(defparameter *scrollbar-width* 10)

;;; === data model =============================================================
(defclass viewer-row ()
  ((index :initarg :index :accessor row-index)
   (home  :initarg :home  :accessor row-home)
   (end   :initarg :end   :accessor row-end)))

(defclass viewer-model ()
  ((text             :initform nil :accessor viewer-text)
   (file-path        :initform nil :accessor viewer-file-path)
   (rows             :initform nil :accessor viewer-rows)
   (wrap-cols        :initform 80  :accessor viewer-wrap-cols)
   (cursor-pos       :initform 0   :accessor viewer-cursor-pos)
   (selection-anchor :initform nil :accessor viewer-selection-anchor)
   (first-row        :initform 0   :accessor viewer-first-row)
   (visible-rows     :initform 1   :accessor viewer-visible-rows)
   (char-width       :initform 10  :accessor viewer-char-width)
   (line-height      :initform 20  :accessor viewer-line-height)
   (dragging-p       :initform nil :accessor viewer-dragging-p)))

(defvar *viewer-model* nil)

(defun make-viewer-model ()
  (make-instance 'viewer-model))

;;; === text & row layout ======================================================
(defun %uri-or-path->filepath (uri-or-path)
  (check-type uri-or-path string)
  (let ((prefix "file://"))
    (if (and (>= (length uri-or-path) (length prefix))
             (string= prefix uri-or-path :end2 (length prefix)))
        (let ((path (gio:file-path (gio:file-new-for-uri uri-or-path))))
          (unless path
            (error "File URI does not refer to a local path: ~S" uri-or-path))
          path)
        uri-or-path)))

(defun %compute-wrap-cols (canvas-width char-width)
  (let ((usable (max 20 (- (or canvas-width 640) (* 2 *padding-x*) *scrollbar-width*))))
    (max 1 (floor usable (max 1 char-width)))))

(defun %compute-visible-rows (canvas-height line-height)
  (let ((usable (max 20 (- (or canvas-height 400) *status-height* (* 2 *padding-y*)))))
    (max 1 (floor usable (max 1 line-height)))))

(defun build-wrapped-rows (text wrap-cols)
  "Split TEXT into a vector of VIEWER-ROWs wrapped at WRAP-COLS.
Each row covers [HOME, END) in TEXT; trailing newline on a logical line is
included in its final visual row's END."
  (let* ((cols (max 1 wrap-cols))
         (len (length text))
         (pos 0)
         (idx 0)
         (acc nil))
    (labels ((emit (home end)
               (push (make-instance 'viewer-row :index idx :home home :end end) acc)
               (incf idx)))
      (if (zerop len)
          (emit 0 0)
          (loop while (< pos len)
                for nl = (position #\Newline text :start pos)
                for line-end = (or nl len)
                for row-end = (if nl (1+ nl) len)
                for line-len = (- line-end pos)
                do (if (<= line-len cols)
                       (emit pos row-end)
                       (loop for start from pos below line-end by cols
                             for last-p = (>= (+ start cols) line-end)
                             do (emit start (if last-p row-end (+ start cols)))))
                   (setf pos row-end)))
      (when (and (> len 0)
                 (char= (char text (1- len)) #\Newline))
        (emit len len))
      (coerce (nreverse acc) 'vector))))

(defun %row-end-cursor-limit (row text)
  "Maximum cursor offset allowed on ROW (before any trailing #\Newline)."
  (let ((h (row-home row))
        (e (row-end row)))
    (if (and (> e h)
             (<= e (length text))
             (char= (char text (1- e)) #\Newline))
        (1- e)
        e)))

(defun %find-row-index-for-pos (rows pos)
  "Binary search ROWS for the row index containing offset POS."
  (let ((count (length rows)))
    (if (zerop count)
        0
        (loop with low = 0
              with high = (1- count)
              while (< low high)
              for mid = (ash (+ low high 1) -1)
              do (if (<= (row-home (aref rows mid)) pos)
                     (setf low mid)
                     (setf high (1- mid)))
              finally (return low)))))

(defun rebuild-layout (model &optional canvas-width canvas-height)
  (when model
    (let* ((w (or canvas-width gui-window-gtk:*initial-window-width* 640))
           (h (or canvas-height gui-window-gtk:*initial-window-height* 400))
           (cols (%compute-wrap-cols w (viewer-char-width model)))
           (vis (%compute-visible-rows h (viewer-line-height model))))
      (setf (viewer-wrap-cols model) cols
            (viewer-visible-rows model) vis)
      (if (viewer-text model)
          (let* ((rows (build-wrapped-rows (viewer-text model) cols))
                 (max-first (max 0 (- (length rows) vis))))
            (setf (viewer-rows model) rows
                  (viewer-first-row model) (max 0 (min (viewer-first-row model) max-first))))
          (setf (viewer-rows model) nil
                (viewer-first-row model) 0)))))

(defun load-text-string (text &key (file-path nil) (model *viewer-model*) window)
  "Load TEXT into MODEL and reset cursor, selection, and scroll position."
  (when model
    (setf (viewer-text model) text
          (viewer-file-path model) file-path
          (viewer-cursor-pos model) 0
          (viewer-selection-anchor model) nil
          (viewer-first-row model) 0
          (viewer-dragging-p model) nil)
    (rebuild-layout model
                    (and window (width window))
                    (and window (height window)))))

(defun close-document (&optional (model *viewer-model*))
  "Clear the display area and reset MODEL to its initial empty state."
  (when model
    (setf (viewer-text model) nil
          (viewer-file-path model) nil
          (viewer-rows model) nil
          (viewer-cursor-pos model) 0
          (viewer-selection-anchor model) nil
          (viewer-first-row model) 0
          (viewer-dragging-p model) nil)))

;;; === selection & clipboard ==================================================
(defun selection-range (&optional (model *viewer-model*))
  "Return (START . END) for the active selection, or NIL if none."
  (when (and model
             (viewer-text model)
             (viewer-selection-anchor model))
    (let* ((len (length (viewer-text model)))
           (a (max 0 (min (viewer-selection-anchor model) len)))
           (b (max 0 (min (viewer-cursor-pos model) len)))
           (start (min a b))
           (end (max a b)))
      (when (< start end)
        (cons start end)))))

(defun clear-selection (&optional (model *viewer-model*))
  (when model
    (setf (viewer-selection-anchor model) nil)))

(defun %ensure-selection-anchor (model)
  (when (and model
             (viewer-text model)
             (null (viewer-selection-anchor model)))
    (setf (viewer-selection-anchor model) (viewer-cursor-pos model))))

(defun select-all (&optional (model *viewer-model*))
  "Move cursor to position 0 and select the entire document."
  (when (and model (viewer-text model))
    (let ((len (length (viewer-text model))))
      (setf (viewer-cursor-pos model) 0
            (viewer-first-row model) 0)
      (if (plusp len)
          (setf (viewer-selection-anchor model) len)
          (setf (viewer-selection-anchor model) nil)))))

(defun copy-selection (&optional (model *viewer-model*))
  "Copy selected text to clipboard and return the copied string, or NIL."
  (let ((range (selection-range model)))
    (when range
      (let ((selected (subseq (viewer-text model) (car range) (cdr range))))
        (gui-window-gtk:clipboard-set-text selected)
        selected))))

;;; === cursor & viewport navigation ===========================================
(defun %ensure-cursor-visible (model)
  (when (and model (viewer-text model) (viewer-rows model))
    (let* ((rows (viewer-rows model))
           (cur-row (%find-row-index-for-pos rows (viewer-cursor-pos model)))
           (first (viewer-first-row model))
           (vis (max 1 (viewer-visible-rows model)))
           (last-visible (+ first vis -1)))
      (cond
        ((< cur-row first)
         (setf (viewer-first-row model) cur-row))
        ((> cur-row last-visible)
         (setf (viewer-first-row model) (max 0 (- cur-row vis -1))))))))

(defun %set-cursor-pos (model new-pos &key extend-selection)
  (when (and model (viewer-text model))
    (let* ((len (length (viewer-text model)))
           (clamped (max 0 (min new-pos len))))
      (if extend-selection
          (%ensure-selection-anchor model)
          (clear-selection model))
      (setf (viewer-cursor-pos model) clamped)
      (%ensure-cursor-visible model))))

(defun scroll-lines (model delta)
  (when (and model (viewer-text model) (viewer-rows model))
    (let* ((total (length (viewer-rows model)))
           (vis (max 1 (viewer-visible-rows model)))
           (max-first (max 0 (- total vis))))
      (setf (viewer-first-row model)
            (max 0 (min max-first (+ (viewer-first-row model) delta)))))))

(defun move-cursor-left (model &key extend-selection)
  (when (and model (viewer-text model))
    (%set-cursor-pos model (1- (viewer-cursor-pos model))
                     :extend-selection extend-selection)))

(defun move-cursor-right (model &key extend-selection)
  (when (and model (viewer-text model))
    (%set-cursor-pos model (1+ (viewer-cursor-pos model))
                     :extend-selection extend-selection)))

(defun move-cursor-vertical (model delta-rows &key extend-selection (scroll-viewport nil))
  "Move cursor by DELTA-ROWS visual rows while preserving column."
  (when (and model (viewer-text model) (viewer-rows model))
    (let* ((text (viewer-text model))
           (rows (viewer-rows model))
           (total (length rows))
           (pos (viewer-cursor-pos model))
           (r-idx (%find-row-index-for-pos rows pos))
           (cur-row (aref rows r-idx))
           (col (- pos (row-home cur-row)))
           (target-idx (max 0 (min (1- total) (+ r-idx delta-rows))))
           (target-row (aref rows target-idx))
           (target-pos (min (%row-end-cursor-limit target-row text)
                            (+ (row-home target-row) col))))
      (when scroll-viewport
        (scroll-lines model delta-rows))
      (%set-cursor-pos model target-pos :extend-selection extend-selection))))

(defun move-cursor-home (model &key extend-selection)
  (when (and model (viewer-text model) (viewer-rows model))
    (let* ((rows (viewer-rows model))
           (r-idx (%find-row-index-for-pos rows (viewer-cursor-pos model)))
           (cur-row (aref rows r-idx)))
      (%set-cursor-pos model (row-home cur-row) :extend-selection extend-selection))))

(defun move-cursor-end (model &key extend-selection)
  (when (and model (viewer-text model) (viewer-rows model))
    (let* ((text (viewer-text model))
           (rows (viewer-rows model))
           (r-idx (%find-row-index-for-pos rows (viewer-cursor-pos model)))
           (cur-row (aref rows r-idx)))
      (%set-cursor-pos model (%row-end-cursor-limit cur-row text)
                       :extend-selection extend-selection))))

(defun move-cursor-file-start (model &key extend-selection)
  (when (and model (viewer-text model))
    (%set-cursor-pos model 0 :extend-selection extend-selection)))

(defun move-cursor-file-end (model &key extend-selection)
  (when (and model (viewer-text model))
    (%set-cursor-pos model (length (viewer-text model))
                     :extend-selection extend-selection)))

(defun page-up (model &key extend-selection)
  (when model
    (let ((vis (max 1 (viewer-visible-rows model))))
      (move-cursor-vertical model (- vis)
                            :extend-selection extend-selection
                            :scroll-viewport t))))

(defun page-down (model &key extend-selection)
  (when model
    (let ((vis (max 1 (viewer-visible-rows model))))
      (move-cursor-vertical model vis
                            :extend-selection extend-selection
                            :scroll-viewport t))))

(defun %pixel-to-text-pos (model lisp-window x y)
  (when (and model (viewer-text model) (viewer-rows model))
    (let* ((w (or (width lisp-window) 640))
           (h (or (height lisp-window) 400))
           (text-area-h (max 20 (- h *status-height*)))
           (text (viewer-text model))
           (rows (viewer-rows model))
           (cw (max 1 (viewer-char-width model)))
           (lh (max 1 (viewer-line-height model))))
      (when (and (<= 0 x)
                 (< x (- w *scrollbar-width*))
                 (<= 0 y)
                 (< y text-area-h))
        (let* ((rel-row (max 0 (floor (- y *padding-y*) lh)))
               (row-idx (+ (viewer-first-row model) rel-row))
               (last-visible-row (+ (viewer-first-row model)
                                    (viewer-visible-rows model))))
          (when (< row-idx (min (length rows) last-visible-row))
            (let* ((row (aref rows row-idx))
                   (rel-col (max 0 (round (- x *padding-x*) cw)))
                   (limit (%row-end-cursor-limit row text)))
              (min limit (+ (row-home row) rel-col)))))))))

;;; === file callbacks & dialogs ===============================================
(defun open-file (file-pair)
  (ecase (car file-pair)
    (:cancelled nil)
    (:selected
     (let* ((path (%uri-or-path->filepath (cdr file-pair)))
            (content (alexandria:read-file-into-string path)))
       (load-text-string content :file-path path)
       t))))

(defun cancel-open-file (info)
  (declare (ignore info))
  nil)

(defun present-shortcuts-dialog (&optional lisp-window)
  "Open a modal GTK4 dialog listing keyboard shortcuts."
  (let* ((app (and gui-app:*lisp-app* (gui-app:gtk4-app gui-app:*lisp-app*)))
         (parent (and app (gtk4:application-active-window app))))
    (when parent
      (let* ((dialog (gtk4:make-window))
             (box (gtk4:make-box :orientation gtk4:+orientation-vertical+ :spacing 12))
             (label (gtk4:make-label
                     :str (format nil
                                  "Keyboard Shortcuts~%~%~
                                   F1             Show this shortcuts window~%~
                                   Alt-f          Open file~%~
                                   Ctrl-c         Copy selected text to clipboard~%~
                                   Ctrl-q         Exit the application~%~
                                   Alt-a          Select all text~%~
                                   Alt-s          Clear selection~%~%~
                                   Navigation & Selection~%~
                                   Arrows         Move cursor~%~
                                   Shift+Move     Extend selection~%~
                                   Home / End     Start / end of line~%~
                                   Ctrl+Home/End  Start / end of file~%~
                                   PgUp / PgDn    Scroll by page")))
             (close-btn (gtk4:make-button :label "Close")))
        (setf (gtk4:window-title dialog) "Shortcuts"
              (gtk4:window-modal-p dialog) t
              (gtk4:window-transient-for dialog) parent
              (gtk4:window-default-size dialog) (list 440 360)
              (gtk4:widget-margin-top box) 16
              (gtk4:widget-margin-bottom box) 16
              (gtk4:widget-margin-start box) 20
              (gtk4:widget-margin-end box) 20
              (gtk4:label-xalign label) 0.0)
        (gtk4:connect close-btn "clicked"
                      (lambda (btn)
                        (declare (ignore btn))
                        (gtk4:window-close dialog)
                        (when lisp-window
                          (gui-window:steal-focus lisp-window))))
        (gtk4:box-append box label)
        (gtk4:box-append box close-btn)
        (setf (gtk4:window-child dialog) box)
        (gtk4:window-present dialog)))))

(defun about-dialog-data ()
  (list :authors (list "Jacek Podkanski")
        :website "https://github.com"
        :program-name "Text Viewer on Canvas"
        :comments "A read-only wrapped text viewer example built on clops-gui."
        :license "Public Domain"
        :system-information (format nil "~A ~A"
                                    (lisp-implementation-type)
                                    (lisp-implementation-version))
        :logo-icon-name "text-x-generic"))

;;; === drawing ================================================================
(defun %measure-font (model)
  (cairo:select-font-face *font-face* :normal :normal)
  (cairo:set-font-size *font-size*)
  (handler-bind
      ((simple-warning
         (lambda (w)
           (when (alexandria:starts-with-subseq
                  "bare references to struct types are deprecated."
                  (simple-condition-format-control w))
             (muffle-warning w)))))
    (multiple-value-bind (xb yb text-w text-h)
        (cairo:text-extents "MMMMMMMMMM")
      (declare (ignore xb yb))
      (let ((cw (max 6 (round (/ text-w 10.0))))
            (lh (max 14 (+ (ceiling text-h) 4))))
        (setf (viewer-char-width model) cw
              (viewer-line-height model) lh)))))

(defun %format-status-text (model)
  (let ((text (and model (viewer-text model))))
    (if (null text)
        "Open a file"
        (let* ((rows (viewer-rows model))
               (pos (viewer-cursor-pos model))
               (r-idx (if rows (%find-row-index-for-pos rows pos) 0))
               (row (and rows (< r-idx (length rows)) (aref rows r-idx)))
               (col (if row (- pos (row-home row)) 0))
               (sel (selection-range model))
               (sel-len (if sel (- (cdr sel) (car sel)) 0))
               (fname (if (viewer-file-path model)
                          (file-namestring (pathname (viewer-file-path model)))
                          "[Buffer]")))
          (format nil "~A  |  Ln ~D, Col ~D (pos ~D/~D)  |  Selected: ~D chars"
                  fname
                  (1+ r-idx)
                  (1+ col)
                  pos
                  (length text)
                  sel-len)))))

(defun %draw-status-bar (model w h)
  (let ((y0 (- h *status-height*)))
    (gui-color:set-rgba "#e8e8e8")
    (cairo:rectangle 0 y0 w *status-height*)
    (cairo:fill-path)

    (gui-color:set-rgba "#999999")
    (cairo:set-line-width 1.0)
    (cairo:move-to 0 y0)
    (cairo:line-to w y0)
    (cairo:stroke)

    (gui-color:set-rgba "black")
    (cairo:select-font-face *font-face* :normal :normal)
    (cairo:set-font-size 14)
    (cairo:move-to *padding-x* (+ y0 20))
    (cairo:show-text (%format-status-text model))))

(defun %draw-scrollbar (model w text-area-h)
  (let* ((rows (and model (viewer-rows model)))
         (total (if rows (length rows) 0))
         (vis (if model (max 1 (viewer-visible-rows model)) 1)))
    (when (> total vis)
      (let* ((sb-x (- w *scrollbar-width*))
             (track-h text-area-h)
             (thumb-h (max 20 (round (* track-h (/ vis (float total))))))
             (max-first (max 1 (- total vis)))
             (ratio (/ (viewer-first-row model) (float max-first)))
             (thumb-y (round (* (- track-h thumb-h) ratio))))
        (gui-color:set-rgba "#dcdca0")
        (cairo:rectangle sb-x 0 *scrollbar-width* track-h)
        (cairo:fill-path)

        (gui-color:set-rgba "#888866")
        (cairo:rectangle (+ sb-x 1) thumb-y (- *scrollbar-width* 2) thumb-h)
        (cairo:fill-path)))))

(defun %draw-text-area (model w text-area-h)
  ;; Yellow background for the text display area
  (gui-color:set-rgba "yellow")
  (cairo:rectangle 0 0 w text-area-h)
  (cairo:fill-path)

  (let ((text (and model (viewer-text model))))
    (when text
      (let* ((rows (viewer-rows model))
             (total-rows (length rows))
             (first-r (viewer-first-row model))
             (vis (viewer-visible-rows model))
             (last-r (min total-rows (+ first-r vis)))
             (cw (viewer-char-width model))
             (lh (viewer-line-height model))
             (sel (selection-range model))
             (cur-pos (viewer-cursor-pos model))
             (cursor-drawn-p nil))
        (cairo:select-font-face *font-face* :normal :normal)
        (cairo:set-font-size *font-size*)

        (loop for r-idx from first-r below last-r
              for screen-row from 0
              for row = (aref rows r-idx)
              for row-start = (row-home row)
              for row-limit = (%row-end-cursor-limit row text)
              for y-top = (+ *padding-y* (* screen-row lh))
              for baseline = (+ y-top (- lh 4))
              do ;; 1. Single lime highlight rectangle for selected span on this row
                 (when sel
                   (let ((s0 (max row-start (car sel)))
                         (s1 (min row-limit (cdr sel))))
                     (when (< s0 s1)
                       (gui-color:set-rgba "lime")
                       (cairo:rectangle (+ *padding-x* (* (- s0 row-start) cw))
                                        y-top
                                        (* (- s1 s0) cw)
                                        lh)
                       (cairo:fill-path))))
                 ;; 2. Single draw call for the visible row text
                 (when (< row-start row-limit)
                   (gui-color:set-rgba "black")
                   (cairo:move-to *padding-x* baseline)
                   (cairo:show-text (subseq text row-start row-limit)))
                 ;; 3. Cursor indicator if on this row
                 (let ((next-home (if (< (1+ r-idx) total-rows)
                                      (row-home (aref rows (1+ r-idx)))
                                      (1+ (length text)))))
                   (when (and (not cursor-drawn-p)
                              (<= row-start cur-pos row-limit)
                              (< cur-pos next-home))
                     (let ((cx (+ *padding-x* (* (- cur-pos row-start) cw))))
                       (gui-color:set-rgba "black")
                       (cairo:set-line-width 2.0)
                       (cairo:move-to cx y-top)
                       (cairo:line-to cx (+ y-top lh))
                       (cairo:stroke)
                       (setf cursor-drawn-p t))))))))
  (%draw-scrollbar model w text-area-h))

(defmethod draw-window ((window boxes-window))
  (let* ((model *viewer-model*)
         (w (or (width window)
                (car (gui-window:dimensions window))
                gui-window-gtk:*initial-window-width*
                640))
         (h (or (height window)
                (cdr (gui-window:dimensions window))
                gui-window-gtk:*initial-window-height*
                400))
         (text-area-h (max 20 (- h *status-height*))))
    (when model
      (%measure-font model)
      (let ((expected-cols (%compute-wrap-cols w (viewer-char-width model)))
            (expected-vis (%compute-visible-rows h (viewer-line-height model))))
        (when (or (/= expected-cols (viewer-wrap-cols model))
                  (/= expected-vis (viewer-visible-rows model))
                  (and (viewer-text model) (null (viewer-rows model))))
          (rebuild-layout model w h))))

    (gui-drawing:with-clip-rect (0 0 w text-area-h)
      (%draw-text-area model w text-area-h))

    (%draw-status-bar model w h)))

;;; === events =================================================================
(defun %shift-held-p (mods)
  (and (member :shift mods) t))

(defun %ctrl-held-p (mods)
  (and (member :ctrl mods) t))

(defun %alt-held-p (mods)
  (and (member :alt mods) t))

(defun %handle-action (action &optional lisp-window)
  (let ((model *viewer-model*))
    (cond
      ((string= action "open")
       (gui-window-gtk:present-file-open-dialog :title "Open Text File"))
      ((string= action "close")
       (close-document model))
      ((string= action "exit")
       (gui-window-gtk:close-all-windows-and-quit))
      ((string= action "select-all")
       (select-all model))
      ((string= action "clear-selection")
       (clear-selection model))
      ((string= action "copy")
       (copy-selection model))
      ((string= action "shortcuts")
       (present-shortcuts-dialog lisp-window))
      ((string= action "about")
       (gui-window-gtk:present-about-dialog (about-dialog-data))))))

(defun %handle-key-pressed (key-name mods &optional lisp-window)
  (let ((model *viewer-model*)
        (shift-p (%shift-held-p mods))
        (ctrl-p (%ctrl-held-p mods))
        (alt-p (%alt-held-p mods)))
    (cond
      ((string= key-name "F1")
       (%handle-action "shortcuts" lisp-window))
      ((and alt-p (string-equal key-name "f"))
       (%handle-action "open" lisp-window))
      ((and ctrl-p (string-equal key-name "c"))
       (%handle-action "copy" lisp-window))
      ((and ctrl-p (string-equal key-name "q"))
       (%handle-action "exit" lisp-window))
      ((and alt-p (string-equal key-name "a"))
       (%handle-action "select-all" lisp-window))
      ((and alt-p (string-equal key-name "s"))
       (%handle-action "clear-selection" lisp-window))
      ((and (not ctrl-p) (not alt-p) (string= key-name "Left"))
       (move-cursor-left model :extend-selection shift-p))
      ((and (not ctrl-p) (not alt-p) (string= key-name "Right"))
       (move-cursor-right model :extend-selection shift-p))
      ((and (not ctrl-p) (not alt-p) (string= key-name "Up"))
       (let ((rows (and model (viewer-rows model)))
             (pos (and model (viewer-cursor-pos model))))
         (move-cursor-vertical model -1
                               :extend-selection shift-p
                               :scroll-viewport (and rows
                                                     (= (%find-row-index-for-pos rows pos)
                                                        (viewer-first-row model))))))
      ((and (not ctrl-p) (not alt-p) (string= key-name "Down"))
       (let* ((rows (and model (viewer-rows model)))
              (pos (and model (viewer-cursor-pos model)))
              (last-vis (+ (viewer-first-row model) (viewer-visible-rows model) -1)))
         (move-cursor-vertical model 1
                               :extend-selection shift-p
                               :scroll-viewport (and rows
                                                     (= (%find-row-index-for-pos rows pos)
                                                        last-vis)))))
      ((and ctrl-p (not alt-p) (string= key-name "Home"))
       (move-cursor-file-start model :extend-selection shift-p))
      ((and ctrl-p (not alt-p) (string= key-name "End"))
       (move-cursor-file-end model :extend-selection shift-p))
      ((and (not ctrl-p) (not alt-p) (string= key-name "Home"))
       (move-cursor-home model :extend-selection shift-p))
      ((and (not ctrl-p) (not alt-p) (string= key-name "End"))
       (move-cursor-end model :extend-selection shift-p))
      ((member key-name '("Page_Up" "Page Up") :test #'string=)
       (page-up model :extend-selection shift-p))
      ((member key-name '("Page_Down" "Page Down") :test #'string=)
       (page-down model :extend-selection shift-p)))))

(defvar *shift-button-down-p* nil)

(defmethod process-gtk-event ((lisp-window boxes-window) event args)
  (let ((model *viewer-model*))
    (case event
      (:focus-enter
       (gui-window:steal-focus lisp-window))
      ((:motion :motion-enter)
       (destructuring-bind (x y) args
         (gui-app:mouse-motion-enter lisp-window x y)
         (when (and model (viewer-dragging-p model) (viewer-text model))
           (let ((pos (%pixel-to-text-pos model lisp-window x y)))
             (when pos
               (%set-cursor-pos model pos :extend-selection t))))))
      (:motion-leave
       (gui-app:mouse-motion-leave))
      (:pressed
       (destructuring-bind (button x y) args
         (gui-app:mouse-button-pressed button)
         (gui-window:steal-focus lisp-window)
         (when (and (= button 1) model (viewer-text model))
           (let ((pos (%pixel-to-text-pos model lisp-window x y)))
             (when pos
               (if *shift-button-down-p*
                   (%set-cursor-pos model pos :extend-selection t)
                   (progn
                     (%set-cursor-pos model pos :extend-selection nil)
                     (setf (viewer-selection-anchor model) pos)))
               (setf (viewer-dragging-p model) t))))))
      (:released
       (destructuring-bind (button _x _y) args
         (declare (ignore _x _y))
         (gui-app:mouse-button-released button)
         (when (= button 1)
           (when model
             (setf (viewer-dragging-p model) nil)
             (unless (selection-range model)
               (clear-selection model))))))
      (:scroll
       (destructuring-bind (_dx dy) args
         (declare (ignore _dx))
         (when model
           (cond ((> dy 0) (scroll-lines model 3))
                 ((< dy 0) (scroll-lines model -3))))))
      (:resize
       (destructuring-bind (new-width new-height) args
         (gui-window:window-resize new-width new-height lisp-window)
         (setf (width lisp-window) new-width
               (height lisp-window) new-height)
         (rebuild-layout model new-width new-height)))
      (:key-pressed
       (destructuring-bind (_entered key-name _key-code mods) args
         (declare (ignore _entered _key-code))
         (when (member key-name '("Shift_L" "Shift_R") :test #'string=)
           (setf *shift-button-down-p* t))
         (%handle-key-pressed key-name mods lisp-window)
         (gui-window:steal-focus lisp-window)))
      (:key-released
       (destructuring-bind (_entered key-name _key-code _mods) args
         (declare (ignore _entered _key-code _mods))
         (when (member key-name '("Shift_L" "Shift_R") :test #'string=)
           (setf *shift-button-down-p* nil))))
      (:menu-simple
       (destructuring-bind (action) args
         (%handle-action action lisp-window)
         (gui-window:steal-focus lisp-window)))
      (otherwise nil)))
  (gui-window:redraw-canvas lisp-window (format nil "~A" event)))

;;; === menu & entrypoints =====================================================
(defun menu-bar (app lisp-window)
  (let ((menu (gio:make-menu)))
    (gui-menu:build-menu
     menu
     (gui-menu:prepare-submenu
      "File"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Open" "open")
        (gui-menu:prepare-item-simple lisp-window app menu "Close" "close")))
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Exit" "exit"))))
     (gui-menu:prepare-submenu
      "Edit"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Select All" "select-all")
        (gui-menu:prepare-item-simple lisp-window app menu "Clear Selection" "clear-selection")
        (gui-menu:prepare-item-simple lisp-window app menu "Copy" "copy"))))
     (gui-menu:prepare-submenu
      "Help"
      (gui-menu:prepare-section
       nil
       (gui-menu:build-items
        (gui-menu:prepare-item-simple lisp-window app menu "Shortcuts" "shortcuts")
        (gui-menu:prepare-item-simple lisp-window app menu "About" "about")))))
    menu))

(defun init ()
  (setf *viewer-model* (make-viewer-model)
        *shift-button-down-p* nil
        gui-app:*client*
        (make-instance 'gui-app:client
                       :process-event 'text-viewer-on-canvas::process-gtk-event
                       :draw          'text-viewer-on-canvas::draw-window
                       :menu-bar      'text-viewer-on-canvas::menu-bar
                       :open-file     'text-viewer-on-canvas::open-file
                       :cancel-open   'text-viewer-on-canvas::cancel-open-file)
        gui-window-gtk:*initial-window-width*  640
        gui-window-gtk:*initial-window-height* 400
        gui-window-gtk:*initial-title*         "Text Viewer on Canvas"))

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
    (load-text-string
     (format nil "First line of the text viewer.~%Second line is longer so it wraps across multiple visual rows when rendered.~%Third line.")
     :file-path "/tmp/sample.txt"
     :window window)
    (process-gtk-event window :resize '(320 220))
    (process-gtk-event window :key-pressed '("" "Right" 114 (:shift)))
    (process-gtk-event window :key-pressed '("" "Right" 114 (:shift)))
    (process-gtk-event window :key-pressed '("" "Down" 116 (:shift)))
    (let ((partial-sel (selection-range *viewer-model*)))
      (process-gtk-event window :key-pressed '("a" "a" 38 (:alt)))
      (values partial-sel
              (viewer-cursor-pos *viewer-model*)
              (selection-range *viewer-model*)))))
