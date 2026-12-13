(defpackage #:gui-color
  (:use #:cl)
  (:export
   #:clear-rgba-cache
   #:rgba-for-color
   #:set-rgba))

(in-package #:gui-color)

(declaim (optimize (speed 0) (safety 3) (debug 3)))

;;; A small named-color table. GDK has hundreds, but the applications in this
;;; repo use only a handful; #RRGGBB / #RRGGBBAA covers everything else.
;;; Values are (RED GREEN BLUE ALPHA) in 0.0–1.0, matching CAIRO:SET-SOURCE-RGBA.
(defparameter *named-colors*
  '(("black"             . (0.0   0.0   0.0   1.0))
    ("white"             . (1.0   1.0   1.0   1.0))
    ("red"               . (1.0   0.0   0.0   1.0))
    ("green"             . (0.0   0.502 0.0   1.0))
    ("blue"              . (0.0   0.0   1.0   1.0))
    ("yellow"            . (1.0   1.0   0.0   1.0))
    ("orange"            . (1.0   0.647 0.0   1.0))
    ("purple"            . (0.502 0.0   0.502 1.0))
    ("pink"              . (1.0   0.753 0.796 1.0))
    ("gray"              . (0.502 0.502 0.502 1.0))
    ("grey"              . (0.502 0.502 0.502 1.0))
    ("silver"            . (0.753 0.753 0.753 1.0))
    ("gainsboro"         . (0.863 0.863 0.863 1.0))
    ("lime"              . (0.0   1.0   0.0   1.0))
    ("khaki"             . (0.941 0.902 0.549 1.0))
    ("darkgreen"         . (0.0   0.392 0.0   1.0))
    ("light gray"        . (0.827 0.827 0.827 1.0))
    ("light grey"        . (0.827 0.827 0.827 1.0))
    ("light blue"        . (0.678 0.847 0.902 1.0))
    ("light yellow"      . (1.0   1.0   0.878 1.0))
    ("light green"       . (0.565 0.933 0.565 1.0))
    ("light sky blue"    . (0.529 0.808 0.980 1.0))
    ("sky blue"          . (0.529 0.808 0.922 1.0))
    ("light steel blue"  . (0.690 0.769 0.871 1.0))
    ("cornflower blue"   . (0.392 0.584 0.929 1.0)))
  "Named colors as an alist of (NAME . (R G B A)) with components in 0.0–1.0.")

(defparameter *rgba-cache* (make-hash-table :test #'equal)
  "Cache mapping color strings to (R G B A) lists.")

(defun clear-rgba-cache ()
  (clrhash *rgba-cache*))

(defun %hex-digit-value (char)
  (or (digit-char-p char 16)
      (error "~S is not a hex digit" char)))

(defun %parse-hex-color (string start)
  "Parse #RGB, #RRGGBB, or #RRGGBBAA starting at START in STRING.
Returns (VALUES R G B A) with components in 0.0–1.0, or signals an error."
  (let* ((len (- (length string) start))
         (digits (subseq string start)))
    (labels ((%byte (a b)
               (/ (logior (ash (%hex-digit-value a) 4)
                          (%hex-digit-value b))
                  255.0)))
      (case len
        (3 (let ((r (%hex-digit-value (char digits 0)))
                 (g (%hex-digit-value (char digits 1)))
                 (b (%hex-digit-value (char digits 2))))
             (values (/ r 15.0) (/ g 15.0) (/ b 15.0) 1.0)))
        (6 (values (%byte (char digits 0) (char digits 1))
                   (%byte (char digits 2) (char digits 3))
                   (%byte (char digits 4) (char digits 5))
                   1.0))
        (8 (values (%byte (char digits 0) (char digits 1))
                   (%byte (char digits 2) (char digits 3))
                   (%byte (char digits 4) (char digits 5))
                   (%byte (char digits 6) (char digits 7))))
        (t (error "Unsupported hex color length ~D in ~S" len string))))))

(defun %parse-color (color)
  "Return (VALUES R G B A) with components in 0.0–1.0 for COLOR, or signal an error.
Accepts #RGB, #RRGGBB, #RRGGBBAA, or a name from *NAMED-COLORS*."
  (check-type color string)
  (cond
    ((and (plusp (length color)) (char= (char color 0) #\#))
     (%parse-hex-color color 1))
    (t
     (let ((entry (assoc (string-downcase color) *named-colors*
                         :test #'string=)))
       (unless entry
         (error "~S is not a valid color" color))
       (values-list (cdr entry))))))

(defun rgba-for-color (color)
  "Return (R G B A) as a list of floats for COLOR, caching the result.
COLOR may be a #RGB / #RRGGBB / #RRGGBBAA hex string or a name from *NAMED-COLORS*.
Signals an error for unknown names or malformed hex strings."
  (check-type color string)
  (multiple-value-bind (cached presentp)
      (gethash color *rgba-cache*)
    (if presentp
        cached
        (let ((rgba (multiple-value-call #'list (%parse-color color))))
          (setf (gethash color *rgba-cache*) rgba)
          rgba))))

(defun set-rgba (color)
  "Set the current Cairo source color to COLOR."
  (apply #'cairo:set-source-rgba (rgba-for-color color)))
