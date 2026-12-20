;;; rounded-ui-render.el --- SVG borders and display helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Build the display strings used in minibuffer and popup margins.
;; Both modes use the same display checks and popup registry.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'svg)

(defgroup rounded-ui nil "Round windows, popups and tabs." :group 'frames)

(defcustom rounded-ui-radius nil
  "Minibuffer corner radius in pixels, or nil for 35% of the line height."
  :type '(choice (const :tag "Automatic" nil) natnum))

(defcustom rounded-ui-padding nil
  "Horizontal minibuffer padding in pixels, or nil for 55% of the line height."
  :type '(choice (const :tag "Automatic" nil) natnum))

(defcustom rounded-ui-inset nil
  "Outer minibuffer inset in pixels, or nil for balanced vertical padding."
  :type '(choice (const :tag "Automatic" nil) natnum))

(defcustom rounded-ui-child-radius 6
  "Horizontal corner radius in pixels, limited by the child margin width."
  :type 'natnum)

(defface rounded-ui-border '((t :inherit minibuffer-prompt))
  "Outline color.")

;;; Display and popup detection

(defvar rounded-ui--windows (make-hash-table :test #'eq)
  "Map each decorated window to its `rounded-ui--state' record.")

(defun rounded-ui--popup-window (frame)
  "Return the live root window of FRAME if it is a visible popup.
Exclude outline strips, minibuffers and frames with split windows."
  (when (and (frame-parent frame)
             (not (frame-parameter frame 'rounded-ui-strip))
             (eq t (frame-visible-p frame)))
    (let ((window (frame-root-window frame)))
      (and (window-live-p window) (not (window-minibuffer-p window)) window))))

(defun rounded-ui--svg-supported-p (&optional frame)
  "Return non-nil if FRAME can display SVG images.
FRAME defaults to the selected frame."
  (and (display-images-p frame) (image-type-available-p 'svg)))

(cl-defun rounded-ui--rgb-hex ((red green blue))
  "Convert normalized RED, GREEN and BLUE components to a six-digit SVG color."
  (color-rgb-to-hex red green blue 2))

(defun rounded-ui--svg-color (color frame)
  "Resolve COLOR on FRAME to a six-digit SVG color.
Return COLOR unchanged if Emacs cannot resolve it."
  (if-let* ((rgb (color-values color frame)))
      (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (ash v -8)) rgb))
    color))

;;; Border rendering

(cl-defstruct rounded-ui--geometry
  "Pixel dimensions and colors used to draw a window border.
Padding is the width of each margin.  Shift aligns the left border
with the character grid.  Trim removes pixels from the top edge to
compensate for a divider above the minibuffer."
  body-width padding line-height color background outer-background
  inset edge-height popup (shift 0) (trim 0) radius window-width)

;;;; Dimensions

(defun rounded-ui--auto-radius (height)
  "Return the default corner radius for a tab or minibuffer of line HEIGHT."
  (round (* 0.35 height)))

(defun rounded-ui--radius (height)
  "Return the minibuffer corner radius for line HEIGHT, both in pixels."
  (min (1- height) (or rounded-ui-radius (rounded-ui--auto-radius height))))

(defun rounded-ui--padding (height radius)
  "Return horizontal padding for line HEIGHT and corner RADIUS in pixels."
  (max (1+ radius) (or rounded-ui-padding (round (* 0.55 height)))))

(defun rounded-ui--row-height (geometry part)
  "Return the height in pixels of PART of the border in GEOMETRY."
  (pcase-exhaustive part
    ('top (- (rounded-ui--geometry-edge-height geometry)
             (rounded-ui--geometry-trim geometry)))
    ('side (rounded-ui--geometry-line-height geometry))
    ((or 'bottom 'footer) (rounded-ui--geometry-edge-height geometry))))

;;;; SVG tiles

(defun rounded-ui--masked-edge-p (geometry part)
  "Return non-nil if PART uses a transparent inset in GEOMETRY."
  (and (> (rounded-ui--geometry-inset geometry) 0)
       (or (eq part 'bottom)
           (and (eq part 'top) (zerop (rounded-ui--geometry-trim geometry))))))

(defun rounded-ui--svg-view (x y width height)
  "Create a WIDTH by HEIGHT pixel SVG with its view starting at X, Y."
  (svg-create width height :viewBox (format "%d %d %d %d" x y width height)))

(defun rounded-ui--tile (geometry part x width)
  "Render WIDTH pixels starting at X in PART of the border in GEOMETRY.
The SVG has three rows.  The footer spans the full window width."
  (pcase-let* (((cl-struct rounded-ui--geometry
                           body-width padding color background outer-background
                           radius popup trim inset window-width)
                geometry)
               (height (rounded-ui--row-height geometry part))
               (y (pcase part ('top 0) ('side height) (_ (* 2 height))))
               (outline-width (if (eq part 'footer) window-width
                                (+ body-width (* 2 padding))))
               (offset (if (eq part 'top) (- inset trim) inset))
               (mask (rounded-ui--masked-edge-p geometry part))
               (corner (min radius (- height offset 1)))
               (svg (rounded-ui--svg-view x y width height)))
    (unless mask
      (svg-rectangle svg x y width height :fill outer-background))
    (svg-rectangle svg 0.5 (+ offset 0.5) (1- outline-width)
                   (- (* 3 height) (* offset 2) 1)
                   :rx (if popup radius corner)
                   :ry (if popup (min radius (- height 0.5)) corner)
                   :fill (if mask "none" background)
                   :stroke color :stroke-width 1)
    (svg-image svg :ascent (if (or mask (eq part 'side)) 'center 100)
               :mask (and mask 'heuristic) :scale 1)))

;;;; Margin glyphs

(defun rounded-ui--margin (area image)
  "Return a space that displays IMAGE in margin AREA."
  (propertize " " 'display (list (list 'margin area) image)))

(defun rounded-ui--rule (geometry part)
  "Draw a one-pixel horizontal rule inside the inset of PART in GEOMETRY."
  (pcase-let* (((cl-struct rounded-ui--geometry
                           body-width edge-height inset color)
                geometry)
               (svg (svg-create body-width 1))
               (offset (if (eq part 'top) inset (- edge-height 1 inset)))
               (rise (- (/ (1- edge-height) 2) offset)))
    (svg-rectangle svg 0 0 body-width 1 :fill color)
    (propertize " " 'display
                (list (list 'raise (/ (float rise) edge-height))
                      (svg-image svg :ascent 'center :scale 1)))))

(define-fringe-bitmap 'rounded-ui-top [#xffff] 1 16 'top)
(define-fringe-bitmap 'rounded-ui-bottom [#xffff] 1 16 'bottom)

(defun rounded-ui--sides (padding color shift)
  "Return one-pixel borders of COLOR in margins of PADDING pixels each.
SHIFT adds space before the left border, in pixels."
  ;; Fill the remaining margin so an extending face cannot bleed into it.
  (cl-flet ((space (area width)
              (when (> width 0)
                (rounded-ui--margin area
                                    `(space :width (,width) :height (1))))))
    ;; Emacs extends a glyph's background to the full row height.
    (let* ((stroke (propertize " " 'face (list :height 1 :background color)))
           (left (rounded-ui--margin 'left-margin stroke))
           (offset (space 'left-margin shift))
           (gap (1- padding)))
      ;; Keep the first two display specs in left/right order like the caps.
      (concat (or offset left)
              (space 'right-margin gap)
              (when offset left)
              (space 'left-margin gap)
              (rounded-ui--margin 'right-margin stroke)))))

(defun rounded-ui--popup-fringes (part)
  "Extend the top or bottom edge given by PART across both popup fringes."
  (let ((bitmap (if (eq part 'top) 'rounded-ui-top 'rounded-ui-bottom)))
    (mapconcat (lambda (area)
                 (propertize " " 'display (list area bitmap 'rounded-ui-border)))
               '(left-fringe right-fringe))))

;;;; Row assembly

(defun rounded-ui--row (geometry part)
  "Return the display string for PART of the border in GEOMETRY.
PART is `top', `side' or `bottom'."
  (pcase-let* (((cl-struct rounded-ui--geometry
                           body-width padding color popup shift)
                geometry)
               (side (eq part 'side)))
    (if (and side (not popup))
        (rounded-ui--sides padding color shift)
      (cl-flet ((tile (x width) (rounded-ui--tile geometry part x width)))
        (concat
         (rounded-ui--margin 'left-margin (tile (- shift) (+ shift padding)))
         (rounded-ui--margin 'right-margin
                             (tile (+ padding body-width) padding))
         (when (and popup (not side))
           (rounded-ui--popup-fringes part))
         (unless side
           (if (rounded-ui--masked-edge-p geometry part)
               (rounded-ui--rule geometry part)
             ;; Candidates can pass their faces to overlay strings.
             (propertize " " 'display (tile padding body-width)
                         'face '(:underline nil :strike-through nil
                                            :overline nil)))))))))

(provide 'rounded-ui-render)
;;; rounded-ui-render.el ends here
