;;; rounded-ui-render.el --- SVG borders and display helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Build the display strings used in minibuffer and popup margins.
;; Both modes use the same display checks and popup registry.

;;; Code:

(require 'cl-lib)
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
    (let ((w (frame-root-window frame)))
      (and (window-live-p w) (not (window-minibuffer-p w)) w))))

(defun rounded-ui--svg-supported-p (&optional frame)
  "Return non-nil if FRAME can display SVG images.
FRAME defaults to the selected frame."
  (and (display-images-p frame) (image-type-available-p 'svg)))

(defun rounded-ui--svg-color (color frame)
  "Resolve COLOR on FRAME to a six-digit SVG color.
Return COLOR unchanged if Emacs cannot resolve it."
  (if-let* ((rgb (color-values color frame)))
      (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (ash v -8)) rgb))
    color))

;;; Border images and margin strings

(defun rounded-ui--radius (height)
  "Return the minibuffer corner radius for line HEIGHT, both in pixels."
  (min (1- height) (or rounded-ui-radius (round (* 0.35 height)))))

(defun rounded-ui--padding (height radius)
  "Return horizontal padding for line HEIGHT and corner RADIUS in pixels."
  (max (1+ radius) (or rounded-ui-padding (round (* 0.55 height)))))

(defun rounded-ui--tile (width height x y w h color bg outer inset cap
                               &optional popup)
  "Return an SVG image of a tile from a WIDTH by HEIGHT pixel outline.
X and Y locate the tile's top left corner.  W and H give its pixel size.
Use COLOR for the stroke, BG for the interior and OUTER for the exterior.
INSET moves the horizontal edges inward by that many pixels.
When CAP is t and INSET is positive, mask the background.  A CAP of
`compact' keeps the fill.  POPUP allows different corner radii per axis."
  (let* ((mask (and (eq cap t) (> inset 0)))
         (radius (min rounded-ui-radius (- h inset 1)))
         (svg (svg-create w h :viewBox (format "%d %d %d %d" x y w h))))
    (unless mask (svg-rectangle svg x y w h :fill outer))
    (svg-rectangle svg 0.5 (+ inset 0.5) (1- width)
                   (- height (* inset 2) 1)
                   :rx (if popup rounded-ui-radius radius)
                   :ry (if popup (min rounded-ui-radius (- h 0.5)) radius)
                   :fill (if mask "none" bg) :stroke color :stroke-width 1)
    (svg-image svg :ascent (if (and cap (not mask)) 100 'center)
               :mask (and mask 'heuristic) :scale 1)))

(defun rounded-ui--margin (area image)
  "Return a space that displays IMAGE in margin AREA."
  (propertize " " 'display (list (list 'margin area) image)))

(defun rounded-ui--rule (body h y color inset)
  "Return a one-pixel rule of width BODY and color COLOR in a row H pixels tall.
Offset the rule by INSET pixels from the top if Y is zero, else the bottom."
  (let* ((s (svg-create body 1))
         (rise (- (/ (1- h) 2) (if (zerop y) inset (- h 1 inset)))))
    (svg-rectangle s 0 0 body 1 :fill color)
    (propertize " " 'display
                (list (list 'raise (/ (float rise) h))
                      (svg-image s :ascent 'center :scale 1)))))

(define-fringe-bitmap 'rounded-ui-top [#xffff] 1 16 'top)
(define-fringe-bitmap 'rounded-ui-bottom [#xffff] 1 16 'bottom)

(defun rounded-ui--side (area color)
  "Return a strip of COLOR that fills the row height in margin AREA."
  ;; Emacs extends a glyph's background to the row edges, even for tall faces.
  (rounded-ui--margin area
                      (propertize " " 'face
                                  (list :height 1 :background color))))

(defun rounded-ui--sides (left right color shift)
  "Return one-pixel borders of COLOR in margins LEFT and RIGHT pixels wide.
SHIFT adds space before the left border, in pixels."
  ;; An extending face (e.g. org-block-end-line) can spread the last
  ;; glyph's background across the remaining margin.  Fill it explicitly.
  (cl-flet ((space (area width)
              (when (> width 0)
                (rounded-ui--margin area
                                    `(space :width (,width) :height (1))))))
    ;; Keep the first two display specs in left/right order like the caps.
    (concat (if (> shift 0)
                (space 'left-margin shift)
              (rounded-ui--side 'left-margin color))
            (space 'right-margin (1- right))
            (when (> shift 0) (rounded-ui--side 'left-margin color))
            (space 'left-margin (1- left))
            (rounded-ui--side 'right-margin color))))

(defun rounded-ui--row (body pad h y color bg outer inset
                             &optional cap popup shift)
  "Return a display string for one row of the outline at pixel offset Y.
BODY is the text width, PAD the padding on each side and H the row height,
all in pixels.  SHIFT offsets the left edge to align with column margins.
CAP selects a top or bottom edge instead of a body row.  For COLOR, BG,
OUTER, INSET, CAP and POPUP, see `rounded-ui--tile'."
  (let ((shift (or shift 0)))
    (if (and (not cap) (not popup))
        (rounded-ui--sides pad pad color shift)
      (cl-flet ((tile (x w)
                  (rounded-ui--tile (+ body pad pad) (* 3 h) x y w h
                                    color bg outer inset cap popup)))
        (concat (rounded-ui--margin 'left-margin (tile (- shift) (+ shift pad)))
                (rounded-ui--margin 'right-margin (tile (+ pad body) pad))
                (when (and popup cap)
                  (let ((bitmap (if (zerop y) 'rounded-ui-top
                                  'rounded-ui-bottom)))
                    (concat (propertize " " 'display
                                        (list 'left-fringe bitmap
                                              'rounded-ui-border))
                            (propertize " " 'display
                                        (list 'right-fringe bitmap
                                              'rounded-ui-border)))))
                (when cap
                  (if (and (eq cap t) (> inset 0))
                      (rounded-ui--rule body h y color inset)
                    ;; Candidates can pass their faces to overlay strings.
                    (propertize " " 'display (tile pad body)
                                'face '(:underline nil :strike-through nil
                                                   :overline nil)))))))))

(provide 'rounded-ui-render)
;;; rounded-ui-render.el ends here
