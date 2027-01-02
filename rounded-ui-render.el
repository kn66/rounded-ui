;;; rounded-ui-render.el --- SVG borders and display helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2027 kn66

;; Author: kn66 <kn66@users.noreply.github.com>
;; Assisted-by: Codex:gpt-6
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of rounded-ui.
;;
;; rounded-ui is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; rounded-ui is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with rounded-ui.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Build the display strings used in window, minibuffer and popup margins.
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
  "Child frame corner radius in pixels, limited by the margin width."
  :type 'natnum)

(defface rounded-ui-border '((t :inherit minibuffer-prompt))
  "Outline color.")

;;; Display and popup detection

(defvar rounded-ui--windows (make-hash-table :test #'eq)
  "Map each decorated window to its `rounded-ui--state' record.")

(defun rounded-ui--popup-side (main)
  "Return the sole narrow left or right side window adjacent to MAIN."
  (when-let* ((parent (window-parent main))
              ((eq parent (frame-root-window (window-frame main))))
              (side (or (window-next-sibling main) (window-prev-sibling main)))
              ((window-live-p side))
              ((= (window-child-count parent) 2))
              ((memq (window-parameter side 'window-side) '(left right)))
              ((= (window-pixel-height main) (window-pixel-height side)))
              ((zerop (window-right-divider-width (window-child parent))))
              (column (frame-char-width (window-frame main)))
              ((<= (* 2 column) (window-pixel-width side) (* 3 column)))
              ((> (window-pixel-width main) (* 3 column))))
    side))

(defun rounded-ui--popup-target (frame)
  "Return (MAIN . SIDE) for a supported visible popup FRAME, or nil.
SIDE is nil for a single-window popup."
  (when-let* (((frame-parent frame))
              ((eq t (frame-visible-p frame)))
              (main (window-main-window frame))
              ((window-live-p main))
              ((not (window-minibuffer-p main))))
    (if (window-parent main)
        (when-let* ((side (rounded-ui--popup-side main)))
          (cons main side))
      (cons main nil))))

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
  (pcase (color-values color frame)
    (`(,red ,green ,blue)
     (format "#%02x%02x%02x" (ash red -8) (ash green -8) (ash blue -8)))
    (_ color)))

(defface rounded-ui-window-border-active '((t :inherit minibuffer-prompt))
  "Foreground color of selected window and tab borders."
  :group 'rounded-ui)

(defface rounded-ui-window-border-inactive '((t ()))
  "Foreground color of unselected window and tab borders.
If unspecified, mix 25% of the default foreground into the background."
  :group 'rounded-ui)

(defun rounded-ui--border-color (frame active)
  "Return the border color for an ACTIVE or inactive tab or window on FRAME."
  (if-let* ((fg (if active
                    (face-foreground 'rounded-ui-window-border-active frame 'default)
                  (face-foreground 'rounded-ui-window-border-inactive frame t))))
      (rounded-ui--svg-color fg frame)
    (rounded-ui--rgb-hex
     (color-blend (color-name-to-rgb (face-foreground 'default frame) frame)
                  (color-name-to-rgb (face-background 'default frame) frame)
                  0.25))))

(defun rounded-ui--inner-fringes (window)
  "Move WINDOW's fringes inside its margins and return the original settings."
  (pcase-let* ((fringes (window-fringes window))
               (`(,left ,right ,outside ,persistent) fringes))
    (when outside
      (set-window-fringes window left right nil persistent))
    fringes))

;;; Border rendering

(defcustom rounded-ui-tab-corners 'all
  "Which corners to round on tab bar tabs."
  :type '(choice (const :tag "All four corners" all)
                 (const :tag "Top corners only" top))
  :group 'rounded-ui)

(defun rounded-ui--cap (height radius fill face right stroke
                               &optional top no-divider)
  "Return a display string for a rounded end with color FILL on FACE.
HEIGHT and RADIUS are in pixels.  Draw the right end if RIGHT is
non-nil, or the left end otherwise.  STROKE sets the outline color.
TOP draws a header line or leaves the bottom of a tab open.
NO-DIVIDER omits the rule between a header or mode line and the buffer."
  (let ((svg (svg-create radius height))
        (x (if right (- radius) 0))
        (corner (- radius 0.5)))
    (if (eq face 'tab-bar)
        (let ((square (eq rounded-ui-tab-corners 'top)))
          (svg-rectangle svg (+ x 0.5) 0.5 (* 2 corner)
                         (if square (+ height radius) (1- height))
                         :rx corner :ry corner :fill fill :stroke stroke)
          (when (and square (not top))
            (svg-rectangle svg 0 (1- height) radius 1 :fill stroke)))
      (svg-rectangle svg (+ x 0.5) (if top 0.5 (- radius))
                     (* 2 corner) (+ height corner)
                     :rx corner :ry corner :fill fill :stroke stroke)
      (unless no-divider
        (svg-rectangle svg 0 (if top (1- height) 0) radius 1 :fill stroke)))
    (propertize " " 'face face
                'display (svg-image svg :ascent 'center :scale 1))))

(defun rounded-ui--caps (height radius fill face stroke
                                &optional top no-divider)
  "Return the (LEFT . RIGHT) pair of rounded ends for a tab, header or mode line.
Pass HEIGHT, RADIUS, FILL, FACE, STROKE, TOP and NO-DIVIDER to
`rounded-ui--cap'."
  (cons (rounded-ui--cap height radius fill face nil stroke top no-divider)
        (rounded-ui--cap height radius fill face t stroke top no-divider)))

(cl-defstruct rounded-ui--geometry
  "Pixel dimensions and colors used to draw a window border.
Padding is the width of each margin.  Shift aligns the left border
with the character grid.  INNER-FRINGE is the pixel gap between a
minibuffer margin and the text when its border aligns with the frame."
  body-width padding color background outer-background
  inset edge-height popup (shift 0) radius window-width inner-fringe)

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

;;;; SVG tiles

(defun rounded-ui--svg-view (x y width height)
  "Create a WIDTH by HEIGHT pixel SVG with its view starting at X, Y."
  (svg-create width height :viewBox (format "%d %d %d %d" x y width height)))

(cl-defun rounded-ui--svg-outline (svg width height radius color
                                      &key (inset 0) (fill "none"))
  "Draw a rounded WIDTH by HEIGHT outline in SVG with a one-pixel COLOR stroke.
INSET moves the top and bottom inward.  FILL defaults to transparent."
  ;; Center the stroke half a pixel inside each edge.
  (svg-rectangle svg 0.5 (+ inset 0.5) (1- width) (- height (* 2 inset) 1)
                 :rx radius :ry radius :fill fill :stroke color :stroke-width 1))

(defun rounded-ui--tile (geometry part x width &optional mask)
  "Render WIDTH pixels starting at X in PART of the border in GEOMETRY.
The footer spans the full window width.  MASK makes the inset transparent."
  (pcase-let* (((cl-struct rounded-ui--geometry
                           body-width padding color background outer-background
                           radius inset window-width edge-height popup)
                geometry)
               (y (if (memq part '(top header)) 0 (* 2 edge-height)))
               (outline-width (if (memq part '(header footer)) window-width
                                (+ body-width (* 2 padding))))
               (corner (min radius (- edge-height inset 1)))
               (svg (rounded-ui--svg-view x y width edge-height)))
    (unless mask
      (svg-rectangle svg x y width edge-height :fill outer-background))
    (rounded-ui--svg-outline svg outline-width (* 3 edge-height) corner color
                             :inset inset :fill (if mask "none" background))
    ;; Leave one pixel below the baseline for the popup row's newline.
    (svg-image svg :ascent (cond (mask 'center)
                                 ((and popup (eq part 'top)) 99)
                                 (t 100))
               :mask (and mask 'heuristic) :scale 1)))

;;;; Margin glyphs

(defun rounded-ui--margin (area image)
  "Return a space that displays IMAGE in margin AREA."
  (propertize " " 'display (list (list 'margin area) image)))

(defun rounded-ui--rule-image (width color ascent)
  "Return a one-pixel-high SVG line of WIDTH pixels in COLOR with ASCENT."
  (let ((svg (svg-create width 1)))
    (svg-rectangle svg 0 0 width 1 :fill color)
    (svg-image svg :ascent ascent :scale 1)))

(defun rounded-ui--rule (geometry part)
  "Draw a one-pixel horizontal rule inside the inset of PART in GEOMETRY."
  (pcase-let* (((cl-struct rounded-ui--geometry
                           body-width edge-height inset color)
                geometry)
               (offset (if (eq part 'top) inset (- edge-height 1 inset)))
               (rise (- (/ (1- edge-height) 2) offset)))
    (propertize " " 'display
                (list (list 'raise (/ (float rise) edge-height))
                      (rounded-ui--rule-image body-width color 'center)))))

(define-fringe-bitmap 'rounded-ui-top [#xffff] 1 16 'top)
(define-fringe-bitmap 'rounded-ui-bottom [#xffff] 1 16 'bottom)

(defun rounded-ui--sides (padding color shift)
  "Return one-pixel borders in margins of PADDING pixels each.
COLOR is a color string or a face whose foreground follows window selection.
SHIFT adds space before the left border, in pixels."
  ;; Fill the remaining margin so an extending face cannot bleed into it.
  (cl-flet ((space (area width)
              (when (> width 0)
                (rounded-ui--margin area
                                    `(space :width (,width) :height (1))))))
    ;; Emacs extends a glyph's background to the full row height.
    ;; A 0.1pt face can round to zero on Windows and use the default
    ;; font size.  A two-pixel font gives a one-pixel monospace advance.
    (let* ((font (font-spec :size 2))
           (face (if (symbolp color)
                     (list (list :font font :inverse-video t) color)
                   (list :font font :background color)))
           (stroke (propertize " " 'face face))
           (left (rounded-ui--margin 'left-margin stroke))
           (offset (space 'left-margin shift))
           (gap (1- padding)))
      ;; Keep the first two display specs in left/right order like the caps.
      (concat (or offset left)
              (space 'right-margin gap)
              (when offset left)
              (space 'left-margin gap)
              (rounded-ui--margin 'right-margin stroke)))))

(defun rounded-ui--edge-fringes (part)
  "Extend the top or bottom edge given by PART across both inner fringes."
  (let ((bitmap (if (eq part 'top) 'rounded-ui-top 'rounded-ui-bottom)))
    (mapconcat (lambda (area)
                 (propertize " " 'display (list area bitmap 'rounded-ui-border)))
               '(left-fringe right-fringe))))

;;;; Row assembly

(defun rounded-ui--row (geometry part)
  "Return the display string for PART of the border in GEOMETRY.
PART is `top', `side' or `bottom'."
  (pcase-let (((cl-struct rounded-ui--geometry
                          body-width padding color popup shift inset inner-fringe)
               geometry))
    ;; Centering a line-sized SVG can increase the row's ascent or
    ;; descent, leaving gaps and pushing the bottom edge out of view.
    (if (eq part 'side)
        (rounded-ui--sides padding color shift)
      (let ((mask (> inset 0)))
        (cl-flet ((tile (x width) (rounded-ui--tile geometry part x width mask)))
          (concat
           (rounded-ui--margin 'left-margin (tile (- shift) (+ shift padding)))
           (rounded-ui--margin 'right-margin
                               (tile (+ padding body-width) padding))
           (when (or popup inner-fringe)
             (rounded-ui--edge-fringes part))
           (if mask
               (rounded-ui--rule geometry part)
             ;; Candidates can pass their faces to overlay strings.
             (propertize " " 'display (tile padding body-width)
                         'face '(:underline nil :strike-through nil
                                            :overline nil)))))))))

(provide 'rounded-ui-render)
;;; rounded-ui-render.el ends here
