;;; rounded-ui.el --- SVG borders for minibuffers, child frames and windows -*- lexical-binding: t; -*-

;; Version: 0.6.2
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:
;; Enable `rounded-ui-mode' for minibuffers, child frames and the selected tab.
;; Enable `rounded-ui-window-mode' separately for ordinary window outlines.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'svg)
(require 'tab-bar)

(defgroup rounded-ui nil "Decorate transient windows and tabs." :group 'frames)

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

(defcustom rounded-ui-grow-child-frames t
  "Allow just enough extra height for the edges of a tightly fitted popup."
  :type 'boolean)

(defface rounded-ui-border '((t :inherit minibuffer-prompt))
  "Outline color.")

(cl-defstruct rounded-ui--geometry
  "Pixel dimensions and colors that determine the cached border rows.
Body is the text width and pad is the width of each margin.
Cap is the edge height before trimming the top by trim pixels.
Shift aligns the left border with the column-based margin.
Radius and window width affect the SVG tiles and popup footer."
  body pad line-height color bg outer inset cap popup shift trim
  radius window-width)

(cl-defstruct rounded-ui--redraw-key
  "Snapshot of the text, viewport and border inputs at the last redraw.
Height is the window body height in pixels.  Start, min and max are
buffer positions."
  tick geometry candidates start height min max line-prefix wrap-prefix)

(cl-defstruct rounded-ui--state
  "Saved settings and cached border rows for one decorated window.
Key tracks changes that require new overlays.  Row-key tracks the
geometry and footer choice that determine the reusable row strings.
Margins and fringes hold the original values.  Applied and outside
hold the last values installed by this mode."
  buffer margins applied fringes outside
  overlays key row-key rows
  original-height expanded
  faces matte origin placed
  edits locals footer)

(defvar rounded-ui--windows (make-hash-table :test #'eq)
  "Map each decorated window to its `rounded-ui--state' record.")

(defvar rounded-ui-mode)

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

;;; Completion overlays

(defvar icomplete-overlay)
(defvar icomplete-prospects-height)

(defun rounded-ui--candidates ()
  "Return (OVERLAY . PROPERTY) for the completion list, or nil.
Vertical Icomplete uses `after-string'.  Other supported overlays
supply candidates in `before-string' at the end of the buffer."
  (if (and (bound-and-true-p icomplete-vertical-mode)
           (bound-and-true-p icomplete-overlay)
           (eq (overlay-buffer icomplete-overlay) (current-buffer))
           (stringp (overlay-get icomplete-overlay 'after-string)))
      (cons icomplete-overlay 'after-string)
    (cl-loop for ov in (overlays-in (point-max) (point-max))
             for text = (overlay-get ov 'before-string)
             when (and (= (overlay-start ov) (point-max))
                       (stringp text)
                       (string-match-p (rx bos " " eol) text)
                       (get-text-property 0 'cursor text))
             return (cons ov 'before-string))))

(defun rounded-ui--edit (state ov prop text)
  "Set PROP on overlay OV to TEXT and record the change in STATE."
  (push (list ov prop (overlay-get ov prop) text)
        (rounded-ui--state-edits state))
  (overlay-put ov prop text))

(defun rounded-ui--decorate-list (w state candidates side bottom)
  "Fit the completion list in window W and record its overlay edit in STATE.
CANDIDATES is the pair returned by `rounded-ui--candidates'.  Add SIDE to
each candidate row and BOTTOM below the list.  If vertical Icomplete
overflows its allotted height, trim candidates around the selection."
  (pcase-let* ((`(,ov . ,prop) candidates)
               (lines (string-lines (overlay-get ov prop) nil t))
               (line (frame-char-size w))
               (fixed (and resize-mini-windows (eq prop 'after-string)))
               (target (if fixed
                           (* line (min (floor (max-mini-window-lines))
                                        (+ 2 icomplete-prospects-height)))
                         (window-body-height w t)))
               (prefix nil)
               (gap nil))
    (cl-letf (((overlay-get ov prop)))
      (cl-loop
       do (setq prefix (string-join lines side))
          (unless (or (string-empty-p prefix) (string-suffix-p "\n" prefix))
            (setq prefix (concat prefix "\n")))
          (put-text-property 0 (length prefix) 'wrap-prefix side prefix)
          (overlay-put ov prop (concat prefix bottom))
          (setq gap (- target (cdr (window-text-pixel-size w)) line))
       while (and fixed (< gap 0) (cdr lines))
       do (let ((tail (car (last lines))))
            (cond
             ((length= lines 2)
              (when (<= (length tail) 3) (cl-return))
              (setcar (cdr lines)
                      (concat (substring tail 0 (/ (1- (length tail)) 2))
                              "…\n")))
             ((text-property-not-all 0 (length tail)
                                     'icomplete-selected nil tail)
              (setcdr lines (cddr lines)))
             (t (setq lines (nbutlast lines)))))))

    (rounded-ui--edit
     state ov prop
     (concat prefix
             (when (and (> gap 0) (or fixed (not (eq resize-mini-windows t))))
               (concat side
                       (propertize " " 'display `(space :height (,gap)))
                       (propertize "\n" 'face '(:height 1))))
             bottom))))

;;; Decoration cleanup and placement

(defun rounded-ui--clear (state)
  "Remove overlays owned by STATE and undo its completion list edits.
Preserve properties that the completion package has since replaced."
  (pcase-dolist (`(,ov ,prop ,original ,decorated)
                 (rounded-ui--state-edits state))
    (when (eq (overlay-get ov prop) decorated)

      (overlay-put ov prop original)))
  (setf (rounded-ui--state-edits state) nil)
  (mapc #'delete-overlay (rounded-ui--state-overlays state))
  (setf (rounded-ui--state-overlays state) nil))

(defun rounded-ui--detach (w state)
  "Remove the decoration for window W and discard its saved STATE.
Restore buffer settings and undo window and frame changes that still
match the values applied by Rounded UI."
  (rounded-ui--clear state)

  (when (buffer-live-p (rounded-ui--state-buffer state))
    (with-current-buffer (rounded-ui--state-buffer state)
      (mapc #'buffer-local-restore-state (rounded-ui--state-locals state))))

  (when (and (window-live-p w)
             (eq (window-buffer w) (rounded-ui--state-buffer state))
             (equal (window-margins w) (rounded-ui--state-applied state)))
    (let ((m (rounded-ui--state-margins state)))
      (set-window-margins w (car m) (cdr m))))

  (when (window-live-p w)
    (when-let* ((footer (rounded-ui--state-footer state))
                ((eq (window-parameter w 'mode-line-format) (cdr footer))))
      (set-window-parameter w 'mode-line-format (car footer)))
    (when (equal (window-fringes w) (rounded-ui--state-outside state))
      (apply #'set-window-fringes w (rounded-ui--state-fringes state)))

    (let ((frame (window-frame w)))
      (dolist (pair (rounded-ui--state-faces state))
        (when (equal (face-background (car pair) frame)
                     (if (eq (car pair) 'fringe)
                         (car (rounded-ui--state-matte state))
                       (cdr (rounded-ui--state-matte state))))
          (set-face-background (car pair) (cdr pair) frame)))

      (when (and (frame-parent frame)
                 (equal (rounded-ui--size frame)
                        (rounded-ui--state-expanded state)))
        (let ((window-min-height 1))
          (set-frame-height frame
                            (rounded-ui--state-original-height state) nil t)))

      (when (and (frame-parent frame)
                 (equal (frame-position frame)
                        (rounded-ui--state-placed state)))
        (let ((pos (rounded-ui--state-origin state)))
          (set-frame-position frame (car pos) (cdr pos))))))
  (remhash w rounded-ui--windows))

(defun rounded-ui--put (w state pos prop str &optional end)
  "Display STR via property PROP on an overlay specific to window W.
The overlay runs from POS to END, which defaults to POS.  Record it in
STATE for removal on the next redraw."
  (let ((ov (make-overlay pos (or end pos))))
    (overlay-put ov 'window w)
    (overlay-put ov prop str)
    (push ov (rounded-ui--state-overlays state))))

;;; Popup sizing and positioning

(defun rounded-ui--size (frame)
  "Return the text area size of FRAME as (WIDTH . HEIGHT) in pixels."
  (cons (frame-text-width frame) (frame-text-height frame)))

(defun rounded-ui--fit (w state cap h)
  "Grow the popup containing W if its text fills the available height.
Reserve CAP pixels per edge when the parent has room.  H is the line
height in pixels.  Save the original height and new size in STATE."
  (let* ((frame (window-frame w))
         (parent (frame-parent frame))
         (size (rounded-ui--size frame))
         (pos (frame-position frame))
         (height (cdr size))
         (key (rounded-ui--state-key state))
         (rows (/ height h))
         (extra (* 2 cap)))
    (unless (equal pos (rounded-ui--state-placed state))
      (setf (rounded-ui--state-origin state) pos))

    (unless (equal size (rounded-ui--state-expanded state))
      (when (and key
                 (/= (window-body-height w t)
                     (rounded-ui--redraw-key-height key)))
        (rounded-ui--clear state)
        (setf (rounded-ui--state-key state) nil))

      (setf (rounded-ui--state-expanded state) nil)
      (when (and rounded-ui-grow-child-frames (> rows 0)
                 (zerop (% height h))
                 (save-excursion
                   (goto-char (point-min))
                   (forward-line rows)
                   (and (eobp)
                        (or (= rows
                               (max 1 (count-lines (point-min) (point-max))))
                            (and (not truncate-lines)
                                 (not (rounded-ui--state-key state))
                                 (>= (cdr (window-text-pixel-size w))
                                     height)))))
                 (<= (+ (frame-pixel-height frame) extra)
                     (frame-pixel-height parent)))
        (setf (rounded-ui--state-original-height state) height)
        (let ((window-min-height 1))
          (set-frame-height frame (+ height extra) nil t))
        (setf (rounded-ui--state-expanded state) (rounded-ui--size frame))))))

(defun rounded-ui--extra-height (w state)
  "Return the height in pixels added to W's frame according to STATE."
  (if (rounded-ui--state-expanded state)
      (- (frame-text-height (window-frame w))
         (rounded-ui--state-original-height state))
    0))

(defun rounded-ui--anchor (w targets)
  "Adjust the position of W's popup to accommodate its extra border height.
Account for other popups in TARGETS stacked at the same horizontal
position in the same parent frame.  Keep the popup within the parent."
  (let* ((frame (window-frame w))
         (parent (frame-parent frame))
         (state (gethash w rounded-ui--windows))
         (origin (and state (rounded-ui--state-origin state))))
    (when (and parent origin rounded-ui-grow-child-frames)
      (let* ((win (frame-selected-window parent))
             (pos (posn-at-point (window-point win) win))
             ;; Before redisplay, only the window's text origin may be known.
             (line (+ (cadr (window-inside-pixel-edges win))
                      (if pos (cdr (posn-x-y pos)) 0)))
             (y (cdr origin))
             (height (frame-pixel-height frame))
             (extra (rounded-ui--extra-height w state))
             (bottom (+ y height (- extra)))
             (up (or (<= bottom line)
                     (> (+ y height) (frame-pixel-height parent))))
             (top (if up (- y extra) y)))

        (dolist (other targets)
          (when (and (not (eq other w))
                     (eq parent (frame-parent (window-frame other))))
            (when-let* ((peer (gethash other rounded-ui--windows))
                        (start (rounded-ui--state-origin peer))
                        ((= (car origin) (car start))))
              (let* ((dy (rounded-ui--extra-height other peer))
                     (distance (if up (- (cdr start) bottom)
                                 (- (+ y dy) (cdr start)
                                    (frame-pixel-height
                                     (window-frame other))))))
                (when (<= -2 distance (1- dy))
                  (cl-incf top (if up (- dy) dy)))))))

        (setq top (max 0 (min top (- (frame-pixel-height parent) height))))
        (unless (= (cdr (frame-position frame)) top)
          (set-frame-position frame (car origin) top))
        (setf (rounded-ui--state-placed state) (cons (car origin) top))))))

(defun rounded-ui--footer (w state cap color bg outer)
  "Pin a bottom edge CAP pixels high to W when its mode line is unused.
Use COLOR for the stroke, BG for the interior and OUTER for the exterior.
Save both the original and replacement mode line parameters in STATE."
  (let* ((old (window-parameter w 'mode-line-format))
         (saved (rounded-ui--state-footer state)))
    (when (or (and saved (eq old (cdr saved)))
              (and (not saved)
                   (or (eq old 'none) (not (or old mode-line-format)))))
      (let* ((width (window-pixel-width w))
             (image (rounded-ui--tile width (* 3 cap) 0 (* 2 cap) width cap
                                      color bg outer 0 t t))
             (line (list (propertize " " 'display image
                                     'face
                                     '(:height 1 :box nil
                                       :underline nil :overline nil)))))

        (set-window-parameter w 'mode-line-format line)
        (setf (rounded-ui--state-footer state)
              (cons (if saved (car saved) old) line))))))

;;; Border rendering and redisplay

(defun rounded-ui--border-rows (w state geometry fixed)
  "Return the top, side and bottom strings for W as a list.
Reuse the rows in STATE while GEOMETRY and FIXED are unchanged.
When FIXED is non-nil, try to pin the bottom edge to the mode line."
  (let ((key (cons fixed geometry)))
    (unless (equal key (rounded-ui--state-row-key state))
      (pcase-let* (((cl-struct rounded-ui--geometry
                               body pad line-height color bg outer
                               inset cap popup shift trim)
                    geometry)
                   (top-height (- cap trim))
                   (top (rounded-ui--row
                         body pad top-height 0 color bg outer (- inset trim)
                         (if (zerop trim) t 'compact) popup shift))
                   (side (rounded-ui--row
                          body pad line-height line-height color bg outer
                          inset nil popup shift))
                   (bottom (rounded-ui--row
                            body pad cap (* 2 cap) color bg outer
                            inset t popup shift))
                   (break (propertize "\n" 'line-height (list top-height)
                                      'face '(:height 1))))
        (when fixed
          (rounded-ui--footer w state cap color bg outer))

        (setf (rounded-ui--state-row-key state) key
              (rounded-ui--state-rows state)
              (list (concat top break side) side bottom))))
    (rounded-ui--state-rows state)))

(defun rounded-ui--draw-sides (w state side start end)
  "Add SIDE to lines after the first in W between START and END.
Record the overlays in STATE.  Preserve existing line prefixes by
using individual overlays in the minibuffer and on prefixed text."
  (if (or (window-minibuffer-p w) line-prefix
          (get-char-property start 'line-prefix w)
          (< (next-single-char-property-change start 'line-prefix nil end) end))
      (save-excursion
        (goto-char start)
        (cl-loop repeat (window-body-height w)
                 while (and (zerop (forward-line 1)) (bolp))
                 unless (and (eobp) (not (window-minibuffer-p w)))
                 do (rounded-ui--put w state (point) 'before-string side)))
    (when (< (1+ start) end)
      (rounded-ui--put w state (1+ start) 'line-prefix side end))))

(defun rounded-ui--draw (w state geometry fixed candidates)
  "Replace the border overlays in W using STATE and GEOMETRY.
FIXED requests a mode line footer for a popup.  CANDIDATES is the
overlay and property returned by `rounded-ui--candidates', or nil."
  (rounded-ui--clear state)
  (pcase-let ((`(,top ,side ,bottom)
               (rounded-ui--border-rows w state geometry fixed)))
    (save-excursion
      (goto-char (window-start w))
      (if (eq (cdr candidates) 'after-string)
          (let ((overlay (car candidates)))
            (rounded-ui--edit state overlay 'before-string
                              (concat top
                                      (overlay-get overlay 'before-string))))
        (rounded-ui--put w state (point) 'before-string top))

      (when (and (rounded-ui--state-footer state)
                 (not truncate-lines) (not wrap-prefix))
        (rounded-ui--put w state (point) 'wrap-prefix side (point-max)))

      (let ((start (point)))
        (forward-line (window-body-height w))
        (rounded-ui--draw-sides w state side start
                                (min (1+ (point)) (point-max))))

      (cond
       (candidates
        (rounded-ui--decorate-list w state candidates side bottom))
       ((and (eobp) (rounded-ui--state-footer state))
        (let ((rows (make-list (window-body-height w) (concat side "\n"))))
          (rounded-ui--put w state (point) 'after-string
                           (concat (unless (and (bolp) (not (bobp))) "\n")
                                   (string-join rows)))))
       ((eobp)
        (rounded-ui--put
         w state (point) 'after-string
         (if (and (bolp) (not (bobp)) (not (window-minibuffer-p w)))
             bottom
           (concat (propertize " " 'cursor t) "\n" bottom))))))))

(defun rounded-ui--blend (frame state bg outer)
  "Set the fringe background of FRAME to BG and its borders to OUTER.
Save the original face backgrounds in STATE for restoration on detach."
  (unless (equal (cons bg outer) (rounded-ui--state-matte state))
    (dolist (face '(fringe child-frame-border internal-border))
      (with-memoization (alist-get face (rounded-ui--state-faces state))
        (face-attribute face :background frame))
      (set-face-background face (if (eq face 'fringe) bg outer) frame))
    (setf (rounded-ui--state-matte state) (cons bg outer))))

(defun rounded-ui--svg-color (color frame)
  "Resolve COLOR on FRAME to a six-digit SVG color.
Return COLOR unchanged if Emacs cannot resolve it."
  (if-let* ((rgb (color-values color frame)))
      (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (ash v -8)) rgb))
    color))

(defun rounded-ui--refresh (w)
  "Update the margins, fringes and rounded border of window W.
Call with the buffer of W current.  Redraw when the display inputs
change or another package replaces a decorated overlay property."
  (let* ((frame (window-frame w))
         (cw (frame-char-width frame))
         (h (frame-char-height frame))
         (parent (frame-parent frame))
         (popup (and parent (not (window-minibuffer-p w))))
         (rounded-ui-radius (if popup (min rounded-ui-child-radius (1- cw))
                              (rounded-ui--radius h)))
         (cap (if popup (min 4 cw (1+ (/ h 4))) h))
         (inset (if popup 0
                  (min (1- h)
                       (or rounded-ui-inset (- h 1 (round (* 0.35 h)))))))
         (pad (if popup cw (rounded-ui--padding h rounded-ui-radius)))
         (cols (ceiling pad cw))
         (shift (mod (- pad) cw))
         (margins (cons cols cols))
         (state (with-memoization (gethash w rounded-ui--windows)
                  (make-rounded-ui--state :buffer (current-buffer)
                                          :fringes (window-fringes w)
                                          :margins (window-margins w)
                                          :applied margins)))
         (bg (rounded-ui--svg-color (face-background 'default frame t) frame))
         (outer (if parent
                    (rounded-ui--svg-color
                     (face-background 'default parent t) parent)
                  bg))
         (color (rounded-ui--svg-color
                 (face-foreground 'rounded-ui-border frame t) frame)))

    (when popup
      (let ((original (rounded-ui--state-margins state)))
        (setq margins (cons (max 1 (or (car original) 0))
                            (max 1 (or (cdr original) 0)))))
      (rounded-ui--fit w state cap h))
    (when parent (rounded-ui--blend frame state (if popup bg outer) outer))

    (if popup
        (pcase-let ((`(,l ,r ,outside ,persistent) (window-fringes w)))
          (when outside (set-window-fringes w l r nil persistent)))
      (let ((edge (max 1 (- (or rounded-ui-inset rounded-ui-radius) shift))))
        (set-window-fringes w edge edge t)))
    (setf (rounded-ui--state-outside state) (window-fringes w))
    (when (set-window-margins w (car margins) (cdr margins))
      (setf (rounded-ui--state-applied state) margins))

    (let* ((body (window-body-width w t))
           (trim (if popup 0
                   (min inset (rounded-ui--extra-divider-height frame))))
           (geometry
            (make-rounded-ui--geometry
             :body body :pad pad :line-height h :color color :bg bg :outer outer
             :inset inset :cap cap :popup popup :shift shift :trim trim
             :radius rounded-ui-radius :window-width (window-pixel-width w)))
           (candidates (and (window-minibuffer-p w) (rounded-ui--candidates)))
           (key (make-rounded-ui--redraw-key
                 :tick (buffer-chars-modified-tick)
                 :geometry geometry :candidates candidates
                 :start (window-start w) :height (window-body-height w t)
                 :min (point-min) :max (point-max)
                 :line-prefix line-prefix :wrap-prefix wrap-prefix)))
      (when (and (> body 16) (equal margins (window-margins w))
                 (or (not (equal key (rounded-ui--state-key state)))
                     (cl-some (pcase-lambda (`(,ov ,prop ,_ ,value))
                                (not (eq (overlay-get ov prop) value)))
                              (rounded-ui--state-edits state))))
        (let ((fixed
               (and popup
                    (or (not truncate-lines)
                        (not (equal (rounded-ui--size frame)
                                    (rounded-ui--state-expanded state)))))))
          (rounded-ui--draw w state geometry fixed candidates))
        (setf (rounded-ui--state-key state) key)))))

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

(defun rounded-ui--sync (&rest _)
  "Refresh visible popups and the active minibuffer, then anchor them.
Detach decorations from windows that changed buffers or left the
target list.  Ignore hook arguments."
  (let ((targets (when rounded-ui-mode
                   (nconc (seq-keep #'rounded-ui--popup-window
                                    (visible-frame-list))
                          (ensure-list (active-minibuffer-window))))))
    (maphash (lambda (w s)
               (unless (and (memq w targets)
                            (eq (window-buffer w) (rounded-ui--state-buffer s)))
                 (rounded-ui--detach w s)))
             rounded-ui--windows)

    (dolist (w targets)
      (when (rounded-ui--svg-supported-p (window-frame w))
        (with-current-buffer (window-buffer w)
          (rounded-ui--refresh w))))

    (dolist (w targets) (rounded-ui--anchor w targets))))

(defun rounded-ui--pre-redisplay (w)
  "Sync a popup rewritten after the last command, before Emacs paints W."
  (when (eq w (rounded-ui--popup-window (window-frame w)))
    (let* ((state (gethash w rounded-ui--windows))
           (key (and state (rounded-ui--state-key state))))
      (unless (and key
                   (eq (current-buffer) (rounded-ui--state-buffer state))
                   (equal (window-start w)
                          (rounded-ui--redraw-key-start key))
                   (eql (buffer-chars-modified-tick)
                        (rounded-ui--redraw-key-tick key)))
        (rounded-ui--sync)))))

(defun rounded-ui--exit ()
  "Remove decorations from the active minibuffer before it exits."
  (let* ((w (active-minibuffer-window))
         (state (gethash w rounded-ui--windows)))
    (when state (rounded-ui--detach w state))))

(defun rounded-ui--reserve-rows ()
  "Limit vertical Icomplete candidates to leave room for both borders.
Save the local value of `icomplete-prospects-height' for restoration
when the minibuffer has a decoration state."
  (when (and (rounded-ui--svg-supported-p)
             (bound-and-true-p icomplete-vertical-mode)
             (local-variable-p 'icomplete-prospects-height))
    (let ((saved (buffer-local-set-state
                  icomplete-prospects-height
                  (min icomplete-prospects-height
                       (max 2 (- (floor (max-mini-window-lines)) 2))))))
      (when-let* ((state
                   (gethash (active-minibuffer-window) rounded-ui--windows)))
        (push saved (rounded-ui--state-locals state))))))

;;; Tab bar

(defun rounded-ui--tab-fill ()
  "Return the selected tab background as an SVG color."
  (let* ((bar (color-name-to-rgb (face-background 'tab-bar nil 'default)))
         (tab (color-name-to-rgb (face-background 'tab-bar-tab nil 'default))))
    (when (equal tab bar)
      (setq tab (color-name-to-rgb (face-background 'default)))
      (when (equal tab bar)
        (setq tab (color-blend
                   (color-name-to-rgb
                    (face-foreground 'tab-bar-tab nil 'default))
                   bar 0.18))))
    (apply #'color-rgb-to-hex (append tab '(2)))))

(defun rounded-ui--tab-cap (height radius fill right)
  "Return a display string for one rounded tab end in color FILL.
HEIGHT and RADIUS are in pixels.  Draw the right end if RIGHT is
non-nil, or the left end otherwise."
  (let ((svg (svg-create radius height)))
    (svg-rectangle svg (if right (- radius) 0) 0 (* 2 radius) height
                   :rx radius :ry radius :fill fill)
    (propertize " " 'face 'tab-bar
                'display (svg-image svg :ascent 'center :scale 1))))

(defun rounded-ui--tab-radius ()
  "Return the tab corner radius in pixels for the selected frame."
  (round (* 0.35 (frame-char-height))))

(defun rounded-ui--size-tabs (resize items)
  "Reserve both rounded ends when RESIZE distributes space among ITEMS."
  (if (and (rounded-ui--svg-supported-p) (assq 'current-tab items))
      (let* ((width (* 2 (rounded-ui--tab-radius)))
             (space (propertize " " 'display `(space :width (,width)))))
        (cdr (funcall resize (cons (list 'rounded-ui 'menu-item space) items))))
    (funcall resize items)))

(defun rounded-ui--format-tab (keymap)
  "Round the selected tab in KEYMAP after Emacs has sized the tabs."
  (pcase (and (rounded-ui--svg-supported-p) (assq 'current-tab keymap))
    ((and item `(current-tab menu-item ,(and (pred stringp) name) . ,rest))
     (let* ((height (frame-char-height))
            (radius (rounded-ui--tab-radius))
            (fill (rounded-ui--tab-fill))
            (label (copy-sequence name)))
       (add-face-text-property 0 (length label)
                               `(:box nil :background ,fill) nil label)
       (setq label (concat (rounded-ui--tab-cap height radius fill nil)
                           label (rounded-ui--tab-cap height radius fill t)))
       (cl-substitute `(current-tab menu-item ,label ,@rest)
                      item keymap :test #'eq)))
    (_ keymap)))

;;; Window outlines

(defcustom rounded-ui-window-radius 12
  "Outer corner radius in pixels for ordinary windows."
  :type 'natnum :group 'rounded-ui)

(defcustom rounded-ui-window-padding-x 9
  "Pixels between the outline and each side of the window, minimum three."
  :type 'natnum :group 'rounded-ui)

(defcustom rounded-ui-window-padding-y 11
  "Pixels above and below the window inside the outline.
The padding and stroke together occupy at least four pixels per side."
  :type 'natnum :group 'rounded-ui)

(defface rounded-ui-window-border-active '((t :inherit minibuffer-prompt))
  "Foreground color of the selected window's border."
  :group 'rounded-ui)

(defface rounded-ui-window-border-inactive '((t ()))
  "Foreground color of unselected window borders.
If unspecified, mix 25% of the default foreground into the background."
  :group 'rounded-ui)

(defun rounded-ui--window-border-color (w)
  "Return the SVG outline color for window W.
Use the active face for the selected window of each frame.  If the
inactive face has no foreground, blend the default face colors."
  (let* ((frame (window-frame w))
         (color (if (eq w (frame-selected-window frame))
                    (face-foreground
                     'rounded-ui-window-border-active frame 'default)
                  (face-foreground
                   'rounded-ui-window-border-inactive frame t))))
    (if color
        (rounded-ui--svg-color color frame)
      (apply #'color-rgb-to-hex
             (append (color-blend
                      (color-name-to-rgb (face-foreground 'default frame) frame)
                      (color-name-to-rgb (face-background 'default frame) frame)
                      0.25)
                     '(2))))))

(defcustom rounded-ui-window-gap 6
  "Minimum gap in pixels between outlines, at least three."
  :type 'natnum :group 'rounded-ui)

(defcustom rounded-ui-window-prewarm-count 6
  "Maximum number of spare strips per parent frame.
Set to zero before enabling the mode to disable the spare pool."
  :type 'natnum :group 'rounded-ui)

(defcustom rounded-ui-window-tab-cache-limit 16
  "Maximum extra strips retained for larger layouts in other tabs.
Only existing frames are kept.  Zero disables extra tab retention."
  :type 'natnum :group 'rounded-ui)

(defcustom rounded-ui-window-prewarm-delay 0.5
  "Seconds of idle time before creating spare strips."
  :type 'number :group 'rounded-ui)

(defcustom rounded-ui-window-prewarm-interval 0.2
  "Idle seconds between successive spare strip creations."
  :type 'number :group 'rounded-ui)

(defface rounded-ui-window-background
  '((t :inherit default))
  "Background outside rounded windows, inherited from the frame's default face."
  :group 'rounded-ui)

(defconst rounded-ui--strip-tail 3
  "Pixels reserved after the SVG for the end-of-line glyph.")


(defvar rounded-ui--strip-buffers (make-hash-table :test #'eq)
  "Hash table mapping strip frames to their dedicated buffers.")

(defun rounded-ui--delete-strip (frame)
  "Delete strip FRAME and kill its registered buffer.
The buffer can outlive FRAME when Emacs deletes its parent."
  (when-let* ((buffer (gethash frame rounded-ui--strip-buffers)))
    (remhash frame rounded-ui--strip-buffers)
    (when (frame-live-p frame) (delete-frame frame t))
    (when (buffer-live-p buffer) (kill-buffer buffer))))

;; PGTK can wait 100 ms per unmapped decoration for a GTK event.
;; Limit this wait only while creating or hiding our own strips.

(defvar pgtk-wait-for-event-timeout)

(defconst rounded-ui--strip-timeout 0.001
  "Maximum wait in seconds for a PGTK event during strip setup.")

(defun rounded-ui--make-strip (parent x y width height background)
  "Return a hidden strip frame on PARENT with color BACKGROUND.
X and Y are pixel offsets from the top left of PARENT.  WIDTH and
HEIGHT are image dimensions in pixels.  Reserve extra width for the
end-of-line glyph and register the dedicated buffer for cleanup."
  ;; These private frames should not run normal frame setup (fonts,
  ;; dividers, tab bars) or redisplay before their image is ready.
  (let* ((before-make-frame-hook nil)
         (after-make-frame-functions nil)
         (inhibit-redisplay t)
         (pgtk-wait-for-event-timeout rounded-ui--strip-timeout)
         (frame (make-frame
                 `((parent-frame . ,parent)
                   (rounded-ui-strip . t)
                   (alpha-background . 0)
                   (left . ,x) (top . ,y) (visibility . nil)
                   (width . (text-pixels . ,(+ width rounded-ui--strip-tail)))
                   (height . (text-pixels . ,height))
                   (background-color . ,background) (font . "Monospace-2")
                   (undecorated . t) (no-accept-focus . t) (no-focus-on-map . t)
                   (no-other-frame . t) (skip-taskbar . t)
                   (desktop-dont-save . t)
                   (internal-border-width . 0) (child-frame-border-width . 0)
                   (left-fringe . 0) (right-fringe . 0) (minibuffer . nil)
                   (right-divider-width . 0) (bottom-divider-width . 0)
                   (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
                   (vertical-scroll-bars . nil)
                   (horizontal-scroll-bars . nil))))
         (window (frame-root-window frame))
         (buffer (generate-new-buffer " *rounded-ui-strip*")))

    (puthash frame buffer rounded-ui--strip-buffers)
    (with-current-buffer buffer
      (setq-local mode-line-format nil
                  header-line-format nil
                  tab-line-format nil
                  cursor-type nil line-spacing nil display-line-numbers nil
                  truncate-lines nil truncate-partial-width-windows nil
                  buffer-undo-list t)
      (set-window-buffer window buffer))
    (set-window-fringes window 0 0 nil t)
    (set-window-dedicated-p window t)
    frame))

(defvar rounded-ui--strip-pools nil
  "Alist of parent frames and their hidden, unassigned strips.")

(defvar rounded-ui--prewarm-timer nil
  "Timer for the next spare strip, or nil when none is scheduled.")

(defvar rounded-ui-window-mode)

(defun rounded-ui--release-strip (frame)
  "Hide strip FRAME and return it to its parent's pool if space permits.
Delete the strip if it cannot be reused or window mode is off."
  (let ((parent (and (frame-live-p frame) (frame-parent frame))))
    (if (and rounded-ui-window-mode parent
             (buffer-live-p (gethash frame rounded-ui--strip-buffers))
             (< (length (alist-get parent rounded-ui--strip-pools))
                rounded-ui-window-prewarm-count))
        ;; Avoid a separate GTK round trip for every hidden edge.
        (let ((pgtk-wait-for-event-timeout nil))
          (when (frame-visible-p frame) (make-frame-invisible frame))
          (push frame (alist-get parent rounded-ui--strip-pools)))
      (rounded-ui--delete-strip frame))))

(defun rounded-ui--usable-strip-p (frame)
  "Return non-nil if strip FRAME and its registered buffer are live."
  (and (frame-live-p frame)
       (buffer-live-p (gethash frame rounded-ui--strip-buffers))))

(defun rounded-ui--take-strip (parent key)
  "Remove and return a reusable strip from the pool of PARENT.
Prefer a strip whose cached image matches KEY.  Return nil if no
usable strip remains."
  (let* ((pool (assq parent rounded-ui--strip-pools))
         (match (seq-find (lambda (f)
                            (and (rounded-ui--usable-strip-p f)
                                 (equal key
                                        (frame-parameter f 'rounded-ui-image))))
                          (cdr pool))))
    (if match
        (progn
          (setcdr pool (delq match (cdr pool)))
          match)
      (while (and (cdr pool) (not (rounded-ui--usable-strip-p (cadr pool))))
        (rounded-ui--delete-strip (pop (cdr pool))))
      (when (cdr pool) (pop (cdr pool))))))

(defun rounded-ui--place-strip (frame parent x y width height background key)
  "Show a strip on PARENT and return its frame, reusing FRAME if usable.
X and Y are pixel offsets from the top left of PARENT.  WIDTH and
HEIGHT are image dimensions in pixels.  Redraw when BACKGROUND or
KEY changes.  KEY holds the arguments to `rounded-ui--border-strip'."
  (let ((window-min-width 1) (window-min-height 1)
        (frame-resize-pixelwise t))
    (unless (rounded-ui--usable-strip-p frame)
      (rounded-ui--delete-strip frame)
      (setq frame (or (rounded-ui--take-strip parent key)
                      (rounded-ui--make-strip parent x y
                                              width height background))))

    ;; Global bar toggles can also resize child frames created earlier.
    (dolist (bar '(tab-bar-lines tool-bar-lines menu-bar-lines))
      (when (> (or (frame-parameter frame bar) 0) 0)
        (set-frame-parameter frame bar 0)))

    (unless (and (equal key (frame-parameter frame 'rounded-ui-image))
                 (equal background (frame-parameter frame 'background-color)))
      (let ((svg (apply #'rounded-ui--border-strip key))
            (window (frame-root-window frame)))
        (with-current-buffer (window-buffer window)
          (erase-buffer)
          (insert-image
           (svg-image svg :scale 1 :ascent 'center
                      :mask (list 'heuristic (color-values background parent))))
          (goto-char (point-min))
          (set-window-point window (point-min)))
        (unless (equal background (frame-parameter frame 'background-color))
          (set-frame-parameter frame 'background-color background))
        (set-frame-parameter frame 'rounded-ui-image key)))

    (unless (and (= (frame-pixel-width frame) (+ width rounded-ui--strip-tail))
                 (= (frame-pixel-height frame) height))
      (set-frame-size frame (+ width rounded-ui--strip-tail) height t))
    (unless (equal (cons x y) (frame-parameter frame 'rounded-ui-position))
      (set-frame-position frame x y)
      (set-frame-parameter frame 'rounded-ui-position (cons x y)))
    (unless (eq t (frame-visible-p frame)) (make-frame-visible frame))
    frame))

;;; Outline geometry and popup clipping

(defun rounded-ui--border-insets ()
  "Return outline padding in pixels as (HORIZONTAL . VERTICAL)."
  ;; Reserve one pixel for the stroke and space for the trailing glyph.
  (cons (1+ (max rounded-ui--strip-tail rounded-ui-window-padding-x))
        (1+ (max 3 rounded-ui-window-padding-y))))

(defun rounded-ui--border-strip (view width height radius color)
  "Return an SVG showing VIEW of a WIDTH by HEIGHT pixel outline.
VIEW is (X Y WIDTH HEIGHT) in pixels relative to the outline's origin.
RADIUS is the outer corner radius in pixels.  COLOR is the stroke color."
  (pcase-let* ((`(,x ,y ,w ,h) view)
               (svg (svg-create w h :viewBox (format "%d %d %d %d" x y w h)))
               (r (max 0 (- radius 0.5))))
    (svg-rectangle svg 0.5 0.5 (1- width) (1- height)
                   :rx r :ry r :fill "none" :stroke color :stroke-width 1)
    svg))

(defvar rounded-ui--window-strips-table (make-hash-table :test #'eq)
  "Reusable strip frames keyed by the window they surround.")

(defun rounded-ui--window-strips (w count)
  "Return the vector of strip frames for window W with COUNT active slots.
New slots start empty.  Return surplus frames to the shared pool or
hide them for reuse by W when pooling is disabled."
  (let ((frames (gethash w rounded-ui--window-strips-table)))
    (when (< (length frames) count)
      (setq frames (vconcat frames (make-vector (- count (length frames)) nil)))
      (puthash w frames rounded-ui--window-strips-table))
    (when (< count (length frames))
      (if (> rounded-ui-window-prewarm-count 0)
          (progn
            (mapc #'rounded-ui--release-strip (seq-drop frames count))
            (setq frames (seq-take frames count))
            (puthash w frames rounded-ui--window-strips-table))
        ;; Without a shared pool, keep popup fragments local to this window.
        (let ((pgtk-wait-for-event-timeout rounded-ui--strip-timeout))
          (cl-loop for i from count below (length frames)
                   for frame = (aref frames i)
                   when (and (frame-live-p frame) (frame-visible-p frame))
                   do (make-frame-invisible frame)))))
    frames))

(defun rounded-ui--visible-strips (view horizontal popups)
  "Return the visible pieces of VIEW after clipping it around POPUPS.
VIEW is (X Y WIDTH HEIGHT).  Each popup is (LEFT TOP RIGHT BOTTOM).
Both use pixels relative to the outline's top left corner.
Order pieces left to right if HORIZONTAL, otherwise top to bottom."
  (pcase-let* ((`(,x ,y ,w ,h) view)
               (start (if horizontal x y))
               (end (+ start (if horizontal w h)))
               (cuts nil) (pieces nil))

    ;; Every child frame extends past the SVG's right edge.
    (pcase-dolist (`(,left ,top ,right ,bottom) popups)
      (setq left (- left rounded-ui--strip-tail))
      (when (and (< x right) (< left (+ x w)) (< y bottom) (< top (+ y h)))
        (push (if horizontal (cons left right) (cons top bottom)) cuts)))

    (dolist (cut (nconc (sort cuts :key #'car) (list (cons end end))))
      (let ((length (- (car cut) start)))
        (when (>= length (if horizontal 1 4))
          (push (if horizontal (list start y length h) (list x start w length))
                pieces)))
      (setq start (max start (cdr cut))))
    (nreverse pieces)))

(defun rounded-ui--clip-edges (edges cuts)
  "Clip EDGES around popup bounds CUTS and return at most six views.
EDGES lists the top, bottom, left and right views in that order.
See `rounded-ui--visible-strips' for the view and popup formats."
  (let (primary extra)
    ;; Append fragments last so splitting one edge leaves the other
    ;; edges in their existing frames, with their cached SVGs intact.
    (cl-loop for edge in edges for i from 0
             for horizontal = (< i 2)
             for views = (rounded-ui--visible-strips edge horizontal cuts)
             for pieces = (cl-loop for view in views
                                   for (_ _ width height) = view
                                   collect (cons (if horizontal width height)
                                                 view))
             when pieces do
             (push (car pieces) primary)
             (setq extra (nconc extra (cdr pieces))))

    (let ((pieces (nconc (nreverse primary) extra)))
      (when (> (length pieces) 6)
        (setq pieces (seq-take (sort pieces :key #'car :lessp #'>) 6)))
      (mapcar #'cdr pieces))))

(defun rounded-ui--outline-window (w gap popups)
  "Draw the outline of window W using GAP as the background color.
Exclude areas covered by POPUPS on the same parent frame.
See `rounded-ui--visible-popups' for the format of POPUPS."
  (pcase-let* ((parent (window-frame w))
               (`(,left ,top ,right ,bottom) (window-pixel-edges w))
               (`(,px . ,py) (rounded-ui--border-insets))
               (width (- (+ right (* 2 px))
                         left (window-right-divider-width w)))
               (body (- bottom top (window-bottom-divider-width w)))
               (height (+ body (* 2 py)))
               (side (- px rounded-ui--strip-tail))

               ;; The inner arc must fit through or outside the unpainted
               ;; corner (side, py).  Solve (r-x)^2 + (r-y)^2 = r^2
               ;; for the largest inner radius that clears that point.
               (x (1- side)) (y (1- py))
               (radius (min rounded-ui-window-radius (/ width 2) (/ height 2)
                            (+ 1 x y (floor (sqrt (* 2 x y))))))

               (color (rounded-ui--window-border-color w))
               (ox (- left px)) (oy (- top py))
               (cuts (cl-loop for (frame l u r b) in popups
                              when (eq frame parent)
                              collect (list (- l ox) (- u oy)
                                            (- r ox) (- b oy))))
               (edges `((0 0 ,width ,py)
                        (0 ,(- height py) ,width ,py)
                        (0 ,py ,side ,body)
                        (,(- width side) ,py ,side ,body)))
               (views (if cuts (rounded-ui--clip-edges edges cuts) edges))
               (frames (rounded-ui--window-strips w (length views))))

    (cl-loop for view in views
             for (dx dy sw sh) = view
             for i from 0
             for spec = (list view width height radius color)
             do (aset frames i
                      (rounded-ui--place-strip
                       (aref frames i) parent (+ ox dx) (+ oy dy)
                       sw sh gap spec)))))

(defvar rounded-ui--window-timer nil
  "Timer for the pending outline update, or nil.")

(defvar rounded-ui--window-frames nil
  "Original frame parameters and face colors, keyed by parent frame.")

(defvar rounded-ui--popup-bounds nil
  "Popup bounds returned by `rounded-ui--visible-popups' at the last update.")

(defvar rounded-ui--existing-popups nil
  "Alist of PGTK children predating the outlines and their last visibility.")

(defun rounded-ui--visible-popups ()
  "Return bounds of visible child frames other than outline strips.
Each entry is (PARENT LEFT TOP RIGHT BOTTOM) in PARENT's pixel coordinates."
  ;; PGTK can paint a newer sibling over a reused completion frame.
  (cl-loop for f in (visible-frame-list)
           for parent = (frame-parent f)
           when (and parent (not (frame-parameter f 'rounded-ui-strip)))
           collect (pcase-let ((`(,x . ,y) (frame-position f)))
                     (list parent x y (+ x (frame-pixel-width f))
                           (+ y (frame-pixel-height f))))))

(defun rounded-ui--extra-divider-height (frame)
  "Return the extra divider height in pixels for stacked windows on FRAME."
  (if-let* ((params (cadr (assq frame rounded-ui--window-frames))))
      (let ((single (+ (cdr (rounded-ui--border-insets))
                       (max rounded-ui-window-gap rounded-ui--strip-tail)))
            (original (or (alist-get 'bottom-divider-width params) 0)))
        (max 0 (- (frame-parameter frame 'bottom-divider-width)
                  (max original single))))
    0))

(defun rounded-ui--window-style (frame gap)
  "Reserve space for outlines on FRAME and use GAP as the gap color.
Save the original frame parameters and face colors on the first call."
  ;; Change only this frame.  In particular, leave window-divider-mode alone.
  (unless (assq frame rounded-ui--window-frames)
    (let ((params (mapcar (lambda (key) (cons key (frame-parameter frame key)))
                          '(internal-border-width
                            right-divider-width bottom-divider-width)))
          (faces (cl-loop for face in '(internal-border
                                        window-divider
                                        window-divider-first-pixel
                                        window-divider-last-pixel)
                          for attr = (if (eq face 'internal-border)
                                         :background :foreground)
                          collect (list face attr
                                        (face-attribute face attr frame)))))
      (push (list frame params faces) rounded-ui--window-frames)))

  (pcase-let ((`(,px . ,py) (rounded-ui--border-insets)))
    (pcase-dolist (`(,key . ,original)
                   (cadr (assq frame rounded-ui--window-frames)))
      (let ((size (+ (max rounded-ui-window-gap rounded-ui--strip-tail)
                     (pcase key
                       ('right-divider-width (* 2 px))
                       ('bottom-divider-width
                        (if (cl-every (lambda (w) (window-at-side-p w 'bottom))
                                      (window-list frame 'no-minibuf))
                            py
                          (* 2 py)))
                       ('internal-border-width (max px py))))))
        (setq size (max size (or original 0)))
        (unless (equal size (frame-parameter frame key))
          (set-frame-parameter frame key size)))))

  (dolist (entry (nth 2 (assq frame rounded-ui--window-frames)))
    (pcase-let ((`(,face ,attr ,_) entry))
      (unless (equal gap (face-attribute face attr frame))
        (set-face-attribute face frame attr gap)))))

(defun rounded-ui--window-color (face frame)
  "Return the background color of FACE on FRAME in SVG format."
  (rounded-ui--svg-color (face-background face frame 'default) frame))

;;; Spare strip frames

(defun rounded-ui--prewarm-parent ()
  "Return a visible parent ready for more spare strips, or nil."
  (and rounded-ui-window-mode
       (cl-loop for (parent) in rounded-ui--window-frames
                when (and (frame-live-p parent) (eq t (frame-visible-p parent))
                          (not (assq parent rounded-ui--popup-bounds))
                          (< (length (alist-get parent rounded-ui--strip-pools))
                             rounded-ui-window-prewarm-count))
                return parent)))

(defun rounded-ui--schedule-prewarm (&optional continuing)
  "Schedule the next strip allocation if a parent needs spare strips.
Wait for idle time unless CONTINUING an existing prewarm cycle."
  (when (and (not rounded-ui--prewarm-timer) (rounded-ui--prewarm-parent))
    ;; A frame event can reset Emacs's idle clock.  Recheck idleness
    ;; after each interval instead of accumulating absolute idle times.
    (setq rounded-ui--prewarm-timer
          (if continuing
              (run-at-time (max 0.01 rounded-ui-window-prewarm-interval)
                           nil #'rounded-ui--prewarm-one)
            (run-with-idle-timer (max 0 rounded-ui-window-prewarm-delay)
                                 nil #'rounded-ui--prewarm-one)))))

(defun rounded-ui--prewarm-one ()
  "Allocate at most one spare strip while idle.
Reschedule as needed until all eligible parents have enough strips."
  (setq rounded-ui--prewarm-timer nil)
  (when-let* ((parent (rounded-ui--prewarm-parent)))
    (let ((idle (current-idle-time)))
      (if (or (not idle) (time-less-p idle rounded-ui-window-prewarm-delay))
          (rounded-ui--schedule-prewarm)
        (unless (or (input-pending-p)
                    rounded-ui--window-timer (active-minibuffer-window))
          (let ((window-min-width 1) (window-min-height 1)
                (frame-resize-pixelwise t) (frame-inhibit-implied-resize t)
                (gap (rounded-ui--window-color
                      'rounded-ui-window-background parent)))
            (rounded-ui--release-strip
             (rounded-ui--make-strip parent 0 0 32 12 gap))))
        (rounded-ui--schedule-prewarm t)))))

(defun rounded-ui--sync-pools ()
  "Remove unusable strips and update the prewarm timer."
  (dolist (pool rounded-ui--strip-pools)
    (if (and rounded-ui-window-mode (frame-live-p (car pool)))
        (dolist (frame (cdr pool))
          (unless (rounded-ui--usable-strip-p frame)
            (rounded-ui--delete-strip frame)
            (setcdr pool (delq frame (cdr pool)))))
      (mapc #'rounded-ui--delete-strip (cdr pool))
      (setq rounded-ui--strip-pools (delq pool rounded-ui--strip-pools))))

  (when (and rounded-ui--prewarm-timer (not (rounded-ui--prewarm-parent)))
    (cancel-timer rounded-ui--prewarm-timer)
    (setq rounded-ui--prewarm-timer nil))
  (rounded-ui--schedule-prewarm))

(defun rounded-ui--tab-reserve (frame count)
  "Return the number of spare strips to keep for other tabs on FRAME.
COUNT is the number of visible windows on the current tab."
  (if (or (zerop rounded-ui-window-prewarm-count)
          (zerop rounded-ui-window-tab-cache-limit))
      0
    (let ((largest count))
      (dolist (tab (frame-parameter frame 'tabs))
        (when-let* ((state (alist-get 'ws (cdr tab))))
          (setq largest (max largest (length (window-state-buffers state))))))
      (min rounded-ui-window-tab-cache-limit (* 4 (- largest count))))))

;;; Outline updates

(defun rounded-ui--sync-frame-windows (frame retired)
  "Update outlines on FRAME, reusing RETIRED vectors of strip frames.
Assign vectors to new windows before releasing any surplus strips."
  (let ((gap (rounded-ui--window-color 'rounded-ui-window-background frame)))
    (rounded-ui--window-style frame gap)
    (let ((windows (window-list frame 'no-minibuf)))
      (dolist (w windows)
        (when (and retired (not (gethash w rounded-ui--window-strips-table)))
          (puthash w (pop retired) rounded-ui--window-strips-table))
        (rounded-ui--outline-window w gap rounded-ui--popup-bounds))

      ;; Keep only the difference from the largest saved layout.  This
      ;; limit never increases the number of frames generated on idle.
      (when (or retired (> (length (alist-get frame rounded-ui--strip-pools))
                           rounded-ui-window-prewarm-count))
        (let ((rounded-ui-window-prewarm-count
               (+ rounded-ui-window-prewarm-count
                  (rounded-ui--tab-reserve frame (length windows)))))
          (dolist (strips retired)
            (mapc #'rounded-ui--release-strip strips))
          (let ((pool (assq frame rounded-ui--strip-pools)))
            (while (> (length (cdr pool)) rounded-ui-window-prewarm-count)
              (rounded-ui--delete-strip (pop (cdr pool))))))))))

(defun rounded-ui--window-sync ()
  "Synchronize window outlines with the current frames and popup bounds.
Reuse strips from closed windows on the same parent frame.
When the mode is disabled, discard all active and pooled strips."
  (when rounded-ui--window-timer
    (cancel-timer rounded-ui--window-timer)
    (setq rounded-ui--window-timer nil))

  (setq rounded-ui--popup-bounds
        (and rounded-ui-window-mode (rounded-ui--visible-popups)))
  (let ((frame-inhibit-implied-resize t) retired
        (parents (and rounded-ui-window-mode
                      (cl-loop for f in (frame-list)
                               when (and (not (frame-parent f))
                                         (not (eq (frame-parameter
                                                   f 'minibuffer) 'only))
                                         (rounded-ui--svg-supported-p f))
                               collect f))))
    (maphash
     (lambda (w strips)
       (unless (and (window-live-p w) (memq (window-frame w) parents))
         (remhash w rounded-ui--window-strips-table)
         (let* ((strip (seq-find #'frame-live-p strips))
                (parent (and strip (frame-parent strip))))
           (if (memq parent parents)
               (push strips (alist-get parent retired))
             (mapc #'rounded-ui--delete-strip strips)))))
     rounded-ui--window-strips-table)
    (dolist (frame parents)
      (rounded-ui--sync-frame-windows frame
                                      (nreverse (alist-get frame retired)))))

  (setq rounded-ui--window-frames
        (cl-delete-if-not (lambda (entry) (frame-live-p (car entry)))
                          rounded-ui--window-frames))
  (rounded-ui--sync-pools)

  ;; PGTK can leave stale border and scroll bar colors on popups
  ;; created before the strips.  Repaint only when such a popup opens.
  (dolist (entry rounded-ui--existing-popups)
    (let ((frame (car entry)))
      (if (and rounded-ui-window-mode (frame-live-p frame))
          (let ((w (rounded-ui--popup-window frame)))
            (when (and w (not (cdr entry)) (gethash w rounded-ui--windows))
              (redraw-frame frame))
            (setcdr entry w))
        (setq rounded-ui--existing-popups
              (delq entry rounded-ui--existing-popups))))))

(defun rounded-ui--window-schedule (&optional frame &rest _)
  "Schedule one deferred outline update for a change on FRAME.
Ignore live child frames and coalesce changes while an update is pending."
  ;; Creating frames inside redisplay can trigger another window change.
  (when (and rounded-ui-window-mode (not rounded-ui--window-timer)
             (or (not (framep frame))
                 (if (frame-live-p frame) (not (frame-parent frame))
                   (assq frame rounded-ui--window-frames))))
    (setq rounded-ui--window-timer
          (run-at-time 0 nil #'rounded-ui--window-sync))))

(defun rounded-ui--watch-popups (w)
  "Check for changes to popup bounds before redisplaying window W.
Schedule an outline update if the bounds have changed."
  (when (and (not rounded-ui--window-timer)
             (or (eq w (selected-window))
                 (rounded-ui--popup-window (window-frame w)))
             (not (equal rounded-ui--popup-bounds
                         (rounded-ui--visible-popups))))
    (rounded-ui--window-schedule)))

(defun rounded-ui--tab-selected (&rest _)
  "Update outlines before the newly selected tab is redisplayed."
  ;; The restored configuration is ready, but its first redisplay has
  ;; not happened yet.  Do not leave the previous tab's strips on screen.
  (let ((inhibit-redisplay t))
    (rounded-ui--window-sync)))

;;; Global minor modes

(defun rounded-ui--set-hooks (enabled hooks)
  "Add or remove HOOKS according to ENABLED.
Each entry is (HOOK FUNCTION [DEPTH])."
  (cl-loop for (hook fn depth) in hooks
           do (if enabled
                  (add-hook hook fn depth)
                (remove-hook hook fn))))

;;;###autoload
(define-minor-mode rounded-ui-window-mode
  "Draw an outline outside each ordinary window using child frames.
This global mode reserves space around windows on graphical frames
with SVG support.  Disabling it restores the saved frame parameters
and face colors and releases the child frames.
See `rounded-ui-mode' for minibuffers, popups and tabs."
  :global t :group 'rounded-ui
  (when (and rounded-ui-window-mode (not rounded-ui--window-frames))
    (setq rounded-ui--existing-popups
          (cl-loop for f in (frame-list)
                   when (and (eq (window-system f) 'pgtk) (frame-parent f))
                   collect (list f))))

  (rounded-ui--set-hooks
   rounded-ui-window-mode
   '((tab-bar-tab-post-select-functions rounded-ui--tab-selected)
     (pre-redisplay-functions rounded-ui--watch-popups 90)
     (window-state-change-functions rounded-ui--window-schedule)
     (tab-bar-tab-pre-close-functions rounded-ui--window-schedule)
     (after-make-frame-functions rounded-ui--window-schedule)
     ;; A timer scheduled before deletion can run during PGTK frame teardown.
     (after-delete-frame-functions rounded-ui--window-schedule)
     (enable-theme-functions rounded-ui--window-schedule)
     (disable-theme-functions rounded-ui--window-schedule)))
  (rounded-ui--window-sync)

  (unless rounded-ui-window-mode
    (pcase-dolist (`(,frame ,params ,faces) rounded-ui--window-frames)
      (let ((frame-inhibit-implied-resize t))
        (modify-frame-parameters frame params))
      (pcase-dolist (`(,face ,attr ,color) faces)
        (set-face-attribute face frame attr color)))
    (setq rounded-ui--window-frames nil)))

;;;###autoload
(define-minor-mode rounded-ui-mode
  "Round minibuffers, child frames and the selected tab.
This global mode decorates the active minibuffer and visible popups
on frames with SVG support.  It preserves tab bar visibility.
See `rounded-ui-window-mode' for ordinary window outlines."
  :global t :group 'rounded-ui

  (rounded-ui--set-hooks
   rounded-ui-mode
   '((minibuffer-setup-hook rounded-ui--reserve-rows 90)
     (minibuffer-setup-hook rounded-ui--sync)
     (window-state-change-functions rounded-ui--sync)
     (post-command-hook rounded-ui--sync)
     (pre-redisplay-functions rounded-ui--pre-redisplay)
     (minibuffer-exit-hook rounded-ui--exit)))

  (if rounded-ui-mode
      (progn
        (advice-add 'tab-bar-auto-width :around #'rounded-ui--size-tabs)
        (advice-add 'tab-bar-make-keymap-1 :filter-return
                    #'rounded-ui--format-tab))
    (advice-remove 'tab-bar-auto-width #'rounded-ui--size-tabs)
    (advice-remove 'tab-bar-make-keymap-1 #'rounded-ui--format-tab))

  (force-mode-line-update t)
  (rounded-ui--sync))

(provide 'rounded-ui)
;;; rounded-ui.el ends here
