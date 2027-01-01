;;; rounded-ui.el --- SVG borders for minibuffers, child frames and windows -*- lexical-binding: t; -*-

;; Copyright (C) 2026 kn66

;; Author: kn66 <kn66@users.noreply.github.com>
;; Assisted-by: Codex:gpt-6
;; Maintainer: kn66 <kn66@users.noreply.github.com>
;; URL: https://github.com/kn66/rounded-ui
;; Keywords: convenience, frames
;; Version: 0.6.2
;; Package-Requires: ((emacs "31.1"))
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

;; Draw rounded borders in graphical Emacs using SVG.
;; Enable `rounded-ui-mode' to decorate the active minibuffer, supported
;; child frames and visible tabs.  Enable `rounded-ui-window-mode' to draw
;; outlines around regular and side windows.  The two modes work independently.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'rounded-ui-render)
(require 'rounded-ui-tab)
(require 'rounded-ui-window)

(defcustom rounded-ui-grow-child-frames t
  "Allow child frames to grow for border margins and edges."
  :type 'boolean :group 'rounded-ui)

(cl-defstruct rounded-ui--redraw-key
  "Snapshot of the viewport and border inputs at the last redraw.
Height is the window body height in pixels.  Keep the window mode line
separate so redisplay can check its identity."
  viewport geometry candidates height window-mode-line footer)

(cl-defstruct rounded-ui--state
  "Saved settings and cached border rows for one decorated window.
Overlays are owned by this mode.  Wrap-sources are (OVERLAY START END)
snapshots of external overlays that supply wrap prefixes.
Key tracks changes that require new overlays.  Row-cache holds the
last border strings as (GEOMETRY . ROWS).  Footer holds the original
mode line parameter, replacement and geometry while pinned.
Width stores (ORIGINAL . APPLIED) in pixels while the popup is wider.
Margins and fringes hold the original values.  Applied and outside
hold the last values installed by this mode.  Prospects-height
holds (APPLIED . ORIGINAL) when this mode limits Icomplete candidates."
  buffer margins applied fringes outside
  overlays wrap-sources key row-cache
  width original-height content-height expanded
  faces origin placed
  edits prospects-height footer split)

(cl-defstruct rounded-ui--split
  "Settings owned by a popup with a narrow SIDE window.
WIDTH records a one-pixel enlargement.  PRESERVATION pairs the original
and installed `window-preserved-size' parameters.  LINES holds each window's
original fringes, installed fringes and edge formats."
  side width preservation lines geometry)

(defvar rounded-ui-mode)

;;; Completion overlays

;;;; Candidate detection and edits

(defvar minibuffer-depth-overlay)
(defvar icomplete-overlay)
(defvar icomplete-prospects-height)

(defun rounded-ui--candidates ()
  "Return (OVERLAY . PROPERTY) for the completion list, or nil.
Vertical Icomplete uses `after-string'.  Other supported overlays
supply candidates in `before-string' at the end of the buffer."
  (or (cl-loop for overlay in (overlays-in (point-max) (point-max))
               for text = (overlay-get overlay 'before-string)
               when (and (= (overlay-start overlay) (point-max))
                         (stringp text)
                         (string-match-p (rx bos " " eol) text)
                         (get-text-property 0 'cursor text))
               return (cons overlay 'before-string))
      (and (bound-and-true-p icomplete-vertical-mode)
           (bound-and-true-p icomplete-overlay)
           (eq (overlay-buffer icomplete-overlay) (current-buffer))
           (stringp (overlay-get icomplete-overlay 'after-string))
           (cons icomplete-overlay 'after-string))))

(defun rounded-ui--edit (state overlay property value)
  "Set PROPERTY on OVERLAY to VALUE and record the change in STATE."
  (let ((original (cl-shiftf (overlay-get overlay property) value)))
    (push (list overlay property original value) (rounded-ui--state-edits state))))

(defun rounded-ui--isolate-icomplete (state)
  "Keep Icomplete in the original minibuffer while STATE draws popup candidates.
Icomplete may remain active after Fido is disabled.  Its after-string
would otherwise appear before the popup's list at the same position."
  (when-let* ((mini (active-minibuffer-window))
              ((bound-and-true-p icomplete-overlay))
              ((eq (overlay-buffer icomplete-overlay) (window-buffer mini)))
              ((eq (window-buffer mini) (rounded-ui--state-buffer state)))
              ((not (overlay-get icomplete-overlay 'window))))
    (rounded-ui--edit state icomplete-overlay 'window mini)))

;;;; Candidate layout

(defun rounded-ui--trim-candidates (lines)
  "Return a shorter version of LINES, or nil if no further cut is possible.
Keep the first line and the selected candidate.  When only one candidate
remains, shorten its display text.  LINES may be modified in place."
  (let ((tail (car (last lines))))
    (cond
     ((length= lines 2)
      (when (length> tail 3)
        (let ((half (/ (1- (length tail)) 2)))
          (setf (cadr lines) (concat (substring tail 0 half) "…\n")))
        lines))
     ((text-property-not-all 0 (length tail) 'icomplete-selected nil tail)
      (pop (cdr lines))
      lines)
     (t (nbutlast lines)))))

(defun rounded-ui--candidate-rows (lines side)
  "Join candidate LINES with SIDE and use SIDE as the wrap prefix."
  (let ((text (string-join lines side)))
    (unless (or (string-empty-p text) (string-suffix-p "\n" text))
      (setq text (concat text "\n")))
    (put-text-property 0 (length text) 'wrap-prefix side text)
    text))

(defun rounded-ui--fit-candidates (window overlay property side bottom)
  "Return (ROWS . GAP) for the candidates in PROPERTY of OVERLAY.
Measure ROWS with SIDE and BOTTOM in WINDOW, trimming vertical Icomplete
around the selection until it fits.  GAP is the pixel padding to add, or nil."
  (let ((lines (string-lines (overlay-get overlay property) nil t))
        (fixed (and resize-mini-windows (eq property 'after-string))))
    (if (and (not fixed) (eq resize-mini-windows t))
        (cons (rounded-ui--candidate-rows lines side) nil)
      (let* ((line-height (frame-char-size window))
             (target (if fixed
                         (* line-height (min (floor (max-mini-window-lines))
                                             (+ 2 icomplete-prospects-height)))
                       (window-body-height window t))))
        (cl-letf (((overlay-get overlay property)))
          (cl-loop while lines
                   for rows = (rounded-ui--candidate-rows lines side)
                   do (overlay-put overlay property (concat rows bottom))
                   for gap = (- target (cdr (window-text-pixel-size window))
                                line-height)
                   while (and fixed (< gap 0) (cdr lines))
                   do (setq lines (rounded-ui--trim-candidates lines))
                   finally return (cons rows (and (> gap 0) gap))))))))

(defun rounded-ui--decorate-list (window state candidates side bottom)
  "Add SIDE and BOTTOM to CANDIDATES in WINDOW and save the edit in STATE."
  (pcase-let* ((`(,overlay . ,property) candidates)
               (`(,rows . ,gap)
                (rounded-ui--fit-candidates window overlay property
                                            side bottom)))
    (rounded-ui--edit
     state overlay property
     (concat rows
             (when gap
               (concat side
                       (propertize " " 'display `(space :height (,gap)))
                       (propertize "\n" 'face '(:height 1))))
             bottom))))

;;; Decoration cleanup and placement

(defun rounded-ui--clear (state)
  "Remove overlays owned by STATE and undo its completion list edits.
Preserve properties that the completion package has since replaced."
  (setf (rounded-ui--state-wrap-sources state) nil)
  (cl-loop for (overlay property original decorated)
           in (cl-shiftf (rounded-ui--state-edits state) nil)
           when (eq (overlay-get overlay property) decorated)
           do (overlay-put overlay property original))
  (mapc #'delete-overlay (cl-shiftf (rounded-ui--state-overlays state) nil)))

(defun rounded-ui--restore-frame (frame state)
  "Restore colors, size and position still owned by STATE on FRAME."
  (pcase-let (((cl-struct rounded-ui--state
                          faces width expanded original-height placed origin)
               state))
    (pcase-dolist (`(,face ,attribute ,original ,applied) faces)
      (when (equal (face-attribute face attribute frame) applied)
        (set-face-attribute face frame attribute original)))

    (when (frame-parent frame)
      (when (or width expanded)
        (let* ((size (rounded-ui--size frame))
               (restore-width (equal (car size) (cdr width)))
               (restore-height (equal size expanded))
               (window-min-height 1))
          (when (or restore-width restore-height)
            (set-frame-size frame (if restore-width (car width) (car size))
                            (if restore-height original-height (cdr size)) t))))
      (when (and placed (equal (frame-position frame) placed))
        (set-frame-position frame (car origin) (cdr origin))))))

(defun rounded-ui--original-margins (window state)
  "Return WINDOW's margins without columns added by Rounded UI.
Use STATE to preserve later changes on either side independently."
  (let ((current (window-margins window))
        (original (rounded-ui--state-margins state))
        (applied (rounded-ui--state-applied state)))
    (cons (if (equal (car current) (car applied)) (car original) (car current))
          (if (equal (cdr current) (cdr applied)) (cdr original) (cdr current)))))

(defun rounded-ui--detach (window state)
  "Remove the decoration for WINDOW and discard its saved STATE.
Restore buffer settings and undo window and frame changes that still
match the values applied by Rounded UI."
  (rounded-ui--clear state)
  (when-let* ((split (rounded-ui--state-split state)))
    (rounded-ui--release-split split))

  (pcase-let (((cl-struct rounded-ui--state
                          buffer prospects-height applied footer
                          fringes outside)
               state))
    (when (and prospects-height (buffer-live-p buffer))
      (with-current-buffer buffer
        (when (and (local-variable-p 'icomplete-prospects-height)
                   (equal icomplete-prospects-height (car prospects-height)))
          (setq icomplete-prospects-height (cdr prospects-height)))))

    (when (window-live-p window)
      (when (and applied (eq (window-buffer window) buffer))
        (let ((restore (rounded-ui--original-margins window state)))
          (set-window-margins window (car restore) (cdr restore))))
      (when footer
        (rounded-ui--sync-footer window state nil))
      (when (equal (window-fringes window) outside)
        (apply #'set-window-fringes window fringes))
      (rounded-ui--restore-frame (window-frame window) state)))

  (remhash window rounded-ui--windows))

(defun rounded-ui--put (window state start property text &optional end)
  "Display TEXT via PROPERTY on an overlay specific to WINDOW.
The overlay runs from START to END, which defaults to START.  Record it in
STATE for removal on the next redraw.  Return the overlay."
  (let ((overlay (make-overlay start (or end start))))
    (overlay-put overlay 'window window)
    (overlay-put overlay property text)
    (push overlay (rounded-ui--state-overlays state))))

;;; Popup sizing and positioning

;;;; Size

(defun rounded-ui--fit-width (frame state frames)
  "Keep the body width of FRAME when STATE adds margin columns.
Check for overlap with other visible FRAMES."
  (let* ((current (frame-text-width frame))
         (saved (rounded-ui--state-width state))
         (original (if (equal current (cdr saved)) (car saved) current))
         (margins (rounded-ui--state-margins state))
         (target original))
    (when-let* (rounded-ui-grow-child-frames
                (columns (+ (if (car margins) 0 1) (if (cdr margins) 0 1)))
                ((> columns 0))
                (extra (* (frame-char-width frame) columns))
                (parent (frame-parent frame))
                (pos (frame-position frame))
                (x (car pos))
                (y (cdr pos))
                (right (+ x (frame-pixel-width frame) (- original current) extra))
                ((<= right (frame-pixel-width parent)))
                ((cl-loop for peer in frames
                          when (and (not (eq peer frame))
                                    (eq parent (frame-parent peer)))
                          never (let ((start (frame-position peer)))
                                  (and (< x (car start) right)
                                       (< (cdr start) (+ y (frame-pixel-height frame)))
                                       (< y (+ (cdr start) (frame-pixel-height peer))))))))
      (setq target (+ original extra)))
    (unless (= current target)
      (let ((window-min-height 1)
            (expanded (equal (rounded-ui--size frame)
                             (rounded-ui--state-expanded state))))
        (set-frame-size frame target (frame-text-height frame) t)
        (when expanded
          (setf (rounded-ui--state-expanded state) (rounded-ui--size frame)))))
    (setf (rounded-ui--state-width state)
          (and (/= original target) (cons original target)))))

(defun rounded-ui--size (frame)
  "Return the text area size of FRAME as (WIDTH . HEIGHT) in pixels."
  (cons (frame-text-width frame) (frame-text-height frame)))

(defun rounded-ui--popup-content-height (window state height)
  "Measure WINDOW after adding margins, excluding STATE's decorations.
Allow extra wrapping only when the original text fit within HEIGHT."
  (let ((key (rounded-ui--state-key state)))
    (if (and key
             (= (window-body-height window t) (rounded-ui--redraw-key-height key))
             (= (window-body-width window t)
                (rounded-ui--geometry-body-width (rounded-ui--redraw-key-geometry key)))
             (rounded-ui--popup-current-p window state))
        (rounded-ui--state-content-height state)
      (rounded-ui--clear state)
      (setf (rounded-ui--state-key state) nil)
      ;; A menu's final newline leaves an empty row for the inline border.
      (let* ((end (and truncate-lines (eq (char-before (point-max)) ?\n)
                       (1- (point-max))))
             (width (frame-text-width (window-frame window))))
        (when (<= (cdr (window-text-pixel-size window nil end width (1+ height)))
                  height)
          ;; At body width a truncated final candidate can count as an
          ;; extra row when a neighboring popup takes the margin space.
          (cdr (window-text-pixel-size window nil end (and truncate-lines width)
                                       nil 'header-line)))))))

(defun rounded-ui--fit (window state edge-height &optional candidates)
  "Grow the popup containing WINDOW if its text fills the available height.
Reserve EDGE-HEIGHT pixels per edge when the parent has room.
For minibuffer popups, grow only when CANDIDATES are present.
Save the original height and new size in STATE.
Return the key whose overlays were validated if no resize intervened."
  (let* ((frame (window-frame window))
         (parent (frame-parent frame))
         (size (rounded-ui--size frame))
         (pos (frame-position frame))
         ;; A scrollbar owner can resize horizontally while scrolling.
         ;; Its two fixed edges already occupy the extra height.
         (expanded (if (rounded-ui--state-split state)
                       (equal (cdr size) (cdr (rounded-ui--state-expanded state)))
                     (equal size (rounded-ui--state-expanded state))))
         (height (if expanded (rounded-ui--state-original-height state)
                   (cdr size)))
         checked-key)
    (unless (equal pos (rounded-ui--state-placed state))
      (setf (rounded-ui--state-origin state) pos))
    (setf (rounded-ui--state-expanded state) (and expanded size))

    (when-let* (rounded-ui-grow-child-frames
                (content-height
                 (setf (rounded-ui--state-content-height state)
                       (cond ((rounded-ui--state-split state) height)
                             ((minibufferp) (and candidates height))
                             (t
                              ;; A cache miss clears the key before measuring.
                              (prog1 (rounded-ui--popup-content-height window state height)
                                (setq checked-key (rounded-ui--state-key state)))))))
                (target (max height (+ content-height (* 2 edge-height))))
                (delta (- target (cdr size)))
                ((not (zerop delta)))
                ((<= (+ (frame-pixel-height frame) delta)
                     (frame-pixel-height parent))))
      (setq checked-key nil)
      (setf (rounded-ui--state-original-height state) height)
      (let ((window-min-height 1))
        (set-frame-height frame target nil t))
      ;; The first redisplay can still use a full-height mode line for
      ;; the new footer and scroll to point at the end of a short doc.
      (when (and (not (rounded-ui--state-split state))
                 (> delta 0) (not (minibufferp)) (not truncate-lines)
                 (= (window-start window) (point-min))
                 (= (window-point window) (point-max)))
        (set-window-start window (point-min)))
      (setf (rounded-ui--state-expanded state) (rounded-ui--size frame)))
    checked-key))

(defun rounded-ui--extra-height (window state)
  "Return the height in pixels added to WINDOW's frame according to STATE."
  (if (rounded-ui--state-expanded state)
      (- (frame-text-height (window-frame window))
         (rounded-ui--state-original-height state))
    0))

;;;; Position

(defun rounded-ui--input-line-y (parent)
  "Return the pixel Y coordinate of the input line in PARENT."
  (let* ((window (frame-selected-window parent))
         (pos (posn-at-point (window-point window) window)))
    ;; Before redisplay, only the window's text origin may be known.
    (+ (cadr (window-inside-pixel-edges window))
       (if pos (cdr (posn-x-y pos)) 0))))

(defun rounded-ui--anchor (window targets)
  "Position the popup for WINDOW after adding border height.
Account for other (MAIN . SIDE) pairs in TARGETS at the same horizontal
position in the same parent frame.  Keep the popup within the parent."
  (when-let* (rounded-ui-grow-child-frames
              (frame (window-frame window))
              (parent (frame-parent frame))
              (state (gethash window rounded-ui--windows))
              (origin (rounded-ui--state-origin state)))
    (let* ((x (car origin))
           (y (cdr origin))
           (height (frame-pixel-height frame))
           (extra (rounded-ui--extra-height window state))
           (bottom (- (+ y height) extra))
           (max-top (- (frame-pixel-height parent) height))
           (up (or (> y max-top)
                   (and (or (/= extra 0) (cdr targets))
                        (<= bottom (rounded-ui--input-line-y parent)))))
           (top (if up (- y extra) y)))

      (pcase-dolist (`(,other . ,_) targets)
        (when-let* (((not (eq other window)))
                    (other-frame (window-frame other))
                    ((eq parent (frame-parent other-frame)))
                    (peer (gethash other rounded-ui--windows))
                    (start (rounded-ui--state-origin peer))
                    ((= x (car start))))
          (let* ((peer-extra (rounded-ui--extra-height other peer))
                 (peer-gap (if up (- (cdr start) bottom)
                             (- (+ y peer-extra) (cdr start)
                                (frame-pixel-height other-frame)))))
            (when (<= -2 peer-gap (1- peer-extra))
              (cl-incf top (if up (- peer-extra) peer-extra))))))

      (setq top (max 0 (min top max-top)))
      (unless (= (cdr (frame-position frame)) top)
        (set-frame-position frame x top))
      (setf (rounded-ui--state-placed state) (cons x top)))))

;;;; Popup footer

(defun rounded-ui--edge-format (geometry part start width)
  "Slice WIDTH pixels from START across the common PART of GEOMETRY.
Use two images to avoid clipping at the mode line's face box."
  (let* ((padding (rounded-ui--geometry-padding geometry))
         (split (- width padding))
         (face '(:height 1 :box nil :underline nil :overline nil)))
    (list (propertize " " 'face face 'display
                      (rounded-ui--tile geometry part start split))
          (propertize " " 'face face 'display
                      (rounded-ui--tile geometry part (+ start split) padding)))))

(defun rounded-ui--sync-footer (window state geometry)
  "Pin the bottom of GEOMETRY to WINDOW, or release it if GEOMETRY is nil.
Restore the original mode line only while STATE owns its replacement."
  (pcase-let* ((current (window-parameter window 'mode-line-format))
               (`(,original ,installed ,previous) (rounded-ui--state-footer state))
               (owned (and installed (eq current installed)))
               (override (if owned original current))
               (eligible (and geometry
                              (or (eq override 'none)
                                  (not (or override mode-line-format))))))
    (cond
     ((not eligible)
      (when owned
        (set-window-parameter window 'mode-line-format original))
      (setf (rounded-ui--state-footer state) nil))
     ((or (not owned) (not (equal geometry previous)))
      (let* ((width (rounded-ui--geometry-window-width geometry))
             (replacement (rounded-ui--edge-format geometry 'footer 0 width)))
        (set-window-parameter window 'mode-line-format replacement)
        (setf (rounded-ui--state-footer state)
              (list override replacement geometry)))))))

;;; Border rendering and redisplay

;;;; Cached rows and overlays

(defun rounded-ui--border-rows (state geometry)
  "Reuse the top, side and bottom strings in STATE while GEOMETRY matches."
  (let ((cache (rounded-ui--state-row-cache state)))
    (unless (equal geometry (car cache))
      (let* ((top (rounded-ui--row geometry 'top))
             (side (rounded-ui--row geometry 'side))
             (height (rounded-ui--geometry-edge-height geometry))
             (break (propertize "\n" 'line-height (list height)
                                'face '(:height 1)))
             (first (concat (propertize top 'line-prefix "") break side)))
        (setq cache (list geometry first side nil))
        (setf (rounded-ui--state-row-cache state) cache)))
    ;; A fixed footer draws its own edge and can disappear without resizing.
    (unless (rounded-ui--state-footer state)
      (with-memoization (nth 3 cache)
        (rounded-ui--row geometry 'bottom)))
    (cdr cache)))

(defun rounded-ui--draw-sides (window state side)
  "Add SIDE after the first line in WINDOW and advance to the bottom edge.
Record overlays in STATE.  Use individual overlays in the minibuffer
and on prefixed lines to preserve existing line prefixes.  Keep local
wrap overrides and prepend SIDE to the buffer's wrap prefix elsewhere."
  (let* ((start (point))
         (footer (rounded-ui--state-footer state))
         ;; Short lines can fit more rows than the default font suggests.
         (bottom (if (and footer (rounded-ui--state-content-height state))
                     (point-max)
                   (pos-bol (1+ (window-body-height window)))))
         (end (min (1+ bottom) (point-max)))
         (mini (window-minibuffer-p window)))
    (if (or mini line-prefix (get-char-property start 'line-prefix window)
            (< (next-single-char-property-change start 'line-prefix nil end) end))
        (save-match-data
          (while (and (< (point) bottom) (search-forward "\n" bottom t))
            (when (or mini (not (eobp)))
              (rounded-ui--put window state (point) 'before-string side))))
      (when (< (1+ start) end)
        (rounded-ui--put window state (1+ start) 'line-prefix side end)))
    (when (and footer (not truncate-lines))
      (when wrap-prefix
        (setq side (concat side (if (stringp wrap-prefix) wrap-prefix
                                  (propertize " " 'display wrap-prefix)))))
      (while (< start end)
        (let ((next (next-single-char-property-change start 'wrap-prefix nil end))
              (prefix (get-char-property-and-overlay start 'wrap-prefix window)))
          (cond
           ((cdr prefix)
            (let ((source (cdr prefix)))
              (push (list source (overlay-start source) (overlay-end source))
                    (rounded-ui--state-wrap-sources state))))
           ((not (car prefix))
            (rounded-ui--put window state start 'wrap-prefix side next)))
          (setq start next))))
    (goto-char bottom)))

(defun rounded-ui--footer-sides (window side)
  "Repeat SIDE to fill any space above WINDOW's fixed footer."
  (string-join (make-list (window-body-height window) (concat side "\n"))))

(defun rounded-ui--bottom-string (window side bottom footer)
  "Return the text after the last line of WINDOW.
With a fixed FOOTER, extend SIDE down to it.  Otherwise append BOTTOM."
  (let ((after-newline (eq (char-before) ?\n)))
    (cond
     (footer
      (concat (unless after-newline "\n")
              (rounded-ui--footer-sides window side)))
     ((and after-newline (not (window-minibuffer-p window))) bottom)
     (t (concat (propertize " " 'cursor t) "\n" bottom)))))

(defun rounded-ui--draw (window state geometry candidates)
  "Replace the border overlays in WINDOW using STATE and GEOMETRY.
CANDIDATES is the pair returned by `rounded-ui--candidates', or nil."
  (rounded-ui--clear state)
  (when (and (not (window-minibuffer-p window))
             (eq (cdr candidates) 'before-string))
    (rounded-ui--isolate-icomplete state))
  (pcase-let* ((`(,top ,side ,bottom)
                (rounded-ui--border-rows state geometry))
               (footer (rounded-ui--state-footer state)))
    (save-excursion
      (goto-char (window-start window))
      (if-let* ((overlay
                 (cond
                  ((eq (cdr candidates) 'after-string) (car candidates))
                  ((and (window-minibuffer-p window)
                        (bound-and-true-p minibuffer-depth-overlay)
                        (eq (overlay-buffer minibuffer-depth-overlay) (current-buffer))
                        (eq (overlay-start minibuffer-depth-overlay) (point)))
                   minibuffer-depth-overlay))))
          (rounded-ui--edit state overlay 'before-string
                            (concat top (overlay-get overlay 'before-string)))
        (rounded-ui--put window state (point) 'before-string top))

      (rounded-ui--draw-sides window state side)

      (cond
       (candidates
        (rounded-ui--decorate-list
         window state candidates side
         (if footer (rounded-ui--footer-sides window side) bottom)))
       ((eobp)
        (rounded-ui--put window state (point) 'after-string
                         (rounded-ui--bottom-string window side bottom footer)))))))

;;;; Window layout

(defconst rounded-ui--min-popup-edge-height 4
  "Minimum height in pixels of each horizontal popup edge for normal fonts.")

(defconst rounded-ui--min-body-width 17
  "Minimum text width in pixels required to draw the border.")

(defun rounded-ui--popup-face (frame state face attribute value)
  "Set one ATTRIBUTE per FACE on FRAME, recording ownership in STATE.
Return non-nil when VALUE changed."
  (let ((current (face-attribute face attribute frame)))
    (unless (equal current value)
      (let* ((saved (assq face (rounded-ui--state-faces state)))
             (original (if (and saved (equal current (nth 3 saved)))
                           (nth 2 saved) current)))
        (setf (alist-get face (rounded-ui--state-faces state))
              (list attribute original value)))
      (set-face-attribute face frame attribute value)
      t)))

(defun rounded-ui--blend (frame state fringe-color border-color)
  "Apply FRINGE-COLOR and BORDER-COLOR to FRAME, saving originals in STATE."
  ;; Posframe can reset the border face on every keystroke.
  (rounded-ui--popup-face frame state 'fringe :background fringe-color)
  (dolist (face '(child-frame-border internal-border))
    (rounded-ui--popup-face frame state face :background border-color)))

(defun rounded-ui--measure (window)
  "Compute border dimensions and colors for WINDOW before layout.
The final body and window widths depend on the margins and popup size."
  (let* ((frame (window-frame window))
         (parent (frame-parent frame))
         (mini (window-minibuffer-p window))
         (popup (and parent (not mini)))
         (aligned (and mini (null rounded-ui-inset)
                       (gethash frame rounded-ui--gaps)))
         (char-width (frame-char-width frame))
         (line-height (frame-char-height frame))
         (radius (if popup (min rounded-ui-child-radius (1- char-width))
                   (rounded-ui--radius line-height)))
         (padding (if popup char-width
                    (rounded-ui--padding line-height radius)))
         ;; Margins take whole columns. Put the remaining pixels inside
         ;; the outline so the outer edge stays flush with the frame gap.
         (margin (if aligned
                     (* char-width (max 1 (/ (1- padding) char-width)))
                   padding))
         (background (rounded-ui--svg-color
                      (face-background 'default frame t) frame)))
    (make-rounded-ui--geometry
     :popup popup :radius radius :padding margin
     :inner-fringe (and aligned (max 1 (- padding margin)))
     :shift (mod (- margin) char-width)
     :edge-height (cond (popup (max (1+ radius)
                                    (min rounded-ui--min-popup-edge-height
                                         char-width (1+ (/ line-height 4)))))
                        (aligned (1+ (rounded-ui--auto-radius line-height)))
                        (t line-height))
     :inset (cond ((or popup aligned) 0)
                  (rounded-ui-inset (min (1- line-height) rounded-ui-inset))
                  (t (- line-height 1 (rounded-ui--auto-radius line-height))))
     :color (rounded-ui--svg-color
             (face-foreground 'rounded-ui-border frame t) frame)
     :background background
     :outer-background (if parent
                           (rounded-ui--svg-color
                            (face-background 'default parent t) parent)
                         background))))

(defun rounded-ui--apply-layout (window state geometry)
  "Apply GEOMETRY to WINDOW and record the resulting layout in STATE.
Round minibuffer padding up to whole columns.  For popups, keep
existing margins and add one column on any side without a margin.
Return non-nil if the requested margins fit."
  (pcase-let* (((cl-struct rounded-ui--geometry
                           popup radius shift inner-fringe padding
                           background outer-background)
                geometry)
               (frame (window-frame window))
               (margins
                (if popup
                    (let ((original (rounded-ui--original-margins window state)))
                      (setf (rounded-ui--state-margins state) original)
                      (cons (or (car original) 1) (or (cdr original) 1)))
                  (let ((columns (ceiling padding (frame-char-width frame))))
                    (cons columns columns)))))
    (when (frame-parent frame)
      (rounded-ui--blend frame state
                         (if popup background outer-background)
                         outer-background))
    (if popup
        (let ((fringes (rounded-ui--inner-fringes window)))
          (unless (equal fringes (rounded-ui--state-outside state))
            (setf (rounded-ui--state-fringes state) fringes)))
      (let ((edge (or inner-fringe (max 1 (- (or rounded-ui-inset radius) shift)))))
        (set-window-fringes window edge edge (not inner-fringe))))
    (setf (rounded-ui--state-outside state) (window-fringes window))
    (set-window-margins window (car margins) (cdr margins))
    (when (equal margins (window-margins window))
      (setf (rounded-ui--state-applied state) margins))))

;;;; Two-window popups

(defun rounded-ui--release-split (split)
  "Release only the edges and width adjustment still owned by SPLIT."
  (pcase-dolist (`(,window ,original ,installed ,header ,footer)
                 (rounded-ui--split-lines split))
    (when (window-live-p window)
      (when (eq header (window-parameter window 'header-line-format))
        (set-window-parameter window 'header-line-format nil))
      (when (eq footer (window-parameter window 'mode-line-format))
        (set-window-parameter window 'mode-line-format nil))
      (when (equal installed (window-fringes window))
        (apply #'set-window-fringes window original))))
  (let ((side (rounded-ui--split-side split))
        (preservation (rounded-ui--split-preservation split))
        (window-resize-pixelwise t))
    (when (and preservation (window-live-p side)
               (eq (window-parameter side 'window-preserved-size)
                   (cdr preservation)))
      (set-window-parameter side 'window-preserved-size (car preservation)))
    (when (and (window-live-p side)
               (equal (window-pixel-width side) (rounded-ui--split-width split))
               (window-resizable-p side -1 t t t))
      (window-resize side -1 t t t))))

(defun rounded-ui--split-free-p (window split)
  "Return non-nil if WINDOW has room for SPLIT and no competing lines."
  (let ((entry (assq window (rounded-ui--split-lines split))))
    (and (not (memq (nth 2 (window-scroll-bars window)) '(left right)))
         (not (buffer-local-value 'mode-line-format (window-buffer window)))
         (not (buffer-local-value 'header-line-format (window-buffer window)))
         (eq (window-parameter window 'header-line-format) (nth 3 entry))
         (eq (window-parameter window 'mode-line-format) (nth 4 entry)))))

(defun rounded-ui--refresh-split (main side state geometry)
  "Frame MAIN and SIDE together, sharing STATE and GEOMETRY.
Use one-pixel outer fringes so variable-height scrollbar glyphs and
candidate buffers need no text properties or overlays."
  (let* ((frame (window-frame main))
         (window-resize-pixelwise t)
         (split (with-memoization (rounded-ui--state-split state)
                  (make-rounded-ui--split :side side)))
         (left (if side (window-child (frame-root-window frame)) main))
         (right (if side (window-next-sibling left) main))
         widened)
    (if (not (and (rounded-ui--split-free-p main split)
                  (or (not side) (rounded-ui--split-free-p side split))))
        (rounded-ui--detach main state)
      (rounded-ui--blend frame state (rounded-ui--geometry-color geometry)
                         (rounded-ui--geometry-outer-background geometry))
      ;; The inactive mode line box clips the last pixel of the side tile.
      (rounded-ui--popup-face frame state 'mode-line-inactive :box nil)
      (when (and side (rounded-ui--popup-face
                       frame state 'vertical-border :foreground
                       (rounded-ui--geometry-background geometry)))
        ;; Redisplay can still use the previous theme's realized border.
        (run-at-time 0 nil (lambda ()
                             (when (and (window-live-p main)
                                        (eq state (gethash main rounded-ui--windows)))
                               (redraw-frame frame)))))
      (rounded-ui--fit main state (rounded-ui--geometry-edge-height geometry))
      ;; Emacs requires two whole columns of text beside the fringe.
      (when (and side (= (window-pixel-width side) (* 2 (frame-char-width frame)))
                 (window-resizable-p side 1 t t t))
        (window-resize side 1 t t t)
        (setq widened t)
        (setf (rounded-ui--split-width split) (window-pixel-width side)))
      ;; Cache the seam and total width.  Scrolling changes neither.
      (setf (rounded-ui--geometry-window-width geometry) (frame-inner-width frame)
            (rounded-ui--geometry-body-width geometry) (window-pixel-width left))
      (let ((changed (not (equal geometry (rounded-ui--split-geometry split)))))
        (dolist (w (if side (list left right) (list main)))
          (let* ((entry (assq w (rounded-ui--split-lines split)))
                 (fringes (window-fringes w)))
            (unless (and entry (equal fringes (nth 2 entry)))
              (set-window-fringes w (if (eq w left) 1 0) (if (eq w right) 1 0)))
            (when changed
              (let* ((original (if entry (nth 1 entry) fringes))
                     (start (if (eq w left) 0 (rounded-ui--geometry-body-width geometry)))
                     (width (window-pixel-width w))
                     (header (rounded-ui--edge-format geometry 'header start width))
                     (footer (rounded-ui--edge-format geometry 'footer start width)))
                (set-window-parameter w 'header-line-format header)
                (set-window-parameter w 'mode-line-format footer)
                (setf (alist-get w (rounded-ui--split-lines split))
                      (list original (window-fringes w) header footer)))))))
      ;; Keep frame resizes from distributing extra pixels to the scrollbar.
      ;; Preserve its body width only after installing the outer fringe.
      (when (and widened (not (window-preserved-size side t)))
        (let ((original (window-parameter side 'window-preserved-size)))
          (window-preserve-size side t t)
          (setf (rounded-ui--split-preservation split)
                (cons original (window-parameter side 'window-preserved-size)))))
      (setf (rounded-ui--split-geometry split) geometry))))

;;;; Redraw decisions

(defun rounded-ui--overlays-live-p (state)
  "Return non-nil if STATE's border overlays and wrap sources are intact."
  (and (cl-every #'overlay-buffer (rounded-ui--state-overlays state))
       (cl-loop for (source start end) in (rounded-ui--state-wrap-sources state)
                always (and (eq (overlay-buffer source)
                                (rounded-ui--state-buffer state))
                            (= (overlay-start source) start)
                            (= (overlay-end source) end)
                            (overlay-get source 'wrap-prefix)))))

(defun rounded-ui--redraw-needed-p (state key &optional checked-key)
  "Return non-nil if KEY changed or a package disturbed STATE's decorations.
CHECKED-KEY identifies overlays already validated during this layout."
  (or (not (equal key (rounded-ui--state-key state)))
      (unless (and checked-key (eq checked-key (rounded-ui--state-key state)))
        (not (rounded-ui--overlays-live-p state)))
      (cl-loop for (overlay property _ decorated) in
               (rounded-ui--state-edits state)
               thereis (not (eq (overlay-get overlay property) decorated)))))

(defun rounded-ui--fixed-footer-p (frame state)
  "Return non-nil if popup FRAME should pin its bottom edge.
A non-wrapping popup expanded by STATE can use an inline edge instead."
  (let ((expanded (rounded-ui--state-expanded state)))
    (or (not truncate-lines) (not expanded)
        (not (equal (rounded-ui--size frame) expanded)))))

(defun rounded-ui--refresh (window side frames)
  "Update the margins, fringes and rounded border of WINDOW and its SIDE window.
Use visible FRAMES to check for overlap.  Call with WINDOW's buffer current."
  (let* ((state (gethash window rounded-ui--windows))
         (split (and state (rounded-ui--state-split state)))
         (geometry (rounded-ui--measure window))
         ;; Some popups clear both margins after we install them.
         (reset (and state (not side) (not split)
                     (rounded-ui--geometry-popup geometry) (not (minibufferp))
                     (equal (rounded-ui--state-applied state) '(1 . 1))
                     (equal (window-margins window) '(nil . nil))
                     (not (or header-line-format mode-line-format))
                     (equal (take 2 (window-fringes window)) '(0 0)))))
    (when (and state
               (or reset (not (eq side (and split (rounded-ui--split-side split))))))
      (rounded-ui--detach window state)
      (setq state nil))
    (unless state
      (setq state (make-rounded-ui--state :buffer (current-buffer)
                                          :fringes (window-fringes window)
                                          :margins (window-margins window)))
      (puthash window state rounded-ui--windows))

    (cond
     ((or side split reset)
      (rounded-ui--refresh-split window side state geometry))
     ((rounded-ui--apply-layout window state geometry)
      (let ((candidates (and (minibufferp) (rounded-ui--candidates)))
            checked-key)
        (when (rounded-ui--geometry-popup geometry)
          (unless (minibufferp)
            (rounded-ui--fit-width (window-frame window) state frames))
          (setq checked-key
                (rounded-ui--fit window state (rounded-ui--geometry-edge-height geometry)
                                 candidates)))
        (when-let* ((body-width (window-body-width window t))
                    ((>= body-width rounded-ui--min-body-width)))
          (setf (rounded-ui--geometry-body-width geometry) body-width
                (rounded-ui--geometry-window-width geometry)
                (window-pixel-width window))
          (rounded-ui--redraw window state geometry candidates checked-key)))))))

(defun rounded-ui--viewport (window)
  "Return the display inputs shared by layout and redisplay in WINDOW.
Call with WINDOW's buffer current.  Popup prefixes can change through
text properties alone, while minibuffer candidates are tracked separately."
  (let ((popup (not (window-minibuffer-p window))))
    (vector (if popup (buffer-modified-tick) (buffer-chars-modified-tick))
            (window-start window) (point-min) (point-max)
            (frame-char-height (window-frame window))
            line-prefix wrap-prefix truncate-lines (and popup mode-line-format t)
            (and popup header-line-format t))))

(defun rounded-ui--redraw (window state geometry candidates checked-key)
  "Draw WINDOW with GEOMETRY and CANDIDATES if inputs differ from STATE.
CHECKED-KEY is the result of `rounded-ui--fit' for this layout."
  (when (rounded-ui--geometry-popup geometry)
    (rounded-ui--sync-footer
     window state (and (or (minibufferp)
                           (rounded-ui--fixed-footer-p (window-frame window) state))
                       geometry)))
  (let ((key (make-rounded-ui--redraw-key
              :viewport (rounded-ui--viewport window)
              :geometry geometry :candidates candidates
              :height (window-body-height window t)
              :window-mode-line (window-parameter window 'mode-line-format)
              :footer (and (rounded-ui--state-footer state) t))))
    (when (rounded-ui--redraw-needed-p state key checked-key)
      (rounded-ui--draw window state geometry candidates))
    (setf (rounded-ui--state-key state) key)))

;;;; Synchronization hooks

(defun rounded-ui--before-frame-fit
    (&optional frame _max-height _min-height _max-width min-width only &rest _)
  "Measure minibuffer popups consistently before Posframe positions FRAME.
Use MIN-WIDTH for the initial measurement unless ONLY restricts fitting
to the vertical axis.  Later fits must exclude our margins and footer."
  (when-let* (((frame-parent frame))
              (window (frame-root-window frame))
              ((window-live-p window))
              ((minibufferp (window-buffer window))))
    (when-let* ((state (gethash window rounded-ui--windows))
                ((eq (window-buffer window) (rounded-ui--state-buffer state)))
                (margins (rounded-ui--original-margins window state)))
      (rounded-ui--clear state)
      (with-current-buffer (window-buffer window)
        (when (eq (cdr (rounded-ui--candidates)) 'before-string)
          (rounded-ui--isolate-icomplete state)))
      (setf (rounded-ui--state-key state) nil)
      (set-window-margins window (car margins) (cdr margins))
      (rounded-ui--sync-footer window state nil))
    ;; A new one-column frame reports zero text width for the candidate list.
    (when (and (not (eq only 'vertically)) (integerp min-width)
               (> min-width 1) (= (frame-width frame) 1))
      (set-frame-width frame min-width))))

(defun rounded-ui--sync ()
  "Refresh visible popups and the active minibuffer, then anchor them.
Detach decorations from windows that changed buffers or left the
target list."
  (let* ((frames (and rounded-ui-mode (visible-frame-list)))
         (targets (seq-keep #'rounded-ui--popup-target frames))
         (mini (and rounded-ui-mode (active-minibuffer-window))))
    ;; A popup showing the minibuffer shares its candidate overlays.
    (when (and mini
               (not (cl-loop for (main) in targets
                             thereis (eq (window-buffer mini) (window-buffer main)))))
      (setq targets (nconc targets (list (cons mini nil)))))

    (cl-loop for window being the hash-keys of rounded-ui--windows
             using (hash-values state)
             unless (and (assq window targets)
                         (eq (window-buffer window)
                             (rounded-ui--state-buffer state)))
             do (rounded-ui--detach window state))

    (pcase-dolist (`(,window . ,side) targets)
      (when (rounded-ui--svg-supported-p (window-frame window))
        (with-current-buffer (window-buffer window)
          (rounded-ui--refresh window side frames))))

    (dolist (target targets) (rounded-ui--anchor (car target) targets))))

(defun rounded-ui--popup-current-p (window state)
  "Return non-nil if WINDOW still displays the popup recorded in STATE."
  ;; Split edges are independent of scrolling.  Window state hooks
  ;; already handle layout changes.
  (or (and state (rounded-ui--state-split state))
      (when-let* ((key (and state (rounded-ui--state-key state))))
        (with-current-buffer (window-buffer window)
          (and (eq (current-buffer) (rounded-ui--state-buffer state))
               (equal (rounded-ui--viewport window)
                      (rounded-ui--redraw-key-viewport key))
               (eq (window-parameter window 'mode-line-format)
                   (rounded-ui--redraw-key-window-mode-line key))
               (rounded-ui--overlays-live-p state))))))

(defun rounded-ui--pre-redisplay (window)
  "Sync changed popups before Emacs paints WINDOW."
  (let ((target (eq window (car (rounded-ui--popup-target (window-frame window))))))
    (when (or (and target
                   (not (rounded-ui--popup-current-p
                         window (gethash window rounded-ui--windows))))
              ;; Narrowing a popup can redisplay only the selected window.
              (and (eq window (selected-window))
                   (cl-loop for popup being the hash-keys of rounded-ui--windows
                            using (hash-values state)
                            thereis (and (not (and target (eq popup window)))
                                         (window-live-p popup)
                                         (not (window-minibuffer-p popup))
                                         (rounded-ui--state-key state)
                                         (not (rounded-ui--popup-current-p popup state))))))
      (rounded-ui--sync))))

(defun rounded-ui--exit ()
  "Remove decorations from the active minibuffer before it exits."
  (when-let* ((window (active-minibuffer-window))
              (state (gethash window rounded-ui--windows)))
    (rounded-ui--detach window state)))

(defun rounded-ui--reserve-rows ()
  "Limit vertical Icomplete candidates to leave room for both borders."
  (when-let* (((bound-and-true-p icomplete-vertical-mode))
              ((local-variable-p 'icomplete-prospects-height))
              (state (gethash (active-minibuffer-window) rounded-ui--windows))
              ((rounded-ui--svg-supported-p))
              (limit (max 2 (- (floor (max-mini-window-lines)) 2)))
              ((> icomplete-prospects-height limit)))
    (setf (rounded-ui--state-prospects-height state)
          (cons limit icomplete-prospects-height))
    (setq icomplete-prospects-height limit)))

;;; Global minor modes

;;;###autoload
(define-minor-mode rounded-ui-window-mode
  "Round mode lines and decorate free lines and margins.
See `rounded-ui-mode' for minibuffers, popups and tabs."
  :global t :group 'rounded-ui
  (dolist (fn '(scroll-up scroll-down))
    (if rounded-ui-window-mode
        (advice-add fn :around #'rounded-ui--scroll)
      (advice-remove fn #'rounded-ui--scroll)))
  (if rounded-ui-window-mode
      (progn
        (add-to-list 'window-persistent-parameters '(rounded-ui-margins . t))
        (add-hook 'pre-redisplay-functions #'rounded-ui--org-edges 85)
        (advice-add 'org-modern-indent--draw-block :around #'rounded-ui--org-draw-block)
        (add-hook 'pre-redisplay-functions #'rounded-ui--check-inline-layout 90)
        (add-hook 'window-state-change-hook #'rounded-ui--inline-sync 90)
        (add-hook 'enable-theme-functions #'rounded-ui--theme-changed 90)
        (add-hook 'disable-theme-functions #'rounded-ui--theme-changed 90)
        (advice-add 'set-window-buffer :around #'rounded-ui--keep-margins)
        (advice-add 'split-window :around #'rounded-ui--inherit-margins)
        (add-variable-watcher 'rounded-ui-window-gap #'rounded-ui--gap-changed)
        (rounded-ui--inline-sync))
    (remove-hook 'pre-redisplay-functions #'rounded-ui--org-edges)
    (advice-remove 'org-modern-indent--draw-block #'rounded-ui--org-draw-block)
    (remove-hook 'pre-redisplay-functions #'rounded-ui--check-inline-layout)
    (remove-hook 'window-state-change-hook #'rounded-ui--inline-sync)
    (remove-hook 'enable-theme-functions #'rounded-ui--theme-changed)
    (remove-hook 'disable-theme-functions #'rounded-ui--theme-changed)
    (advice-remove 'set-window-buffer #'rounded-ui--keep-margins)
    (advice-remove 'split-window #'rounded-ui--inherit-margins)
    (remove-variable-watcher 'rounded-ui-window-gap #'rounded-ui--gap-changed)
    (setq window-persistent-parameters
          (assq-delete-all 'rounded-ui-margins window-persistent-parameters))
    (rounded-ui--inline-clear)))

;;;###autoload
(define-minor-mode rounded-ui-mode
  "Round minibuffers, child frames and tabs.
This global mode decorates the active minibuffer and visible popups
on frames with SVG support.  It preserves tab bar visibility.
See `rounded-ui-window-mode' for regular and side window outlines."
  :global t :group 'rounded-ui

  (if rounded-ui-mode
      (progn
        (add-hook 'minibuffer-setup-hook #'rounded-ui--reserve-rows 90)
        (add-hook 'minibuffer-setup-hook #'rounded-ui--sync)
        (add-hook 'post-command-hook #'rounded-ui--sync)
        (add-hook 'window-state-change-hook #'rounded-ui--sync)
        (add-hook 'pre-redisplay-functions #'rounded-ui--pre-redisplay)
        (add-hook 'minibuffer-exit-hook #'rounded-ui--exit)
        (advice-add 'fit-frame-to-buffer-1 :before #'rounded-ui--before-frame-fit))
    (remove-hook 'minibuffer-setup-hook #'rounded-ui--reserve-rows)
    (remove-hook 'minibuffer-setup-hook #'rounded-ui--sync)
    (remove-hook 'post-command-hook #'rounded-ui--sync)
    (remove-hook 'window-state-change-hook #'rounded-ui--sync)
    (remove-hook 'pre-redisplay-functions #'rounded-ui--pre-redisplay)
    (remove-hook 'minibuffer-exit-hook #'rounded-ui--exit)
    (advice-remove 'fit-frame-to-buffer-1 #'rounded-ui--before-frame-fit))
  (rounded-ui--set-tab-advice rounded-ui-mode)
  (when (and rounded-ui-window-mode (eq rounded-ui-window-gap 'auto))
    (rounded-ui--inline-sync))
  (force-mode-line-update t)
  (rounded-ui--sync))

(defun rounded-ui-unload-function ()
  "Disable Rounded UI modes before unloading the library."
  (when rounded-ui-mode
    (rounded-ui-mode -1))
  (when rounded-ui-window-mode
    (rounded-ui-window-mode -1))
  nil)

(provide 'rounded-ui)
;;; rounded-ui.el ends here
