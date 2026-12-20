;;; rounded-ui.el --- SVG borders for minibuffers, child frames and windows -*- lexical-binding: t; -*-

;; Version: 0.6.2
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:
;; Enable `rounded-ui-mode' for minibuffers, child frames and the selected tab.
;; Enable `rounded-ui-window-mode' separately for ordinary window outlines.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'rounded-ui-render)
(require 'rounded-ui-tab)
(require 'rounded-ui-window)

(defcustom rounded-ui-grow-child-frames t
  "Allow just enough extra height for the edges of a tightly fitted popup."
  :type 'boolean :group 'rounded-ui)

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

(defvar rounded-ui-mode)

;;; Completion overlays

;;;; Candidate detection and edits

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
    (cl-loop for overlay in (overlays-in (point-max) (point-max))
             for text = (overlay-get overlay 'before-string)
             when (and (= (overlay-start overlay) (point-max))
                       (stringp text)
                       (string-match-p (rx bos " " eol) text)
                       (get-text-property 0 'cursor text))
             return (cons overlay 'before-string))))

(defun rounded-ui--edit (state overlay property text)
  "Set PROPERTY on OVERLAY to TEXT and record the change in STATE."
  (push (list overlay property (overlay-get overlay property) text)
        (rounded-ui--state-edits state))
  (overlay-put overlay property text))

;;;; Candidate layout

(defun rounded-ui--trim-candidates (lines)
  "Return a shorter version of LINES, or nil if no further cut is possible.
Keep the first line and the selected candidate.  When only one candidate
remains, shorten its display text.  LINES may be modified in place."
  (let ((tail (car (last lines))))
    (cond
     ((length= lines 2)
      (when (> (length tail) 3)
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

(defun rounded-ui--decorate-list (window state candidates side bottom)
  "Fit the list in WINDOW and record its overlay edit in STATE.
CANDIDATES is the pair returned by `rounded-ui--candidates'.  Add SIDE to
each candidate row and BOTTOM below the list.  If vertical Icomplete
overflows its allotted height, trim candidates around the selection."
  (pcase-let* ((`(,overlay . ,property) candidates)
               (lines (string-lines (overlay-get overlay property) nil t))
               (line-height (frame-char-size window))
               (fixed (and resize-mini-windows (eq property 'after-string)))
               (target-height
                (if fixed
                    (* line-height (min (floor (max-mini-window-lines))
                                        (+ 2 icomplete-prospects-height)))
                  (window-body-height window t)))
               (prefix nil)
               (gap nil))
    (cl-letf (((overlay-get overlay property)))
      (cl-loop
       do (setq prefix (rounded-ui--candidate-rows lines side))
          (overlay-put overlay property (concat prefix bottom))
          (setq gap (- target-height (cdr (window-text-pixel-size window))
                       line-height))
       while (and fixed (< gap 0) (cdr lines))
       do (setq lines (rounded-ui--trim-candidates lines))
       while lines))

    (rounded-ui--edit
     state overlay property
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
  (pcase-dolist (`(,overlay ,property ,original ,decorated)
                 (rounded-ui--state-edits state))
    (when (eq (overlay-get overlay property) decorated)
      (overlay-put overlay property original)))
  (setf (rounded-ui--state-edits state) nil)
  (mapc #'delete-overlay (rounded-ui--state-overlays state))
  (setf (rounded-ui--state-overlays state) nil))

(defun rounded-ui--restore-frame (frame state)
  "Restore colors, height and position still owned by STATE on FRAME."
  (let ((matte (rounded-ui--state-matte state)))
    (pcase-dolist (`(,face . ,original) (rounded-ui--state-faces state))
      (let ((applied (if (eq face 'fringe) (car matte) (cdr matte))))
        (when (equal (face-background face frame) applied)
          (set-face-background face original frame)))))

  (when (frame-parent frame)
    (when (equal (rounded-ui--size frame) (rounded-ui--state-expanded state))
      (let ((window-min-height 1))
        (set-frame-height frame (rounded-ui--state-original-height state)
                          nil t)))
    (when (equal (frame-position frame) (rounded-ui--state-placed state))
      (let ((origin (rounded-ui--state-origin state)))
        (set-frame-position frame (car origin) (cdr origin))))))

(defun rounded-ui--detach (window state)
  "Remove the decoration for WINDOW and discard its saved STATE.
Restore buffer settings and undo window and frame changes that still
match the values applied by Rounded UI."
  (rounded-ui--clear state)

  (let ((buffer (rounded-ui--state-buffer state)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (mapc #'buffer-local-restore-state (rounded-ui--state-locals state))))

    (when (and (window-live-p window)
               (eq (window-buffer window) buffer)
               (equal (window-margins window)
                      (rounded-ui--state-applied state)))
      (let ((margins (rounded-ui--state-margins state)))
        (set-window-margins window (car margins) (cdr margins)))))

  (when (window-live-p window)
    (when-let* ((footer (rounded-ui--state-footer state))
                ((eq (window-parameter window 'mode-line-format) (cdr footer))))
      (set-window-parameter window 'mode-line-format (car footer)))
    (when (equal (window-fringes window) (rounded-ui--state-outside state))
      (apply #'set-window-fringes window (rounded-ui--state-fringes state)))
    (rounded-ui--restore-frame (window-frame window) state))

  (remhash window rounded-ui--windows))

(defun rounded-ui--put (window state start property text &optional end)
  "Display TEXT via PROPERTY on an overlay specific to WINDOW.
The overlay runs from START to END, which defaults to START.  Record it in
STATE for removal on the next redraw."
  (let ((overlay (make-overlay start (or end start))))
    (overlay-put overlay 'window window)
    (overlay-put overlay property text)
    (push overlay (rounded-ui--state-overlays state))))

;;; Popup sizing and positioning

;;;; Height

(defun rounded-ui--size (frame)
  "Return the text area size of FRAME as (WIDTH . HEIGHT) in pixels."
  (cons (frame-text-width frame) (frame-text-height frame)))

(defun rounded-ui--popup-full-p (window state rows height)
  "Return non-nil when the current buffer fills popup WINDOW.
Count an empty buffer as one row.  Before the first draw recorded
in STATE, also check wrapped text against HEIGHT in pixels."
  (save-excursion
    (goto-char (point-min))
    (let ((remaining (forward-line rows)))
      (and (eobp)
           (or (zerop remaining)
               (and (bobp) (= rows 1))
               (and (not truncate-lines)
                    (not (rounded-ui--state-key state))
                    (>= (cdr (window-text-pixel-size window)) height)))))))

(defun rounded-ui--fit (window state edge-height line-height)
  "Grow the popup containing WINDOW if its text fills the available height.
Reserve EDGE-HEIGHT pixels per edge when the parent has room.
LINE-HEIGHT is in pixels.  Save the original height and new size in STATE."
  (let* ((frame (window-frame window))
         (parent (frame-parent frame))
         (size (rounded-ui--size frame))
         (pos (frame-position frame))
         (height (cdr size))
         (key (rounded-ui--state-key state))
         (rows (/ height line-height))
         (extra (* 2 edge-height)))
    (unless (equal pos (rounded-ui--state-placed state))
      (setf (rounded-ui--state-origin state) pos))

    (unless (equal size (rounded-ui--state-expanded state))
      (when (and key
                 (/= (window-body-height window t)
                     (rounded-ui--redraw-key-height key)))
        (rounded-ui--clear state)
        (setf (rounded-ui--state-key state) nil))

      (setf (rounded-ui--state-expanded state) nil)
      (when (and rounded-ui-grow-child-frames (> rows 0)
                 (zerop (% height line-height))
                 (rounded-ui--popup-full-p window state rows height)
                 (<= (+ (frame-pixel-height frame) extra)
                     (frame-pixel-height parent)))
        (setf (rounded-ui--state-original-height state) height)
        (let ((window-min-height 1))
          (set-frame-height frame (+ height extra) nil t))
        (setf (rounded-ui--state-expanded state) (rounded-ui--size frame))))))

(defun rounded-ui--extra-height (window state)
  "Return the height in pixels added to WINDOW's frame according to STATE."
  (if (rounded-ui--state-expanded state)
      (- (frame-text-height (window-frame window))
         (rounded-ui--state-original-height state))
    0))

;;;; Position

(defun rounded-ui--anchor (window targets)
  "Position the popup for WINDOW after adding border height.
Account for other popups in TARGETS stacked at the same horizontal
position in the same parent frame.  Keep the popup within the parent."
  (let* ((frame (window-frame window))
         (parent (frame-parent frame))
         (state (gethash window rounded-ui--windows))
         (origin (and state (rounded-ui--state-origin state))))
    (when (and parent origin rounded-ui-grow-child-frames)
      (let* ((input-window (frame-selected-window parent))
             (pos (posn-at-point (window-point input-window) input-window))
             ;; Before redisplay, only the window's text origin may be known.
             (line (+ (cadr (window-inside-pixel-edges input-window))
                      (if pos (cdr (posn-x-y pos)) 0)))
             (y (cdr origin))
             (height (frame-pixel-height frame))
             (extra (rounded-ui--extra-height window state))
             (bottom (+ y height (- extra)))
             (up (or (<= bottom line)
                     (> (+ y height) (frame-pixel-height parent))))
             (top (if up (- y extra) y)))

        (dolist (other targets)
          (when (and (not (eq other window))
                     (eq parent (frame-parent (window-frame other))))
            (when-let* ((peer (gethash other rounded-ui--windows))
                        (start (rounded-ui--state-origin peer))
                        ((= (car origin) (car start))))
              (let* ((peer-extra (rounded-ui--extra-height other peer))
                     (distance (if up (- (cdr start) bottom)
                                 (- (+ y peer-extra) (cdr start)
                                    (frame-pixel-height
                                     (window-frame other))))))
                (when (<= -2 distance (1- peer-extra))
                  (cl-incf top (if up (- peer-extra) peer-extra)))))))

        (setq top (max 0 (min top (- (frame-pixel-height parent) height))))
        (unless (= (cdr (frame-position frame)) top)
          (set-frame-position frame (car origin) top))
        (setf (rounded-ui--state-placed state) (cons (car origin) top))))))

;;;; Popup footer

(defun rounded-ui--footer (window state geometry)
  "Pin the bottom of GEOMETRY to WINDOW if its mode line is unused.
Save the original and replacement mode line parameters in STATE."
  (let ((current (window-parameter window 'mode-line-format))
        (saved (rounded-ui--state-footer state)))
    (when (if saved
              (eq current (cdr saved))
            (or (eq current 'none) (not (or current mode-line-format))))
      (let* ((width (rounded-ui--geometry-window-width geometry))
             (image (rounded-ui--tile geometry 'footer 0 width))
             (face '(:height 1 :box nil :underline nil :overline nil))
             (line (list (propertize " " 'display image 'face face))))
        (set-window-parameter window 'mode-line-format line)
        (setf (rounded-ui--state-footer state)
              (cons (if saved (car saved) current) line))))))

;;; Border rendering and redisplay

;;;; Cached rows and overlays

(defun rounded-ui--border-rows (window state geometry fixed)
  "Return the top, side and bottom strings for WINDOW as a list.
Reuse the rows in STATE while GEOMETRY and FIXED are unchanged.
When FIXED is non-nil, try to pin the bottom edge to the mode line."
  (let ((key (cons fixed geometry)))
    (unless (equal key (rounded-ui--state-row-key state))
      (let* ((top (rounded-ui--row geometry 'top))
             (side (rounded-ui--row geometry 'side))
             (bottom (rounded-ui--row geometry 'bottom))
             (height (rounded-ui--row-height geometry 'top))
             (break (propertize "\n" 'line-height (list height)
                                'face '(:height 1))))
        (when fixed
          (rounded-ui--footer window state geometry))
        (setf (rounded-ui--state-row-key state) key
              (rounded-ui--state-rows state)
              (list (concat top break side) side bottom))))
    (rounded-ui--state-rows state)))

(defun rounded-ui--draw-sides (window state side start end)
  "Add SIDE to lines after the first in WINDOW between START and END.
Record the overlays in STATE.  Preserve existing line prefixes by
using individual overlays in the minibuffer and on prefixed text."
  (if (or (window-minibuffer-p window) line-prefix
          (get-char-property start 'line-prefix window)
          (< (next-single-char-property-change start 'line-prefix nil end) end))
      (save-excursion
        (goto-char start)
        (cl-loop repeat (window-body-height window)
                 while (and (zerop (forward-line 1)) (bolp))
                 unless (and (eobp) (not (window-minibuffer-p window)))
                 do (rounded-ui--put window state (point) 'before-string side)))
    (when (< (1+ start) end)
      (rounded-ui--put window state (1+ start) 'line-prefix side end))))

(defun rounded-ui--bottom-string (window side bottom footer)
  "Return the text after the last line of WINDOW.
With a fixed FOOTER, extend SIDE down to it.  Otherwise append BOTTOM."
  (let ((after-newline (and (bolp) (not (bobp)))))
    (cond
     (footer
      (concat (unless after-newline "\n")
              (string-join (make-list (window-body-height window)
                                      (concat side "\n")))))
     ((and after-newline (not (window-minibuffer-p window))) bottom)
     (t (concat (propertize " " 'cursor t) "\n" bottom)))))

(defun rounded-ui--draw (window state geometry fixed candidates)
  "Replace the border overlays in WINDOW using STATE and GEOMETRY.
FIXED requests a mode line footer for a popup.  CANDIDATES is the
overlay and property returned by `rounded-ui--candidates', or nil."
  (rounded-ui--clear state)
  (pcase-let* ((`(,top ,side ,bottom)
                (rounded-ui--border-rows window state geometry fixed))
               (footer (rounded-ui--state-footer state)))
    (save-excursion
      (goto-char (window-start window))
      (if (eq (cdr candidates) 'after-string)
          (let ((overlay (car candidates)))
            (rounded-ui--edit state overlay 'before-string
                              (concat top
                                      (overlay-get overlay 'before-string))))
        (rounded-ui--put window state (point) 'before-string top))

      (when (and footer (not truncate-lines) (not wrap-prefix))
        (rounded-ui--put window state (point) 'wrap-prefix side (point-max)))

      (let ((start (point)))
        (forward-line (window-body-height window))
        (rounded-ui--draw-sides window state side start
                                (min (1+ (point)) (point-max))))

      (cond
       (candidates
        (rounded-ui--decorate-list window state candidates side bottom))
       ((eobp)
        (rounded-ui--put window state (point) 'after-string
                         (rounded-ui--bottom-string window side bottom footer)))))))

;;;; Window layout

(defconst rounded-ui--max-popup-edge-height 4
  "Maximum height in pixels of each horizontal popup edge.")

(defconst rounded-ui--min-body-width 17
  "Minimum text width in pixels required to draw the border.")

(defun rounded-ui--blend (frame state fringe-color border-color)
  "Apply FRINGE-COLOR and BORDER-COLOR to FRAME.
Save the original face backgrounds in STATE for restoration on detach."
  (let ((matte (cons fringe-color border-color)))
    (unless (equal matte (rounded-ui--state-matte state))
      (dolist (face '(fringe child-frame-border internal-border))
        (with-memoization (alist-get face (rounded-ui--state-faces state))
          (face-attribute face :background frame))
        (set-face-background face (if (eq face 'fringe)
                                      fringe-color border-color)
                             frame))
      (setf (rounded-ui--state-matte state) matte))))

(defun rounded-ui--measure (window)
  "Compute border dimensions and colors for WINDOW before layout.
The final body and window widths depend on the margins and popup size."
  (let* ((frame (window-frame window))
         (parent (frame-parent frame))
         (popup (and parent (not (window-minibuffer-p window))))
         (char-width (frame-char-width frame))
         (line-height (frame-char-height frame))
         (radius (if popup (min rounded-ui-child-radius (1- char-width))
                   (rounded-ui--radius line-height)))
         (padding (if popup char-width
                    (rounded-ui--padding line-height radius)))
         (background (rounded-ui--svg-color
                      (face-background 'default frame t) frame)))
    (make-rounded-ui--geometry
     :popup popup :radius radius :padding padding
     :line-height line-height :shift (mod (- padding) char-width)
     :edge-height (if popup
                      (min rounded-ui--max-popup-edge-height char-width
                           (1+ (/ line-height 4)))
                    line-height)
     :inset (if popup 0
              (min (1- line-height)
                   (or rounded-ui-inset
                       (- line-height 1 (round (* 0.35 line-height))))))
     :color (rounded-ui--svg-color
             (face-foreground 'rounded-ui-border frame t) frame)
     :background background
     :outer-background (if parent
                           (rounded-ui--svg-color
                            (face-background 'default parent t) parent)
                         background))))

(defun rounded-ui--apply-layout (window state geometry margins)
  "Apply GEOMETRY to WINDOW and record the resulting layout in STATE.
MARGINS gives the requested column counts.  Keep existing popup margins
of at least one column.  Return non-nil if the requested margins fit."
  (pcase-let (((cl-struct rounded-ui--geometry
                          popup edge-height line-height radius shift
                          background outer-background)
               geometry)
              (frame (window-frame window)))
    (when popup
      (let ((original (rounded-ui--state-margins state)))
        (setq margins (cons (max 1 (or (car original) 0))
                            (max 1 (or (cdr original) 0)))))
      (rounded-ui--fit window state edge-height line-height))

    (when (frame-parent frame)
      (rounded-ui--blend frame state
                         (if popup background outer-background)
                         outer-background))
    (if popup
        (pcase-let ((`(,left ,right ,outside ,persistent)
                     (window-fringes window)))
          (when outside
            (set-window-fringes window left right nil persistent)))
      (let ((edge (max 1 (- (or rounded-ui-inset radius) shift))))
        (set-window-fringes window edge edge t)))
    (setf (rounded-ui--state-outside state) (window-fringes window))
    (when (set-window-margins window (car margins) (cdr margins))
      (setf (rounded-ui--state-applied state) margins))
    (equal margins (window-margins window))))

;;;; Redraw decisions

(defun rounded-ui--redraw-needed-p (state key)
  "Return non-nil if KEY changed or a package replaced an edit in STATE."
  (or (not (equal key (rounded-ui--state-key state)))
      (cl-some (pcase-lambda (`(,overlay ,property ,_ ,value))
                 (not (eq (overlay-get overlay property) value)))
               (rounded-ui--state-edits state))))

(defun rounded-ui--fixed-footer-p (frame state)
  "Return non-nil if popup FRAME should pin its bottom edge.
A non-wrapping popup expanded by STATE can use an inline edge instead."
  (or (not truncate-lines)
      (not (equal (rounded-ui--size frame)
                  (rounded-ui--state-expanded state)))))

(defun rounded-ui--refresh (window)
  "Update the margins, fringes and rounded border of WINDOW.
Call with the buffer of WINDOW current."
  (let* ((frame (window-frame window))
         (geometry (rounded-ui--measure window))
         (columns (ceiling (rounded-ui--geometry-padding geometry)
                           (frame-char-width frame)))
         (margins (cons columns columns))
         (state (with-memoization (gethash window rounded-ui--windows)
                  (make-rounded-ui--state :buffer (current-buffer)
                                          :fringes (window-fringes window)
                                          :margins (window-margins window)
                                          :applied margins))))
    (when-let* (((rounded-ui--apply-layout window state geometry margins))
                (body-width (window-body-width window t))
                ((>= body-width rounded-ui--min-body-width)))
      (setf (rounded-ui--geometry-body-width geometry) body-width
            (rounded-ui--geometry-window-width geometry)
            (window-pixel-width window))
      (unless (rounded-ui--geometry-popup geometry)
        (setf (rounded-ui--geometry-trim geometry)
              (min (rounded-ui--geometry-inset geometry)
                   (rounded-ui--extra-divider-height frame))))
      (rounded-ui--redraw window state geometry))))

(defun rounded-ui--redraw (window state geometry)
  "Draw WINDOW with GEOMETRY if its display inputs differ from STATE."
  (let* ((candidates (and (window-minibuffer-p window)
                          (rounded-ui--candidates)))
         (key (make-rounded-ui--redraw-key
               :tick (buffer-chars-modified-tick)
               :geometry geometry :candidates candidates
               :start (window-start window)
               :height (window-body-height window t)
               :min (point-min) :max (point-max)
               :line-prefix line-prefix :wrap-prefix wrap-prefix)))
    (when (rounded-ui--redraw-needed-p state key)
      (let ((fixed (and (rounded-ui--geometry-popup geometry)
                        (rounded-ui--fixed-footer-p (window-frame window)
                                                    state))))
        (rounded-ui--draw window state geometry fixed candidates))
      (setf (rounded-ui--state-key state) key))))

;;;; Synchronization hooks

(defun rounded-ui--sync (&rest _)
  "Refresh visible popups and the active minibuffer, then anchor them.
Detach decorations from windows that changed buffers or left the
target list.  Ignore hook arguments."
  (let ((targets (when rounded-ui-mode
                   (nconc (seq-keep #'rounded-ui--popup-window
                                    (visible-frame-list))
                          (ensure-list (active-minibuffer-window))))))
    (maphash (lambda (window state)
               (unless (and (memq window targets)
                            (eq (window-buffer window)
                                (rounded-ui--state-buffer state)))
                 (rounded-ui--detach window state)))
             rounded-ui--windows)

    (dolist (window targets)
      (when (rounded-ui--svg-supported-p (window-frame window))
        (with-current-buffer (window-buffer window)
          (rounded-ui--refresh window))))

    (dolist (window targets) (rounded-ui--anchor window targets))))

(defun rounded-ui--pre-redisplay (window)
  "Sync a popup rewritten after the last command, before Emacs paints WINDOW."
  (when (eq window (rounded-ui--popup-window (window-frame window)))
    (let* ((state (gethash window rounded-ui--windows))
           (key (and state (rounded-ui--state-key state))))
      (unless (and key
                   (eq (current-buffer) (rounded-ui--state-buffer state))
                   (equal (window-start window)
                          (rounded-ui--redraw-key-start key))
                   (eql (buffer-chars-modified-tick)
                        (rounded-ui--redraw-key-tick key)))
        (rounded-ui--sync)))))

(defun rounded-ui--exit ()
  "Remove decorations from the active minibuffer before it exits."
  (let* ((window (active-minibuffer-window))
         (state (gethash window rounded-ui--windows)))
    (when state (rounded-ui--detach window state))))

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

  (rounded-ui--set-tab-advice rounded-ui-mode)
  (force-mode-line-update t)
  (rounded-ui--sync))

(provide 'rounded-ui)
;;; rounded-ui.el ends here
