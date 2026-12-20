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

(defvar rounded-ui-mode)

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
