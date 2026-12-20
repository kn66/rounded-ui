;;; rounded-ui-window.el --- Ordinary window outlines -*- lexical-binding: t; -*-

;;; Commentary:

;; Draw window outlines with reusable child frames.  Clip the outline
;; around visible popups and reuse frames across window and tab changes.
;; The entry point in rounded-ui.el manages the global mode and hooks.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'range)
(require 'seq)
(require 'svg)
(require 'rounded-ui-render)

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

(defun rounded-ui--window-border-color (window)
  "Return the SVG outline color for WINDOW.
Use the active face for the selected window of each frame.  If the
inactive face has no foreground, blend the default face colors."
  (let* ((frame (window-frame window))
         (color (if (eq window (frame-selected-window frame))
                    (face-foreground
                     'rounded-ui-window-border-active frame 'default)
                  (face-foreground
                   'rounded-ui-window-border-inactive frame t))))
    (if color
        (rounded-ui--svg-color color frame)
      (rounded-ui--rgb-hex
       (color-blend (color-name-to-rgb (face-foreground 'default frame) frame)
                    (color-name-to-rgb (face-background 'default frame) frame)
                    0.25)))))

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

;;; Strip frames

;;;; Creation and cleanup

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
    (set-window-scroll-bars window nil nil nil nil t)
    (set-window-dedicated-p window t)
    frame))

;;;; Pool management

(defvar rounded-ui--strip-pools nil
  "Alist of parent frames and their hidden, unassigned strips.")

(defvar rounded-ui--prewarm-timer nil
  "Timer for the next spare strip, or nil when none is scheduled.")

(defvar rounded-ui-window-mode)

(defun rounded-ui--usable-strip-p (frame)
  "Return non-nil if strip FRAME and its registered buffer are live."
  (and (frame-live-p frame)
       (buffer-live-p (gethash frame rounded-ui--strip-buffers))))

(defun rounded-ui--discard-stale-strip (frame)
  "Return non-nil for an unusable FRAME after releasing its resources."
  (unless (rounded-ui--usable-strip-p frame)
    (rounded-ui--delete-strip frame)
    t))

(cl-defun rounded-ui--release-strip
    (frame &optional (limit rounded-ui-window-prewarm-count))
  "Hide FRAME for reuse if its parent's pool holds fewer than LIMIT strips.
Delete the strip if it cannot be reused or window mode is off."
  (let ((parent (and (rounded-ui--usable-strip-p frame) (frame-parent frame))))
    (if (and rounded-ui-window-mode parent
             (length< (alist-get parent rounded-ui--strip-pools) limit))
        ;; Avoid a separate GTK round trip for every hidden edge.
        (let ((pgtk-wait-for-event-timeout nil))
          (when (frame-visible-p frame) (make-frame-invisible frame))
          (push frame (alist-get parent rounded-ui--strip-pools)))
      (rounded-ui--delete-strip frame))))

(defun rounded-ui--take-strip (parent key)
  "Remove and return a reusable strip from the pool of PARENT.
Prefer a strip whose cached image matches KEY.  Return nil if no
usable strip remains."
  (when-let* ((pool (assq parent rounded-ui--strip-pools))
              (frames (cdr pool)))
    (or (cl-loop for frame in frames
                 when (and (rounded-ui--usable-strip-p frame)
                           (equal key (frame-parameter frame 'rounded-ui-image)))
                 do (setcdr pool (delq frame frames))
                 and return frame)
        (let ((usable (seq-drop-while #'rounded-ui--discard-stale-strip frames)))
          (setcdr pool (cdr usable))
          (car usable)))))

;;;; Rendering and placement

(defun rounded-ui--update-strip-image (frame parent background key)
  "Refresh FRAME when BACKGROUND or the image KEY changes.
Resolve the SVG mask color on PARENT."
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
      (set-frame-parameter frame 'rounded-ui-image key))))

(defun rounded-ui--place-strip (frame parent origin-x origin-y background key)
  "Show a strip on PARENT and return its frame, reusing FRAME if usable.
ORIGIN-X and ORIGIN-Y locate the outline in parent pixels.  KEY holds
the arguments to `rounded-ui--border-strip', starting with the strip's
view relative to that outline.  BACKGROUND supplies the mask color."
  (pcase-let* ((`(,dx ,dy ,width ,height) (car key))
               (x (+ origin-x dx))
               (y (+ origin-y dy))
               (position (cons x y))
               (pixel-width (+ width rounded-ui--strip-tail))
               (window-min-width 1)
               (window-min-height 1)
               (frame-resize-pixelwise t))
    (when (rounded-ui--discard-stale-strip frame)
      (setq frame (or (rounded-ui--take-strip parent key)
                      (rounded-ui--make-strip parent x y
                                              width height background))))

    ;; Global bar toggles can also resize child frames created earlier.
    (dolist (bar '(tab-bar-lines tool-bar-lines menu-bar-lines))
      (when (> (or (frame-parameter frame bar) 0) 0)
        (set-frame-parameter frame bar 0)))

    (rounded-ui--update-strip-image frame parent background key)

    (unless (and (= (frame-pixel-width frame) pixel-width)
                 (= (frame-pixel-height frame) height))
      (set-frame-size frame pixel-width height t))
    (unless (equal position (frame-parameter frame 'rounded-ui-position))
      (set-frame-position frame x y)
      (set-frame-parameter frame 'rounded-ui-position position))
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
  (let ((svg (apply #'rounded-ui--svg-view view))
        (stroke-radius (max 0 (- radius 0.5))))
    (svg-rectangle svg 0.5 0.5 (1- width) (1- height)
                   :rx stroke-radius :ry stroke-radius
                   :fill "none" :stroke color :stroke-width 1)
    svg))

(defvar rounded-ui--window-strips-table (make-hash-table :test #'eq)
  "Reusable strip frames keyed by the window they surround.")

(defun rounded-ui--window-strips (window count)
  "Return the vector of strip frames for WINDOW with COUNT active slots.
New slots start empty.  Return surplus frames to the shared pool or
hide them for reuse by WINDOW when pooling is disabled."
  (let* ((frames (gethash window rounded-ui--window-strips-table))
         (size (length frames)))
    (cond
     ((< size count)
      (puthash window (vconcat frames (make-vector (- count size) nil))
               rounded-ui--window-strips-table))
     ((= size count) frames)
     ((> rounded-ui-window-prewarm-count 0)
      (mapc #'rounded-ui--release-strip (seq-drop frames count))
      (puthash window (seq-take frames count) rounded-ui--window-strips-table))
     (t
      ;; Without a shared pool, keep popup fragments local to this window.
      (let ((pgtk-wait-for-event-timeout rounded-ui--strip-timeout))
        (cl-loop for i from count below size
                 for frame = (aref frames i)
                 when (and (frame-live-p frame) (frame-visible-p frame))
                 do (make-frame-invisible frame)))
      frames))))

;;;; Popup clipping

(defconst rounded-ui--max-outline-strips 6
  "Maximum number of visible strips per window outline.")

(defconst rounded-ui--min-strip-height 4
  "Minimum height in pixels of a vertical strip after clipping.")

(defun rounded-ui--edge-fragments (view horizontal popups)
  "Return the visible parts of VIEW as (SPAN . RECTANGLE) pairs.
SPAN is the length along the edge, used to rank fragments.
VIEW and each RECTANGLE are (X Y WIDTH HEIGHT) in pixels.
Each popup is (LEFT TOP RIGHT BOTTOM) relative to the same origin.
Allow for the child frame extending past the SVG's right edge.
Order pieces left to right if HORIZONTAL, otherwise top to bottom."
  (pcase-let* ((`(,x ,y ,width ,height) view)
               (start (if horizontal x y))
               (end (+ start (if horizontal width height)))
               (minimum (if horizontal 1 rounded-ui--min-strip-height))
               ;; Pixel bounds are half-open.  Emacs ranges include both ends.
               (edge (cons start (1- end)))
               (cuts
                (cl-loop for (left top right bottom) in popups
                         for cut-left = (- left rounded-ui--strip-tail)
                         when (and (< x right) (< cut-left (+ x width))
                                   (< y bottom) (< top (+ y height)))
                         collect (if horizontal (cons cut-left (1- right))
                                   (cons top (1- bottom))))))
    (cl-loop for piece in (range-difference edge
                                            (sort cuts :key #'car :in-place t))
             for offset = (if (consp piece) (car piece) piece)
             for span = (if (consp piece) (range-length piece) 1)
             when (>= span minimum)
             collect (cons span (if horizontal (list offset y span height)
                                  (list x offset width span))))))

(defun rounded-ui--clip-edges (edges cuts)
  "Clip EDGES around popup bounds CUTS and limit the strip count.
EDGES lists the top, bottom, left and right views in that order.
Keep the first piece of each edge ahead of extra fragments so the
other edges can reuse their frames and cached images."
  (let ((ordered
         (cl-loop for edge in edges
                  for i from 0
                  for pieces = (rounded-ui--edge-fragments edge (< i 2) cuts)
                  when pieces collect (car pieces) into primary
                  and nconc (cdr pieces) into extra
                  finally return (nconc primary extra))))
    (when (length> ordered rounded-ui--max-outline-strips)
      (setq ordered (ntake rounded-ui--max-outline-strips
                           (sort ordered :key #'car :lessp #'> :in-place t))))
    (mapcar #'cdr ordered)))

(defun rounded-ui--outline-radius (width height side padding-y)
  "Limit the corner radius of a WIDTH by HEIGHT outline in pixels.
SIDE and PADDING-Y bound the corners outside the window contents."
  ;; Solve (r-x)^2 + (r-y)^2 = r^2 for the largest inner radius that
  ;; clears the corner of the unpainted area.
  (let ((x (1- side))
        (y (1- padding-y)))
    (min rounded-ui-window-radius (/ width 2) (/ height 2)
         (+ 1 x y (cl-isqrt (* 2 x y))))))

(defun rounded-ui--outline-window (window gap popups)
  "Draw the outline of WINDOW using GAP as the background color.
POPUPS lists (LEFT TOP RIGHT BOTTOM) bounds in parent frame pixels."
  (pcase-let* ((parent (window-frame window))
               (`(,left ,top ,right ,bottom) (window-pixel-edges window))
               (`(,padding-x . ,padding-y) (rounded-ui--border-insets))
               (width (- (+ right (* 2 padding-x))
                         left (window-right-divider-width window)))
               (body-height (- bottom top (window-bottom-divider-width window)))
               (height (+ body-height (* 2 padding-y)))
               (side (- padding-x rounded-ui--strip-tail))
               (radius (rounded-ui--outline-radius width height side padding-y))
               (color (rounded-ui--window-border-color window))
               (origin-x (- left padding-x))
               (origin-y (- top padding-y))
               (cuts (cl-loop for (x1 y1 x2 y2) in popups
                              collect (list (- x1 origin-x) (- y1 origin-y)
                                            (- x2 origin-x) (- y2 origin-y))))
               (edges `((0 0 ,width ,padding-y)
                        (0 ,(- height padding-y) ,width ,padding-y)
                        (0 ,padding-y ,side ,body-height)
                        (,(- width side) ,padding-y ,side ,body-height)))
               (views (if cuts (rounded-ui--clip-edges edges cuts) edges))
               (frames (rounded-ui--window-strips window (length views))))
    (cl-loop for view in views
             for frame across-ref frames
             for key = (list view width height radius color)
             do (setf frame (rounded-ui--place-strip
                             frame parent origin-x origin-y gap key)))))

;;; Frame layout

(defvar rounded-ui--window-timer nil
  "Timer for the pending outline update, or nil.")

(defvar rounded-ui--window-frames nil
  "Alist of (FRAME PARAMS FACES) for window outlines.
Each parameter and face attribute stores (ORIGINAL . APPLIED).")

(defvar rounded-ui--popup-bounds nil
  "Popup bounds returned by `rounded-ui--visible-popups' at the last update.")

(defvar rounded-ui--existing-popups nil
  "Alist of PGTK children predating the outlines and their last visibility.")

(defun rounded-ui--visible-popups ()
  "Return bounds of visible child frames other than outline strips.
Each entry is (PARENT LEFT TOP RIGHT BOTTOM) in PARENT's pixel coordinates."
  ;; PGTK can paint a newer sibling over a reused completion frame.
  (cl-loop for frame in (visible-frame-list)
           for parent = (frame-parent frame)
           when (and parent (not (frame-parameter frame 'rounded-ui-strip)))
           ;; On PGTK, `frame-edges' can still report (0, 0) just after
           ;; a hidden popup moves and becomes visible again.
           collect (pcase-let ((`(,x . ,y) (frame-position frame)))
                     (list parent x y (+ x (frame-pixel-width frame))
                           (+ y (frame-pixel-height frame))))))

(defun rounded-ui--extra-divider-height (frame)
  "Return the extra divider height in pixels for stacked windows on FRAME."
  (if-let* ((params (car (alist-get frame rounded-ui--window-frames))))
      (let ((single (+ (cdr (rounded-ui--border-insets))
                       (max rounded-ui-window-gap rounded-ui--strip-tail)))
            (original (or (car (alist-get 'bottom-divider-width params)) 0)))
        (max 0 (- (frame-parameter frame 'bottom-divider-width)
                  (max original single))))
    0))

(defun rounded-ui--saved-window-style (frame)
  "Return mutable parameter and face records for FRAME."
  (with-memoization (alist-get frame rounded-ui--window-frames)
    (copy-tree '(((internal-border-width nil)
                  (right-divider-width nil)
                  (bottom-divider-width nil))
                 ((internal-border :background nil)
                  (window-divider :foreground nil)
                  (window-divider-first-pixel :foreground nil)
                  (window-divider-last-pixel :foreground nil))))))

(defun rounded-ui--restore-window-styles ()
  "Restore only frame settings that still match the values we applied."
  (pcase-dolist (`(,frame ,params ,faces) rounded-ui--window-frames)
    (let ((frame-inhibit-implied-resize t))
      (modify-frame-parameters
       frame (cl-loop for (key original . applied) in params
                      when (equal applied (frame-parameter frame key))
                      collect (cons key original))))
    (pcase-dolist (`(,face ,attr ,original . ,applied) faces)
      (when (equal applied (face-attribute face attr frame))
        (set-face-attribute face frame attr original))))
  (setq rounded-ui--window-frames nil))

(defun rounded-ui--window-style (frame gap)
  "Reserve space for outlines on FRAME and use GAP as the gap color."
  ;; Change only this frame.  In particular, leave window-divider-mode alone.
  (pcase-let* ((`(,params ,faces) (rounded-ui--saved-window-style frame))
               (`(,padding-x . ,padding-y) (rounded-ui--border-insets))
               (spacing (max rounded-ui-window-gap rounded-ui--strip-tail))
               (windows (window-list frame 'no-minibuf)))
    (cl-flet ((reserve (key padding)
                (let ((saved (alist-get key params))
                      (current (frame-parameter frame key)))
                  (unless (equal current (cdr saved))
                    (setcar saved current))
                  (let ((size (max (or (car saved) 0) (+ spacing padding))))
                    (unless (equal size current)
                      (set-frame-parameter frame key size))
                    (setcdr saved size)))))
      (reserve 'internal-border-width (max padding-x padding-y))
      (reserve 'right-divider-width (* 2 padding-x))
      (reserve 'bottom-divider-width
               (if (seq-every-p #'window-at-side-p windows)
                   padding-y
                 (* 2 padding-y))))

    (pcase-dolist (`(,face ,attr . ,saved) faces)
      (let ((current (face-attribute face attr frame)))
        (unless (equal current (cdr saved))
          (setcar saved current))
        (unless (equal gap current)
          (set-face-attribute face frame attr gap))
        (setcdr saved gap)))))

(defun rounded-ui--gap-color (frame)
  "Return the SVG color between window outlines on FRAME."
  (rounded-ui--svg-color
   (face-background 'rounded-ui-window-background frame 'default) frame))

;;; Spare strip frames

(defun rounded-ui--prewarm-parent ()
  "Return a visible parent ready for more spare strips, or nil."
  (and rounded-ui-window-mode
       (cl-loop for (parent) in rounded-ui--window-frames
                when (and (frame-live-p parent) (eq t (frame-visible-p parent))
                          (not (assq parent rounded-ui--popup-bounds))
                          (length< (alist-get parent rounded-ui--strip-pools)
                                   rounded-ui-window-prewarm-count))
                return parent)))

(defun rounded-ui--schedule-prewarm (&optional continuing)
  "Keep one timer while a parent needs spare strips, otherwise cancel it.
Wait for idle time unless CONTINUING an existing prewarm cycle."
  (if (rounded-ui--prewarm-parent)
      (with-memoization rounded-ui--prewarm-timer
        ;; Frame events can reset the idle clock.  Recheck it at each interval.
        (if continuing
            (run-at-time (max 0.01 rounded-ui-window-prewarm-interval)
                         nil #'rounded-ui--prewarm-one)
          (run-with-idle-timer (max 0 rounded-ui-window-prewarm-delay)
                               nil #'rounded-ui--prewarm-one)))
    (when rounded-ui--prewarm-timer
      (cancel-timer (cl-shiftf rounded-ui--prewarm-timer nil)))))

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
                (gap (rounded-ui--gap-color parent)))
            (rounded-ui--release-strip
             (rounded-ui--make-strip parent 0 0 32 12 gap))))
        (rounded-ui--schedule-prewarm t)))))

(defun rounded-ui--sync-pools ()
  "Remove unusable strips and update the prewarm timer."
  (setq rounded-ui--strip-pools
        (cl-loop for (parent . strips) in rounded-ui--strip-pools
                 if (and rounded-ui-window-mode (frame-live-p parent))
                 collect (cons parent
                               (cl-delete-if #'rounded-ui--discard-stale-strip
                                             strips))
                 else do (mapc #'rounded-ui--delete-strip strips)))

  (rounded-ui--schedule-prewarm))

(defun rounded-ui--tab-reserve (frame count)
  "Return the number of spare strips to keep for other tabs on FRAME.
COUNT is the number of visible windows on the current tab."
  (if (or (zerop rounded-ui-window-prewarm-count)
          (zerop rounded-ui-window-tab-cache-limit))
      0
    (let ((largest
           (cl-loop for tab in (frame-parameter frame 'tabs)
                    for state = (alist-get 'ws (cdr tab))
                    when state maximize (length (window-state-buffers state)))))
      (if (and largest (> largest count))
          (min rounded-ui-window-tab-cache-limit (* 4 (- largest count)))
        0))))

(defun rounded-ui--recycle-strips (frame retired count)
  "Return RETIRED strip vectors to the pool for FRAME with COUNT windows.
Keep extra strips for larger tabs without increasing idle prewarming."
  (when (or retired (length> (alist-get frame rounded-ui--strip-pools)
                             rounded-ui-window-prewarm-count))
    (let ((limit (+ rounded-ui-window-prewarm-count
                    (rounded-ui--tab-reserve frame count))))
      (dolist (strips retired)
        (seq-doseq (strip strips)
          (rounded-ui--release-strip strip limit)))
      (let ((pool (assq frame rounded-ui--strip-pools)))
        (cl-loop repeat (- (length (cdr pool)) limit)
                 do (rounded-ui--delete-strip (pop (cdr pool))))))))

;;; Outline updates

(defun rounded-ui--sync-frame-windows (frame retired)
  "Update outlines on FRAME, reusing RETIRED vectors of strip frames.
Assign vectors to new windows before releasing any surplus strips."
  (let ((gap (rounded-ui--gap-color frame))
        (popups (cl-loop for (parent . bounds) in rounded-ui--popup-bounds
                         when (eq parent frame) collect bounds)))
    (rounded-ui--window-style frame gap)
    (let ((windows (window-list frame 'no-minibuf)))
      (dolist (window windows)
        (when retired
          (with-memoization (gethash window rounded-ui--window-strips-table)
            (pop retired)))
        (rounded-ui--outline-window window gap popups))
      (rounded-ui--recycle-strips frame retired (length windows)))))

(defun rounded-ui--retire-outlines (parents)
  "Remove inactive outlines and return reusable strips grouped by PARENTS."
  (let (retired)
    (cl-loop for window being the hash-keys of rounded-ui--window-strips-table
             using (hash-values strips)
             unless (and (window-live-p window)
                         (memq (window-frame window) parents))
             do (remhash window rounded-ui--window-strips-table)
             (let* ((strip (seq-find #'frame-live-p strips))
                    (parent (and strip (frame-parent strip))))
               (if (memq parent parents)
                   (push strips (alist-get parent retired))
                 (mapc #'rounded-ui--delete-strip strips))))
    retired))

(defun rounded-ui--remember-popups ()
  "Record PGTK child frames before creating the first outline strips."
  (unless rounded-ui--window-frames
    (setq rounded-ui--existing-popups
          (cl-loop for frame in (frame-list)
                   when (and (eq (window-system frame) 'pgtk)
                             (frame-parent frame))
                   collect (list frame)))))

(defun rounded-ui--redraw-popups ()
  "Redraw previously hidden PGTK popups when they reopen."
  ;; PGTK can leave stale border and scroll bar colors on popups
  ;; created before the strips.
  (setq rounded-ui--existing-popups
        (and rounded-ui-window-mode
             (cl-delete-if-not #'frame-live-p rounded-ui--existing-popups
                               :key #'car)))
  (dolist (entry rounded-ui--existing-popups)
    (let* ((frame (car entry))
           (window (rounded-ui--popup-window frame)))
      (when (and window (not (cdr entry)) (gethash window rounded-ui--windows))
        (redraw-frame frame))
      (setcdr entry window))))

(defun rounded-ui--outline-parent-p (frame)
  "Return non-nil if FRAME can host ordinary window outlines."
  (and (not (frame-parent frame))
       (not (eq (frame-parameter frame 'minibuffer) 'only))
       (rounded-ui--svg-supported-p frame)))

(defun rounded-ui--window-sync ()
  "Synchronize window outlines with the current frames and popup bounds.
Reuse strips from closed windows on the same parent frame.
When the mode is disabled, discard all active and pooled strips."
  (when rounded-ui--window-timer
    (cancel-timer (cl-shiftf rounded-ui--window-timer nil)))

  (setq rounded-ui--popup-bounds
        (and rounded-ui-window-mode (rounded-ui--visible-popups)))
  (let* ((frame-inhibit-implied-resize t)
         (parents (when rounded-ui-window-mode
                    (filtered-frame-list #'rounded-ui--outline-parent-p)))
         (retired (rounded-ui--retire-outlines parents)))
    (dolist (frame parents)
      (rounded-ui--sync-frame-windows frame
                                      (nreverse (alist-get frame retired)))))

  (setq rounded-ui--window-frames
        (cl-delete-if-not #'frame-live-p rounded-ui--window-frames :key #'car))
  (rounded-ui--sync-pools)
  (rounded-ui--redraw-popups))

;;;; Scheduling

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

(defun rounded-ui--watch-popups (window)
  "Check for changes to popup bounds before redisplaying WINDOW.
Schedule an outline update if the bounds have changed."
  (when (and (not rounded-ui--window-timer)
             (or (eq window (selected-window))
                 (rounded-ui--popup-window (window-frame window)))
             (not (equal rounded-ui--popup-bounds
                         (rounded-ui--visible-popups))))
    (rounded-ui--window-schedule)))

(defun rounded-ui--tab-selected (&rest _)
  "Update outlines before the newly selected tab is redisplayed."
  ;; The restored configuration is ready, but its first redisplay has
  ;; not happened yet.  Do not leave the previous tab's strips on screen.
  (let ((inhibit-redisplay t))
    (rounded-ui--window-sync)))

(provide 'rounded-ui-window)
;;; rounded-ui-window.el ends here
