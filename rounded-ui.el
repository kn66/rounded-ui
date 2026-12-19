;;; rounded-ui.el --- SVG borders for minibuffers and child frames -*- lexical-binding: t; -*-

;; Version: 0.6.2
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:
;; Enable `rounded-ui-mode' for minibuffers, child frames and the selected tab.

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

(cl-defstruct rounded-ui--state
  buffer margins applied fringes outside overlays key geometry rows size expanded
  faces matte origin placed edits locals footer)
(defvar rounded-ui--windows (make-hash-table :test #'eq))
(defvar rounded-ui-mode)

(defun rounded-ui--radius (height)
  (min (1- height) (or rounded-ui-radius (round (* 0.35 height)))))

(defun rounded-ui--padding (height radius)
  (max (1+ radius) (or rounded-ui-padding (round (* 0.55 height)))))

(defun rounded-ui--tile (width height x y w h color bg outer inset cap &optional popup)
  (let* ((mask (and cap (> inset 0)))
         (radius (min rounded-ui-radius (- h inset 1)))
         (svg (svg-create w h :viewBox (format "%d %d %d %d" x y w h))))
    (unless mask (svg-rectangle svg x y w h :fill outer))
    (svg-rectangle svg 0.5 (+ inset 0.5) (1- width)
                   (- height (* inset 2) 1)
                   :rx (if popup rounded-ui-radius radius)
                   :ry (if popup (min rounded-ui-radius (- h 0.5)) radius)
                   :fill (if mask "none" bg) :stroke color :stroke-width 1)
    (svg-image svg :ascent (if (and cap (zerop inset)) 100 'center)
               :mask (and mask 'heuristic) :scale 1)))

(defun rounded-ui--margin (area image)
  (propertize " " 'display (list (list 'margin area) image)))

(defun rounded-ui--rule (body h y color inset)
  (let* ((s (svg-create body 1))
         (rise (- (/ (1- h) 2) (if (zerop y) inset (- h 1 inset)))))
    (svg-rectangle s 0 0 body 1 :fill color)
    (propertize " " 'display
                (list (list 'raise (/ (float rise) h))
                      (svg-image s :ascent 'center :scale 1)))))

(define-fringe-bitmap 'rounded-ui-top [#xffff] 1 16 'top)
(define-fringe-bitmap 'rounded-ui-bottom [#xffff] 1 16 'bottom)

(defun rounded-ui--side (area color)
  "Paint a narrow strip in AREA across the full height of each display row."
  ;; Emacs extends a glyph's background to the row edges, even for tall faces.
  (rounded-ui--margin area (propertize " " 'face (list :height 1 :background color))))

(defun rounded-ui--row (body pad h y color bg outer inset &optional cap popup shift)
  (let* ((shift (or shift 0))
         (width (+ body pad pad))
         (height (* 3 h))
         (tile (lambda (x w)
                 (rounded-ui--tile width height x y w h color bg outer inset cap popup))))
    (if (and (not cap) (not popup))
        (let ((left (rounded-ui--side 'left-margin color)))
          (concat (if (> shift 0)
                      (rounded-ui--margin 'left-margin `(space :width (,shift) :height (1)))
                    left)
                  (rounded-ui--margin 'right-margin `(space :width (,(1- pad)) :height (1)))
                  (when (> shift 0) left)
                  (rounded-ui--side 'right-margin color)))
      (concat (rounded-ui--margin 'left-margin (funcall tile (- shift) (+ shift pad)))
              (rounded-ui--margin 'right-margin (funcall tile (+ pad body) pad))
              (when (and popup cap)
                (let ((bitmap (if (zerop y) 'rounded-ui-top 'rounded-ui-bottom)))
                  (concat (propertize " " 'display (list 'left-fringe bitmap 'rounded-ui-border))
                          (propertize " " 'display (list 'right-fringe bitmap 'rounded-ui-border)))))
              (when cap
                (if (> inset 0)
                    (rounded-ui--rule body h y color inset)
                  ;; Overlay strings inherit decorations from the adjacent candidate.
                  (propertize " " 'display (funcall tile pad body)
                              'face '(:underline nil :strike-through nil :overline nil))))))))

(defvar icomplete-overlay)
(defvar icomplete-prospects-height)

(defun rounded-ui--candidates ()
  "Return the completion overlay and its candidate string property."
  (if (and (bound-and-true-p icomplete-vertical-mode)
           (bound-and-true-p icomplete-overlay)
           (eq (overlay-buffer icomplete-overlay) (current-buffer))
           (stringp (overlay-get icomplete-overlay 'after-string)))
      (cons icomplete-overlay 'after-string)
    (cl-loop for ov in (overlays-in (point-max) (point-max))
             for text = (overlay-get ov 'before-string)
             when (and (= (overlay-start ov) (point-max))
                       (stringp text)
                       (or (equal text " ") (string-prefix-p " \n" text))
                       (get-text-property 0 'cursor text))
             return (cons ov 'before-string))))

(defun rounded-ui--edit (state ov prop text)
  (push (list ov prop (overlay-get ov prop) text) (rounded-ui--state-edits state))
  (overlay-put ov prop text))

(defun rounded-ui--restore-list (state)
  (pcase-dolist (`(,ov ,prop ,original ,decorated) (rounded-ui--state-edits state))
    (when (eq (overlay-get ov prop) decorated)
      (overlay-put ov prop original)))
  (setf (rounded-ui--state-edits state) nil))

(defun rounded-ui--decorate-list (w state candidates side bottom)
  (pcase-let* ((`(,ov . ,prop) candidates)
               (text (overlay-get ov prop))
               (lines (string-lines text nil t))
               (line (frame-char-size w))
               (fixed (and resize-mini-windows (eq prop 'after-string)))
               (target (if fixed
                           (* line (min (floor (max-mini-window-lines))
                                        (+ 2 icomplete-prospects-height)))
                         (window-body-height w t)))
               (prefix nil)
               (gap nil))
    (unwind-protect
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
               ((null (cddr lines))
                (when (<= (length tail) 3) (cl-return))
                (setcar (cdr lines)
                        (concat (substring tail 0 (/ (1- (length tail)) 2)) "…\n")))
               ((text-property-not-all 0 (length tail) 'icomplete-selected nil tail)
                (setcdr lines (cddr lines)))
               (t (setq lines (nbutlast lines))))))
      (overlay-put ov prop text))
    (rounded-ui--edit
     state ov prop
     (concat prefix
             (when (and (> gap 0) (or fixed (not (eq resize-mini-windows t))))
               (concat side
                       (propertize " " 'display `(space :height (,gap)))
                       (propertize "\n" 'face '(:height 1))))
             bottom))))

(defun rounded-ui--clear (state)
  (rounded-ui--restore-list state)
  (mapc #'delete-overlay (rounded-ui--state-overlays state))
  (setf (rounded-ui--state-overlays state) nil))

(defun rounded-ui--detach (w state)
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
                 (equal (rounded-ui--size frame) (rounded-ui--state-expanded state)))
        (pcase-let ((`(,width . ,height) (rounded-ui--state-size state)))
          (let ((window-min-height 1))
            (set-frame-size frame width height t))))
      (when (and (frame-parent frame)
                 (equal (frame-position frame) (rounded-ui--state-placed state)))
        (let ((pos (rounded-ui--state-origin state)))
          (set-frame-position frame (car pos) (cdr pos))))))
  (remhash w rounded-ui--windows))

(defun rounded-ui--put (w state pos prop str &optional end)
  (let ((ov (make-overlay pos (or end pos))))
    (overlay-put ov 'window w)
    (overlay-put ov prop str)
    (push ov (rounded-ui--state-overlays state))))

(defun rounded-ui--size (frame)
  (cons (frame-text-width frame) (frame-text-height frame)))

(defun rounded-ui--fit (w state cap h)
  "Reserve only the height of the SVG edges in a fully occupied popup."
  (let* ((frame (window-frame w))
         (parent (frame-parent frame))
         (size (rounded-ui--size frame))
         (pos (frame-position frame))
         (rows (/ (cdr size) h))
         (extra (* 2 cap)))
    (unless (equal pos (rounded-ui--state-placed state))
      (setf (rounded-ui--state-origin state) pos))
    (unless (equal size (rounded-ui--state-expanded state))
      (when (and (rounded-ui--state-key state)
                 (not (equal (window-body-height w t) (nth 4 (rounded-ui--state-key state)))))
        (rounded-ui--clear state)
        (setf (rounded-ui--state-key state) nil))
      (setf (rounded-ui--state-expanded state) nil)
      (when (and rounded-ui-grow-child-frames (> rows 0)
                 (zerop (% (cdr size) h))
                 (save-excursion
                   (goto-char (point-min))
                   (forward-line rows)
                   (and (eobp)
                        (or (= rows (max 1 (count-lines (point-min) (point-max))))
                            (and (not truncate-lines) (not (rounded-ui--state-key state))
                                 (>= (cdr (window-text-pixel-size w)) (cdr size))))))
                 (<= (+ (frame-pixel-height frame) extra) (frame-pixel-height parent)))
        (setf (rounded-ui--state-size state) size)
        (let ((window-min-height 1))
          (set-frame-size frame (car size) (+ (cdr size) extra) t))
        (setf (rounded-ui--state-expanded state) (rounded-ui--size frame))))))

(defun rounded-ui--extra-height (w state)
  (if (rounded-ui--state-expanded state)
      (- (frame-text-height (window-frame w)) (cdr (rounded-ui--state-size state)))
    0))

(defun rounded-ui--anchor (w targets)
  "Keep W clear of the input and compensate for stacked SVG edges only."
  (let* ((frame (window-frame w))
         (parent (frame-parent frame))
         (state (gethash w rounded-ui--windows))
         (origin (and state (rounded-ui--state-origin state))))
    (when (and parent origin rounded-ui-grow-child-frames)
      (let* ((win (frame-selected-window parent))
             (pos (posn-at-point (window-point win) win))
             (line (if pos (+ (cadr (window-inside-pixel-edges win)) (cdr (posn-x-y pos))) 0))
             (y (cdr origin))
             (height (frame-pixel-height frame))
             (extra (rounded-ui--extra-height w state))
             (bottom (+ y height (- extra)))
             (up (or (<= bottom line) (> (+ y height) (frame-pixel-height parent))))
             (top (if up (- y extra) y)))
        (dolist (other targets)
          (when (and (not (eq other w)) (eq parent (frame-parent (window-frame other))))
            (when-let* ((peer (gethash other rounded-ui--windows))
                        (start (rounded-ui--state-origin peer))
                        ((= (car origin) (car start))))
              (let* ((dy (rounded-ui--extra-height other peer))
                     (distance (if up (- (cdr start) bottom)
                                 (- (+ y dy) (cdr start) (frame-pixel-height (window-frame other))))))
                (when (<= -2 distance (1- dy))
                  (cl-incf top (if up (- dy) dy)))))))
        (setq top (max 0 (min top (- (frame-pixel-height parent) height))))
        (unless (= (cdr (frame-position frame)) top)
          (set-frame-position frame (car origin) top))
        (setf (rounded-ui--state-placed state) (cons (car origin) top))))))

(defun rounded-ui--footer (w state cap color bg outer)
  "Pin the bottom edge to W without replacing an existing mode line."
  (let* ((old (window-parameter w 'mode-line-format))
         (saved (rounded-ui--state-footer state)))
    (when (or (and saved (eq old (cdr saved)))
              (and (not saved) (or (eq old 'none) (not (or old mode-line-format)))))
      (let* ((width (window-pixel-width w))
             (image (rounded-ui--tile width (* 3 cap) 0 (* 2 cap) width cap
                                      color bg outer 0 t t))
             (line (list (propertize " " 'display image
                                     'face '(:height 1 :box nil :underline nil :overline nil)))))
        (set-window-parameter w 'mode-line-format line)
        (setf (rounded-ui--state-footer state) (cons (if saved (car saved) old) line))))))

(defun rounded-ui--draw (w state geometry candidates)
  (rounded-ui--clear state)
  (unless (equal geometry (rounded-ui--state-geometry state))
    (pcase-let* ((`(,fixed ,body ,pad ,h ,color ,bg ,outer ,inset ,cap ,popup ,shift . ,_) geometry)
                 (top (rounded-ui--row body pad cap 0 color bg outer inset t popup shift))
                 (side (rounded-ui--row body pad h h color bg outer inset nil popup shift))
                 (bottom (rounded-ui--row body pad cap (* 2 cap) color bg outer inset t popup shift)))
      (when fixed (rounded-ui--footer w state cap color bg outer))
      (setf (rounded-ui--state-geometry state) geometry
            (rounded-ui--state-rows state)
            (list (concat top (propertize "\n" 'line-height (list cap) 'face '(:height 1)) side)
                  side bottom))))
  (pcase-let ((`(,top ,side ,bottom) (rounded-ui--state-rows state)))
    (save-excursion
      (goto-char (window-start w))
      (if (eq (cdr candidates) 'after-string)
          (rounded-ui--edit state (car candidates) 'before-string
                            (concat top (overlay-get (car candidates) 'before-string)))
        (rounded-ui--put w state (point) 'before-string top))
      (when (and (rounded-ui--state-footer state) (not truncate-lines) (not wrap-prefix))
        (rounded-ui--put w state (point) 'wrap-prefix side (point-max)))
      (let* ((start (point))
             (end (progn (forward-line (window-body-height w))
                         (min (1+ (point)) (point-max)))))
        (if (or (window-minibuffer-p w) line-prefix
                (get-char-property start 'line-prefix w)
                (< (next-single-char-property-change start 'line-prefix nil end) end))
            (save-excursion
              (goto-char start)
              (cl-loop repeat (window-body-height w)
                       while (and (zerop (forward-line 1)) (bolp))
                       unless (and (eobp) (not (window-minibuffer-p w)))
                       do (rounded-ui--put w state (point) 'before-string side)))
          ;; The top edge already includes the first row's sides.
          (when (< (1+ start) end)
            (rounded-ui--put w state (1+ start) 'line-prefix side end))))
      (cond
       (candidates (rounded-ui--decorate-list w state candidates side bottom))
       ((and (eobp) (rounded-ui--state-footer state))
        (rounded-ui--put w state (point) 'after-string
                         (concat (unless (and (bolp) (not (bobp))) "\n")
                                 (string-join (make-list (window-body-height w)
                                                         (concat side "\n"))))))
       ((eobp)
        (rounded-ui--put
         w state (point) 'after-string
         (if (and (bolp) (not (bobp)) (not (window-minibuffer-p w)))
             bottom
           (concat (propertize " " 'cursor t) "\n" bottom))))))))

(defun rounded-ui--blend (frame state bg outer)
  (unless (equal (cons bg outer) (rounded-ui--state-matte state))
    (dolist (face '(fringe child-frame-border internal-border))
      (unless (assq face (rounded-ui--state-faces state))
        (push (cons face (face-attribute face :background frame))
              (rounded-ui--state-faces state)))
      (set-face-background face (if (eq face 'fringe) bg outer) frame))
    (setf (rounded-ui--state-matte state) (cons bg outer))))

(defun rounded-ui--svg-color (color frame)
  "Resolve Emacs COLOR on FRAME to a six-digit SVG color."
  (if-let* ((rgb (color-values color frame)))
      (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (ash v -8)) rgb))
    color))

(defun rounded-ui--refresh (w)
  (let* ((frame (window-frame w))
         (cw (frame-char-width frame))
         (h (frame-char-height frame))
         (parent (frame-parent frame))
         (popup (and parent (not (window-minibuffer-p w))))
         (rounded-ui-radius (if popup (min rounded-ui-child-radius (1- cw))
                              (rounded-ui--radius h)))
         (cap (if popup (min 4 cw (1+ (/ h 4))) h))
         (inset (if popup 0
                  (min (1- h) (or rounded-ui-inset (- h 1 (round (* 0.35 h)))))))
         (pad (rounded-ui--padding h rounded-ui-radius))
         (cols (if popup 1 (ceiling pad cw)))
         (shift (if popup 0 (- (* cols cw) pad)))
         (m (cons cols cols))
         (state (with-memoization (gethash w rounded-ui--windows)
                  (make-rounded-ui--state :buffer (current-buffer)
                                          :fringes (window-fringes w)
                                          :margins (window-margins w) :applied m)))
         (bg (rounded-ui--svg-color (face-background 'default frame t) frame))
         (outer (if parent
                    (rounded-ui--svg-color (face-background 'default parent t) parent)
                  bg))
         (color (rounded-ui--svg-color (face-foreground 'rounded-ui-border frame t) frame)))
    (when popup
      (let ((original (rounded-ui--state-margins state)))
        (setq m (cons (max 1 (or (car original) 0)) (max 1 (or (cdr original) 0)))))
      (rounded-ui--fit w state cap h))
    (when parent (rounded-ui--blend frame state (if popup bg outer) outer))
    (if popup
        (pcase-let ((`(,l ,r ,outside ,persistent) (window-fringes w)))
          (when outside (set-window-fringes w l r nil persistent)))
      (let ((edge (max 1 (- (or rounded-ui-inset rounded-ui-radius) shift))))
        (unless (equal (window-fringes w) (list edge edge t nil))
          (set-window-fringes w edge edge t))))
    (setf (rounded-ui--state-outside state) (window-fringes w))
    (unless (equal m (window-margins w))
      (set-window-margins w (car m) (cdr m))
      (setf (rounded-ui--state-applied state) m))
    (let* ((body (window-body-width w t))
           (geometry (list body (if popup (* cols cw) pad) h color bg outer inset cap popup shift
                           rounded-ui-radius (window-pixel-width w)))
           (candidates (and (window-minibuffer-p w) (rounded-ui--candidates)))
           (key (list (buffer-chars-modified-tick) geometry candidates
                      (window-start w) (window-body-height w t) (point-min) (point-max)
                      line-prefix wrap-prefix)))
      (when (and (> body 16) (equal m (window-margins w))
                 (or (not (equal key (rounded-ui--state-key state)))
                     (cl-some (pcase-lambda (`(,ov ,prop ,_ ,value))
                                (not (eq (overlay-get ov prop) value)))
                              (rounded-ui--state-edits state))))
        (let ((fixed (and popup (or (not truncate-lines)
                                    (not (equal (rounded-ui--size frame)
                                                (rounded-ui--state-expanded state)))))))
          (rounded-ui--draw w state (cons fixed geometry) candidates))
        (setf (rounded-ui--state-key state) key)))))

(defun rounded-ui--popup-window (frame)
  (when (and (frame-parent frame) (eq t (frame-visible-p frame)))
    (let ((w (frame-root-window frame)))
      (and (window-live-p w) (not (window-minibuffer-p w)) w))))

(defun rounded-ui--sync (&rest _)
  (let ((targets (when rounded-ui-mode
                   (nconc (nreverse (seq-keep #'rounded-ui--popup-window (frame-list)))
                          (when-let* ((mini (active-minibuffer-window))) (list mini))))))
    (maphash (lambda (w s)
               (unless (and (memq w targets)
                            (eq (window-buffer w) (rounded-ui--state-buffer s)))
                 (rounded-ui--detach w s)))
             rounded-ui--windows)
    (dolist (w targets)
      (when (and (display-graphic-p (window-frame w)) (image-type-available-p 'svg))
        (with-current-buffer (window-buffer w)
          (rounded-ui--refresh w))))
    (dolist (w targets) (rounded-ui--anchor w targets))))

(defun rounded-ui--pre-redisplay (w)
  "Sync a popup rewritten after the last command, before Emacs paints W."
  (when (eq w (rounded-ui--popup-window (window-frame w)))
    (let ((state (gethash w rounded-ui--windows)))
      (unless (and state (eq (current-buffer) (rounded-ui--state-buffer state))
                   (equal (window-start w) (nth 3 (rounded-ui--state-key state)))
                   (eql (buffer-chars-modified-tick) (car (rounded-ui--state-key state))))
        (rounded-ui--sync)))))

(defun rounded-ui--exit ()
  (let* ((w (active-minibuffer-window)) (state (gethash w rounded-ui--windows)))
    (when state (rounded-ui--detach w state))))

(defun rounded-ui--reserve-rows ()
  (when (and (display-graphic-p) (image-type-available-p 'svg)
             (bound-and-true-p icomplete-vertical-mode)
             (local-variable-p 'icomplete-prospects-height))
    (let ((saved (buffer-local-set-state
                  icomplete-prospects-height
                  (min icomplete-prospects-height
                       (max 2 (- (floor (max-mini-window-lines)) 2))))))
      (when-let* ((state (gethash (active-minibuffer-window) rounded-ui--windows)))
        (push saved (rounded-ui--state-locals state))))))

(defun rounded-ui--tab-fill ()
  "Return the selected tab background as an SVG color."
  (let* ((bar (color-name-to-rgb (face-background 'tab-bar nil 'default)))
         (tab (color-name-to-rgb (face-background 'tab-bar-tab nil 'default))))
    (when (equal tab bar)
      (setq tab (color-name-to-rgb (face-background 'default)))
      (when (equal tab bar)
        (setq tab (color-blend
                   (color-name-to-rgb (face-foreground 'tab-bar-tab nil 'default))
                   bar 0.18))))
    (apply #'color-rgb-to-hex (append tab '(2)))))

(defun rounded-ui--tab-cap (height radius fill right)
  (let ((svg (svg-create radius height)))
    (svg-rectangle svg (if right (- radius) 0) 0 (* 2 radius) height
                   :rx radius :ry radius :fill fill)
    (propertize " " 'face 'tab-bar
                'display (svg-image svg :ascent 'center :scale 1))))

(defun rounded-ui--tab-radius ()
  (round (* 0.35 (frame-char-height))))

(defun rounded-ui--size-tabs (resize items)
  "Reserve both rounded ends when RESIZE distributes space among ITEMS."
  (if (and (display-graphic-p) (image-type-available-p 'svg)
           (assq 'current-tab items))
      (let* ((width (* 2 (rounded-ui--tab-radius)))
             (space (propertize " " 'display `(space :width (,width)))))
        (cdr (funcall resize (cons (list 'rounded-ui 'menu-item space) items))))
    (funcall resize items)))

(defun rounded-ui--format-tab (keymap)
  "Round the selected tab in KEYMAP after Emacs has sized the tabs."
  (if-let* (((display-graphic-p)) ((image-type-available-p 'svg))
            (item (assq 'current-tab keymap))
            ((eq (cadr item) 'menu-item))
            ((stringp (nth 2 item))))
      (let* ((height (frame-char-height))
             (radius (rounded-ui--tab-radius))
             (fill (rounded-ui--tab-fill))
             (rounded (copy-sequence item))
             (label (copy-sequence (nth 2 item))))
        (add-face-text-property 0 (length label)
                                `(:box nil :background ,fill) nil label)
        (setf (nth 2 rounded)
              (concat (rounded-ui--tab-cap height radius fill nil)
                      label (rounded-ui--tab-cap height radius fill t)))
        (cl-substitute rounded item keymap :test #'eq))
    keymap))

;;;###autoload
(define-minor-mode rounded-ui-mode
  "Round minibuffers, child frames and the selected tab."
  :global t :group 'rounded-ui
  (cl-loop for (hook fn depth) in
           '((minibuffer-setup-hook rounded-ui--reserve-rows 90)
             (minibuffer-setup-hook rounded-ui--sync)
             (window-state-change-functions rounded-ui--sync)
             (post-command-hook rounded-ui--sync)
             (pre-redisplay-functions rounded-ui--pre-redisplay)
             (minibuffer-exit-hook rounded-ui--exit))
           do (if rounded-ui-mode
                  (add-hook hook fn depth)
                (remove-hook hook fn)))
  (if rounded-ui-mode
      (progn
        (advice-add 'tab-bar-auto-width :around #'rounded-ui--size-tabs)
        (advice-add 'tab-bar-make-keymap-1 :filter-return #'rounded-ui--format-tab))
    (advice-remove 'tab-bar-auto-width #'rounded-ui--size-tabs)
    (advice-remove 'tab-bar-make-keymap-1 #'rounded-ui--format-tab))
  (force-mode-line-update t)
  (rounded-ui--sync))

(provide 'rounded-ui)
;;; rounded-ui.el ends here
