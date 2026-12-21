;;; rounded-ui-window.el --- Ordinary window outlines -*- lexical-binding: t; -*-

;;; Commentary:

;; Draw SVG edges in vacant window lines and vertical rules in fringes.
;; Round mode lines while preserving custom formats and prefixes.
;; The entry point in rounded-ui.el manages the global mode and hooks.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'face-remap)
(require 'svg)
(require 'rounded-ui-render)

;;; Window outlines

(defcustom rounded-ui-window-gap 6
  "Space around the frame interior and between windows, in pixels.
Set to nil to preserve the existing internal border and dividers.
The bottom divider also separates the last window from the minibuffer."
  :type '(choice (const :tag "Keep existing spacing" nil) natnum)
  :group 'rounded-ui)

(defcustom rounded-ui-window-radius 12
  "Outer corner radius in pixels for ordinary windows."
  :type 'natnum :group 'rounded-ui)

(defcustom rounded-ui-mode-line-radius 8
  "Corner radius for mode lines in pixels, or nil to leave them alone."
  :type '(choice (const :tag "Disabled" nil) natnum)
  :group 'rounded-ui)

(defface rounded-ui-window-border-active '((t :inherit minibuffer-prompt))
  "Foreground color of the selected window's border."
  :group 'rounded-ui)

(defface rounded-ui-window-border-inactive '((t ()))
  "Foreground color of unselected window borders.
If unspecified, mix 25% of the default foreground into the background."
  :group 'rounded-ui)

(unless (facep 'rounded-ui--inactive-outline)
  (make-face 'rounded-ui--inactive-outline))

(defun rounded-ui--sync-side-color (frame)
  "Resolve the inactive SVG and fringe color for FRAME."
  (let* ((fg (face-foreground 'rounded-ui-window-border-inactive frame t))
         (color (if fg
                    (rounded-ui--svg-color fg frame)
                  (rounded-ui--rgb-hex
                   (color-blend
                    (color-name-to-rgb (face-foreground 'default frame) frame)
                    (color-name-to-rgb (face-background 'default frame) frame)
                    0.25)))))
    (unless (equal color (face-foreground 'rounded-ui--inactive-outline frame))
      (set-face-foreground 'rounded-ui--inactive-outline color frame))))

(defun rounded-ui--window-border-color (window)
  "Return the SVG outline color for WINDOW."
  (let ((frame (window-frame window)))
    (if (eq window (frame-selected-window frame))
        (rounded-ui--svg-color
         (face-foreground 'rounded-ui-window-border-active frame 'default) frame)
      (face-foreground 'rounded-ui--inactive-outline frame))))

(defvar rounded-ui--inline-lines (make-hash-table :test 'eq :weakness 'key)
  "Window to installed (PARAMETER KEY FORMAT) records.")

(defface rounded-ui-window-side '((t :inherit rounded-ui--inactive-outline))
  "Thin vertical rules in fringes."
  :group 'rounded-ui)

(defvar rounded-ui--inline-prefixes (make-hash-table :test 'eq)
  "Buffer to (LAYOUT PREFIX LINE-STATE WRAP-STATE REMAP-COOKIE) records.")

(defvar rounded-ui--inline-cache (make-hash-table :test 'equal)
  "Recent SVG edges, shared across splits and tab changes.")

(defvar-local rounded-ui--truncate-width nil
  "Visible columns before truncation, or nil for wrapped lines.")

(defvar-local rounded-ui--prefix-windows nil
  "Visible windows sharing this buffer's fringe rules.")

(defun rounded-ui--check-truncation (_window)
  "Reserve the fringes for truncation in any view of this buffer."
  ;; Prefixes are shared.  Measure before display, since measuring line
  ;; numbers from a display condition would evaluate the prefix again.
  (when (gethash (current-buffer) rounded-ui--inline-prefixes)
    (setq rounded-ui--prefix-windows (get-buffer-window-list nil 'no-minibuf 'visible))
    (let (width)
      (dolist (window rounded-ui--prefix-windows)
        (when (or truncate-lines (truncated-partial-width-window-p window))
          (let ((columns (window-max-chars-per-line window)))
            (setq width (if width (min width columns) columns)))))
      (setq rounded-ui--truncate-width width))))

(defun rounded-ui--left-rule-p ()
  "Yield the left fringe when Emacs scrolls horizontally during redisplay."
  (cl-loop for window in rounded-ui--prefix-windows
           never (and (window-live-p window)
                      (eq (window-buffer window) (current-buffer))
                      (> (window-hscroll window) 0))))

(defun rounded-ui--right-rule-p (pos)
  "Yield the right fringe to Emacs on truncated lines starting at POS."
  (or (not rounded-ui--truncate-width)
      (and (> rounded-ui--truncate-width 0)
           (save-excursion
             (goto-char pos)
             (<= (move-to-column (1+ rounded-ui--truncate-width))
                 rounded-ui--truncate-width)))))

(defun rounded-ui--inline-bitmap (area width)
  "Return a repeating one-pixel stroke at the outer edge of AREA."
  (when (and width (<= 1 width 16))
    (let ((name (intern (format "rounded-ui-%s-%d" area width))))
      (unless (fringe-bitmap-p name)
        (define-fringe-bitmap name
          (vector (if (eq area 'left-fringe) (ash 1 (1- width)) 1))
          1 width '(top t)))
      (let ((condition (if (eq area 'right-fringe)
                           '(rounded-ui--right-rule-p buffer-position)
                         '(rounded-ui--left-rule-p))))
        (propertize " " 'display
                    `((when ,condition ,area ,name rounded-ui-window-side) ""))))))

(defvar-local rounded-ui--org-view nil
  "Last visible Org range and modification tick decorated in this buffer.")

(defun rounded-ui--org-prefix (value marks)
  "Return a replacement for Org prefix VALUE, or nil to leave it alone.
Save the original string on the fringe marks for removal when MARKS is nil."
  (when (stringp value)
    (cond
     ((null marks) (get-text-property 0 'rounded-ui-original value))
     ;; Org uses empty strings before the first heading and at level one.
     ((or (string-empty-p value) (eq (get-text-property 0 'face value) 'org-indent))
      (concat (propertize marks 'rounded-ui-original value) value)))))

(defun rounded-ui--org-prefixes (start end marks)
  "Compose visible Org prefixes with MARKS, or restore them from START to END."
  (with-silent-modifications
    (dolist (prop '(line-prefix wrap-prefix))
      (let ((pos start))
        (while (< pos end)
          (if (and marks (invisible-p pos))
              (setq pos (next-single-char-property-change pos 'invisible nil end))
            (let ((next (next-single-property-change pos prop nil end))
                  (prefix (rounded-ui--org-prefix (get-text-property pos prop) marks)))
              (when prefix (put-text-property pos next prop prefix))
              (setq pos next))))))))

(defun rounded-ui--org-edges (window)
  "Decorate newly visible or reindented Org lines in WINDOW."
  (when-let* ((enabled (bound-and-true-p org-indent-mode))
              (entry (gethash (current-buffer) rounded-ui--inline-prefixes))
              (marks (nth 1 entry))
              ((eq marks line-prefix))
              ((eq marks wrap-prefix)))
    (let ((start (max (point-min) (window-start window)))
          (end (min (point-max) (or (window-end window t) (window-start window)))))
      (unless (equal rounded-ui--org-view (list start end (buffer-modified-tick)))
        (rounded-ui--org-prefixes start end marks)
        (setq rounded-ui--org-view (list start end (buffer-modified-tick)))))))

(defun rounded-ui--remove-prefix (buffer entry)
  "Restore BUFFER's prefixes only while they still match ENTRY."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (kill-local-variable 'rounded-ui--truncate-width)
      (kill-local-variable 'rounded-ui--prefix-windows)
      (face-remap-remove-relative (nth 4 entry))
      (when rounded-ui--org-view
        (save-restriction
          (widen)
          (rounded-ui--org-prefixes (point-min) (point-max) nil))
        (kill-local-variable 'rounded-ui--org-view))
      (when (eq line-prefix (nth 1 entry))
        (buffer-local-restore-state (nth 2 entry)))
      (when (and (nth 3 entry) (eq wrap-prefix (nth 1 entry)))
        (buffer-local-restore-state (nth 3 entry)))))
  (remhash buffer rounded-ui--inline-prefixes))

(defun rounded-ui--sync-prefixes (layouts)
  "Apply LAYOUTS mapping each visible buffer to (LEFT . RIGHT) or `skip'."
  (maphash (lambda (buffer entry)
             (unless (and (equal (car entry) (alist-get buffer layouts))
                          (eq (nth 1 entry) (buffer-local-value 'line-prefix buffer)))
               (rounded-ui--remove-prefix buffer entry)))
           rounded-ui--inline-prefixes)
  (pcase-dolist (`(,buffer . ,layout) layouts)
    (when (and (consp layout) (not (gethash buffer rounded-ui--inline-prefixes)))
      (with-current-buffer buffer
        (unless line-prefix
          (let ((prefix (concat (rounded-ui--inline-bitmap 'left-fringe (car layout))
                                (rounded-ui--inline-bitmap 'right-fringe (cdr layout)))))
            (unless (string-empty-p prefix)
              (puthash buffer (list layout prefix
                                    (buffer-local-set-state line-prefix prefix)
                                    (unless wrap-prefix
                                      (buffer-local-set-state wrap-prefix prefix))
                                    (face-remap-add-relative
                                     'rounded-ui--inactive-outline
                                     '(:filtered (:window rounded-ui-active t)
                                                 rounded-ui-window-border-active)))
                       rounded-ui--inline-prefixes))))))))

(defun rounded-ui--inline-edge (width left right radius bg color bottom)
  "Build two small SVG corners and a one-pixel rule for a free line."
  (let* ((h (max 4 radius))
         (w (+ h (max left right) 1))
         (ascent (if bottom 100 0))
         (face (list :height 1 :background bg :box nil :overline nil :underline nil)))
    (cl-flet ((corner (end)
                (let* ((x (if end (* 2 w) 0)) (y (if bottom h 0))
                       (svg (rounded-ui--svg-view x y w h)))
                  (svg-rectangle svg x y w h :fill bg)
                  (svg-rectangle svg 0.5 0.5 (1- (* 3 w)) (1- (* 2 h))
                                 :rx radius :ry radius :stroke color :fill "none")
                  (propertize " " 'display (svg-image svg :ascent ascent :scale 1)
                              'face face))))
      (list (corner nil)
            (let* ((span (- width w w)) (svg (svg-create span 1)))
              (svg-rectangle svg 0 0 span 1 :fill color)
              (propertize " " 'display (svg-image svg :ascent ascent :scale 1)
                          'face face))
            (corner t)))))

(defconst rounded-ui--standard-mode-line
  (cadar (get 'mode-line-format 'standard-value))
  "The factory mode line, independent of the user's default format.")

(defvar rounded-ui--mode-line-formats (make-hash-table :test 'eq :weakness 'key)
  "Buffer mode line format at the last layout of each decorated window.")

(defun rounded-ui--check-mode-line (window)
  "Request layout after WINDOW displays a different mode line."
  (unless (eq mode-line-format
              (gethash window rounded-ui--mode-line-formats mode-line-format))
    (set-frame-window-state-change (window-frame window) t)))

(defun rounded-ui--capsule-key (window width bg border format)
  "Choose dimensions, colors and rendering for WINDOW's mode line FORMAT.
WIDTH is in pixels.  BG and BORDER are the surrounding window colors."
  (let* ((frame (window-frame window))
         (char-width (frame-char-width frame))
         (standard (or (equal format rounded-ui--standard-mode-line)
                       (equal format (list rounded-ui--standard-mode-line))))
         (face (if (or (eq window (frame-selected-window frame))
                       (not mode-line-in-non-selected-windows))
                   'mode-line-active 'mode-line-inactive))
         ;; Start a new format at its face height.  Reusing a taller cap would
         ;; prevent the line from shrinking when a package removes its icons.
         (previous (gethash window rounded-ui--mode-line-formats format))
         (box (face-attribute face :box frame 'default))
         (line (if (consp box) (or (plist-get box :line-width) 1) (if box 1 0)))
         (font-height (window-font-height window face))
         (height (if (or standard (not (eq format previous)))
                     (+ font-height (* 2 (max 0 (if (consp line) (cdr line) line))))
                   (max font-height (window-mode-line-height window))))
         (radius (min rounded-ui-mode-line-radius (/ height 2))))
    (when (and (> radius 0) (>= width (+ (* 2 radius) char-width)))
      (let ((fill (rounded-ui--svg-color (face-background face frame 'default) frame))
            (stroke (and standard (eq face 'mode-line-inactive) border)))
        (list width char-width height radius bg fill stroke
              (cond ((not standard) 'custom)
                    ((or stroke
                         (face-attribute face :underline frame 'default)
                         (face-attribute face :overline frame 'default))
                     'restyle)
                    (t 'standard)))))))

(defun rounded-ui--capsule-text (face)
  "Apply FACE over the standard mode line's individual field faces."
  (let ((text (format-mode-line mode-line-format t)))
    (add-face-text-property 0 (length text) face nil text)
    ;; Emacs interprets percent escapes again in an :eval result.
    (replace-regexp-in-string "%" "\\&\\&" text t)))

(defun rounded-ui--capsule (width char-width height radius bg fill stroke style)
  "Fit live mode line text between two caps in WIDTH pixels.
CHAR-WIDTH bounds the text.  HEIGHT, RADIUS, BG and FILL describe the caps.
STROKE is the optional outline color.
STYLE is `custom', `standard' or `restyle' for standard fields with rules."
  (let* ((key (list 'caps height radius bg fill stroke))
         (face (list :background bg :box nil :overline nil :underline nil))
         (body (list :background fill :overline nil :underline nil
                     :box (when stroke (list :line-width '(0 . -1) :color stroke))))
         (caps (with-memoization (gethash key rounded-ui--inline-cache)
                 (cons (rounded-ui--cap height radius fill face nil stroke)
                       (rounded-ui--cap height radius fill face t stroke))))
         (columns (/ (- width (* 2 radius)) char-width))
         (gap (propertize " " 'face body
                          'display `(space :align-to (+ left-fringe (,(- width radius)))))))
    (list (car caps)
          (pcase style
            ('custom `(,(- columns) ("" mode-line-format)))
            ('restyle `(,(- columns) (:eval (rounded-ui--capsule-text ',body))))
            ('standard `(:propertize (,(- columns) ("" mode-line-format)) face ,body)))
          gap (cdr caps))))

(defun rounded-ui--inline-format (param key)
  "Build a format for PARAM using cached images for geometry and colors KEY."
  (let* ((args (append key (list (eq param 'mode-line-format))))
         (edge (with-memoization (gethash args rounded-ui--inline-cache)
                 (apply #'rounded-ui--inline-edge args))))
    ;; A minor mode can install its buffer format between layout hooks.
    ;; Let it take effect on the very next redisplay.
    (list (list param param edge))))

(defun rounded-ui--inline-window (window bg)
  "Decorate free lines and the mode line in WINDOW on BG."
  (let* ((old (gethash window rounded-ui--inline-lines))
         (width (- (window-pixel-width window) (window-right-divider-width window)))
         (fringes (window-fringes window))
         (radius (min 20 rounded-ui-window-radius))
         (border (rounded-ui--window-border-color window))
         (eligible (and (>= (window-total-height window) 4)
                        (not (window-parameter window 'window-side))))
         (edge-key (and eligible
                        (> width (* 2 (+ 1 (max 4 radius)
                                         (max (car fringes) (cadr fringes)))))
                        (list width (car fringes) (cadr fringes) radius bg border)))
         entries)
    (dolist (param '(header-line-format mode-line-format))
      (let* ((value (buffer-local-value param (window-buffer window)))
             (capsule (and eligible (eq param 'mode-line-format)
                           rounded-ui-mode-line-radius value
                           (rounded-ui--capsule-key window width bg border value)))
             (key (or capsule (and (not value) edge-key)))
             (entry (assq param old))
             (current (window-parameter window param))
             (owned (and entry (eq current (nth 2 entry)))))
        (when (eq param 'mode-line-format)
          (puthash window value rounded-ui--mode-line-formats))
        (cond
         ((null key)
          (when owned (set-window-parameter window param nil)))
         ((and owned (equal (cadr entry) key)) (push entry entries))
         ((or owned (not current))
          (when (>= (hash-table-count rounded-ui--inline-cache) 64)
            (clrhash rounded-ui--inline-cache))
          (let ((format (if capsule
                            (apply #'rounded-ui--capsule capsule)
                          (rounded-ui--inline-format param key))))
            (set-window-parameter window param format)
            (push (list param key format) entries))))))
    (if entries (puthash window entries rounded-ui--inline-lines)
      (remhash window rounded-ui--inline-lines))))

(defun rounded-ui--outline-parent-p (frame)
  "Return non-nil if FRAME can host ordinary window outlines."
  (and (not (frame-parent frame))
       (not (eq (frame-parameter frame 'minibuffer) 'only))
       (rounded-ui--svg-supported-p frame)))

(defvar rounded-ui--gaps (make-hash-table :test 'eq :weakness 'key)
  "Frame to (GAP BACKGROUND SAVED-WIDTHS SAVED-COLORS).")

(defun rounded-ui--restore-gap (frame state)
  "Restore the border and dividers on FRAME that still match STATE."
  (remhash frame rounded-ui--gaps)
  (when (frame-live-p frame)
    (pcase-let ((`(,gap ,bg ,widths ,colors) state))
      (pcase-dolist (`(,param . ,original) widths)
        (when (equal (frame-parameter frame param) gap)
          (set-frame-parameter frame param original)))
      (pcase-dolist (`(,face ,attribute ,original) colors)
        (when (equal (face-attribute face attribute frame) bg)
          (set-face-attribute face frame attribute original))))))

(defun rounded-ui--sync-gap (frame bg)
  "Match the internal border and dividers of FRAME to BG."
  (let ((old (gethash frame rounded-ui--gaps))
        (gap (and bg rounded-ui-window-gap)))
    (unless (and (equal gap (car old)) (equal bg (cadr old)))
      (when old (rounded-ui--restore-gap frame old))
      (when gap
        (let (widths colors)
          (dolist (param '(internal-border-width right-divider-width bottom-divider-width))
            (push (cons param (frame-parameter frame param)) widths))
          (pcase-dolist (`(,face ,attribute)
                         '((internal-border :background)
                           (window-divider :foreground)
                           (window-divider-first-pixel :foreground)
                           (window-divider-last-pixel :foreground)))
            (push (list face attribute (face-attribute face attribute frame)) colors))
          (puthash frame (list gap bg widths colors) rounded-ui--gaps)
          (dolist (entry widths)
            (set-frame-parameter frame (car entry) gap))
          (pcase-dolist (`(,face ,attribute ,_) colors)
            (set-face-attribute face frame attribute bg)))))))

(defun rounded-ui--gap-changed (_symbol _value operation _where)
  "Refresh divider and mode line geometry after a gap setting OPERATION."
  ;; Variable watchers run before the new value is installed.
  (when (eq operation 'set)
    (set-frame-window-state-change (selected-frame) t)))

(defun rounded-ui--inline-sync (&rest _)
  "Refresh inline edges and collect buffer-local sides across frames."
  (let (layouts)
    (dolist (frame (frame-list))
      (let ((bg (and (rounded-ui--outline-parent-p frame)
                     (rounded-ui--svg-color (face-background 'default frame) frame))))
        (rounded-ui--sync-gap frame bg)
        (when bg (rounded-ui--sync-side-color frame))
        (dolist (window (window-list frame 'no-minibuf))
          (let ((active (and bg (eq window (frame-selected-window frame)))))
            (unless (eq active (window-parameter window 'rounded-ui-active))
              (set-window-parameter window 'rounded-ui-active active)))
          (when bg (rounded-ui--inline-window window bg))
          ;; Prefixes are buffer-local, so every view must agree.
          (let* ((buffer (window-buffer window))
                 (previous (alist-get buffer layouts))
                 (fringes (and bg (not (window-parameter window 'window-side))
                               (window-fringes window)))
                 (layout (and fringes (cons (car fringes) (cadr fringes)))))
            (setf (alist-get buffer layouts)
                  (if (and layout (or (null previous) (equal previous layout)))
                      layout
                    'skip))))))
    (rounded-ui--sync-prefixes layouts)))

(defun rounded-ui--theme-changed (_theme)
  "Reapply gap colors even when a theme leaves the background unchanged."
  (maphash #'rounded-ui--restore-gap rounded-ui--gaps)
  (rounded-ui--inline-sync))

(defun rounded-ui--inline-clear ()
  "Release only settings still owned by the inline renderer."
  (maphash (lambda (window entries)
             (when (windowp window)
               (pcase-dolist (`(,param ,_ ,format) entries)
                 (when (eq format (window-parameter window param))
                   (set-window-parameter window param nil)))))
           rounded-ui--inline-lines)
  (maphash (lambda (window _format)
             (when (and (window-live-p window)
                        (window-parameter window 'rounded-ui-active))
               (set-window-parameter window 'rounded-ui-active nil)))
           rounded-ui--mode-line-formats)
  (clrhash rounded-ui--mode-line-formats)
  (clrhash rounded-ui--inline-lines)
  (clrhash rounded-ui--inline-cache)
  (rounded-ui--sync-prefixes nil)
  (maphash #'rounded-ui--restore-gap rounded-ui--gaps))

(provide 'rounded-ui-window)
;;; rounded-ui-window.el ends here
