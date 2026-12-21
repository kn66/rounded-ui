;;; rounded-ui-window.el --- Ordinary window outlines -*- lexical-binding: t; -*-

;;; Commentary:

;; Draw SVG edges in vacant window lines and vertical rules in fringes.
;; Preserve existing formats and prefixes.
;; The entry point in rounded-ui.el manages the global mode and hooks.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'svg)
(require 'rounded-ui-render)

;;; Window outlines

(defcustom rounded-ui-window-radius 12
  "Outer corner radius in pixels for ordinary windows."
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

(defvar rounded-ui--inline-lines (make-hash-table :test 'eq :weakness 'key)
  "Window to installed (PARAMETER KEY FORMAT) records.")

(defface rounded-ui-window-side '((t :inherit shadow))
  "Thin vertical rules in fringes."
  :group 'rounded-ui)

(defvar rounded-ui--inline-prefixes (make-hash-table :test 'eq)
  "Buffer to (LAYOUT PREFIX LINE-STATE WRAP-STATE) records.")

(defvar rounded-ui--inline-cache (make-hash-table :test 'equal)
  "Recent SVG edges, shared across splits and tab changes.")

(defun rounded-ui--inline-bitmap (area width)
  "Return a repeating one-pixel stroke at the outer edge of AREA."
  (when (and width (<= 1 width 16))
    (let ((name (intern (format "rounded-ui-%s-%d" area width))))
      (unless (fringe-bitmap-p name)
        (define-fringe-bitmap name
          (vector (if (eq area 'left-fringe) (ash 1 (1- width)) 1))
          1 width '(top t)))
      (propertize " " 'display (list area name 'rounded-ui-window-side)))))

(defun rounded-ui--remove-prefix (buffer entry)
  "Restore BUFFER's prefixes only while they still match ENTRY."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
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
                                      (buffer-local-set-state wrap-prefix prefix)))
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

(defun rounded-ui--inline-format (param key)
  "Build a format for PARAM using cached images for geometry and colors KEY."
  (let* ((args (append key (list (eq param 'mode-line-format))))
         (edge (with-memoization (gethash args rounded-ui--inline-cache)
                 ;; Bound retained images during a long interactive resize.
                 (when (>= (hash-table-count rounded-ui--inline-cache) 64)
                   (clrhash rounded-ui--inline-cache))
                 (apply #'rounded-ui--inline-edge args))))
    ;; A minor mode can install its buffer format between layout hooks.
    ;; Let it take effect on the very next redisplay.
    (list (list param param edge))))

(defun rounded-ui--inline-window (window bg)
  "Decorate vacant lines in WINDOW without replacing package formats."
  (let* ((old (gethash window rounded-ui--inline-lines))
         (width (- (window-pixel-width window) (window-right-divider-width window)))
         (fringes (window-fringes window))
         (radius (min 20 rounded-ui-window-radius))
         (key (list width (car fringes) (cadr fringes) radius bg
                    (rounded-ui--window-border-color window)))
         entries)
    (dolist (param '(header-line-format mode-line-format))
      (let* ((entry (assq param old))
             (current (window-parameter window param))
             (owned (and entry (eq current (nth 2 entry)))))
        (cond
         ((or (buffer-local-value param (window-buffer window))
              (<= width (* 2 (+ 1 (max 4 radius)
                                 (max (car fringes) (cadr fringes)))))
              (< (window-total-height window) 4)
              (window-parameter window 'window-side))
          (when owned (set-window-parameter window param nil)))
         ((and owned (equal (cadr entry) key)) (push entry entries))
         ((or owned (not current))
          (let ((format (rounded-ui--inline-format param key)))
            (set-window-parameter window param format)
            (push (list param key format) entries))))))
    (if entries (puthash window entries rounded-ui--inline-lines)
      (remhash window rounded-ui--inline-lines))))

(defun rounded-ui--outline-parent-p (frame)
  "Return non-nil if FRAME can host ordinary window outlines."
  (and (not (frame-parent frame))
       (not (eq (frame-parameter frame 'minibuffer) 'only))
       (rounded-ui--svg-supported-p frame)))

(defun rounded-ui--inline-sync (&rest _)
  "Refresh inline edges and collect buffer-local sides across frames."
  (let (layouts)
    (dolist (frame (frame-list))
      (let ((bg (and (rounded-ui--outline-parent-p frame)
                     (rounded-ui--svg-color (face-background 'default frame) frame))))
        (dolist (window (window-list frame 'no-minibuf))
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

(defun rounded-ui--inline-clear ()
  "Release only settings still owned by the inline renderer."
  (maphash (lambda (window entries)
             (when (windowp window)
               (pcase-dolist (`(,param ,_ ,format) entries)
                 (when (eq format (window-parameter window param))
                   (set-window-parameter window param nil)))))
           rounded-ui--inline-lines)
  (clrhash rounded-ui--inline-lines)
  (clrhash rounded-ui--inline-cache)
  (rounded-ui--sync-prefixes nil))

(provide 'rounded-ui-window)
;;; rounded-ui-window.el ends here
