;;; rounded-ui-tab.el --- Selected tab styling -*- lexical-binding: t; -*-

;;; Commentary:

;; Reserve space for rounded ends before sizing tabs, then decorate
;; the selected tab in the keymap produced by the tab bar.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'svg)
(require 'tab-bar)
(require 'rounded-ui-render)

(defun rounded-ui--tab-fill ()
  "Return the selected tab background as an SVG color."
  (let* ((bar (color-name-to-rgb (face-background 'tab-bar nil 'default)))
         (tab (color-name-to-rgb (face-background 'tab-bar-tab nil 'default)))
         (background (if (equal tab bar)
                         (color-name-to-rgb (face-background 'default))
                       tab))
         (fill (if (equal background bar)
                   (color-blend
                    (color-name-to-rgb
                     (face-foreground 'tab-bar-tab nil 'default))
                    bar 0.18)
                 background)))
    (apply #'color-rgb-to-hex (append fill '(2)))))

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
       (let ((rounded (concat (rounded-ui--tab-cap height radius fill nil)
                              label (rounded-ui--tab-cap height radius fill t))))
         (cl-substitute `(current-tab menu-item ,rounded . ,rest)
                        item keymap :test #'eq))))
    (_ keymap)))

(defun rounded-ui--set-tab-advice (enabled)
  "Install tab sizing and rendering advice when ENABLED, else remove it."
  (if enabled
      (progn
        (advice-add 'tab-bar-auto-width :around #'rounded-ui--size-tabs)
        (advice-add 'tab-bar-make-keymap-1 :filter-return
                    #'rounded-ui--format-tab))
    (advice-remove 'tab-bar-auto-width #'rounded-ui--size-tabs)
    (advice-remove 'tab-bar-make-keymap-1 #'rounded-ui--format-tab)))

(provide 'rounded-ui-tab)
;;; rounded-ui-tab.el ends here
