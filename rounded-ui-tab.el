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
                       tab)))
    (rounded-ui--rgb-hex
     (if (equal background bar)
         (color-blend
          (color-name-to-rgb (face-foreground 'tab-bar-tab nil 'default))
          bar 0.18)
       background))))

(defun rounded-ui--size-tabs (resize items)
  "Reserve both rounded ends when RESIZE distributes space among ITEMS."
  (if (and (rounded-ui--svg-supported-p) (assq 'current-tab items))
      (let* ((width (* 2 (rounded-ui--auto-radius (frame-char-height))))
             (space (propertize " " 'display `(space :width (,width)))))
        (cdr (funcall resize (cons (list 'rounded-ui 'menu-item space) items))))
    (funcall resize items)))

(defun rounded-ui--format-tab (keymap)
  "Round the selected tab in KEYMAP after Emacs has sized the tabs."
  (pcase (and (rounded-ui--svg-supported-p) (assq 'current-tab keymap))
    ((and item `(current-tab menu-item ,(and (pred stringp) name) . ,rest))
     (let* ((height (frame-char-height))
            (radius (rounded-ui--auto-radius height))
            (fill (rounded-ui--tab-fill))
            (label (concat (rounded-ui--cap height radius fill 'tab-bar nil)
                           name
                           (rounded-ui--cap height radius fill 'tab-bar t))))
       ;; Each cap occupies one character and keeps the tab bar face.
       (add-face-text-property 1 (1- (length label))
                               `(:box nil :background ,fill) nil label)
       (cl-substitute `(current-tab menu-item ,label . ,rest)
                      item keymap :test #'eq)))
    (_ keymap)))

(defun rounded-ui--set-tab-advice (enabled)
  "Install tab sizing and rendering advice when ENABLED, else remove it."
  (pcase-dolist (`(,target ,where ,fn)
                 '((tab-bar-auto-width :around rounded-ui--size-tabs)
                   (tab-bar-make-keymap-1 :filter-return rounded-ui--format-tab)))
    (if enabled
        (advice-add target where fn)
      (advice-remove target fn))))

(provide 'rounded-ui-tab)
;;; rounded-ui-tab.el ends here
