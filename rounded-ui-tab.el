;;; rounded-ui-tab.el --- Rounded tab styling -*- lexical-binding: t; -*-

;; Copyright (C) 2026 kn66

;; Author: kn66 <kn66@users.noreply.github.com>
;; Assisted-by: Codex:gpt-6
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

;; Reserve space for rounded ends before sizing tabs, then decorate
;; each tab in the keymap produced by the tab bar.

;;; Code:

(require 'cl-lib)
(require 'tab-bar)
(require 'rounded-ui-render)

(defun rounded-ui--tab-style (active height radius joined)
  "Return the label face and both caps for a tab of HEIGHT and RADIUS.
Outline the ACTIVE tab and any inactive tab that blends into the bar.
When JOINED, square both lower corners and share the selected tab's
bottom edge with the window."
  (let* ((frame (selected-frame))
         (face (if active 'tab-bar-tab 'tab-bar-tab-inactive))
         (focused (and active (not (window-minibuffer-p (frame-selected-window frame)))))
         (fill (rounded-ui--svg-color (face-background face frame 'default) frame))
         (stroke (when (or active
                           (equal fill (rounded-ui--svg-color
                                        (face-background 'tab-bar frame 'default) frame)))
                   (rounded-ui--border-color frame focused)))
         (open (and active joined))
         (box (and stroke (not open) (list :line-width '(0 . -1) :color stroke))))
    (cons (if open
              (list :box nil :overline stroke :background fill)
            (list :box box :background fill))
          (rounded-ui--caps height radius fill 'tab-bar stroke
                            (and joined (if active 'open 'closed))))))

(defun rounded-ui--tab-item-p (item)
  "Return non-nil for a tab label in the tab bar keymap ITEM."
  (pcase item
    (`(,(and (pred symbolp) key) menu-item ,(pred stringp) . ,_)
     (or (eq key 'current-tab)
         (string-match-p (rx bos "tab-" (+ digit) eos) (symbol-name key))))))

(defvar rounded-ui--plain-tabs nil
  "Non-nil when tab labels are being collected as text.")

(defun rounded-ui--plain-tab-keymap (make-keymap &rest args)
  "Call MAKE-KEYMAP with ARGS without adding SVG placeholders to names."
  (let ((rounded-ui--plain-tabs t))
    (apply make-keymap args)))

(defun rounded-ui--size-tabs (resize items)
  "Reserve space for rounded tabs before calling RESIZE on ITEMS."
  (let ((count (if (and (not rounded-ui--plain-tabs) (rounded-ui--svg-supported-p))
                   (cl-count-if #'rounded-ui--tab-item-p items)
                 0)))
    (if (zerop count)
        (funcall resize items)
      (let* ((width (* count 2 (rounded-ui--auto-radius (frame-char-height))))
             (space (propertize " " 'display `(space :width (,width)))))
        (cdr (funcall resize (cons (list 'rounded-ui 'menu-item space) items)))))))

(defun rounded-ui--format-tab (keymap)
  "Round each tab in KEYMAP after Emacs has sized the tabs."
  (if (or rounded-ui--plain-tabs (not (rounded-ui--svg-supported-p)))
      keymap
    (let* ((joined (and (bound-and-true-p rounded-ui-window-mode)
                        (not (frame-parent))
                        (zerop (frame-internal-border-width))))
           (radius (rounded-ui--auto-radius (frame-char-height)))
           (height (+ (frame-char-height) (if joined (max 0 (1- overline-margin)) 0)))
           styles)
      (mapcar
       (lambda (item)
         (if (not (rounded-ui--tab-item-p item))
             item
           (pcase-let* ((active (eq (car item) 'current-tab))
                        (`(,face ,left . ,right)
                         (with-memoization (alist-get active styles)
                           (rounded-ui--tab-style active height radius joined)))
                        (label (concat left (nth 2 item) right)))
             (add-face-text-property 1 (1- (length label)) face nil label)
             `(,(car item) menu-item ,label . ,(nthcdr 3 item)))))
       keymap))))

(defun rounded-ui--set-tab-advice (enabled)
  "Install tab sizing and rendering advice when ENABLED, else remove it."
  ;; The outer filter runs last, after other filters add group names.
  (pcase-dolist (`(,target ,where ,fn . ,props)
                 '((tab-bar-auto-width :around rounded-ui--size-tabs)
                   (tab-bar-echo-area-make-keymap :around rounded-ui--plain-tab-keymap)
                   (tab-bar-make-keymap-1 :filter-return rounded-ui--format-tab
                                          (depth . -90))))
    (if enabled
        (advice-add target where fn props)
      (advice-remove target fn))))

(provide 'rounded-ui-tab)
;;; rounded-ui-tab.el ends here
