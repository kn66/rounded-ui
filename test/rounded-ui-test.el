;;; rounded-ui-test.el --- GUI regression tests -*- lexical-binding: t; -*-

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

;; Test tabs, minibuffers and popups in graphical Emacs with SVG support.
;; Window outline tests live in `rounded-ui-window-test'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rounded-ui)
(require 'icomplete)
(require 'rounded-ui-test-helper)

;;; Mode lifecycle

(ert-deftest rounded-ui-mode-toggle-and-unload ()
  "Check repeated toggles and unloading in an isolated Emacs process."
  (with-temp-buffer
    (let ((status
           (call-process
            (expand-file-name invocation-name invocation-directory) nil t nil
            "-Q" "--batch" "-L" (file-name-directory (locate-library "rounded-ui"))
            "-l" "rounded-ui" "--eval"
            (prin1-to-string
             '(progn
                (dolist (action '(disable unload))
                  (dotimes (_ 2)
                    (rounded-ui-mode 1)
                    (rounded-ui-window-mode 1))
                  (cl-assert (= 1 (cl-count 'rounded-ui--pre-redisplay
                                            pre-redisplay-functions)))
                  (cl-assert (advice-member-p 'rounded-ui--scroll 'scroll-up))
                  (cl-assert (= 1 (cl-count 'rounded-ui--gap-changed
                                            (get-variable-watchers 'rounded-ui-window-gap))))
                  (if (eq action 'disable)
                      (dotimes (_ 2)
                        (rounded-ui-mode -1)
                        (rounded-ui-window-mode -1))
                    (unload-feature 'rounded-ui)
                    (cl-assert (not (featurep 'rounded-ui))))
                  (cl-assert (not (memq 'rounded-ui--pre-redisplay pre-redisplay-functions)))
                  (cl-assert (not (memq 'rounded-ui--org-edges pre-redisplay-functions)))
                  (cl-assert (not (advice-member-p 'rounded-ui--scroll 'scroll-up)))
                  (cl-assert (not (advice-member-p 'rounded-ui--format-tab
                                                   'tab-bar-make-keymap-1)))
                  (cl-assert (not (memq 'rounded-ui--gap-changed
                                        (get-variable-watchers 'rounded-ui-window-gap))))))))))
      (unless (equal status 0)
        (ert-fail (buffer-string))))))

;;; Tab bar

(ert-deftest rounded-ui-preserves-tab-bar-visibility ()
  "Keep the tab bar visibility unchanged when toggling Rounded UI."
  (let ((enabled rounded-ui-mode)
        (visible tab-bar-mode))
    (unwind-protect
        (dolist (arg '(1 1 -1))
          (rounded-ui-mode arg)
          (should (eq visible tab-bar-mode)))
      (rounded-ui-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-inactive-tab-color-on-demand ()
  "Resolve the inactive background once only when an inactive tab is present."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((active '((current-tab menu-item "Edit")))
        (background (symbol-function 'face-background))
        (calls 0))
    (cl-letf (((symbol-function 'face-background)
               (lambda (face &rest args)
                 (when (eq face 'tab-bar-tab-inactive) (cl-incf calls))
                 (apply background face args))))
      (rounded-ui--format-tab active)
      (should (zerop calls))
      (rounded-ui--format-tab
       (append active '((tab-2 menu-item "Help") (tab-3 menu-item "Mail"))))
      (should (= calls 1)))))

(ert-deftest rounded-ui-rounded-tabs ()
  "Round both tab states without changing their commands or close buttons."
  (let ((enabled rounded-ui-mode)
        (tab-bar-format '(tab-bar-format-tabs))
        (tab-bar-auto-width-max '(100 10))
        (tab-bar-tabs-function
         (lambda (&optional _frame)
           '((current-tab (name . "Edit") (close-binding . ignore))
             (tab (name . "Help") (binding . help-command) (close-binding . ignore)))))
        (tab-bar-close-button-show t)
        (tab-bar-close-button (propertize "x" 'close-tab t)))

    (unwind-protect
        (dolist (tab-bar-auto-width '(nil t))
          (rounded-ui-mode -1)
          (let ((plain (tab-bar-make-keymap)))
            (rounded-ui-mode 1)
            (let ((map (tab-bar-make-keymap)))
              (if (rounded-ui-test--svg-display-p)
                  (progn
                    (dolist (key '(current-tab tab-2))
                      (let* ((item (assq key map))
                             (label (nth 2 item))
                             (original (assq key plain)))
                        (should (equal (nthcdr 3 item) (nthcdr 3 original)))
                        (should (equal (substring label 1 -1) (nth 2 original)))
                        (should (get-text-property (- (length label) 2)
                                                   'close-tab label))
                        (dolist (pos (list 0 (1- (length label))))
                          (let ((image (get-text-property pos 'display label)))
                            (should (eq 'svg (plist-get (cdr image) :type)))))))
                    (dolist (key '(sep-1 sep-2 C-current-tab C-tab-2))
                      (should (equal-including-properties (assq key map)
                                                          (assq key plain)))))
                (should (equal-including-properties map plain))))

            (rounded-ui-mode -1)
            (should (equal-including-properties (tab-bar-make-keymap) plain))))
      (rounded-ui-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-tab-group-prefix-order ()
  "Enclose tab-bar-groups style prefixes regardless of activation order."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((enabled rounded-ui-mode)
        (tab-bar-format '(tab-bar-format-tabs))
        (tab-bar-auto-width nil)
        (tab-bar-close-button-show nil)
        (tab-bar-tabs-function
         (lambda (&optional _frame) '((current-tab (name . "Work")))))
        (group (lambda (map)
                 (let ((item (assq 'current-tab map)))
                   (setf (nth 2 item) (concat "Code " (nth 2 item))))
                 map)))
    (unwind-protect
        (dolist (first '(t nil))
          (rounded-ui-mode -1)
          (when first (rounded-ui-mode 1))
          (advice-add 'tab-bar-make-keymap-1 :filter-return group)
          (unless first (rounded-ui-mode 1))
          (let ((label (nth 2 (assq 'current-tab (tab-bar-make-keymap)))))
            (should (get-text-property 0 'display label))
            (should (string-prefix-p "Code " (substring label 1 -1))))
          (advice-remove 'tab-bar-make-keymap-1 group))
      (advice-remove 'tab-bar-make-keymap-1 group)
      (rounded-ui-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-tab-echo-area-plain-names ()
  "Keep echo-area names intact without disabling the tab bar's SVG caps."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((enabled rounded-ui-mode)
        (tab-bar-format '(tab-bar-format-tabs))
        (tab-bar-auto-width nil)
        (tab-bar-close-button-show nil)
        (tab-bar-tab-hints nil)
        (tab-bar-tabs-function
         (lambda (&optional _frame)
           '((current-tab (name . "Work")) (tab (name . " Notes "))))))
    (unwind-protect
        (progn
          (rounded-ui-mode -1)
          (cl-letf (((symbol-function 'tab-bar-echo-area-make-keymap)
                     (lambda () (tab-bar-make-keymap))))
            (unwind-protect
                (let ((plain (tab-bar-make-keymap)))
                  (rounded-ui-mode 1)
                  (let ((echo (funcall (symbol-function 'tab-bar-echo-area-make-keymap)))
                        (bar (tab-bar-make-keymap)))
                    (dolist (key '(current-tab tab-2))
                      (should (equal (nth 2 (assq key echo)) (nth 2 (assq key plain))))
                      (should (get-text-property 0 'display (nth 2 (assq key bar)))))))
              (rounded-ui-mode -1))))
      (rounded-ui-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-tab-theme-colors ()
  "Keep theme fills and distinguish tabs by outline even with equal fills."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let* ((enabled rounded-ui-mode)
         (frame (selected-frame))
         (tab-bar-format '(tab-bar-format-tabs))
         (tab-bar-tabs-function
          (lambda (&optional _frame)
            '((current-tab (name . "Edit")) (tab (name . "Help")))))
         (settings '((tab-bar :background "#000000")
                     (tab-bar-tab :background "#000000")
                     (tab-bar-tab-inactive :background "black")
                     (rounded-ui-window-border-active :foreground "#55aaff")
                     (rounded-ui-window-border-inactive :foreground "#555555")))
         (saved (cl-loop for (face attr _) in settings
                         collect (list face attr (face-attribute face attr frame)))))
    (unwind-protect
        (progn
          (pcase-dolist (`(,face ,attr ,color) settings)
            (set-face-attribute face frame attr color))
          (rounded-ui-mode 1)
          (cl-flet ((check (key fill stroke)
                      (let* ((label (nth 2 (assq key (tab-bar-make-keymap))))
                             (style (car (get-text-property 1 'face label))))
                        (should (equal (plist-get style :background) fill))
                        (should (equal (plist-get (plist-get style :box) :color) stroke))
                        (dolist (i (list 0 (1- (length label))))
                          (let* ((image (get-text-property i 'display label))
                                 (svg (plist-get (cdr image) :data)))
                            (should (string-search fill svg))
                            (when stroke (should (string-search stroke svg))))))))
            (check 'current-tab "#000000" "#55aaff")
            (check 'tab-2 "#000000" "#555555")
            (set-face-background 'tab-bar "#333333" frame)
            (check 'tab-2 "#000000" nil)
            (check 'current-tab "#000000" "#55aaff")))
      (pcase-dolist (`(,face ,attr ,value) saved)
        (set-face-attribute face frame attr value))
      (rounded-ui-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-tab-minibuffer-focus ()
  "Dim the current tab's border during minibuffer input and restore it on exit."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((rounded-ui-window-mode t)
        (frame (selected-frame))
        (items '((current-tab menu-item "Edit")))
        during)
    (cl-letf (((symbol-function 'frame-internal-border-width)
               (lambda (&optional _frame) 0)))
      (cl-flet ((style ()
                  (let ((label (nth 2 (car (rounded-ui--format-tab items)))))
                    (get-text-property 1 'face label))))
        (let ((before (style)))
          (minibuffer-with-setup-hook
              (lambda ()
                (setq during (style)
                      unread-command-events (list 13)))
            (read-from-minibuffer "Switch to: "))
          (should (equal (plist-get before :overline) (rounded-ui--border-color frame t)))
          (should (equal (plist-get during :overline) (rounded-ui--border-color frame nil)))
          (should (equal (plist-get before :background) (plist-get during :background)))
          (should (equal before (style))))))))

(ert-deftest rounded-ui-tab-shared-border ()
  "Share only the selected tab's bottom edge with an adjacent window."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((rounded-ui-window-mode t)
        (gap 0)
        (items '((current-tab menu-item "Edit") (tab-2 menu-item "Help"))))
    (cl-letf (((symbol-function 'frame-internal-border-width)
               (lambda (&optional _frame) gap)))
      (cl-flet ((style (key)
                  (let ((label (nth 2 (assq key (rounded-ui--format-tab items)))))
                    (get-text-property 1 'face label))))
        (let ((active (style 'current-tab)))
          (should (plist-get active :overline))
          (should-not (plist-get active :box))
          (should-not (plist-get (style 'tab-2) :overline)))
        (setq gap 6)
        (should (plist-get (style 'current-tab) :box))
        (setq gap 0 rounded-ui-window-mode nil)
        (should (plist-get (style 'current-tab) :box))))))

(ert-deftest rounded-ui-tab-corner-shapes ()
  "Use the configured corners on both tabs regardless of window spacing."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((items '((current-tab menu-item "Edit") (tab-2 menu-item "Help"))))
    (pcase-dolist (`(,rounded-ui-window-mode ,gap ,rounded-ui-tab-corners)
                   '((t 0 all) (t 6 all) (nil 0 all)
                     (t 0 top) (t 6 top) (nil 0 top)))
      (cl-letf (((symbol-function 'frame-internal-border-width)
                 (lambda (&optional _frame) gap)))
        (dolist (item (rounded-ui--format-tab items))
          (let ((label (nth 2 item)))
            (dolist (i (list 0 (1- (length label))))
              (let* ((image (get-text-property i 'display label))
                     (svg (plist-get (cdr image) :data)))
                (should (string-match (concat "<svg[^>]* height=\"\\([0-9.]+\\)\"[^>]*>"
                                              "<rect[^>]* height=\"\\([0-9.]+\\)\"")
                                      svg))
                (should (eq (> (string-to-number (match-string 2 svg))
                               (string-to-number (match-string 1 svg)))
                            (eq rounded-ui-tab-corners 'top)))))))))))

(ert-deftest rounded-ui-auto-width-fits-tab-bar ()
  "Fit rounded tabs and the add button within the frame at automatic width."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((enabled rounded-ui-mode)
        (tab-bar-format '(tab-bar-format-tabs tab-bar-format-add-tab))
        (tab-bar-tabs-function (lambda (&optional _frame)
                                 '((tab (name . "Files"))
                                   (current-tab (name . "Edit"))
                                   (tab (name . "Help")))))
        (tab-bar-auto-width t)
        (tab-bar-auto-width-max nil))

    (unwind-protect
        (progn
          (rounded-ui-mode 1)
          (let ((line (cl-loop for item in (tab-bar-make-keymap)
                               when (eq (car-safe (cdr-safe item)) 'menu-item)
                               concat (nth 2 item))))
            (add-face-text-property 0 (length line) 'tab-bar t line)
            (should (<= (string-pixel-width line) (frame-inner-width)))))
      (rounded-ui-mode (if enabled 1 -1)))))

;;; Border geometry

(ert-deftest rounded-ui-balanced-dimensions ()
  "Scale default radius and padding with line height and honor overrides."
  (let ((rounded-ui-radius nil) (rounded-ui-padding nil))
    (pcase-dolist (`(,height ,radius ,padding) '((17 6 9) (22 8 12) (28 10 15)))
      (should (= radius (rounded-ui--radius height)))
      (should (= padding (rounded-ui--padding height radius)))))

  (let ((rounded-ui-radius 5) (rounded-ui-padding 10))
    (should (= 5 (rounded-ui--radius 22)))
    (should (= 10 (rounded-ui--padding 22 5)))))

(ert-deftest rounded-ui-sides-use-row-backgrounds ()
  "Paint both margins with row backgrounds in minibuffers and popups."
  (pcase-dolist (`(,popup ,shift) '((nil 0) (nil 8) (t 0)))
    (let* ((geometry (make-rounded-ui--geometry
                      :popup popup :padding 12 :color "#333" :shift shift))
           (side (rounded-ui--row geometry 'side))
           (strips
            (cl-loop for i below (length side)
                     for (area glyph) = (get-text-property i 'display side)
                     when (stringp glyph)
                     collect (list area
                                   (plist-get (get-text-property 0 'face glyph)
                                              :background)))))
      (should (equal strips '(((margin left-margin) "#333")
                              ((margin right-margin) "#333")))))))

(ert-deftest rounded-ui-minibuffer-stroke-width ()
  "Both vertical strokes should occupy one pixel on a graphical display."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((side (rounded-ui--sides 12 "#333" 0)))
    (dolist (index (list 0 (1- (length side))))
      (let ((stroke (cadr (get-text-property index 'display side))))
        (should (= 1 (string-pixel-width stroke)))))))

(ert-deftest rounded-ui-popup-edges-ignore-candidate-decoration ()
  "Keep candidate text decorations off both popup edges."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((geometry (make-rounded-ui--geometry
                   :body-width 200 :padding 10 :edge-height 9 :radius 8
                   :color "#333" :background "#fff" :outer-background "#eee"
                   :inset 0 :popup t)))
    (dolist (part '(top bottom))
      (let* ((row (rounded-ui--row geometry part))
             (face (get-text-property (1- (length row)) 'face row)))
        (dolist (attribute '(:underline :strike-through :overline))
          (should (plist-member face attribute))
          (should-not (plist-get face attribute)))))))

;;; Minibuffer spacing and completion

(ert-deftest rounded-ui-minibuffer-depth-indicator ()
  "Keep the recursion indicator on the prompt row below the top border."
  (skip-unless (rounded-ui-test--svg-display-p))
  (let ((enable-recursive-minibuffers t)
        (enabled (bound-and-true-p minibuffer-depth-indicate-mode))
        normal nested)
    (cl-labels ((prompt-position ()
                  (redisplay t)
                  (posn-x-y (posn-at-point (minibuffer-prompt-end)
                                          (minibuffer-window))))
                (inner ()
                  (setq nested (prompt-position)
                        unread-command-events (list 13)))
                (outer ()
                  (setq normal (prompt-position))
                  (minibuffer-with-setup-hook
                      (lambda () (run-at-time 0.1 nil #'inner))
                    (read-from-minibuffer "Eval: " "x"))
                  (setq unread-command-events (list 13))))
      (unwind-protect
          (progn
            (rounded-ui-window-mode 1)
            (rounded-ui-mode 1)
            (minibuffer-depth-indicate-mode 1)
            (minibuffer-with-setup-hook
                (lambda () (run-at-time 0.1 nil #'outer))
              (read-from-minibuffer "Eval: " "x"))
            (should (= (cdr normal) (cdr nested)))
            (should (< (car normal) (car nested))))
        (rounded-ui-mode -1)
        (rounded-ui-window-mode -1)
        (unless enabled (minibuffer-depth-indicate-mode -1))))))

(ert-deftest rounded-ui-minibuffer-independent-margins ()
  "Preserve external changes on either side when detaching the minibuffer."
  (let* ((window (minibuffer-window))
         (original (window-margins window))
         (rounded-ui--windows (make-hash-table :test 'eq))
         (state (make-rounded-ui--state :buffer (window-buffer window)
                                        :margins '(nil . 2) :applied '(1 . 1))))
    (unwind-protect
        (pcase-dolist (`(,left ,right ,expected)
                       '((3 1 (3 . 2)) (1 3 (nil . 3)) (3 4 (3 . 4)) (1 1 (nil . 2))))
          (set-window-margins window left right)
          (rounded-ui--detach window state)
          (should (equal (window-margins window) expected)))
      (set-window-margins window (car original) (cdr original)))))

(ert-deftest rounded-ui-minibuffer ()
  "Accept minibuffer input in place and restore margins and fringes."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let* ((window (minibuffer-window))
         (margins (window-margins window))
         (fringes (window-fringes window))
         (frames (frame-list)) seen)
    (unwind-protect
        (progn
          (rounded-ui-mode 1)

          (should
           (equal "abc"
                  (minibuffer-with-setup-hook
                      (lambda ()
                        (run-at-time
                         0.1 nil
                         (lambda ()
                           (setq seen
                                 (and (eq window (active-minibuffer-window))
                                      (equal frames (frame-list))
                                      (>= (window-body-height window) 3)
                                      (gethash window rounded-ui--windows)))
                           (setq unread-command-events
                                 (list ?b ?c 13)))))
                    (read-from-minibuffer "M-x " "a"))))

          (should seen)
          (should-not (gethash window rounded-ui--windows))
          (should (equal margins (window-margins window)))
          (should (equal fringes (window-fringes window))))
      (rounded-ui-mode -1))))

(defun rounded-ui-test--check-row-margins (rows)
  "Check that each string in ROWS starts with both margin glyphs."
  (dolist (row rows)
    (should (equal (car (get-text-property 0 'display row))
                   '(margin left-margin)))
    (should (equal (car (get-text-property 1 'display row))
                   '(margin right-margin)))))

(ert-deftest rounded-ui-auto-sized-candidates-skip-measurement ()
  "Leave the overlay untouched when rows need neither trimming nor padding."
  (with-temp-buffer
    (let ((resize-mini-windows t)
          (overlay (make-overlay 1 1))
          (text (concat (propertize " " 'cursor t) "\nFirst\nSecond")))
      (overlay-put overlay 'before-string text)
      (cl-letf (((symbol-function 'window-text-pixel-size)
                 (lambda (&rest _) (ert-fail "Unexpected measurement")))
                ((symbol-function 'overlay-put)
                 (lambda (&rest _) (ert-fail "Unexpected overlay edit"))))
        (pcase-let ((`(,rows . ,gap)
                     (rounded-ui--fit-candidates
                      (selected-window) overlay 'before-string "|" "-")))
          (should-not gap)
          (should (equal rows " \n|First\n|Second\n"))
          (should (get-text-property 0 'cursor rows))
          (should (equal (get-text-property 0 'wrap-prefix rows) "|")))))))

(ert-deftest rounded-ui-completion-rows ()
  "Frame completion rows and restore the original overlay string."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((text (concat (propertize " " 'cursor t) "\nFirst\nSecond\n"))
        displayed restored)
    (unwind-protect
        (progn
          (rounded-ui-mode 1)

          (minibuffer-with-setup-hook
              (lambda ()
                (let ((overlay (make-overlay (point-max) (point-max))))
                  (overlay-put overlay 'before-string text)
                  (run-at-time
                   0.15 nil
                   (lambda ()
                     (setq displayed (overlay-get overlay 'before-string))
                     (rounded-ui-mode -1)
                     (setq restored (overlay-get overlay 'before-string)
                           unread-command-events '(13))))))
            (read-from-minibuffer "Command: "))

          (should (eq restored text))
          (should (get-text-property 0 'cursor displayed))

          (let ((rows (split-string displayed "\n")))
            (should (= 4 (length rows)))
            (rounded-ui-test--check-row-margins (cdr rows))
            (should (string-suffix-p "First" (nth 1 rows)))
            (should (string-suffix-p "Second" (nth 2 rows)))
            (should (memq 'image
                          (flatten-tree
                           (get-text-property 2 'display (nth 3 rows)))))))
      (rounded-ui-mode -1))))

(ert-deftest rounded-ui-preserves-replaced-completion-text ()
  "Restore only the strings that the completion package has left untouched."
  (with-temp-buffer
    (let* ((overlay (make-overlay (point) (point)))
           (state (make-rounded-ui--state))
           (original (copy-sequence "prompt"))
           (decorated (copy-sequence "candidate"))
           (replacement (copy-sequence decorated)))
      (overlay-put overlay 'before-string original)
      (rounded-ui--edit state overlay 'before-string "border")
      (rounded-ui--edit state overlay 'after-string decorated)
      (should-not (rounded-ui--redraw-needed-p state nil))
      (overlay-put overlay 'after-string replacement)
      (should (rounded-ui--redraw-needed-p state nil))
      (rounded-ui--clear state)
      (should (eq (overlay-get overlay 'before-string) original))
      (should (eq (overlay-get overlay 'after-string) replacement)))))

;;;; Icomplete and Fido

(defun rounded-ui-test--prospects-height (&optional replacement)
  "Set REPLACEMENT if given, then disable the mode and return the limit."
  (let ((icomplete-vertical-mode t)
        (max-mini-window-height 6)
        (minibuffer-setup-hook nil)
        during after)
    (unwind-protect
        (progn
          (rounded-ui-mode 1)
          (add-hook 'minibuffer-setup-hook
                    (lambda () (setq-local icomplete-prospects-height 12)) 80)
          (add-hook 'minibuffer-setup-hook
                    (lambda ()
                      (setq during icomplete-prospects-height)
                      (when replacement
                        (setq-local icomplete-prospects-height replacement))
                      (rounded-ui-mode -1)
                      (setq after icomplete-prospects-height)
                      (setq unread-command-events '(13))) 95)

          (read-from-minibuffer "Input: ")

          (should (= during 4))
          after)
      (rounded-ui-mode -1))))

(ert-deftest rounded-ui-inactive-icomplete-skips-svg-check ()
  "Leave SVG support unchecked when vertical completion is inactive."
  (with-temp-buffer
    (let ((icomplete-vertical-mode nil)
          (rounded-ui--windows (make-hash-table)))
      (setq-local icomplete-prospects-height 12)
      (puthash (active-minibuffer-window) (make-rounded-ui--state) rounded-ui--windows)
      (cl-letf (((symbol-function 'rounded-ui--svg-supported-p)
                 (lambda () (ert-fail "Unexpected SVG check"))))
        (rounded-ui--reserve-rows)))))

(ert-deftest rounded-ui-restores-prospects-height ()
  "Restore the local Icomplete candidate limit when disabling the mode."
  (skip-unless (rounded-ui-test--svg-display-p))
  (should (= (rounded-ui-test--prospects-height) 12)))

(ert-deftest rounded-ui-preserves-replaced-prospects-height ()
  "Keep a candidate limit set after Rounded UI reserved its rows."
  (skip-unless (rounded-ui-test--svg-display-p))
  (should (= (rounded-ui-test--prospects-height 3) 3)))

(defun rounded-ui-test--read-fido (prompt choices initial &rest steps)
  "Read from CHOICES with PROMPT and INITIAL input.
Each step receives the candidate text and window.  Return nil to wait
for another redisplay or a list of input events to advance."
  (let (timer unread-command-events)
    (cl-flet ((advance ()
                (when (and steps (current-idle-time)
                           (not unread-command-events))
                  (redisplay t)
                  (when-let* ((window (active-minibuffer-window))
                              ((overlayp icomplete-overlay))
                              ((eq (overlay-buffer icomplete-overlay)
                                   (window-buffer window)))
                              (text (overlay-get icomplete-overlay
                                                 'after-string))
                              (keys (funcall (car steps) text window)))
                    (pop steps)
                    (setq unread-command-events keys)))))
      (unwind-protect
          (with-timeout (5 (ert-fail (format "Fido timed out with %d steps left"
                                             (length steps))))
            (minibuffer-with-setup-hook
                (lambda () (setq timer (run-at-time 0.02 0.02 #'advance)))
              (completing-read prompt choices nil t initial)))
        (when timer (cancel-timer timer))))))

(ert-deftest rounded-ui-fido-vertical ()
  "Fit the Fido counter, bordered candidates and bottom edge in the minibuffer."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((choices (mapcar (lambda (n) (format "item-%02d" n))
                         (number-sequence 1 40)))
        before after fits)
    (unwind-protect
        (progn
          (fido-vertical-mode 1)
          (rounded-ui-mode 1)

          (rounded-ui-test--read-fido
           "Choose: " choices "item-"
           (lambda (text window)
             (when (string-match-p "item-01" text)
               (setq before (overlay-get icomplete-overlay 'before-string)
                     after text
                     fits (<= (cdr (window-text-pixel-size window))
                              (window-body-height window t)))
               '(13))))

          (should (string-match-p "\n.*1/40" before))
          (should (string-match-p "item-01" after))
          (should fits)

          (let ((rows (cdr (split-string after "\n"))))
            (should (length> rows 2))
            (rounded-ui-test--check-row-margins rows)
            (should (memq 'image
                          (flatten-tree
                           (get-text-property 2 'display (car (last rows))))))))
      (rounded-ui-mode -1)
      (fido-vertical-mode -1)
      (fido-mode -1))))

(ert-deftest rounded-ui-fido-keeps-window-bottom ()
  "Keep the minibuffer and its contents at a stable height as Fido filters."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((resize-mini-windows t)
        (max-mini-window-height 9)
        (choices (list "test-01"
                       (concat "test-02" (make-string (frame-width) ?x))
                       (propertize "test-03" 'face '(:height 1.5))))
        initial narrowed height full-pixels filtered-pixels)
    (unwind-protect
        (progn
          (fido-vertical-mode 1)
          (rounded-ui-mode 1)

          (rounded-ui-test--read-fido
           "Test: " choices "test-"
           (lambda (text window)
             (when (string-match-p "test-02" text)
               (setq full-pixels (cdr (window-text-pixel-size window))
                     initial (window-body-height window t))
               '(?0 ?1)))
           (lambda (text window)
             (when (and (string-match-p "test-01" text)
                        (not (string-match-p "test-02" text)))
               (setq filtered-pixels (cdr (window-text-pixel-size window))
                     narrowed text
                     height (window-body-height window t))
               '(13))))

          (should (equal height initial))
          (should (string-match-p "test-01" narrowed))
          (should-not (string-match-p "test-02" narrowed))
          (should (= full-pixels filtered-pixels)))
      (rounded-ui-mode -1)
      (fido-vertical-mode -1)
      (fido-mode -1))))

(ert-deftest rounded-ui-wrapped-candidates ()
  "Fit wrapped Fido candidates and return the full text of a shortened item."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-height) 26)))

  (let* ((minibuffer-history nil)
         (max-mini-window-height 7)
         (resize-mini-windows 'grow-only)
         (window (minibuffer-window))
         (suffix (make-string (+ 8 (frame-width)) ?x))
         (long (concat "4" (make-string (* 10 (frame-width)) ?x)))
         (choices (list (concat "1" suffix) (concat "2" suffix)
                        (concat "3" suffix) long))
         initial first displayed height pixels result)
    (unwind-protect
        (progn
          (fido-vertical-mode 1)
          (rounded-ui-mode 1)

          (minibuffer-with-setup-hook
              (lambda ()
                (window-resize window (- 1 (window-total-height window))))
            (setq result
                  (rounded-ui-test--read-fido
                   "Choose: " choices nil
                   (lambda (text win)
                     (when (and (string-match-p (car choices) text)
                                (= (window-body-height win t)
                                   (* 7 (frame-char-height))))
                       (setq initial (window-body-height win t) first text)
                       '(?\C-n ?\C-n ?\C-n)))
                   (lambda (text win)
                     (when (string-match-p "4x+…" text)
                       (setq displayed text
                             height (window-body-height win t)
                             pixels (cdr (window-text-pixel-size win)))
                       '(13))))))

          (should (= initial height (* 7 (frame-char-height))))
          (should (<= pixels height))
          (should (string-match-p (car choices) first))
          (should (string-match-p "4x+…" displayed))
          (should (equal result long))
          (should (= max-mini-window-height 7)))
      (rounded-ui-mode -1)
      (fido-vertical-mode -1)
      (fido-mode -1))))

;;; Popups

;;;; Sizing and redisplay

(cl-defmacro rounded-ui-test--with-popup
    ((frame window width height &rest parameters) &rest body)
  "Run BODY in a temporary buffer with a child FRAME and its root WINDOW.
WIDTH and HEIGHT are in columns and lines.  PARAMETERS are literal
frame parameter pairs.  BODY decides when to show the buffer in WINDOW.
Disable Rounded UI and delete FRAME even when an assertion fails."
  (declare (indent 1) (debug ((symbolp symbolp form form &rest sexp) body)))
  `(let* ((,frame
           (make-frame
            (append (list (cons 'parent-frame (selected-frame))
                          '(no-accept-focus . t) '(minibuffer . nil))
                    ',parameters
                    (list (cons 'width ,width) (cons 'height ,height)))))
          (,window (frame-root-window ,frame)))
     (unwind-protect
         (with-temp-buffer
           ,@body)
       (rounded-ui-mode -1)
       (delete-frame ,frame))))

(ert-deftest rounded-ui-sync-once-across-frames ()
  "Run each global layout once when parent and child change together."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 5)
    (set-window-buffer window (current-buffer))
    (let ((enabled rounded-ui-window-mode)
          (popups 0)
          (outlines 0))
      (unwind-protect
          (progn
            (rounded-ui-window-mode 1)
            (rounded-ui-mode 1)
            (rounded-ui-test--wait-for-layout)
            (cl-letf (((symbol-function 'rounded-ui--sync)
                       (lambda (&rest _) (cl-incf popups)))
                      ((symbol-function 'rounded-ui--inline-sync)
                       (lambda (&rest _) (cl-incf outlines))))
              (set-frame-window-state-change (frame-parent frame) t)
              (set-frame-window-state-change frame t)
              (redisplay t))
            (should (= popups 1))
            (should (= outlines 1)))
        (rounded-ui-window-mode (if enabled 1 -1))))))

(ert-deftest rounded-ui-selected-popup-checked-once ()
  "Check a selected popup once and still notice a stale peer."
  (save-window-excursion
    (let* ((window (selected-window))
           (peer (split-window window))
           (rounded-ui--windows (make-hash-table :test 'eq))
           (state (make-rounded-ui--state :key (make-rounded-ui--redraw-key)))
           checked synced)
      (puthash window state rounded-ui--windows)
      (cl-letf (((symbol-function 'rounded-ui--popup-target)
                 (lambda (_) (list window)))
                ((symbol-function 'rounded-ui--popup-current-p)
                 (lambda (w _) (push w checked) (eq w window)))
                ((symbol-function 'rounded-ui--sync)
                 (lambda () (setq synced t))))
        (rounded-ui--pre-redisplay window)
        (should (equal checked (list window)))
        (should-not synced)
        (puthash peer state rounded-ui--windows)
        (rounded-ui--pre-redisplay window)
        (should synced)))))

(ert-deftest rounded-ui-restore-unchanged-frame ()
  "Skip size and position queries when no geometry needs restoring."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame _window 30 4)
    (cl-letf (((symbol-function 'rounded-ui--size)
               (lambda (_) (ert-fail "Unexpected size query")))
              ((symbol-function 'frame-position)
               (lambda (&rest _) (ert-fail "Unexpected position query"))))
      (rounded-ui--restore-frame frame (make-rounded-ui--state)))))

(ert-deftest rounded-ui-fixed-footer-size-check ()
  "Compare frame sizes only for a non-wrapping popup with a saved size."
  (let ((state (make-rounded-ui--state))
        (truncate-lines t)
        (calls 0))
    (cl-letf (((symbol-function 'rounded-ui--size)
               (lambda (_) (cl-incf calls) '(200 . 80))))
      (should (rounded-ui--fixed-footer-p nil state))
      (should (zerop calls))
      (setf (rounded-ui--state-expanded state) '(200 . 80))
      (should-not (rounded-ui--fixed-footer-p nil state))
      (setf (rounded-ui--state-expanded state) '(200 . 60))
      (should (rounded-ui--fixed-footer-p nil state))
      (let ((truncate-lines nil))
        (should (rounded-ui--fixed-footer-p nil state)))
      (should (= calls 2)))))

(ert-deftest rounded-ui-popup-anchor-without-growth ()
  "Clamp a lone unexpanded popup without querying the input line."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4)
    (let ((rounded-ui--windows (make-hash-table :test 'eq))
          (rounded-ui-grow-child-frames t)
          (state (make-rounded-ui--state :origin '(0 . 0))))
      (puthash window state rounded-ui--windows)
      (cl-letf (((symbol-function 'rounded-ui--input-line-y)
                 (lambda (_) (ert-fail "Unexpected input position lookup"))))
        (dolist (y '(0 -10))
          (setf (rounded-ui--state-origin state) (cons 0 y)
                (rounded-ui--state-placed state) nil)
          (rounded-ui--anchor window (list (list window)))
          (should (equal (rounded-ui--state-placed state) '(0 . 0))))))))

(ert-deftest rounded-ui-popup-resize-skips-overlay-check ()
  "Invalidate cached height before inspecting overlays after a width change."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4)
    (set-window-buffer window (current-buffer))
    (let* ((geometry (make-rounded-ui--geometry
                      :body-width (1+ (window-body-width window t))))
           (key (make-rounded-ui--redraw-key
                 :viewport (rounded-ui--viewport window) :geometry geometry
                 :height (window-body-height window t)))
           (state (make-rounded-ui--state :buffer (current-buffer) :key key)))
      (cl-letf (((symbol-function 'rounded-ui--popup-current-p)
                 (lambda (&rest _) (ert-fail "Unexpected popup check"))))
        (rounded-ui--popup-content-height window state (frame-text-height frame))
        (should-not (rounded-ui--state-key state))))))

(ert-deftest rounded-ui-popup-reuses-overlay-check ()
  "Validate once per stable layout and rebuild missing overlays."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 5)
    (setq-local mode-line-format nil)
    (insert "First\nSecond")
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (let ((state (gethash window rounded-ui--windows))
          (live-p (symbol-function 'rounded-ui--overlays-live-p)))
      (dolist (rounded-ui-grow-child-frames '(t nil))
        (rounded-ui--refresh window nil (list frame))
        (let ((checks 0)
              (overlay (car (rounded-ui--state-overlays state))))
          (cl-letf (((symbol-function 'rounded-ui--overlays-live-p)
                     (lambda (s) (cl-incf checks) (funcall live-p s))))
            (rounded-ui--refresh window nil (list frame)))
          (should (= checks 1))
          (should (overlay-buffer overlay))
          (delete-overlay overlay)
          (rounded-ui--refresh window nil (list frame))
          (should (rounded-ui--state-overlays state))
          (should (rounded-ui--overlays-live-p state)))))))

(defun rounded-ui-test--minibuffer-popup (with-icomplete)
  "Check the last candidate, optionally WITH-ICOMPLETE still active."
  (rounded-ui-test--with-popup (frame window 30 3)
    (let ((height (frame-char-height frame))
          (margins (window-margins (minibuffer-window)))
          (window-min-height 1)
          (icomplete-vertical-mode with-icomplete)
          (icomplete-overlay nil)
          (placeholder (propertize " \n" 'cursor t))
          last-row active-margins body-height restored)
      (minibuffer-with-setup-hook
          (lambda ()
            (setq-local truncate-lines t mode-line-format nil)
            (when with-icomplete
              (setq icomplete-overlay (make-overlay (point-min) (point-max)))
              (overlay-put icomplete-overlay 'after-string placeholder))
            (overlay-put (make-overlay (point-max) (point-max)) 'before-string
                         (concat (propertize " " 'cursor t) "\nFirst\nLast\n"))
            (set-window-buffer window (current-buffer))
            (set-frame-height frame (* 3 height) nil t)
            (rounded-ui-mode 1)
            (rounded-ui-test--wait-for-layout)
            (setq active-margins (window-margins (active-minibuffer-window))
                  body-height (window-body-height window t)
                  last-row (posn-at-x-y (* 3 (frame-char-width frame))
                                        (1- body-height) window)
                  unread-command-events (list 13))
            (when with-icomplete
              (rounded-ui-mode -1)
              (setq restored (and (eq (overlay-buffer icomplete-overlay) (current-buffer))
                                  (null (overlay-get icomplete-overlay 'window))
                                  (eq (overlay-get icomplete-overlay 'after-string)
                                      placeholder)))
              (delete-overlay icomplete-overlay)))
        (read-from-minibuffer "Choose: "))
      (when with-icomplete (should restored))
      (should (equal active-margins margins))
      (should (posn-string last-row))
      (pcase-let ((`(,text . ,index) (posn-string last-row)))
        (let ((start (string-match "Last" text)))
          (should start)
          (should (<= start index (+ start 3)))))
      (should (> body-height (* 3 height))))))

(ert-deftest rounded-ui-minibuffer-popup ()
  "Keep the last overlay candidate fully visible above the popup border."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--minibuffer-popup nil))

(ert-deftest rounded-ui-minibuffer-popup-with-icomplete ()
  "Keep popup candidates visible when disabling Fido left Icomplete active."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--minibuffer-popup t))

(ert-deftest rounded-ui-minibuffer-popup-refit ()
  "Keep the size used to position a minibuffer popup stable on first input."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4)
    (let (initial refitted)
      (cl-flet ((fit ()
                  (fit-frame-to-buffer-1 frame 4 4 30 30)
                  (cons (frame-pixel-width frame) (frame-pixel-height frame))))
        (minibuffer-with-setup-hook
            (lambda ()
              (setq-local truncate-lines t mode-line-format nil)
              (set-window-buffer window (current-buffer))
              (redisplay t)
              (setq initial (fit))
              (rounded-ui-mode 1)
              (rounded-ui-test--wait-for-layout)
              (insert "l")
              (setq refitted (fit)
                    unread-command-events (list 13)))
          (read-from-minibuffer "M-x ")))
      (should (equal refitted initial)))))

(ert-deftest rounded-ui-popup-border-refresh ()
  "Hide the square border again when a popup resets it on input."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4 (child-frame-border-width . 2))
    (set-window-buffer window (current-buffer))
    (set-face-background 'child-frame-border "gray50" frame)
    (rounded-ui-mode 1)
    (let ((blended (face-background 'child-frame-border frame)))
      (should-not (equal blended "gray50"))
      (set-face-background 'child-frame-border "gray50" frame)
      (rounded-ui--sync)
      (should (equal blended (face-background 'child-frame-border frame))))
    (rounded-ui-mode -1)
    (should (equal "gray50" (face-background 'child-frame-border frame)))))

(ert-deftest rounded-ui-popup-preserves-row-heights ()
  "Leave room for the inline bottom edge after newline-ended candidates."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 3)
    (setq-local mode-line-format nil truncate-lines t)
    (insert "First\nSecond\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (let ((window-min-height 1)
          (height (frame-char-height frame)))
      (set-frame-height frame (* 3 height) nil t)
      (redisplay t)
      (rounded-ui-mode 1)
      (let* ((rows (should (rounded-ui-test--wait-for-layout
                            (lambda () (window-lines-pixel-dimensions window)))))
             (geometry (rounded-ui--measure window))
             (edge (rounded-ui--geometry-edge-height geometry)))
        (should (equal (mapcar #'cdr (seq-take rows 4))
                       (cl-loop for i from 0 to 3 collect (+ edge (* i height)))))
        (should (= (+ (cdr (nth 3 rows)) edge) (window-body-height window t)))
        (should (posn-image
                 (posn-at-x-y (/ (window-pixel-width window) 2)
                              (1- (window-body-height window t)) window t)))))))

(ert-deftest rounded-ui-popup ()
  "Grow a full popup for its borders and restore its size on disable."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame window 30 3)
    (setq-local mode-line-format nil)
    (setq-local truncate-lines t)
    (insert "First\nSecond\nThird")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (redisplay t)

    (let ((window-min-height 1))
      (set-frame-size frame (frame-text-width frame)
                      (* 3 (frame-char-height frame)) t))

    (let ((margins (window-margins window))
          (fringes (window-fringes window))
          (body (window-body-width window t))
          (size (rounded-ui--size frame)))
      (rounded-ui-mode 1)
      (redisplay t)

      (let ((origin (frame-position frame)))
        (dolist (rounded-ui-child-radius '(6 3 8 6))
          (rounded-ui--sync)
          (redisplay t)
          (let ((edge (min (frame-char-width frame) (1+ rounded-ui-child-radius))))
            (should (= (frame-text-height frame) (+ (cdr size) (* 2 edge))))
            (should (= body (window-body-width window t)))
            (should (equal origin (frame-position frame))))))
      (should (equal (buffer-string) "First\nSecond\nThird"))
      (should (gethash window rounded-ui--windows))

      (rounded-ui-mode -1)
      (should-not (car (overlay-lists)))
      (should-not (cdr (overlay-lists)))
      (should (equal size (rounded-ui--size frame)))
      (should (equal margins (window-margins window)))
      (should (equal fringes (window-fringes window))))))

(ert-deftest rounded-ui-popup-reset-margins ()
  "Keep the outline when a popup clears both candidate margins."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame main 30 3 (left-fringe . 0) (right-fringe . 0)
                                 (vertical-scroll-bars . nil))
    (setq-local mode-line-format nil truncate-lines t)
    (insert "elsp\nelsewhere\nelsrdmecollapse")
    (set-window-buffer main (current-buffer))
    (rounded-ui-mode 1)
    (rounded-ui-test--wait-for-layout)
    (should (equal (window-margins main) '(1 . 1)))
    (let ((state (gethash main rounded-ui--windows)))
      (should state)
      (rounded-ui--sync)
      (should (eq state (gethash main rounded-ui--windows)))
      (set-window-margins main 0 0)
      (rounded-ui--sync)
      (should-not (eq state (gethash main rounded-ui--windows))))
    (rounded-ui-test--wait-for-layout)
    (should (equal (window-fringes main) '(1 1 nil nil)))
    (should (> (window-header-line-height main) 0))
    (should (> (window-mode-line-height main) 0))
    (should (equal (window-margins main) '(nil . nil)))))

(ert-deftest rounded-ui-popup-line-height-change ()
  "Refresh text layout without invalidating unchanged popup edges."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 26 8)
    (set-window-buffer window (current-buffer))
    (should (equal (rounded-ui--popup-target frame) (cons window nil)))
    (let ((height 20))
      (cl-letf (((symbol-function 'frame-char-height) (lambda (&optional _) height)))
        (let ((geometry (rounded-ui--measure window))
              (viewport (rounded-ui--viewport window)))
          (setq height 21)
          (should (equal geometry (rounded-ui--measure window)))
          (should-not (equal viewport (rounded-ui--viewport window))))))))

(ert-deftest rounded-ui-popup-narrow-side ()
  "Share the outline with a two-column scrollbar on either side."
  (skip-unless (rounded-ui-test--svg-display-p))
  (dolist (direction '(left right))
    (rounded-ui-test--with-popup (frame main 26 8 (left-fringe . 0) (right-fringe . 0)
                                   (vertical-scroll-bars . nil))
      (setq-local mode-line-format nil truncate-lines t)
      (insert "one\ntwo\nthree")
      (set-window-buffer main (current-buffer))
      (with-temp-buffer
        (setq-local mode-line-format nil)
        (insert (propertize " " 'display '(space :align-to right-fringe :height 2)))
        (let* ((window-min-width 2)
               (bar (current-buffer))
               (height (frame-text-height frame))
               (side (with-selected-frame frame
                       (display-buffer-in-side-window
                        bar `((side . ,direction) (window-width . 2)))))
               (width (window-pixel-width side))
               (preserved (progn
                            (when (eq direction 'right)
                              (window-preserve-size side nil t))
                            (window-parameter side 'window-preserved-size)))
               (border (face-attribute 'vertical-border :foreground frame))
               (box (face-attribute 'mode-line-inactive :box frame))
               (left (if (eq direction 'left) side main))
               (right (if (eq direction 'right) side main)))
          (rounded-ui-mode 1)
          (rounded-ui-test--wait-for-layout)
          (should (equal (rounded-ui--popup-target frame) (cons main side)))
          (should (equal (window-fringes left) '(1 0 nil nil)))
          (should (equal (window-fringes right) '(0 1 nil nil)))
          (should (= (window-body-width side t) width))
          (should (equal (face-foreground 'vertical-border frame)
                         (rounded-ui--svg-color (face-background 'default frame t) frame)))
          (should-not (face-attribute 'mode-line-inactive :box frame))
          (let ((footer (window-parameter side 'mode-line-format)))
            (rounded-ui--sync)
            (should (eq footer (window-parameter side 'mode-line-format))))
          (dolist (w (list main side))
            (should (> (window-header-line-height w) 0))
            (should (> (window-mode-line-height w) 0))
            (should (= height (window-body-height w t))))
          (let ((expanded (frame-text-height frame)))
            (set-frame-width frame (+ (frame-text-width frame) 20) nil t)
            (rounded-ui-test--wait-for-layout)
            (should (= (window-body-width side t) width))
            (should (= expanded (frame-text-height frame))))
          (set-window-parameter side 'header-line-format "Owner")
          (rounded-ui--sync)
          (rounded-ui-test--wait-for-layout)
          (should (equal (window-parameter side 'header-line-format) "Owner"))
          (should-not (window-parameter main 'mode-line-format))
          (set-window-parameter side 'header-line-format nil)
          (rounded-ui-mode -1)
          (should (equal border (face-attribute 'vertical-border :foreground frame)))
          (should (equal box (face-attribute 'mode-line-inactive :box frame)))
          (should (= (window-pixel-width side) width))
          (should (eq (window-parameter side 'window-preserved-size) preserved))
          (should (= (frame-text-height frame) height))
          (dolist (w (list main side))
            (should-not (window-parameter w 'header-line-format))
            (should-not (window-parameter w 'mode-line-format))
            (should (equal (window-fringes w) '(0 0 nil nil))))
          (rounded-ui-mode 1)
          (delete-window side)
          (rounded-ui-test--wait-for-layout)
          (should (equal (window-fringes main) '(1 1 nil nil)))
          (rounded-ui-mode -1)
          (should (= (frame-text-height frame) height)))))))

(ert-deftest rounded-ui-popup-rejects-unrelated-splits ()
  "Keep ordinary splits and wide side windows out of popup decoration."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame main 30 8)
    (set-window-buffer main (current-buffer))
    (let ((other (split-window main nil 'right)))
      (should-not (rounded-ui--popup-target frame))
      (delete-window other))
    (with-temp-buffer
      (let ((bar (current-buffer)))
        (with-selected-frame frame
          (display-buffer-in-side-window bar '((side . right) (window-width . 8)))))
      (should-not (rounded-ui--popup-target frame)))))

(ert-deftest rounded-ui-popup-truncated-menu ()
  "A delayed neighbor can truncate the last candidate without adding a row."
  (skip-unless (and (rounded-ui-test--svg-display-p) (> (frame-width) 55)))
  (rounded-ui-test--with-popup (frame window 20 4)
    (setq-local mode-line-format nil truncate-lines t)
    (insert "One\nTwo\nThree\n" (make-string 20 ?x) "\n")
    (goto-char (point-min))
    (set-window-buffer window (current-buffer))
    (set-frame-position frame 0 0)
    (let ((right (frame-pixel-width frame)))
      (rounded-ui-mode 1)
      (rounded-ui-test--wait-for-layout)
      (should (> (frame-pixel-width frame) right))
      (let ((height (frame-text-height frame)))
        (rounded-ui-test--with-popup (peer doc 20 4 (visibility . nil))
          (set-window-buffer doc (current-buffer))
          (set-frame-position peer right 0)
          (make-frame-visible peer)
          (rounded-ui-test--wait-for-layout)
          (should (= (frame-pixel-width frame) right))
          (should (= (frame-text-height frame) height)))))))

(ert-deftest rounded-ui-popup-wrap-after-margins ()
  "Keep a fitted line on one row after adding margins."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 3)
    (setq-local mode-line-format nil truncate-lines nil)
    (insert (make-string (1- (window-body-width window)) ?x))
    (goto-char (point-min))
    (set-window-buffer window (current-buffer))
    (let ((window-min-height 1)
          (height (frame-char-height frame)))
      (set-frame-height frame height nil t)
      (rounded-ui-mode 1)
      (rounded-ui-test--wait-for-layout)
      (should (= (cadr (pos-visible-in-window-p (point-min) window t))
                 (cadr (pos-visible-in-window-p (1- (point-max)) window t))))
      (should (pcase (pos-visible-in-window-p (1- (point-max)) window t)
                (`(,_ ,_) t)))
      (rounded-ui-mode -1)
      (should (= height (frame-text-height frame))))))

(ert-deftest rounded-ui-popup-documentation-at-end ()
  "Keep a newly fitted company-box style document visible with point at end."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 3 (visibility . nil))
    (setq-local mode-line-format nil truncate-lines nil)
    (insert "demo-function-13 details")
    (rounded-ui-mode 1)
    (set-window-buffer window (current-buffer))
    (pcase-let ((`(,width . ,height) (window-text-pixel-size window nil nil 10000 10000))
                (window-min-height 1))
      (set-frame-size frame width height t))
    (make-frame-visible frame)
    (rounded-ui-test--wait-for-layout)
    (should (= (window-start window) (point-min)))
    (should (pos-visible-in-window-p (point-min) window))
    (should (pos-visible-in-window-p (1- (point-max)) window))))

(ert-deftest rounded-ui-popup-remeasured-wrapped-text ()
  "Show the entire last line when a popup owner refits replacement text."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 3)
    (setq-local mode-line-format nil truncate-lines nil)
    (insert "Short")
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (let ((window-min-height 1))
      (dotimes (_ 2)
        (erase-buffer)
        (insert (make-string 45 ?x))
        (goto-char (point-min))
        (let ((size (window-text-pixel-size window nil nil nil nil t)))
          (set-frame-height frame (cdr size) nil t))
        (rounded-ui-test--wait-for-layout)
        (should (pcase (pos-visible-in-window-p (1- (point-max)) window t)
                  (`(,_ ,_) t)))))))

(ert-deftest rounded-ui-popup-variable-height-doc ()
  "Show the last word of a refitted document with small spacer lines."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4)
    (setq-local mode-line-format nil truncate-lines nil
                line-prefix '(space :height (1) :width 1)
                wrap-prefix line-prefix)
    (set-window-buffer window (current-buffer))
    (let ((window-min-height 1)
          (spacer (propertize "\n" 'face '(:height 0.3)))
          (width (frame-text-width frame)))
      (dolist (text (list (make-string 28 ?x) "Short" (make-string 28 ?x)))
        (erase-buffer)
        (setq-local header-line-format (and (equal text "Short") "Header"))
        (insert spacer text "\nLast" spacer spacer)
        (goto-char (point-min))
        (let ((size (window-text-pixel-size window nil nil width nil t)))
          (set-frame-height frame (cdr size) nil t))
        (unless rounded-ui-mode (rounded-ui-mode 1))
        (rounded-ui-test--wait-for-layout)
        (should (pcase (pos-visible-in-window-p (- (point-max) 3) window t)
                  (`(,_ ,_) t)))))))

(ert-deftest rounded-ui-popup-prefixed-border ()
  "Keep the border continuous across indented wraps and short spacer rows."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup
      (frame window 32 6 (left-fringe . 0) (right-fringe . 0)
             (vertical-scroll-bars . nil))
    (setq-local mode-line-format nil truncate-lines nil
                line-prefix '(space :height (1) :width 1)
                wrap-prefix line-prefix)
    (let ((spacer (propertize "\n" 'face '(:height 0.3)))
          (window-min-height 1))
      (insert spacer "Title\n" spacer (make-string 30 ?x) "\n" spacer
              "Reference" spacer spacer)
      (goto-char (point-min))
      (set-window-buffer window (current-buffer))
      (set-frame-height frame (cdr (window-text-pixel-size window)) nil t)
      (rounded-ui-mode 1)
      (rounded-ui-test--wait-for-layout)
      (let ((column (frame-char-width frame))
            (edge (window-mode-line-height window)))
        (should (posn-image (posn-at-x-y (1+ column) 0 window t)))
        (should (= column (car (pos-visible-in-window-p (point-min) window t))))
        (dolist (x (list 0 (1- (window-pixel-width window))))
          (cl-loop for y from edge below (window-body-height window t)
                   do (should (posn-string (posn-at-x-y x y window t)))))))))

(ert-deftest rounded-ui-reopen-popup ()
  "Redraw both sides of a reopened popup as its line prefix changes."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup
      (frame window 30 4 (vertical-scroll-bars . nil))
    (setq-local mode-line-format nil)
    (insert "First\nSecond\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))

    (rounded-ui-mode 1)
    (redisplay t)
    (redisplay t)

    (dotimes (i 3)
      (when (zerop i) (make-frame-invisible frame))
      (setq-local line-prefix (and (= i 1) "> "))
      (with-silent-modifications
        (delete-region (point-min) (point-max))
        (insert "Alpha\nBravo\nCharlie\n")
        (goto-char 1))

      (make-frame-visible frame)
      (redisplay t)

      (should (cl-some (lambda (overlay) (overlay-get overlay 'after-string))
                       (overlays-in (point-max) (point-max))))
      (forward-line 1)
      (let* ((xy (posn-x-y (posn-at-point (point) window)))
             (y (cdr xy)))
        (should (eq (> (car xy) 0) (= i 1)))
        (dolist (x (list 0 (1- (window-pixel-width window))))
          (pcase-let ((`(,str . ,index)
                       (posn-string (posn-at-x-y x y window t))))
            (should (equal (plist-get (get-text-property index 'face str)
                                      :background)
                           (rounded-ui--geometry-color
                            (rounded-ui--measure window))))))))))

(ert-deftest rounded-ui-popup-prefix-changes ()
  "Honor new line and wrap prefixes on redisplay without a text edit."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 6)
    (setq-local mode-line-format nil truncate-lines nil word-wrap nil)
    (insert "First\n" (make-string 42 ?x) "\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (redisplay t)
    (cl-flet ((second-line-x (row)
                (save-excursion
                  (forward-line 1)
                  (vertical-motion row window)
                  (car (posn-x-y (posn-at-point (point) window))))))
      (should (zerop (second-line-x 0)))
      (setq-local line-prefix "> ")
      (redisplay t)
      (should (> (second-line-x 0) 0))
      (should (zerop (second-line-x 1)))
      (setq-local wrap-prefix "  ")
      (redisplay t)
      (should (> (second-line-x 1) 0))
      (setq-local line-prefix nil wrap-prefix nil)
      (redisplay t)
      (should (zerop (second-line-x 0)))
      (should (zerop (second-line-x 1))))))

(ert-deftest rounded-ui-popup-text-wrap-prefix ()
  "Preserve indentation on a wrapped line with a local text property."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 7)
    (setq-local mode-line-format nil truncate-lines nil word-wrap nil)
    (insert "First\n" (make-string 42 ?x) "\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (let ((second (pos-bol 2))
          (third (pos-bol 3)))
      (cl-flet ((wrap-x ()
                  (redisplay t)
                  (save-excursion
                    (goto-char second)
                    (vertical-motion 1 window)
                    (car (posn-x-y (posn-at-point (point) window))))))
        (put-text-property second third 'wrap-prefix "    ")
        (let ((indent (wrap-x)))
          (should (> indent 0))
          (rounded-ui-mode 1)
          (should (= (wrap-x) indent))
          (should (get-char-property third 'wrap-prefix window))
          (remove-text-properties second third '(wrap-prefix nil))
          (should (zerop (wrap-x)))
          (put-text-property second third 'wrap-prefix "    ")
          (should (= (wrap-x) indent)))))))

(ert-deftest rounded-ui-popup-removed-wrap-overlay ()
  "Resume the margin rule when another package removes its wrap prefix."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 7)
    (setq-local mode-line-format nil truncate-lines nil word-wrap nil)
    (insert "First\n" (make-string 42 ?x) "\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (let ((prefix (make-overlay (pos-bol 2) (pos-bol 3))))
      (overlay-put prefix 'wrap-prefix "    ")
      (rounded-ui-mode 1)
      (redisplay t)
      (cl-flet ((continuation ()
                  (save-excursion
                    (forward-line 1)
                    (vertical-motion 1 window)
                    (posn-x-y (posn-at-point (point) window)))))
        (should (> (car (continuation)) 0))
        (delete-overlay prefix)
        (redisplay t)
        (pcase-let ((`(,x . ,y) (continuation)))
          (should (zerop x))
          (should (posn-string (posn-at-x-y 0 y window t))))))))

(ert-deftest rounded-ui-popup-moved-wrap-overlay ()
  "Follow a wrap prefix as its owner moves it and changes its bounds."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 7)
    (setq-local mode-line-format nil truncate-lines nil word-wrap nil)
    (insert (make-string 42 ?x) "\n" (make-string 42 ?y) "\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (let* ((second (pos-bol 2))
           (prefix (make-overlay second (point-max))))
      (overlay-put prefix 'wrap-prefix "    ")
      (rounded-ui-mode 1)
      (cl-flet ((check-row (start indented)
                  (save-excursion
                    (goto-char start)
                    (vertical-motion 1 window)
                    (pcase-let ((`(,x . ,y) (posn-x-y (posn-at-point (point) window))))
                      (if indented
                          (should (> x 0))
                        (should (zerop x))
                        (should (posn-string (posn-at-x-y 0 y window t))))))))
        (redisplay t)
        (check-row second t)
        (move-overlay prefix (point-min) second)
        (redisplay t)
        (check-row second nil)
        (check-row (point-min) t)
        (move-overlay prefix (point-min) (point-max))
        (redisplay t)
        (check-row second t)
        (move-overlay prefix second (point-max))
        (redisplay t)
        (check-row (point-min) nil)
        (rounded-ui-mode -1)
        (should (eq (overlay-buffer prefix) (current-buffer)))))))

(ert-deftest rounded-ui-popup-deleted-overlays ()
  "Recreate the border after a popup owner clears its overlays."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 6)
    (setq-local mode-line-format nil)
    (insert "First\nSecond\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (let* ((second (pos-bol 2))
           (position (posn-x-y (posn-at-point second window))))
      (should position)
      (remove-overlays)
      (rounded-ui--sync)
      (redisplay t)
      (should (equal position (posn-x-y (posn-at-point second window))))
      (let ((side (get-char-property second 'line-prefix window)))
        (should side)
        (remove-overlays (point-min) (point-max) 'line-prefix side))
      (redisplay t)
      (should (get-char-property second 'line-prefix window)))))

(ert-deftest rounded-ui-popup-text-prefix-changes ()
  "Show and remove a per-line prefix without editing popup text."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 6)
    (setq-local mode-line-format nil)
    (insert "First\nSecond\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (redisplay t)
    (let ((second (pos-bol 2))
          (third (pos-bol 3)))
      (should (zerop (car (posn-x-y (posn-at-point second window)))))
      (put-text-property second third 'line-prefix "> ")
      (redisplay t)
      (should (> (car (posn-x-y (posn-at-point second window))) 0))
      (should (zerop (car (posn-x-y (posn-at-point third window)))))
      (remove-text-properties second third '(line-prefix nil))
      (redisplay t)
      (should (zerop (car (posn-x-y (posn-at-point second window))))))))

(ert-deftest rounded-ui-popup-narrowing ()
  "Move the bottom decoration with the accessible end of the popup."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 6)
    (setq-local mode-line-format nil truncate-lines nil)
    (insert "First\nSecond\nThird\n")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (redisplay t)
    (let* ((third (pos-bol 3))
           (position (posn-x-y (posn-at-point third window))))
      (should position)
      (narrow-to-region (point-min) third)
      (redisplay t)
      (should (cl-some (lambda (o) (overlay-get o 'after-string))
                       (overlays-in (point-max) (point-max))))
      (widen)
      (redisplay t)
      (should (equal position (posn-x-y (posn-at-point third window)))))))

(ert-deftest rounded-ui-preserves-popup-margins ()
  "Add a column only on the side without a margin and restore it on disable."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4)
    (set-window-buffer window (current-buffer))
    (set-window-margins window 3 0)
    (let ((body (window-body-width window t)))
      (rounded-ui-mode 1)
      (should (= body (window-body-width window t))))
    (should (equal (window-margins window) '(3 . 1)))
    (rounded-ui-mode -1)
    (should (equal (window-margins window) '(3 . nil)))))

(ert-deftest rounded-ui-popup-owner-width ()
  "Use the latest owner width and respect the parent's right edge."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4)
    (set-window-buffer window (current-buffer))
    (let ((width (frame-text-width frame))
          (column (frame-char-width frame)))
      (set-frame-position frame (- (frame-pixel-width (frame-parent frame))
                                   (frame-pixel-width frame)) 0)
      (rounded-ui-mode 1)
      (should (= width (frame-text-width frame)))
      (set-frame-position frame 0 0)
      (set-frame-width frame (+ width column) nil t)
      (rounded-ui--sync)
      (rounded-ui--sync)
      (should (= (+ width (* 3 column)) (frame-text-width frame)))
      (let ((rounded-ui-grow-child-frames nil))
        (rounded-ui--sync)
        (should (= (+ width column) (frame-text-width frame))))
      (rounded-ui--sync)
      (should (= (+ width (* 3 column)) (frame-text-width frame)))
      (rounded-ui-mode -1)
      (should (= (+ width column) (frame-text-width frame)))
      (let ((rounded-ui-grow-child-frames nil))
        (rounded-ui-mode 1)
        (should (= (+ width column) (frame-text-width frame)))))))

(ert-deftest rounded-ui-popup-margin-changes ()
  "Keep later popup margins and release only columns reserved by the mode."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 4)
    (set-window-buffer window (current-buffer))
    (set-window-margins window 3 0)
    (rounded-ui-mode 1)
    (should (equal (window-margins window) '(3 . 1)))
    (set-window-margins window 4 2)
    (rounded-ui--sync)
    (should (equal (window-margins window) '(4 . 2)))
    (rounded-ui-mode -1)
    (should (equal (window-margins window) '(4 . 2)))
    (set-window-margins window 3 0)
    (rounded-ui-mode 1)
    (set-window-margins window 4 1)
    (rounded-ui--sync)
    (rounded-ui-mode -1)
    (should (equal (window-margins window) '(4 . nil)))
    (rounded-ui-mode 1)
    (set-window-margins window 5 1)
    (rounded-ui-mode -1)
    (should (equal (window-margins window) '(5 . nil)))))

(ert-deftest rounded-ui-preserves-popup-fringes ()
  "Preserve body width, fringe widths and the existing fringe marker."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame window 30 4)
    (setq-local mode-line-format nil)
    (insert "First\nSecond\nThird\nFourth")
    (put-text-property 1 2 'display
                       '(right-fringe right-triangle highlight))
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (set-window-fringes window 4 7 t t)
    (redisplay t)

    (let ((original (window-fringes window))
          (width (window-body-width window t)))
      (rounded-ui-mode 1)
      (redisplay t)

      (should (= (car (window-fringes window)) 4))
      (should (= (cadr (window-fringes window)) 7))
      (should (nth 3 (window-fringes window)))
      (should (equal (get-char-property 1 'display window)
                     '(right-fringe right-triangle highlight)))
      (should (= (window-body-width window t) width))

      (rounded-ui-mode -1)
      (should (equal original (window-fringes window))))))

(ert-deftest rounded-ui-popup-fringe-changes ()
  "Restore the latest external fringe settings after multiple refreshes."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 6)
    (set-window-buffer window (current-buffer))
    (set-window-fringes window 4 7 t t)
    (rounded-ui-mode 1)
    (set-window-fringes window 8 12 t t)
    (rounded-ui--sync)
    (should (equal (window-fringes window) '(8 12 nil t)))
    (rounded-ui--sync)
    (rounded-ui-mode -1)
    (should (equal (window-fringes window) '(8 12 t t)))))

(ert-deftest rounded-ui-fixed-bottom-for-exact-fit-help ()
  "Fit the footer below the last line of help text."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame window 56 10)
    (setq-local mode-line-format nil truncate-lines nil word-wrap t)
    (insert (make-string 9 ?\n)
            (propertize "See the manual." 'face 'link))
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (redisplay t)

    (rounded-ui-mode 1)
    (redisplay t)

    (let ((edge (min 7 (frame-char-width frame))))
      (should (= (window-mode-line-height window) edge))
      (should (= (window-body-height window t)
                 (+ (* 10 (frame-char-height frame)) edge))))

    (rounded-ui-mode -1)
    (should-not (window-parameter window 'mode-line-format))))

(ert-deftest rounded-ui-lazy-bottom-row ()
  "Render the inline bottom once when a fixed footer goes away."
  (let ((state (make-rounded-ui--state :footer '(fixed)))
        (geometry (make-rounded-ui--geometry :edge-height 5))
        calls)
    (cl-letf (((symbol-function 'rounded-ui--row)
               (lambda (_geometry part)
                 (push part calls)
                 (symbol-name part))))
      (rounded-ui--border-rows state geometry)
      (should (equal calls '(side top)))
      (setf (rounded-ui--state-footer state) nil)
      (should (equal (nth 2 (rounded-ui--border-rows state geometry)) "bottom"))
      (rounded-ui--border-rows state geometry)
      (should (equal calls '(bottom side top))))))

(ert-deftest rounded-ui-popup-switches-footer ()
  "Update the footer when wrapping changes without editing the buffer."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 56 10)
    (setq-local mode-line-format nil truncate-lines nil)
    (insert (make-string 9 ?\n) "Last line")
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (redisplay t)
    (rounded-ui-mode 1)
    (redisplay t)
    (should (= (window-mode-line-height window) (min 7 (frame-char-width frame))))

    (setq-local truncate-lines t)
    (rounded-ui--sync)
    (redisplay t)
    (should-not (window-parameter window 'mode-line-format))
    (should (zerop (window-mode-line-height window)))

    (setq-local truncate-lines nil)
    (rounded-ui--sync)
    (redisplay t)
    (should (= (window-mode-line-height window) (min 7 (frame-char-width frame))))

    (let ((replacement (list "New mode line")))
      (set-window-parameter window 'mode-line-format replacement)
      (setq-local truncate-lines t)
      (rounded-ui--sync)
      (rounded-ui-mode -1)
      (should (eq replacement (window-parameter window 'mode-line-format))))))

(ert-deftest rounded-ui-popup-window-mode-line-removal ()
  "Restore the footer on redisplay after a window mode line is removed."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 6)
    (setq-local mode-line-format nil truncate-lines nil)
    (insert "Popup")
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (let ((height (window-mode-line-height window))
          (status (list "Status")))
      (should (> height 0))
      (set-window-parameter window 'mode-line-format status)
      (rounded-ui--sync)
      (redisplay t)
      (should (eq status (window-parameter window 'mode-line-format)))
      (set-window-parameter window 'mode-line-format nil)
      (redisplay t)
      (should (window-parameter window 'mode-line-format))
      (should (= height (window-mode-line-height window)))
      (rounded-ui-mode -1)
      (should-not (window-parameter window 'mode-line-format)))))

(ert-deftest rounded-ui-popup-mode-line-changes ()
  "Yield the footer to a new buffer mode line and reclaim it when removed."
  (skip-unless (rounded-ui-test--svg-display-p))
  (rounded-ui-test--with-popup (frame window 30 6)
    (setq-local mode-line-format nil truncate-lines nil)
    (insert "Popup")
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (redisplay t)
    (should (window-parameter window 'mode-line-format))
    (setq-local mode-line-format '("Package status"))
    (redisplay t)
    (should-not (window-parameter window 'mode-line-format))
    (should (equal (car (posn-string
                         (posn-at-x-y 5 (- (window-pixel-height window) 2) window t)))
                   "Package status"))
    (setq-local mode-line-format nil)
    (redisplay t)
    (should (window-parameter window 'mode-line-format))))

(ert-deftest rounded-ui-popup-footer-box ()
  "A mode line box must not clip the right corner of a fixed footer."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (fboundp 'x-export-frames)))
  (rounded-ui-test--with-popup (frame window 32 6)
    (setq-local mode-line-format nil truncate-lines nil cursor-type nil)
    (insert "Reference")
    (set-window-buffer window (current-buffer))
    (rounded-ui-mode 1)
    (let (plain)
      (dolist (box '(nil (:line-width 1)))
        (dolist (face '(mode-line mode-line-active mode-line-inactive))
          (set-face-attribute face frame :box box))
        (rounded-ui-test--wait-for-layout)
        (should (> (window-mode-line-height window) 0))
        (let ((render (secure-hash 'sha256 (x-export-frames frame 'png))))
          (if box (should (equal plain render))
            (setq plain render)))))))

(ert-deftest rounded-ui-fixed-popup-bottom ()
  "Keep the popup footer and window height stable while scrolling."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame window 32 8)
    (setq-local mode-line-format nil)
    (dotimes (n 30) (insert (format "Line %d\n" n)))
    (goto-char 1)
    (set-window-buffer window (current-buffer))
    (redisplay t)

    (let ((height (window-pixel-height window)))
      (rounded-ui-mode 1)
      (redisplay t)

      (let ((line (window-parameter window 'mode-line-format)))
        (should line)
        (should (= (window-mode-line-height window) (min 7 (frame-char-width frame))))

        (forward-line 27)
        (set-window-point window (point))
        (set-window-start window (point))
        (redisplay t)

        (should (> (window-start window) 1))
        (should (eq line (window-parameter window 'mode-line-format)))
        (should (= height (window-pixel-height window)))
        (should (cl-some (lambda (overlay) (overlay-get overlay 'after-string))
                         (overlays-in (point-max) (point-max)))))

      (rounded-ui-mode -1)
      (should-not (window-parameter window 'mode-line-format)))))

;;;; Placement

(defun rounded-ui-test--popup-pair (layout)
  "Check LAYOUT above the minibuffer and restore both popup positions.
Use `stacked' for vertically adjacent popups, `side-by-side' for
equal heights or `bottom' for bottom-aligned popups of different heights."
  (let ((parent (selected-frame))
        (beside (not (eq layout 'stacked)))
        frames buffers positions initial-bottoms edges limit restored gap)
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (run-at-time
               0.15 nil
               (lambda ()
                 (setq limit
                       (cadr (window-pixel-edges (active-minibuffer-window))))

                 (dotimes (i 2)
                   (let* ((tall (and (eq layout 'bottom) (zerop i)))
                          (rows (cond (tall 6) ((or beside (= i 1)) 3) (t 7)))
                          (top (- limit (* rows (frame-char-height))))
                          (x (if (and beside (zerop i))
                                 (+ 20 (* 20 (frame-char-width)))
                               20))
                          (frame
                           (make-frame `((parent-frame . ,parent)
                                         (top . ,top)
                                         (left . ,x) (width . 20)
                                         (height . ,(if tall 6 3))
                                         (minibuffer . nil)
                                         (no-accept-focus . t))))
                          (buffer (generate-new-buffer " *rounded-test*")))
                     (push frame frames)
                     (push buffer buffers)
                     (with-current-buffer buffer
                       (setq-local mode-line-format nil)
                       (insert "First\nSecond\nThird")
                       (when tall (insert "\nFourth\nFifth\nSixth"))
                       (goto-char 1))
                     (set-window-buffer (frame-root-window frame) buffer)))

                 (let ((left (car frames)) (right (cadr frames)))
                   (set-frame-position left 20
                                       (- limit (frame-pixel-height left)))
                   (set-frame-position right
                                       (if beside
                                           (+ 20 (frame-pixel-width left))
                                         20)
                                       (- limit (frame-pixel-height right)
                                          (if beside 0
                                            (frame-pixel-height left)))))

                 (setq positions (mapcar #'frame-position frames))
                 (rounded-ui-mode 1)
                 (when (eq layout 'bottom)
                   (setq initial-bottoms
                         (mapcar (lambda (frame)
                                   (+ (cdr (frame-position frame))
                                      (frame-pixel-height frame)))
                                 frames)))))

              (run-at-time
               0.45 nil
               (lambda ()
                 (setq gap (- (car (frame-position (cadr frames)))
                              (car (frame-position (car frames)))
                              (frame-pixel-width (car frames))))
                 (setq edges
                       (mapcar (lambda (frame)
                                 (let ((top (cdr (frame-position frame))))
                                   (cons top
                                         (+ top (frame-pixel-height frame)))))
                               frames))

                 (rounded-ui-mode -1)
                 (setq restored (mapcar #'frame-position frames)
                       unread-command-events '(13)))))
          (read-from-minibuffer "Eval: "))
      (rounded-ui-mode -1)
      (mapc #'delete-frame frames)
      (mapc #'kill-buffer buffers))

    (should (= 2 (length edges)))
    (should (<= (cdar edges) limit))
    (if beside
        (progn
          (should (= gap 0))
          (if (eq layout 'bottom)
              (progn
                (should (equal initial-bottoms (list limit limit)))
                (should (= (cdadr edges) (cdar edges))))
            (should (= (caadr edges) (caar edges)))))
      (should (= (caar edges) (cdadr edges))))
    (should (equal positions restored))))

(ert-deftest rounded-ui-stack-above-input ()
  "Keep stacked popups touching above the minibuffer."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-height) 19)))

  (rounded-ui-test--popup-pair 'stacked))

(ert-deftest rounded-ui-side-by-side ()
  "Keep adjacent popups level with no gap between them."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-height) 19) (> (frame-width) 55)))

  (rounded-ui-test--popup-pair 'side-by-side))

(ert-deftest rounded-ui-bottom-aligned ()
  "Align the bottom edges of adjacent popups of different heights."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-height) 19) (> (frame-width) 55)))

  (rounded-ui-test--popup-pair 'bottom))

(ert-deftest rounded-ui-editor-popup-pair ()
  "Keep adjacent editor popups aligned and restore their original positions."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-width) 55) (> (frame-height) 20)))

  (let ((parent (selected-frame)) frames buffers)
    (unwind-protect
        (progn
          (dotimes (i 2)
            (let* ((x (if (zerop i) 20 (+ 20 (frame-pixel-width (car frames)))))
                   (frame (make-frame `((parent-frame . ,parent) (top . 30)
                                        (left . ,x) (width . 20) (height . 4)
                                        (minibuffer . nil)
                                        (no-accept-focus . t))))
                   (buf (generate-new-buffer " *rounded-editor*")))
              (push frame frames)
              (push buf buffers)

              (with-current-buffer buf
                (setq-local mode-line-format nil)
                (insert "Alpha\nBravo\nCharlie\nDelta")
                (when (= i 1) (insert (make-string 20 ?\n)))
                (goto-char 1))
              (set-window-buffer (frame-root-window frame) buf)))
          (redisplay t)

          (let ((origins (mapcar #'frame-position frames))
                (left (cadr frames)) (right (car frames)))
            (rounded-ui-mode 1)
            (redisplay t)

            (should (= (+ (car (frame-position left)) (frame-pixel-width left))
                       (car (frame-position right))))
            (should (= (cdr (frame-position left))
                       (cdr (frame-position right))))

            (rounded-ui-mode -1)
            (should (equal origins (mapcar #'frame-position frames)))))
      (rounded-ui-mode -1)
      (mapc #'delete-frame frames)
      (mapc #'kill-buffer buffers))))

(ert-deftest rounded-ui-preserves-input-below-popup ()
  "Keep the bottom of a growing popup directly above the input row."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-height) 25)))
  (save-window-excursion
    (delete-other-windows)
    (select-window (split-window-below))
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local header-line-format "Edit source")
      (insert (make-string 7 ?\n) "abc")
      (redisplay t)

      (let* ((window (selected-window))
             row
             (child (make-frame `((parent-frame . ,(selected-frame))
                                  (no-accept-focus . t) (minibuffer . nil)
                                  (left . 0) (top . 0)
                                  (width . 20) (height . 4)))))
        (unwind-protect
            (with-temp-buffer
              (setq-local mode-line-format nil)
              (insert "Alpha\nBeta\nGamma\nDelta")
              (goto-char 1)
              (set-window-buffer (frame-root-window child) (current-buffer))
              (redisplay t)

              (let ((position (posn-at-point (window-point window) window)))
                (setq row (+ (cadr (window-inside-pixel-edges window))
                             (cdr (posn-x-y position)))))
              (set-frame-position child 0 (- row (frame-pixel-height child)))

              (let ((origin (frame-position child)))
                (rounded-ui-mode 1)
                (redisplay t)

                (should (= row (+ (cdr (frame-position child))
                                  (frame-pixel-height child))))

                (rounded-ui-mode -1)
                (should (equal origin (frame-position child)))))
          (rounded-ui-mode -1)
          (delete-frame child))))))

(provide 'rounded-ui-test)
;;; rounded-ui-test.el ends here
