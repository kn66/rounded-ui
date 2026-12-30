;;; rounded-ui-window.el --- Ordinary window outlines -*- lexical-binding: t; -*-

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

;; Draw SVG edges in vacant window lines and vertical rules in margins.
;; Round header and mode lines while preserving custom formats and prefixes.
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

(defcustom rounded-ui-header-line-radius 8
  "Top corner radius for header lines in pixels, or nil to leave them alone."
  :type '(choice (const :tag "Disabled" nil) natnum)
  :group 'rounded-ui)

(defcustom rounded-ui-mode-line-radius 8
  "Bottom corner radius for mode lines in pixels, or nil to leave them alone."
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
  "Resolve the inactive SVG and margin color for FRAME."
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
  "Thin vertical rules in margins."
  :group 'rounded-ui)

(defvar rounded-ui--inline-prefixes (make-hash-table :test 'eq)
  "Buffer to (LAYOUT PREFIX LINE-STATE WRAP-STATE REMAP-COOKIE) records.")

(defvar rounded-ui--inline-cache (make-hash-table :test 'equal)
  "Recent SVG edges, shared across splits and tab changes.")

(cl-defstruct rounded-ui--margin-state
  "BUFFER owns the reserved columns.  Persistent FRINGES belong to the window.
LEFT is the installed width.  A two-column margin uses ANCHOR at window start."
  buffer fringes left anchor)

(defvar rounded-ui--side-margins (make-hash-table :test 'eq :weakness 'key)
  "Window to `rounded-ui--margin-state' for reserved margins.")

(defun rounded-ui--owned-margins (window)
  "Return the margin reservation for WINDOW's current buffer, if any."
  (let ((saved (gethash window rounded-ui--side-margins)))
    (and saved (eq (rounded-ui--margin-state-buffer saved) (window-buffer window))
         saved)))

(defun rounded-ui--keep-margins (set-buffer window buffer &optional keep-margins)
  "Call SET-BUFFER on WINDOW and BUFFER with KEEP-MARGINS.
Transfer reserved columns only when the margins are preserved."
  (let* ((target (or window (selected-window)))
         (saved (rounded-ui--owned-margins target)))
    (prog1 (funcall set-buffer window buffer keep-margins)
      (when (and saved (window-live-p target)
                 (eq saved (gethash target rounded-ui--side-margins)))
        ;; Even the same buffer can reinstall its own one-column margins.
        ;; Keep the record until persistent fringe placement is restored.
        (setf (rounded-ui--margin-state-buffer saved)
              (and keep-margins (window-buffer target)))))))

(defun rounded-ui--inherit-margins (split &optional window &rest args)
  "Track margins copied by SPLIT from WINDOW into a new window.
Pass ARGS through to SPLIT."
  (let* ((source (or window (selected-window)))
         (saved (rounded-ui--owned-margins source))
         (new (apply split window args)))
    (when (and saved (window-live-p new)
               (eq (rounded-ui--margin-state-buffer saved) (window-buffer new))
               (equal (window-margins new)
                      (cons (rounded-ui--margin-state-left saved) 1)))
      ;; A split copies fringe placement but can reset persistence.
      (pcase-let ((`(,left ,right ,outside ,_) (rounded-ui--margin-state-fringes saved)))
        (puthash new
                 (make-rounded-ui--margin-state
                  :buffer (window-buffer new)
                  :left (rounded-ui--margin-state-left saved)
                  :fringes (list left right outside (nth 3 (window-fringes new))))
                 rounded-ui--side-margins)))
    new))

(defun rounded-ui--release-margins (window saved)
  "Release our columns in WINDOW and restore SAVED fringe placement."
  (when-let* ((anchor (rounded-ui--margin-state-anchor saved)))
    (delete-overlay anchor))
  (remhash window rounded-ui--side-margins)
  (when (window-live-p window)
    (let ((owned (eq (rounded-ui--margin-state-buffer saved) (window-buffer window)))
          (fringes (rounded-ui--margin-state-fringes saved)))
      (when owned
        (pcase-let* ((`(,left . ,right) (window-margins window))
                     (ours (eq left (rounded-ui--margin-state-left saved))))
          ;; A single margin replaces the pair.  Otherwise remove our
          ;; outer column only on sides whose width is still ours.
          (when (and left right (or ours (eq right 1)))
            (set-window-margins window (if ours (1- left) left)
                                (unless (eq right 1) right)))))
      (pcase-let ((`(,left ,right ,outside ,persistent) fringes))
        (when (and outside (or owned persistent)
                   (equal (window-fringes window) (list left right nil persistent)))
          (apply #'set-window-fringes window fringes))))))

(defun rounded-ui--reserve-margins (window)
  "Reserve outer columns in WINDOW beside at most one left margin column."
  (or (when-let* ((saved (rounded-ui--owned-margins window)))
        (equal (window-margins window) (cons (rounded-ui--margin-state-left saved) 1)))
      (progn
        (when-let* ((saved (gethash window rounded-ui--side-margins)))
          (rounded-ui--release-margins window saved))
        (when-let* ((margins (window-margins window))
                    ((member margins '((nil . nil) (1 . nil))))
                    (left (if (car margins) 2 1))
                    ((set-window-margins window left 1)))
          (puthash window
                   (make-rounded-ui--margin-state
                    :buffer (window-buffer window) :left left
                    :fringes (rounded-ui--inner-fringes window))
                   rounded-ui--side-margins)))))

(defvar-local rounded-ui--org-view nil
  "Last decorated Org range and tick, or `partial' if folds skipped text.")

(defun rounded-ui--org-prefix (value marks)
  "Return a replacement for Org prefix VALUE, or nil to leave it alone.
Save the original string on the margin marks for removal when MARKS is nil."
  (when (stringp value)
    (cond
     ((null marks) (get-text-property 0 'rounded-ui-original value))
     ;; Org uses empty prefixes at level one.
     ((or (string-empty-p value)
          (eq (get-text-property 0 'face value) 'org-indent)
          (eq (car-safe (get-text-property 0 'display value)) 'left-fringe))
      (concat (propertize marks 'rounded-ui-original value) value)))))

(defun rounded-ui--org-prefix-range (start end marks)
  "Apply MARKS to Org prefixes from START to END, or restore them if nil."
  (dolist (prop '(line-prefix wrap-prefix))
    (let ((pos start))
      (while (< pos end)
        (let ((next (next-single-property-change pos prop nil end))
              (prefix (rounded-ui--org-prefix (get-text-property pos prop) marks)))
          (when prefix (put-text-property pos next prop prefix))
          (setq pos next))))))

(defun rounded-ui--org-prefixes (start end marks)
  "Compose visible Org prefixes with MARKS, or restore them from START to END.
Return non-nil if any hidden text was skipped."
  (with-silent-modifications
    (let (skipped)
      (while (< start end)
        (let ((limit (if marks
                         (next-single-char-property-change start 'invisible nil end)
                       end)))
          ;; Hidden markup can carry a visible line's prefix.  Skip folds
          ;; that hide the line break as well.
          (if (and marks (invisible-p start)
                   (save-excursion (goto-char start) (< (pos-eol) limit)))
              (setq skipped t)
            (rounded-ui--org-prefix-range start limit marks))
          (setq start limit)))
      skipped)))

(defun rounded-ui--org-edges (window)
  "Decorate newly visible or reindented Org lines in WINDOW."
  (when-let* (((derived-mode-p 'org-mode))
              (entry (gethash (current-buffer) rounded-ui--inline-prefixes))
              (marks (nth 1 entry))
              ((eq marks line-prefix))
              ((eq marks wrap-prefix)))
    (let ((start (max (point-min) (window-start window)))
          (end (min (point-max) (or (window-end window t) (window-start window)))))
      (unless (equal rounded-ui--org-view (list start end (buffer-modified-tick)))
        ;; Removing a fold overlay need not change the buffer tick.
        (setq rounded-ui--org-view
              (if (rounded-ui--org-prefixes start end marks)
                  'partial
                (list start end (buffer-modified-tick))))))))

(defun rounded-ui--remove-prefix (buffer entry)
  "Restore BUFFER's prefixes only while they still match ENTRY."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (pcase-let ((`(,_ ,prefix ,line-state ,wrap-state ,cookie) entry))
        (face-remap-remove-relative cookie)
        (when rounded-ui--org-view
          (save-restriction
            (widen)
            (rounded-ui--org-prefixes (point-min) (point-max) nil))
          (kill-local-variable 'rounded-ui--org-view))
        (when (eq line-prefix prefix)
          (buffer-local-restore-state line-state))
        (when (and wrap-state (eq wrap-prefix prefix))
          (buffer-local-restore-state wrap-state)))))
  (remhash buffer rounded-ui--inline-prefixes))

(defvar rounded-ui--external-prefixes (make-hash-table :test 'eq)
  "Eligible buffers where an external line prefix prevented decoration.")

(defun rounded-ui--sync-prefixes (layouts)
  "Apply LAYOUTS mapping each visible buffer to a column width or `skip'."
  (maphash (lambda (buffer entry)
             (unless (and (equal (car entry) (alist-get buffer layouts))
                          (eq (nth 1 entry) (buffer-local-value 'line-prefix buffer))
                          (buffer-local-value 'wrap-prefix buffer))
               (rounded-ui--remove-prefix buffer entry)))
           rounded-ui--inline-prefixes)
  (clrhash rounded-ui--external-prefixes)
  (pcase-dolist (`(,buffer . ,layout) layouts)
    (when (and (integerp layout) (not (gethash buffer rounded-ui--inline-prefixes)))
      (with-current-buffer buffer
        (if line-prefix
            (puthash buffer t rounded-ui--external-prefixes)
          (let ((prefix (rounded-ui--sides layout 'rounded-ui-window-side 0)))
            (puthash buffer (list layout prefix
                                  (buffer-local-set-state line-prefix prefix)
                                  (unless wrap-prefix
                                    (buffer-local-set-state wrap-prefix prefix))
                                  (face-remap-add-relative
                                   'rounded-ui--inactive-outline
                                   '(:filtered (:window rounded-ui-active t)
                                               rounded-ui-window-border-active)))
                     rounded-ui--inline-prefixes)))))))

(defun rounded-ui--inline-edge (width left right radius bg color bottom)
  "Build an edge of WIDTH pixels with rounded corners and a one-pixel rule.
Allow for LEFT and RIGHT fringe widths and use corner radius RADIUS.
Draw the outline in COLOR over BG, at the lower edge if BOTTOM is set."
  (let* ((h (max 4 radius))
         (w (+ h (max left right) 1))
         (ascent (if bottom 100 0))
         (face (list :height 1 :background bg :box nil :overline nil :underline nil)))
    (cl-flet ((corner (end)
                (let* ((x (if end (* 2 w) 0)) (y (if bottom h 0))
                       (svg (rounded-ui--svg-view x y w h)))
                  (svg-rectangle svg x y w h :fill bg)
                  (rounded-ui--svg-outline svg (* 3 w) (* 2 h) radius color)
                  (propertize " " 'display (svg-image svg :ascent ascent :scale 1)
                              'face face))))
      (list (corner nil)
            (propertize " " 'display (rounded-ui--rule-image (- width w w) color ascent)
                        'face face)
            (corner t)))))

(defconst rounded-ui--standard-mode-line
  (cadar (get 'mode-line-format 'standard-value))
  "The factory mode line, independent of the user's default format.")

(defvar rounded-ui--line-formats (make-hash-table :test 'eq :weakness 'key)
  "Window to (HEADER-FORMAT . MODE-FORMAT) at the last layout.")

(defun rounded-ui--align-left-margin (window)
  "Keep the first visible sign in WINDOW after the border prefix."
  (when-let* ((saved (rounded-ui--owned-margins window))
              ((= 2 (rounded-ui--margin-state-left saved)))
              (start (window-start window)))
    ;; Emacs emits the first overlay glyph before the line prefix.
    (let ((anchor (with-memoization (rounded-ui--margin-state-anchor saved)
                    (let ((ov (make-overlay start start)))
                      (overlay-put ov 'window window)
                      (overlay-put ov 'priority -1)
                      (overlay-put ov 'before-string
                                   (rounded-ui--margin 'left-margin '(space :width (0))))
                      ov))))
      (unless (and (eq (overlay-buffer anchor) (current-buffer))
                   (eq start (overlay-start anchor)) (eq start (overlay-end anchor)))
        (move-overlay anchor start start (current-buffer))))))

(defun rounded-ui--check-inline-layout (window)
  "Request layout when WINDOW's line formats or prefix ownership changes."
  (let ((entry (gethash (current-buffer) rounded-ui--inline-prefixes))
        (formats (gethash window rounded-ui--line-formats)))
    (when (and entry (eq (car (window-margins window)) 2))
      (rounded-ui--align-left-margin window))
    (when (or (and formats
                   (or (not (eq header-line-format (car formats)))
                       (not (eq mode-line-format (cdr formats)))))
              (if entry
                  (or (not (eq line-prefix (nth 1 entry))) (not wrap-prefix))
                (and (not line-prefix)
                     (gethash (current-buffer) rounded-ui--external-prefixes))))
      (set-frame-window-state-change (window-frame window) t))))

(defun rounded-ui--capsule-key (window width bg border param format
                                     max-radius changed)
  "Choose dimensions and colors for WINDOW's PARAM with buffer FORMAT.
WIDTH is in pixels.  BG and BORDER are the surrounding window colors.
MAX-RADIUS bounds the corners.  CHANGED means FORMAT was replaced."
  (let* ((frame (window-frame window))
         (char-width (frame-char-width frame))
         (header (eq param 'header-line-format))
         (standard (and (not header)
                        (or (equal format rounded-ui--standard-mode-line)
                            (equal format (list rounded-ui--standard-mode-line)))))
         (active (or (eq window (frame-selected-window frame))
                     (and (not header) (not mode-line-in-non-selected-windows))))
         (face (if header
                   (if active 'header-line-active 'header-line-inactive)
                 (if active 'mode-line-active 'mode-line-inactive)))
         (box (face-attribute face :box frame 'default))
         (line (if (consp box) (or (plist-get box :line-width) 1) (if box 1 0)))
         (font-height (window-font-height window face))
         ;; A taller cap must not prevent shrinking after a format change.
         (height (if (or standard changed)
                     (+ font-height (* 2 (max 0 (if (consp line) (cdr line) line))))
                   (max font-height (if header (window-header-line-height window)
                                      (window-mode-line-height window)))))
         (radius (min max-radius (/ height 2))))
    (when (and (> radius 0) (>= width (+ (* 2 radius) char-width)))
      (list width char-width height radius bg
            (rounded-ui--svg-color (face-background face frame 'default) frame)
            border standard param face))))

(defun rounded-ui--capsule-text (text face)
  "Apply FACE to formatted TEXT and escape percents for redisplay."
  (add-face-text-property 0 (length text) face nil text)
  ;; Emacs interprets percent escapes again in an :eval result.
  (replace-regexp-in-string "%" "\\&\\&" text t))

(defun rounded-ui--inset-alignments (text radius)
  "Move window-relative alignment targets in TEXT inward by RADIUS pixels."
  (let ((i 0))
    (while (< i (length text))
      (let ((end (next-single-property-change i 'display text (length text)))
            (display (get-text-property i 'display text)))
        (when-let* (((eq (car-safe display) 'space))
                    (target (plist-get (cdr display) :align-to))
                    (props (copy-sequence (cdr display))))
          (put-text-property i end 'display
                             (cons 'space (plist-put props :align-to
                                                     `(- ,target (,radius))))
                             text))
        (setq i end)))))

(defun rounded-ui--compact-padding (text)
  "Display repeated plain spaces in TEXT as one space.
Keep the original characters and leave images and alignment spaces alone."
  (let ((i 0))
    (save-match-data
      (while (string-match "  +" text i)
        (let ((end (match-end 0)))
          (setq i (match-beginning 0))
          (while (< i end)
            (let ((next (next-single-property-change i 'display text end)))
              (when (and (> (- next i) 1) (not (get-text-property i 'display text)))
                (put-text-property i next 'display '(space :width 1) text))
              (setq i next))))))))

(defun rounded-ui--fit-mode-line (base face width radius columns caps gap)
  "Fit the mode line between CAPS with GAP in WIDTH pixels.
Use BASE and FACE for the text and reserve RADIUS pixels on each side.
Use the COLUMNS limit only for lines wider than the entire window."
  (let* ((text (format-mode-line mode-line-format base))
         (available (- width (* 2 radius)))
         (pixels (string-pixel-width text))
         (overflow (when (> pixels available)
                     (rounded-ui--compact-padding text)
                     (> (string-pixel-width text) available))))
    (if (and overflow (<= pixels width))
        ;; The text fits only without corners.  Avoid evaluating fields twice.
        (replace-regexp-in-string "%" "\\&\\&" text t)
      (rounded-ui--inset-alignments text radius)
      (let ((label (rounded-ui--capsule-text text face)))
        (list (car caps) (if overflow (list (- columns) label) label)
              gap (cdr caps))))))

(defun rounded-ui--capsule (width char-width height radius bg fill stroke standard param base)
  "Fit live text from PARAM with BASE face between two caps in WIDTH pixels.
CHAR-WIDTH bounds the text.  HEIGHT, RADIUS, BG and FILL describe the caps.
STROKE colors the outline.  STANDARD uses FILL for all field backgrounds."
  (let* ((key (list 'caps param height radius bg fill stroke))
         (face (list :background bg :box nil :overline nil :underline nil))
         (rules (list :overline nil :underline nil
                      :box (list :line-width '(0 . -1) :color stroke)))
         (body (cl-list* :background fill rules))
         (caps (with-memoization (gethash key rounded-ui--inline-cache)
                 (rounded-ui--caps height radius fill face stroke
                                   (eq param 'header-line-format))))
         (columns (/ (- width (* 2 radius)) char-width))
         (gap (propertize " " 'face body
                          'display `(space :align-to (+ left-margin (,(- width radius)))))))
    (if (eq param 'mode-line-format)
        (list `(:eval (rounded-ui--fit-mode-line
                       ',base ',(if standard body rules)
                       ,width ,radius ,columns ',caps ,gap)))
      (list (car caps)
            `(,(- columns) (:eval (rounded-ui--capsule-text
                                    (format-mode-line ,param ',base) ',rules)))
            gap (cdr caps)))))

(defun rounded-ui--inline-format (param key)
  "Build a format for PARAM using cached images for geometry and colors KEY."
  (let* ((args (append key (list (eq param 'mode-line-format))))
         (edge (with-memoization (gethash args rounded-ui--inline-cache)
                 (apply #'rounded-ui--inline-edge args))))
    ;; A minor mode can install its buffer format between layout hooks.
    ;; Let it take effect on the very next redisplay.
    (list (list param param edge))))

(defun rounded-ui--inline-window (window bg)
  "Decorate header and mode lines in WINDOW on BG."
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
         (previous (gethash window rounded-ui--line-formats))
         (buffer (window-buffer window))
         (formats (cons (buffer-local-value 'header-line-format buffer)
                        (buffer-local-value 'mode-line-format buffer)))
         entries)
    (dolist (param '(header-line-format mode-line-format))
      (let* ((header (eq param 'header-line-format))
             (value (if header (car formats) (cdr formats)))
             (limit (if header rounded-ui-header-line-radius rounded-ui-mode-line-radius))
             (prior (if header (car previous) (cdr previous)))
             (capsule (and eligible value limit
                           (rounded-ui--capsule-key
                            window width bg border param value limit
                            (and previous (not (eq prior value))))))
             (key (or capsule (and (not value) edge-key)))
             (entry (assq param old))
             (current (window-parameter window param))
             (owned (and entry (eq current (nth 2 entry)))))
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
    (puthash window formats rounded-ui--line-formats)
    (if entries (puthash window entries rounded-ui--inline-lines)
      (remhash window rounded-ui--inline-lines))))

(defun rounded-ui--outline-parent-p (frame)
  "Return non-nil if FRAME can host ordinary window outlines."
  (and (not (frame-parent frame))
       (not (eq (frame-parameter frame 'minibuffer) 'only))
       (rounded-ui--svg-supported-p frame)))

(defvar rounded-ui--gaps (make-hash-table :test 'eq :weakness 'key)
  "Frame to (GAP BACKGROUND SAVED-WIDTHS SAVED-COLORS).")

(defun rounded-ui--restore-gap-colors (frame bg colors)
  "Restore saved COLORS on FRAME where the face still matches BG."
  (pcase-dolist (`(,face ,attribute ,original) colors)
    (when (equal (face-attribute face attribute frame) bg)
      (set-face-attribute face frame attribute original))))

(defun rounded-ui--restore-gap (frame state)
  "Restore the border and dividers on FRAME that still match STATE."
  (remhash frame rounded-ui--gaps)
  (when (frame-live-p frame)
    (pcase-let ((`(,gap ,bg ,widths ,colors) state))
      (pcase-dolist (`(,param . ,original) widths)
        (when (equal (frame-parameter frame param) gap)
          (set-frame-parameter frame param original)))
      (rounded-ui--restore-gap-colors frame bg colors))))

(defun rounded-ui--sync-gap (frame bg &optional refresh-colors)
  "Match the internal border and dividers of FRAME to BG.
With REFRESH-COLORS, reapply faces even if BG has not changed."
  (pcase-let* ((old (gethash frame rounded-ui--gaps))
               (`(,previous ,background ,widths ,colors) old)
               (gap (and bg rounded-ui-window-gap)))
    (cond
     ((null gap)
      (when old (rounded-ui--restore-gap frame old)))
     ((or refresh-colors (not (equal bg background)) (not (equal gap previous)))
      ;; Theme changes must not reclaim widths or replace their original values.
      (unless old
        (dolist (param '(internal-border-width right-divider-width bottom-divider-width))
          (push (cons param (frame-parameter frame param)) widths)))
      (unless (equal gap previous)
        (dolist (entry widths)
          (when (or (null old) (equal (frame-parameter frame (car entry)) previous))
            (set-frame-parameter frame (car entry) gap))))
      (rounded-ui--restore-gap-colors frame background colors)
      (setq colors nil)
      (pcase-dolist (`(,face ,attribute)
                     '((internal-border :background)
                       (window-divider :foreground)
                       (window-divider-first-pixel :foreground)
                       (window-divider-last-pixel :foreground)))
        (push (list face attribute (face-attribute face attribute frame)) colors)
        (set-face-attribute face frame attribute bg))
      (puthash frame (list gap bg widths colors) rounded-ui--gaps)))))

(defun rounded-ui--gap-changed (_symbol _value operation _where)
  "Refresh divider and mode line geometry after a gap setting OPERATION."
  ;; Variable watchers run before the new value is installed.
  (when (eq operation 'set)
    (set-frame-window-state-change (selected-frame) t)))

(defun rounded-ui--inline-sync (&optional event)
  "Refresh inline edges and collect buffer-local sides across frames.
EVENT is a frame from the window state hook or the symbol `theme'."
  (let (layouts candidates)
    (dolist (frame (frame-list))
      (let ((bg (and (rounded-ui--outline-parent-p frame)
                     (rounded-ui--svg-color (face-background 'default frame) frame))))
        (rounded-ui--sync-gap frame bg (eq event 'theme))
        (when bg (rounded-ui--sync-side-color frame))
        (dolist (window (window-list frame 'no-minibuf))
          (let ((active (and bg (eq window (frame-selected-window frame)))))
            (unless (eq active (window-parameter window 'rounded-ui-active))
              (set-window-parameter window 'rounded-ui-active active)))
          (when bg (rounded-ui--inline-window window bg))
          ;; Prefixes are buffer-local, so every view must agree.
          (let* ((buffer (window-buffer window))
                 (previous (alist-get buffer layouts))
                 (margins (window-margins window))
                 (layout (and bg (not (window-parameter window 'window-side))
                              (or (member margins '((nil . nil) (1 . nil)))
                                  (when-let* ((saved (rounded-ui--owned-margins window)))
                                    (and (eq (cdr margins) 1)
                                         (or (eq (car margins) 1)
                                             (eq (car margins)
                                                 (rounded-ui--margin-state-left saved))))))
                              (frame-char-width frame))))
            (when layout (push window candidates))
            (setf (alist-get buffer layouts)
                  (if (and layout (or (null previous) (equal previous layout)))
                      layout
                    'skip))))))
    (rounded-ui--sync-prefixes layouts)
    (dolist (window candidates)
      (when (gethash (window-buffer window) rounded-ui--inline-prefixes)
        (rounded-ui--reserve-margins window)))
    (maphash (lambda (window saved)
               (unless (and (memq window candidates)
                            (gethash (window-buffer window) rounded-ui--inline-prefixes))
                 (rounded-ui--release-margins window saved)))
             rounded-ui--side-margins)))

(defun rounded-ui--theme-changed (_theme)
  "Reapply gap colors even when a theme leaves the background unchanged."
  (rounded-ui--inline-sync 'theme))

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
           rounded-ui--line-formats)
  (clrhash rounded-ui--line-formats)
  (clrhash rounded-ui--inline-lines)
  (clrhash rounded-ui--inline-cache)
  (rounded-ui--sync-prefixes nil)
  (maphash #'rounded-ui--release-margins rounded-ui--side-margins)
  (maphash #'rounded-ui--restore-gap rounded-ui--gaps))

(provide 'rounded-ui-window)
;;; rounded-ui-window.el ends here
