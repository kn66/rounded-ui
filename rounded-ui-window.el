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
(require 'face-remap)
(require 'svg)
(require 'rounded-ui-render)

;;; Window outlines

(defcustom rounded-ui-window-gap 'auto
  "Space around the frame interior and between windows, in pixels.
With `auto', use six pixels but remove frame padding when rounded
tabs are visible.  A number sets both padding and divider widths.
Set to nil to preserve the existing internal border and dividers.
The bottom divider also separates the last window from the minibuffer."
  :type '(choice (const :tag "Join rounded tabs to windows" auto)
                 (const :tag "Keep existing spacing" nil) natnum)
  :group 'rounded-ui)

(defcustom rounded-ui-window-radius 12
  "Outer corner radius in pixels for regular and side windows."
  :type 'natnum :group 'rounded-ui)

(defcustom rounded-ui-header-line-radius 8
  "Top corner radius for header lines in pixels, or nil to leave them alone."
  :type '(choice (const :tag "Disabled" nil) natnum)
  :group 'rounded-ui)

(defcustom rounded-ui-mode-line-radius 8
  "Bottom corner radius for mode lines in pixels, or nil to leave them alone."
  :type '(choice (const :tag "Disabled" nil) natnum)
  :group 'rounded-ui)

(unless (facep 'rounded-ui--inactive-outline)
  (make-face 'rounded-ui--inactive-outline))

(defun rounded-ui--sync-side-color (frame)
  "Resolve the inactive SVG and margin color for FRAME."
  (let ((color (rounded-ui--border-color frame nil)))
    (unless (equal color (face-foreground 'rounded-ui--inactive-outline frame))
      (set-face-foreground 'rounded-ui--inactive-outline color frame))))

(defun rounded-ui--window-border-color (frame active)
  "Return the outline color on FRAME for a window with selection state ACTIVE."
  (if active
      (rounded-ui--border-color frame t)
    (face-foreground 'rounded-ui--inactive-outline frame)))

(defvar rounded-ui--inline-lines (make-hash-table :test 'eq :weakness 'key)
  "Window to installed (PARAMETER KEY FORMAT FACE BACKGROUND) records.
FACE and BACKGROUND are nil for edges without a line of text.")

(defface rounded-ui-window-side '((t :inherit rounded-ui--inactive-outline))
  "Thin vertical rules in margins."
  :group 'rounded-ui)

(defvar rounded-ui--inline-prefixes (make-hash-table :test 'eq)
  "Buffer to (LAYOUT PREFIX LINE-STATE WRAP-STATE REMAP-COOKIE) records.")

(defvar rounded-ui--inline-cache (make-hash-table :test 'equal)
  "Recent SVG edges, shared across splits and tab changes.")

(defvar rounded-ui--scroll-window nil
  "Window whose current mode line Emacs is measuring before a scroll.")

(defvar rounded-ui--last-fit nil
  "Last (GAP TEXT RESULT) for repeated mode line evaluations in one redisplay.")

(cl-defstruct rounded-ui--reservation
  "BUFFER owns the reserved columns.  Persistent FRINGES belong to the window.
WIDTHS holds the installed (LEFT . RIGHT) pair."
  (buffer nil :read-only t) (fringes nil :read-only t) (widths nil :read-only t))

(cl-defstruct rounded-ui--margin-state
  "Overlays for one window displaying RESERVATION.
ANCHOR keeps the first sign after the prefix.  SIGNS maps source
overlays to this window's right margin signs.  AGENT-PREFIXES holds the
visible agent-shell indent overlays in buffer order."
  reservation anchor signs agent-prefixes)

(cl-defstruct rounded-ui--sign
  "MARK displays PREFIX with TEXT in place of the first space in BASE.
SEEN records whether the source still qualifies in this redisplay."
  mark text base prefix seen)

(defvar rounded-ui--side-margins (make-hash-table :test 'eq :weakness 'key)
  "Last margin state by window, for removing overlays after layout changes.")

(defun rounded-ui--clear-margin-overlays (saved)
  "Remove temporary overlays from SAVED when its window changes."
  (mapc #'delete-overlay (rounded-ui--margin-state-agent-prefixes saved))
  (when-let* ((anchor (rounded-ui--margin-state-anchor saved)))
    (delete-overlay anchor))
  (when-let* ((signs (rounded-ui--margin-state-signs saved)))
    (maphash (lambda (_ sign) (delete-overlay (rounded-ui--sign-mark sign))) signs)))

(defun rounded-ui--sync-margin-state (window)
  "Return WINDOW's reservation, retiring overlays from the previous layout."
  (let ((saved (window-parameter window 'rounded-ui-margins))
        (old (gethash window rounded-ui--side-margins)))
    (unless (eq (and old (rounded-ui--margin-state-reservation old)) saved)
      (when old (rounded-ui--clear-margin-overlays old))
      (if saved
          (puthash window (make-rounded-ui--margin-state :reservation saved)
                   rounded-ui--side-margins)
        (remhash window rounded-ui--side-margins)))
    saved))

(defun rounded-ui--owned-margins (window)
  "Return the margin reservation for WINDOW's current buffer, if any."
  (let ((saved (rounded-ui--sync-margin-state window)))
    (and saved (eq (rounded-ui--reservation-buffer saved) (window-buffer window))
         saved)))

(defun rounded-ui--keep-margins (set-buffer window buffer &optional keep-margins)
  "Call SET-BUFFER on WINDOW and BUFFER with KEEP-MARGINS.
Transfer reserved columns only when the margins are preserved."
  (let* ((target (or window (selected-window)))
         (saved (rounded-ui--owned-margins target)))
    (prog1 (funcall set-buffer window buffer keep-margins)
      (when (and saved (window-live-p target)
                 (eq saved (window-parameter target 'rounded-ui-margins)))
        ;; Even the same buffer can reinstall its own one-column margins.
        ;; Keep the record until persistent fringe placement is restored.
        (set-window-parameter
         target 'rounded-ui-margins
         (make-rounded-ui--reservation
          :buffer (and keep-margins (window-buffer target))
          :widths (rounded-ui--reservation-widths saved)
          :fringes (rounded-ui--reservation-fringes saved)))))))

(defun rounded-ui--inherit-margins (split &optional window &rest args)
  "Track margins copied by SPLIT from WINDOW into a new window.
Pass ARGS through to SPLIT."
  (let* ((source (or window (selected-window)))
         (saved (rounded-ui--owned-margins source))
         (new (apply split window args)))
    (when (and saved (window-live-p new)
               (eq (rounded-ui--reservation-buffer saved) (window-buffer new))
               (equal (window-margins new) (rounded-ui--reservation-widths saved)))
      ;; A split copies fringe placement but can reset persistence.
      (pcase-let ((`(,left ,right ,outside ,_) (rounded-ui--reservation-fringes saved)))
        (set-window-parameter
         new 'rounded-ui-margins
         (make-rounded-ui--reservation
          :buffer (window-buffer new)
          :widths (rounded-ui--reservation-widths saved)
          :fringes (list left right outside (nth 3 (window-fringes new)))))))
    new))

(defun rounded-ui--release-margins (window state)
  "Release our columns in WINDOW and restore fringe placement from STATE."
  (rounded-ui--clear-margin-overlays state)
  (remhash window rounded-ui--side-margins)
  (when (window-live-p window)
    (set-window-parameter window 'rounded-ui-margins nil)
    (let* ((saved (rounded-ui--margin-state-reservation state))
           (owned (eq (rounded-ui--reservation-buffer saved) (window-buffer window)))
           (fringes (rounded-ui--reservation-fringes saved)))
      (when owned
        (pcase-let* ((`(,left . ,right) (window-margins window))
                     (widths (rounded-ui--reservation-widths saved))
                     ;; A lone column may be a replacement.  A shared
                     ;; margin still includes our outer column.
                     (ours-left (and (or right (eq left 2))
                                     (eq left (car widths))))
                     (ours-right (and (or left (eq right 2))
                                      (eq right (cdr widths)))))
          (when (or ours-left ours-right)
            (set-window-margins window (if ours-left (1- left) left)
                                (if ours-right (1- right) right)))))
      (pcase-let ((`(,left ,right ,outside ,persistent) fringes))
        (when (and outside (or owned persistent)
                   (equal (window-fringes window) (list left right nil persistent)))
          (apply #'set-window-fringes window fringes))))))

(defun rounded-ui--margin-widths (window)
  "Return installed or eligible margin widths for WINDOW.
Release stale reservations before checking for space on each side."
  (let* ((state (gethash window rounded-ui--side-margins))
         (saved (and state (rounded-ui--margin-state-reservation state))))
    (if (and saved (eq (rounded-ui--reservation-buffer saved) (window-buffer window))
             (equal (window-margins window) (rounded-ui--reservation-widths saved)))
        (rounded-ui--reservation-widths saved)
      (when state (rounded-ui--release-margins window state))
      (pcase-let ((`(,left . ,right) (window-margins window)))
        (when (and (memq left '(nil 1)) (memq right '(nil 1)))
          (cons (if left 2 1) (if right 2 1)))))))

(defun rounded-ui--reserve-margins (window widths)
  "Reserve outer columns in WINDOW for the proposed WIDTHS."
  (unless (gethash window rounded-ui--side-margins)
    (when (set-window-margins window (car widths) (cdr widths))
      (set-window-parameter
       window 'rounded-ui-margins
       (make-rounded-ui--reservation
        :buffer (window-buffer window) :widths widths
        :fringes (rounded-ui--inner-fringes window)))
      (rounded-ui--sync-margin-state window))))

(defvar-local rounded-ui--org-views nil
  "Buffer modification tick paired with a table of decorated ranges by window.")

(defun rounded-ui--org-prefix (value marks)
  "Return a replacement for Org prefix VALUE, or nil to leave it alone.
Save the original string on the margin marks for removal when MARKS is nil."
  (when (stringp value)
    (cond
     ((null marks) (get-text-property 0 'rounded-ui-original value))
     ;; Org uses empty prefixes at level one.
     ((or (string-empty-p value)
          (eq (get-text-property 0 'face value) 'org-indent)
          (and (not (get-text-property 0 'rounded-ui-original value))
               (eq (get-text-property (1- (length value)) 'face value)
                   'org-modern-indent-bracket-line))
          (eq (car-safe (get-text-property 0 'display value)) 'left-fringe))
      (concat (propertize marks 'rounded-ui-original value) value)))))

(defun rounded-ui--org-draw-block (draw beg end start finish indent real)
  "Call DRAW for an Org block without counting margin marks in INDENT.
BEG and END bound the redraw within START and FINISH.  REAL counts spaces."
  (let* ((prefix (get-text-property start 'line-prefix))
         (original (and (stringp prefix)
                        (get-text-property 0 'rounded-ui-original prefix))))
    (funcall draw beg end start finish
             (if original (length original) indent) real)))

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

(defun rounded-ui--before-major-mode-change ()
  "Restore Org prefixes before the buffer loses its local state."
  (when-let* ((entry (gethash (current-buffer) rounded-ui--inline-prefixes)))
    (rounded-ui--remove-prefix (current-buffer) entry)))

(defun rounded-ui--org-edges (window)
  "Decorate newly visible or reindented Org lines in WINDOW."
  (when-let* (((derived-mode-p 'org-mode))
              (entry (gethash (current-buffer) rounded-ui--inline-prefixes))
              (marks (nth 1 entry))
              ((eq marks line-prefix))
              ((eq marks wrap-prefix)))
    (let* ((start (max (point-min) (window-start window)))
           (end (min (point-max) (or (window-end window t) start)))
           (range (cons start end))
           (cache (with-memoization rounded-ui--org-views
                    (add-hook 'change-major-mode-hook
                              #'rounded-ui--before-major-mode-change nil t)
                    (cons (buffer-modified-tick)
                          (make-hash-table :test 'eq :weakness 'key))))
           (views (cdr cache)))
      (unless (= (car cache) (buffer-modified-tick))
        (clrhash views))
      (unless (equal range (gethash window views))
        ;; Removing a fold overlay need not change the buffer tick.
        (if (rounded-ui--org-prefixes start end marks)
            (remhash window views)
          (puthash window range views))
        ;; Our own prefix edits advance the tick without invalidating other views.
        (setcar cache (buffer-modified-tick))))))

(defun rounded-ui--remove-prefix (buffer entry)
  "Restore BUFFER's prefixes only while they still match ENTRY."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (pcase-let ((`(,_ ,prefix ,line-state ,wrap-state ,cookie) entry))
        (face-remap-remove-relative cookie)
        (when rounded-ui--org-views
          (remove-hook 'change-major-mode-hook
                       #'rounded-ui--before-major-mode-change t)
          (save-restriction
            (widen)
            (rounded-ui--org-prefixes (point-min) (point-max) nil))
          (kill-local-variable 'rounded-ui--org-views))
        (when (eq line-prefix prefix)
          (buffer-local-restore-state line-state))
        (when (and wrap-state (eq wrap-prefix prefix))
          (buffer-local-restore-state wrap-state)))))
  (remhash buffer rounded-ui--inline-prefixes))

(defvar rounded-ui--external-prefixes (make-hash-table :test 'eq)
  "Eligible buffers where an external line prefix prevented decoration.")

(defun rounded-ui--sync-prefixes (layouts)
  "Apply LAYOUTS mapping buffers to (CHAR-WIDTH . RIGHT-COLUMNS) or `skip'."
  (maphash (lambda (buffer entry)
             (unless (and (equal (car entry) (alist-get buffer layouts))
                          (eq (nth 1 entry) (buffer-local-value 'line-prefix buffer))
                          (buffer-local-value 'wrap-prefix buffer))
               (rounded-ui--remove-prefix buffer entry)))
           rounded-ui--inline-prefixes)
  (clrhash rounded-ui--external-prefixes)
  (pcase-dolist (`(,buffer . ,layout) layouts)
    (when (and (consp layout) (not (gethash buffer rounded-ui--inline-prefixes)))
      (with-current-buffer buffer
        (if line-prefix
            (puthash buffer t rounded-ui--external-prefixes)
          (let* ((sides (rounded-ui--sides (car layout) 'rounded-ui-window-side 0))
                 (prefix (if (= (cdr layout) 2)
                             (concat (rounded-ui--margin 'right-margin '(space :width 1))
                                     sides)
                           sides)))
            (puthash buffer (list layout prefix
                                  (buffer-local-set-state line-prefix prefix)
                                  (unless wrap-prefix
                                    (buffer-local-set-state wrap-prefix prefix))
                                  (face-remap-add-relative
                                   'rounded-ui--inactive-outline
                                   '(:filtered (:window rounded-ui-active t)
                                               rounded-ui-window-border-active)))
                     rounded-ui--inline-prefixes)))))))

(defun rounded-ui--inline-edge (width w h radius bg color bottom)
  "Build an edge of WIDTH pixels with a one-pixel rule.
Each corner spans W by H pixels with radius RADIUS.
Draw the outline in COLOR over BG, at the lower edge if BOTTOM is set."
  (let ((ascent (if bottom 100 0))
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

(defun rounded-ui--anchor-margins (window saved)
  "Keep the first sign in WINDOW after the prefix using the SAVED anchor."
  (let* ((start (window-start window))
         ;; Emacs emits the first overlay glyph before the line prefix.
         (anchor (with-memoization (rounded-ui--margin-state-anchor saved)
                   (let ((ov (make-overlay start start)))
                     (overlay-put ov 'window window)
                     (overlay-put ov 'priority -1)
                     (overlay-put ov 'before-string
                                  (rounded-ui--margin 'left-margin '(space :width (0))))
                     ov))))
    (unless (and (eq (overlay-buffer anchor) (current-buffer))
                 (eq start (overlay-start anchor)) (eq start (overlay-end anchor)))
      (move-overlay anchor start start (current-buffer)))))

(defun rounded-ui--right-margin-end (window start)
  "Bound the lines to inspect in WINDOW starting at START.
Wrapping and tall rows only reduce the number of logical lines.  Allow
two partial rows.  Ask redisplay for an exact end when text can collapse
or change line height, including folds that are backed by overlays."
  (save-excursion
    (goto-char start)
    (forward-line (+ 2 (window-body-height window 'remap)))
    (let ((end (point)))
      (if (and (< end (point-max))
               (or selective-display
                   (cl-some (lambda (prop)
                              (or (get-char-property start prop)
                                  (< (next-single-char-property-change
                                      start prop nil end) end)))
                            '(invisible display line-height))))
          (min (point-max) (or (window-end window t) end))
        end))))

(defun rounded-ui--align-right-margin (window saved)
  "Replace the inner spacer with each visible right sign in WINDOW.
Keep our prefix overlays in SAVED.  Emacs clips the original sign
after the prefix fills both columns."
  (let* ((start (window-start window))
         (end (rounded-ui--right-margin-end window start))
         (signs (with-memoization (rounded-ui--margin-state-signs saved)
                  (make-hash-table :test 'eq))))
    ;; Overlay changes need not advance the buffer tick.  Check sources
    ;; on every redisplay, but only compose prefixes when inputs change.
    (dolist (ov (overlays-in start end))
      (when-let* ((str (overlay-get ov 'before-string))
                  ((and (stringp str) (= (length str) 1)))
                  ((eq (or (overlay-get ov 'window) window) window))
                  (pos (overlay-start ov))
                  ((and (<= start pos) (< pos end)
                        (or (= pos (point-min)) (eq (char-before pos) ?\n))))
                  (spec (get-text-property 0 'display str))
                  ((equal (car-safe spec) '(margin right-margin)))
                  (base (or (get-text-property pos 'line-prefix) line-prefix))
                  ((or (eq base line-prefix)
                       (and (stringp base) (not (string-empty-p base))
                            (get-text-property 0 'rounded-ui-original base)))))
        (let* ((sign (with-memoization (gethash ov signs)
                       (let ((mark (make-overlay pos (1+ pos))))
                         (overlay-put mark 'window window)
                         (overlay-put mark 'rounded-ui-prefix t)
                         (make-rounded-ui--sign :mark mark))))
               (mark (rounded-ui--sign-mark sign)))
          (setf (rounded-ui--sign-seen sign) t)
          (unless (and (eq (overlay-buffer mark) (current-buffer))
                       (= (overlay-start mark) pos) (= (overlay-end mark) (1+ pos)))
            (move-overlay mark pos (1+ pos)))
          ;; BASE is our own prefix.  External signs can be edited in place.
          (unless (and (eq base (rounded-ui--sign-base sign))
                       (equal-including-properties str (rounded-ui--sign-text sign))
                       (eq (overlay-get mark 'line-prefix) (rounded-ui--sign-prefix sign)))
            (setf (rounded-ui--sign-prefix sign) (concat str (substring base 1))
                  (rounded-ui--sign-base sign) base
                  (rounded-ui--sign-text sign) (copy-sequence str))
            (overlay-put mark 'line-prefix (rounded-ui--sign-prefix sign))))))
    (maphash (lambda (source sign)
               (if (rounded-ui--sign-seen sign)
                   (setf (rounded-ui--sign-seen sign) nil)
                 (delete-overlay (rounded-ui--sign-mark sign))
                 (remhash source signs)))
             signs)))

(defun rounded-ui--agent-prefix (pos prop sources)
  "Compose the visible string PROP from SOURCES or text at POS with our rules."
  (let ((prefix (or (cl-loop for ov in sources thereis (overlay-get ov prop))
                    (get-text-property pos prop))))
    (when (stringp prefix) (concat line-prefix prefix))))

(defun rounded-ui--agent-prefixes (window state)
  "Compose visible agent-shell indents with the margin rules in WINDOW.
Reuse STATE's window-specific overlays without editing the transcript."
  (let* ((start (max (point-min) (window-start window)))
         (end (min (point-max) (or (window-end window t) start)))
         (available (rounded-ui--margin-state-agent-prefixes state))
         bounds used)
    ;; Chat labels can change without modifying the text.  Ignore our own
    ;; boundaries so an old indentation run can merge with its neighbors.
    (dolist (ov (overlays-in start end))
      (when (and (not (overlay-get ov 'rounded-ui-prefix))
                 (eq (or (overlay-get ov 'window) window) window)
                 (or (overlay-get ov 'line-prefix) (overlay-get ov 'wrap-prefix)))
        (push (overlay-start ov) bounds)
        (push (overlay-end ov) bounds)))
    (setq bounds (sort bounds #'<))
    (while (< start end)
      (while (and bounds (<= (car bounds) start)) (pop bounds))
      (let* ((limit (min end (or (car bounds) end)))
             (next (min (next-single-property-change start 'line-prefix nil limit)
                        (next-single-property-change start 'wrap-prefix nil limit)))
             (sources (cl-remove-if
                       (lambda (ov)
                         (or (overlay-get ov 'rounded-ui-prefix)
                             (not (eq (or (overlay-get ov 'window) window) window))))
                       (overlays-at start t)))
             (line (rounded-ui--agent-prefix start 'line-prefix sources))
             (wrap (rounded-ui--agent-prefix start 'wrap-prefix sources)))
        (when (or line wrap)
          (let ((mark (or (pop available)
                          (let ((ov (make-overlay start next)))
                            (overlay-put ov 'window window)
                            (overlay-put ov 'rounded-ui-prefix t)
                            ;; The chat label overlays have priority 100.
                            (overlay-put ov 'priority 101)
                            ov))))
            (unless (and (eq (overlay-buffer mark) (current-buffer))
                         (= start (overlay-start mark)) (= next (overlay-end mark)))
              (move-overlay mark start next (current-buffer)))
            (unless (equal-including-properties line (overlay-get mark 'line-prefix))
              (overlay-put mark 'line-prefix line))
            (unless (equal-including-properties wrap (overlay-get mark 'wrap-prefix))
              (overlay-put mark 'wrap-prefix wrap))
            (push mark used)))
        (setq start next)))
    (mapc #'delete-overlay available)
    (setf (rounded-ui--margin-state-agent-prefixes state) (nreverse used))))

(defun rounded-ui--check-inline-layout (window)
  "Request layout when WINDOW's line formats, colors or prefixes change."
  (setq rounded-ui--last-fit nil rounded-ui--scroll-window nil)
  (let* ((entry (gethash (current-buffer) rounded-ui--inline-prefixes))
         (owned (and entry (eq line-prefix (nth 1 entry))))
         (formats (gethash window rounded-ui--line-formats)))
    (when-let* (owned
                (saved (rounded-ui--owned-margins window))
                (widths (rounded-ui--reservation-widths saved))
                (state (gethash window rounded-ui--side-margins)))
      (if (derived-mode-p 'agent-shell-mode)
          (rounded-ui--agent-prefixes window state)
        (when (rounded-ui--margin-state-agent-prefixes state)
          (mapc #'delete-overlay
                (cl-shiftf (rounded-ui--margin-state-agent-prefixes state) nil))))
      (when (or (= (car widths) 2) (= (cdr widths) 2))
        (rounded-ui--anchor-margins window state))
      (when (= (cdr widths) 2)
        (rounded-ui--align-right-margin window state)))
    (when (or (and formats
                   (or (not (eq header-line-format (car formats)))
                       (not (eq mode-line-format (cdr formats)))))
              ;; A visual bell can restore the face after layout has
              ;; captured its temporary background for the caps and gap.
              (cl-loop for (_ _ _ face background) in (gethash window rounded-ui--inline-lines)
                       thereis (and face
                                    (not (equal background
                                                (face-background face (window-frame window)
                                                                 'default)))))
              (if entry
                  (or (not owned) (not wrap-prefix))
                (and (not line-prefix)
                     (gethash (current-buffer) rounded-ui--external-prefixes))))
      (set-frame-window-state-change (window-frame window) t))))

(defun rounded-ui--capsule-key (window width bg border param format
                                     max-radius changed selected)
  "Choose dimensions and colors for WINDOW's PARAM with buffer FORMAT.
WIDTH is in pixels.  BG and BORDER are the surrounding window colors.
MAX-RADIUS bounds the corners.  CHANGED means FORMAT was replaced.
SELECTED is non-nil for the frame's selected window."
  (let* ((frame (window-frame window))
         (char-width (frame-char-width frame))
         (header (eq param 'header-line-format))
         (standard (and (not header)
                        (or (equal format rounded-ui--standard-mode-line)
                            (equal format (list rounded-ui--standard-mode-line)))))
         (active (or selected
                     (and (not header) (not mode-line-in-non-selected-windows))))
         (face (if header
                   (if active 'header-line-active 'header-line-inactive)
                 (if active 'mode-line-active 'mode-line-inactive)))
         (font-height (window-font-height window face))
         ;; A taller cap must not prevent shrinking after a format change.
         (height (if (or standard changed)
                     (let* ((box (face-attribute face :box frame 'default))
                            (line (cond ((consp box) (or (plist-get box :line-width) 1))
                                        (box 1)
                                        (t 0))))
                       (+ font-height (* 2 (max 0 (if (consp line) (cdr line) line)))))
                   (max font-height (if header (window-header-line-height window)
                                      (window-mode-line-height window)))))
         (radius (min max-radius (/ height 2))))
    (when (and (> radius 0) (>= width (+ (* 2 radius) char-width)))
      (list face (face-background face frame 'default)
            width char-width height radius bg border standard param))))

(defun rounded-ui--capsule-text (text &optional face pieces)
  "Escape percents in TEXT and apply FACE.
With PIECES, let the mode line display the substrings directly instead
of copying their text properties again into a single string."
  (when face
    (add-face-text-property 0 (length text) face nil text))
  (let ((start 0) (percent (string-search "%" text)) parts)
    (while percent
      (when (< start percent)
        (push (substring text start percent) parts))
      (let ((mark (substring text percent (1+ percent))))
        (push (concat mark mark) parts))
      (setq start (1+ percent)
            percent (string-search "%" text start)))
    (if (null parts)
        text
      (when (< start (length text))
        (push (substring text start) parts))
      (setq parts (nreverse parts))
      (if pieces parts (apply #'concat parts)))))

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
Keep the original characters and leave images and alignment spaces alone.
Return non-nil if any display property changed."
  (let ((i 0) changed)
    (save-match-data
      (while (string-match "  +" text i)
        (let ((end (match-end 0)))
          (setq i (match-beginning 0))
          (while (< i end)
            (let ((next (next-single-property-change i 'display text end)))
              (when (and (> (- next i) 1) (not (get-text-property i 'display text)))
                (put-text-property i next 'display '(space :width 1) text)
                (setq changed t))
              (setq i next))))))
    changed))

(defun rounded-ui--display-snapshot (spec)
  "Copy a literal display SPEC, or return nil if its width could change."
  (pcase spec
    ((or `(space :align-to (,(pred numberp)))
         `(space :align-to ,(pred numberp))
         `((space :relative-width ,(pred numberp)))
         `(raise ,(pred numberp)))
     (copy-tree spec))
    ;; Doom's bar embeds a bitmap.  File-backed images can change on disk.
    (`(image :type pbm :data ,(and data (pred stringp))
             :scale ,(and scale (pred numberp))
             :foreground ,(and color (pred stringp))
             :ascent center :transform-smoothing t)
     `(image :type pbm :data ,(copy-sequence data)
             :scale ,scale :foreground ,(copy-sequence color)
             :ascent center :transform-smoothing t))))

(defun rounded-ui--fit-key (text)
  "Freeze literal display specs in freshly formatted TEXT for reuse.
Return nil if any display may change independently of the text."
  (let ((key text)
        (i 0))
    (while (and key (setq i (text-property-not-all i (length text) 'display nil text)))
      (if-let* ((spec (rounded-ui--display-snapshot (get-text-property i 'display text))))
          (let ((end (next-single-property-change i 'display text (length text))))
            (put-text-property i end 'display spec key)
            (setq i end))
        (setq key nil)))
    key))

(defun rounded-ui--scroll (fn &rest args)
  "Call FN with ARGS while letting Emacs measure live mode line fields."
  (let ((rounded-ui--scroll-window (selected-window)))
    (apply fn args)))

(defun rounded-ui--format-line (format base)
  "Format FORMAT and append BASE beneath each segment's own face."
  (let ((text (format-mode-line format)))
    (add-face-text-property 0 (length text) base t text)
    text))

(defun rounded-ui--fit-mode-line (base face width radius columns caps gap)
  "Format the live mode line with BASE and reuse its fit within one redisplay.
Each capsule has its own GAP identifying FACE, WIDTH, RADIUS, COLUMNS and CAPS."
  (let ((last rounded-ui--last-fit))
    ;; A scroll measures the current line before moving point.  Evaluate
    ;; the fields once, without converting them to a string and back.
    ;; The pre-redisplay hook always clears this shortcut before painting.
    (if (and (eq rounded-ui--scroll-window (selected-window))
             (eq gap (car last)) (consp (nth 2 last)))
        (progn
          (setq rounded-ui--scroll-window nil)
          (list (car caps) (list :propertize mode-line-format 'face face) gap (cdr caps)))
      (let ((text (rounded-ui--format-line mode-line-format base)))
        (if (and (eq gap (car last)) (equal-including-properties text (cadr last)))
            (nth 2 last)
          (let* ((key (rounded-ui--fit-key text))
                 (result (rounded-ui--fit-text (if key (copy-sequence text) text)
                                               face width radius columns caps gap)))
            (setq rounded-ui--last-fit (and key (list gap key result)))
            result))))))

(defun rounded-ui--fit-text (text face width radius columns caps gap)
  "Fit TEXT between CAPS with GAP in WIDTH pixels.
Modify TEXT in place, applying FACE and reserving RADIUS pixels on each side.
Use the COLUMNS limit only for lines wider than the entire window."
  (let* ((available (- width (* 2 radius)))
         (pixels (string-pixel-width text))
         (overflow (and (> pixels available)
                        (or (not (rounded-ui--compact-padding text))
                            (> (string-pixel-width text) available)))))
    (if (and overflow (<= pixels width))
        ;; The text fits only without corners.  Avoid evaluating fields twice.
        (rounded-ui--capsule-text text)
      (rounded-ui--inset-alignments text radius)
      (let ((label (rounded-ui--capsule-text text face t)))
        (list (car caps) (if overflow (list (- columns) label) label)
              gap (cdr caps))))))

(defmacro rounded-ui--cached-images (key &rest body)
  "Reuse images for KEY or evaluate BODY on a cache miss."
  (declare (indent 1) (debug (form body)))
  `(with-memoization (gethash ,key rounded-ui--inline-cache)
     (when (>= (hash-table-count rounded-ui--inline-cache) 64)
       (clrhash rounded-ui--inline-cache))
     ,@body))

(defun rounded-ui--capsule (frame base background width char-width height
                                  radius bg stroke standard param)
  "Fit live text from PARAM with BASE face between two caps in WIDTH pixels.
CHAR-WIDTH bounds the text.  HEIGHT, RADIUS, BG and BACKGROUND describe
the caps on FRAME.  STROKE colors the outline.  STANDARD uses BACKGROUND
for all fields."
  (let* ((fill (rounded-ui--svg-color background frame))
         (key (list 'caps param height radius bg fill stroke))
         (rules (list :overline nil :underline nil
                      :box (list :line-width '(0 . -1) :color stroke)))
         (body (cl-list* :background fill rules))
         (caps (rounded-ui--cached-images key
                 (let ((face (list :background bg :box nil :overline nil :underline nil)))
                   (rounded-ui--caps height radius fill face stroke
                                     (eq param 'header-line-format)))))
         (columns (/ (- width (* 2 radius)) char-width))
         (gap (propertize " " 'face body
                          'display `(space :align-to (+ left-margin (,(- width radius)))))))
    (if (eq param 'mode-line-format)
        (list `(:eval (rounded-ui--fit-mode-line
                       ',base ',(if standard body rules)
                       ,width ,radius ,columns ',caps ,gap)))
      (list (car caps)
            `(,(- columns) (:eval (rounded-ui--capsule-text
                                    (rounded-ui--format-line ,param ',base) ',rules)))
            gap (cdr caps)))))

(defun rounded-ui--inline-format (param key)
  "Build a format for PARAM using cached images for geometry and colors KEY."
  (let* ((args (append key (list (eq param 'mode-line-format))))
         (edge (rounded-ui--cached-images args
                 (apply #'rounded-ui--inline-edge args))))
    ;; A minor mode can install its buffer format between layout hooks.
    ;; Let it take effect on the very next redisplay.
    (list (list param param edge))))

(defun rounded-ui--inline-edge-key (window width bg border)
  "Return dimensions and colors for a free line in WINDOW if WIDTH allows.
BG and BORDER are the background and outline colors."
  (let* ((fringes (window-fringes window))
         (radius (min 20 rounded-ui-window-radius))
         (height (max 4 radius))
         (corner-width (+ height (max (car fringes) (cadr fringes)) 1)))
    (when (> width (* 2 corner-width))
      (list width corner-width height radius bg border))))

(defun rounded-ui--pad-scroll-bar (format side pixels bg)
  "Pad FORMAT on SIDE with PIXELS of BG above or below a scroll bar."
  (let ((pad (propertize " "
                         'display `(space :width (,pixels) :height (1) :ascent 0)
                         'face `(:background ,bg :box nil :overline nil
                                 :underline nil :height 1))))
    (if (eq side 'left) (cons pad format) (append format (list pad)))))

(defun rounded-ui--inline-window (window bg selected)
  "Decorate header and mode lines in WINDOW on BG.
SELECTED indicates the frame's selected window."
  (let* ((old (gethash window rounded-ui--inline-lines))
         (eligible (>= (window-total-height window) 4))
         (previous (gethash window rounded-ui--line-formats))
         (buffer (window-buffer window))
         (formats (cons (buffer-local-value 'header-line-format buffer)
                        (buffer-local-value 'mode-line-format buffer)))
         (edge-key 'unknown)
         width border entries bar pixels)
    (dolist (param '(header-line-format mode-line-format))
      (let* ((entry (assq param old))
             (current (window-parameter window param))
             (owned (and entry (eq current (nth 2 entry))))
             (header (eq param 'header-line-format))
             (value (if header (car formats) (cdr formats)))
             (limit (if header rounded-ui-header-line-radius rounded-ui-mode-line-radius))
             args key)
        (when (and eligible (or owned (not current)) (or (not value) limit))
          (unless width
            (setq bar (car (window-current-scroll-bars window))
                  pixels (if bar (window-scroll-bar-width window) 0)
                  width (- (window-pixel-width window) pixels
                           (window-right-divider-width window))
                  border (rounded-ui--window-border-color (window-frame window) selected)))
          (if value
              (let ((prior (if header (car previous) (cdr previous))))
                (setq args (rounded-ui--capsule-key
                            window width bg border param value limit
                            (and previous (not (eq prior value))) selected)))
            (when (eq edge-key 'unknown)
              (setq edge-key (rounded-ui--inline-edge-key window width bg border)))
            (setq args edge-key))
          (when args (setq key (if bar (list bar pixels args) args))))
        (cond
         ((null key)
          (when owned (set-window-parameter window param nil)))
         ((and owned (equal (cadr entry) key)) (push entry entries))
         (t
          (let ((format (if value
                            (apply #'rounded-ui--capsule (window-frame window) args)
                          (rounded-ui--inline-format param args))))
            (when bar
              (setq format (rounded-ui--pad-scroll-bar format bar pixels bg)))
            (set-window-parameter window param format)
            (push (list param key format (and value (car args))
                        (and value (cadr args))) entries))))))
    (puthash window formats rounded-ui--line-formats)
    (if entries (puthash window entries rounded-ui--inline-lines)
      (remhash window rounded-ui--inline-lines))))

(defun rounded-ui--outline-parent-p (frame)
  "Return non-nil if FRAME can host regular and side window outlines."
  (and (not (frame-parent frame))
       (not (eq (frame-parameter frame 'minibuffer) 'only))
       (rounded-ui--svg-supported-p frame)))

(defvar rounded-ui--gaps (make-hash-table :test 'eq :weakness 'key)
  "Frame to (GAP BACKGROUND SAVED-WIDTHS SAVED-COLORS).")

(defun rounded-ui--frame-gap (frame)
  "Return (PADDING . DIVIDER) for FRAME, or nil to keep existing widths."
  (pcase rounded-ui-window-gap
    ('nil nil)
    ('auto (if (and (bound-and-true-p rounded-ui-mode)
                    (> (or (frame-parameter frame 'tab-bar-lines) 0) 0))
               '(0 . 6)
             '(6 . 6)))
    (width (cons width width))))

(defun rounded-ui--gap-width (gap param)
  "Return the width in GAP for frame parameter PARAM."
  (if (eq param 'internal-border-width) (car gap) (cdr gap)))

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
        (when (equal (frame-parameter frame param) (rounded-ui--gap-width gap param))
          (set-frame-parameter frame param original)))
      (rounded-ui--restore-gap-colors frame bg colors))))

(defun rounded-ui--sync-gap (frame bg &optional refresh-colors)
  "Match the internal border and dividers of FRAME to BG.
With REFRESH-COLORS, reapply faces even if BG has not changed."
  (pcase-let* ((old (gethash frame rounded-ui--gaps))
               (`(,previous ,background ,widths ,colors) old)
               (gap (and bg (rounded-ui--frame-gap frame)))
               (update-colors (or refresh-colors (not (equal bg background)))))
    (cond
     ((null gap)
      (when old (rounded-ui--restore-gap frame old)))
     ((or update-colors (not (equal gap previous)))
      ;; Theme changes must not reclaim widths or replace their original values.
      (unless old
        (dolist (param '(internal-border-width right-divider-width bottom-divider-width))
          (push (cons param (frame-parameter frame param)) widths)))
      (unless (equal gap previous)
        (pcase-dolist (`(,param . ,_) widths)
          (when (or (null old) (equal (frame-parameter frame param)
                                      (rounded-ui--gap-width previous param)))
            (set-frame-parameter frame param (rounded-ui--gap-width gap param)))))
      (when update-colors
        (rounded-ui--restore-gap-colors frame background colors)
        (setq colors nil)
        (pcase-dolist (`(,face ,attribute)
                       '((internal-border :background)
                         (window-divider :foreground)
                         (window-divider-first-pixel :foreground)
                         (window-divider-last-pixel :foreground)))
          (push (list face attribute (face-attribute face attribute frame)) colors)
          (set-face-attribute face frame attribute bg)))
      (puthash frame (list gap bg widths colors) rounded-ui--gaps)))))

(defun rounded-ui--gap-changed (_symbol _value operation _where)
  "Refresh divider and mode line geometry after a gap setting OPERATION."
  ;; Variable watchers run before the new value is installed.
  (when (eq operation 'set)
    (set-frame-window-state-change (selected-frame) t)))

(defun rounded-ui--inline-sync (&optional refresh-colors)
  "Refresh inline edges and collect buffer-local sides across frames.
With REFRESH-COLORS, reapply gap colors after a theme change."
  (let ((candidates (make-hash-table :test 'eq)) layouts)
    (dolist (frame (frame-list))
      (let* ((bg (and (rounded-ui--outline-parent-p frame)
                      (rounded-ui--svg-color (face-background 'default frame) frame)))
             (selected (and bg (frame-selected-window frame))))
        (rounded-ui--sync-gap frame bg refresh-colors)
        (when bg (rounded-ui--sync-side-color frame))
        (dolist (window (window-list frame 'no-minibuf))
          (let ((active (eq window selected)))
            (unless (eq active (window-parameter window 'rounded-ui-active))
              (set-window-parameter window 'rounded-ui-active active))
            (rounded-ui--sync-margin-state window)
            (when bg (rounded-ui--inline-window window bg active))
            ;; Prefixes are buffer-local, so every view must agree.
            (let* ((buffer (window-buffer window))
                   (entry (assq buffer layouts))
                   (widths (and bg (rounded-ui--margin-widths window)))
                   (layout (and widths (cons (frame-char-width frame) (cdr widths)))))
              (when widths (puthash window widths candidates))
              (if entry
                  (unless (equal (cdr entry) layout)
                    (setcdr entry 'skip))
                (push (cons buffer (or layout 'skip)) layouts)))))))
    (rounded-ui--sync-prefixes layouts)
    (maphash (lambda (window widths)
               (if (gethash (window-buffer window) rounded-ui--inline-prefixes)
                   (rounded-ui--reserve-margins window widths)
                 (remhash window candidates)))
             candidates)
    (maphash (lambda (window saved)
               (unless (gethash window candidates)
                 (rounded-ui--release-margins window saved)))
             rounded-ui--side-margins)))

(defun rounded-ui--theme-changed (_theme)
  "Reapply gap colors even when a theme leaves the background unchanged."
  (rounded-ui--inline-sync t))

(defun rounded-ui--inline-clear ()
  "Release only settings still owned by the inline renderer."
  (setq rounded-ui--last-fit nil rounded-ui--scroll-window nil)
  (maphash (lambda (window entries)
             (when (windowp window)
               (pcase-dolist (`(,param ,_ ,format . ,_) entries)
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
  (dolist (frame (frame-list))
    (mapc #'rounded-ui--sync-margin-state (window-list frame 'no-minibuf)))
  (maphash #'rounded-ui--release-margins rounded-ui--side-margins)
  (maphash #'rounded-ui--restore-gap rounded-ui--gaps))

(provide 'rounded-ui-window)
;;; rounded-ui-window.el ends here
