;;; rounded-ui-window-test.el --- Outline tests -*- lexical-binding: t; -*-

;; Copyright (C) 2027 kn66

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

;; Test inline outlines, window layouts and minibuffer spacing.
;; Run in graphical Emacs with SVG support and room to split the frame.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rounded-ui)
(require 'org-indent)
(require 'rounded-ui-test-helper)

;;; Test setup

(defun rounded-ui-test--outline-display-p (&optional columns lines)
  "Return non-nil if the frame supports SVG and fits COLUMNS by LINES.
Omit either dimension to skip that size check."
  (and (rounded-ui-test--svg-display-p)
       (or (null columns) (>= (frame-width) columns))
       (or (null lines) (>= (frame-height) lines))))

(defmacro rounded-ui-test--with-single-window (&rest body)
  "Run BODY with one window and `rounded-ui-window-mode' disabled.
Restore the window layout before restoring the original mode setting."
  (declare (indent 0) (debug body))
  (let ((enabled (make-symbol "enabled")))
    `(let ((,enabled rounded-ui-window-mode))
       (rounded-ui-window-mode -1)
       (unwind-protect
           (save-window-excursion
             (delete-other-windows)
             (set-window-scroll-bars nil nil nil nil nil t)
             ,@body)
         (rounded-ui-window-mode (if ,enabled 1 -1))))))

;;; Inline outlines

(ert-deftest rounded-ui-capsule-text-percents ()
  "Escape literal percents with and without a capsule face."
  (let ((plain (rounded-ui--capsule-text (propertize "80%" 'face 'bold)))
        (rounded (rounded-ui--capsule-text (copy-sequence "80%") 'italic)))
    (should (equal-including-properties plain (propertize "80%%" 'face 'bold)))
    (should (equal rounded "80%%"))
    (should (get-text-property 3 'face rounded))))

(ert-deftest rounded-ui-capsule-adjacent-percents ()
  "Keep each percent's own properties when escaping adjacent percents."
  (let ((first (propertize "%" 'face 'bold))
        (second (propertize "%" 'help-echo "Details")))
    (should (equal-including-properties
             (rounded-ui--capsule-text (concat first second "残り" first))
             (concat first first second second "残り" first first)))))

(ert-deftest rounded-ui-inline-full-cache ()
  "Reuse both edges and caps at capacity, clearing only for new images."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local header-line-format nil mode-line-format "Mode")
      (let ((window (selected-window))
            (rounded-ui-mode-line-radius 5)
            (rounded-ui--inline-cache (make-hash-table :test 'equal))
            (rounded-ui--inline-lines (make-hash-table))
            (rounded-ui--line-formats (make-hash-table)))
        (cl-letf (((window-parameter window 'header-line-format) nil)
                  ((window-parameter window 'mode-line-format) nil))
          (rounded-ui--inline-window window "#111111" t)
          (should (= 2 (hash-table-count rounded-ui--inline-cache)))
          (dotimes (i 62) (puthash i t rounded-ui--inline-cache))
          ;; Reinstall the formats without changing their image keys.
          (set-window-parameter window 'header-line-format nil)
          (set-window-parameter window 'mode-line-format nil)
          (cl-letf (((symbol-function 'rounded-ui--caps)
                     (lambda (&rest _) (ert-fail "Rebuilt cached caps")))
                    ((symbol-function 'rounded-ui--inline-edge)
                     (lambda (&rest _) (ert-fail "Rebuilt cached edge"))))
            (rounded-ui--inline-window window "#111111" t))
          (should (= 64 (hash-table-count rounded-ui--inline-cache)))
          (rounded-ui--inline-window window "#222222" t)
          (should (= 2 (hash-table-count rounded-ui--inline-cache))))))))

(ert-deftest rounded-ui-inline-skips-unused-measurements ()
  "Measure only the lines available for decoration."
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local header-line-format "Header" mode-line-format "Mode")
      (let ((window (selected-window))
            (rounded-ui-header-line-radius 5)
            (rounded-ui-mode-line-radius 5)
            (rounded-ui--line-formats (make-hash-table))
            (rounded-ui--inline-lines (make-hash-table))
            measured)
        (cl-letf (((window-parameter window 'mode-line-format) 'none)
                  ((window-parameter window 'header-line-format) nil)
                  ((symbol-function 'rounded-ui--inline-edge-key)
                   (lambda (&rest _) (ert-fail "Unexpected free line")))
                  ((symbol-function 'rounded-ui--window-border-color)
                   (lambda (_frame _active) (push 'border measured) "#000000"))
                  ((symbol-function 'rounded-ui--capsule-key)
                   (lambda (_window _width _bg _border param &rest _)
                     (push param measured) nil)))
          (rounded-ui--inline-window window "#ffffff" t)
          (should (equal measured '(header-line-format border)))
          (should (eq (window-parameter window 'mode-line-format) 'none))
          (setq measured nil)
          (set-window-parameter window 'header-line-format 'none)
          (rounded-ui--inline-window window "#ffffff" t)
          (should-not measured))))))

(defun rounded-ui-test--side-faces (window row &optional sign right-sign)
  "Check the outer pixels and optional SIGN and RIGHT-SIGN of ROW in WINDOW.
Return the faces of the two rules."
  (let* ((edges (window-inside-pixel-edges window))
         (origin (car (window-pixel-edges window)))
         (fringes (window-fringes window))
         (inner (- (car edges) origin (car fringes)))
         (left (- inner (* (car (window-margins window)) (frame-char-width))))
         (right (+ (- (nth 2 edges) origin) (cadr fringes)
                   (* (cdr (window-margins window)) (frame-char-width)) -1))
         (y (+ (window-header-line-height window) (window-tab-line-height window)
               (nth 2 (window-line-height row window)))))
    (when sign
      (let ((pos (posn-at-x-y (1- inner) y window t)))
        (should (eq (posn-area pos) 'left-margin))
        (should (equal sign (car (posn-string pos))))))
    (when right-sign
      (let ((pos (posn-at-x-y (- right (frame-char-width)) y window t)))
        (should (eq (posn-area pos) 'right-margin))
        (if (eq right-sign 'blank)
            (should-not (equal "+" (car (posn-string pos))))
          (should (equal right-sign (car (posn-string pos)))))))
    (cl-loop for x in (list left right)
             for area in '(left-margin right-margin)
             for pos = (posn-at-x-y x y window t)
             for glyph = (car (posn-string pos))
             do (should (eq area (posn-area pos)))
             do (should (= 1 (car (posn-object-width-height pos))))
             collect (get-text-property 0 'face glyph))))

(ert-deftest rounded-ui-window-agent-shell-prefixes ()
  "Keep both borders beside indented replies, wrapped text and chat prompts."
  (skip-unless (rounded-ui-test--outline-display-p 50 14))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local major-mode 'agent-shell-mode truncate-lines nil)
      (insert "Agent\n")
      (let ((reply (point)))
        (insert (propertize (make-string (+ (window-width) 10) ?x)
                            'line-prefix "  " 'wrap-prefix "    ") "\n")
        (let* ((prompt (point))
               (input (progn (insert "Question\n") (make-overlay prompt (1- (point)))))
               (window (selected-window)))
          (overlay-put input 'line-prefix "    ")
          (goto-char (point-min))
          (set-buffer-modified-p nil)
          (rounded-ui-window-mode 1)
          (rounded-ui-test--wait-for-layout)
          (dolist (row '(0 1 2 3))
            (rounded-ui-test--side-faces window row))
          (should (= (car (posn-x-y (posn-at-point reply))) (* 2 (frame-char-width))))
          (should (= (car (posn-x-y (posn-at-point prompt))) (* 4 (frame-char-width))))
          (overlay-put input 'line-prefix "")
          (rounded-ui-test--wait-for-layout)
          (rounded-ui-test--side-faces window 3)
          (should (zerop (car (posn-x-y (posn-at-point prompt)))))
          (delete-overlay input)
          (rounded-ui-test--wait-for-layout)
          (rounded-ui-test--side-faces window 3)
          (rounded-ui-window-mode -1)
          (should-not (buffer-modified-p))
          (should-not (overlays-in (point-min) (point-max)))
          (should (equal "  " (get-text-property reply 'line-prefix)))
          (should (equal "    " (get-text-property reply 'wrap-prefix))))))))

;; `dired-subtree' puts one indent overlay over all lines of a subtree.
(ert-deftest rounded-ui-window-dired-subtree-prefixes ()
  "Keep both borders beside nested Dired subtrees."
  (skip-unless (rounded-ui-test--outline-display-p 50 14))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local major-mode 'dired-mode truncate-lines t)
      (insert "audio\nalbum\nsong\nother\nvideo\n")
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (let* ((line (lambda (n) (goto-char (point-min)) (pos-bol (1+ n))))
             (outer (make-overlay (funcall line 1) (funcall line 4)))
             (inner (make-overlay (funcall line 2) (funcall line 3)))
             (window (selected-window))
             (check (lambda (columns)
                      (rounded-ui-test--wait-for-layout)
                      (cl-loop for column in columns for row from 0
                               do (rounded-ui-test--side-faces window row)
                               (should (= (car (posn-x-y (posn-at-point (funcall line row))))
                                          (* column (frame-char-width))))))))
        (overlay-put outer 'line-prefix "  ")
        (overlay-put inner 'line-prefix "    ")
        (goto-char (point-min))
        (funcall check '(0 2 4 2 0))
        (delete-overlay inner)
        (funcall check '(0 2 2 2 0))
        (delete-overlay outer)
        (funcall check '(0 0 0 0 0))
        (rounded-ui-window-mode -1)
        (should-not (overlays-in (point-min) (point-max)))))))

(ert-deftest rounded-ui-inline-org-indent ()
  "Keep both margin rules and Org indentation visible across edits."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "#+title: Example\n* Title\n** Child\nBody text."
              (make-string (* 2 (window-width)) ?x) "\n")
      (goto-char (point-min))
      (forward-line 3)
      (org-mode)
      (visual-line-mode 1)
      (org-indent-mode 1)
      (org-indent-indent-buffer)
      (set-window-fringes nil 8 8)
      (redisplay t)
      (let ((overlays (overlays-in (point-min) (point-max)))
            (x (car (posn-x-y (posn-at-point))))
            (line (get-text-property (point) 'line-prefix))
            (wrap (get-text-property (point) 'wrap-prefix)))
        (should (> x 0))
        (should (and line wrap))
        (rounded-ui-window-mode 1)
        (dotimes (i 2)
          (when (= i 1) (save-excursion (insert "a")))
          (redisplay t)
          (dolist (row '(0 3 4))
            (rounded-ui-test--side-faces (selected-window) row))
          (should (= x (car (posn-x-y (posn-at-point)))))
          (should (equal overlays (overlays-in (point-min) (point-max)))))
        (rounded-ui-window-mode -1)
        (should (equal-including-properties line (get-char-property (point) 'line-prefix)))
        (should (equal-including-properties wrap (get-char-property (point) 'wrap-prefix)))))))

(ert-deftest rounded-ui-org-modern-indent ()
  "Keep bracket prefixes and exclude border marks from block indentation."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (org-mode)
      (insert "#+begin_src\nbody\n#+end_src\n")
      (goto-char (point-min))
      (let* ((bracket (propertize "│" 'face 'org-modern-indent-bracket-line))
             (indented (concat (propertize "  " 'face '(org-indent default)) bracket))
             (body (pos-bol 2)))
        (cl-letf (((get 'org-modern-indent-bracket-line 'face-alias) 'default)
                  ((symbol-function 'org-modern-indent--draw-block)
                   (lambda (_beg _end _beg0 _end0 indent _real) indent)))
          (dolist (prefix (list bracket indented))
            (add-text-properties (point-min) (point-max)
                                 (list 'line-prefix prefix 'wrap-prefix prefix))
            (rounded-ui-window-mode 1)
            (redisplay t)
            (rounded-ui-test--side-faces (selected-window) 1)
            (let ((width (length (get-text-property (point) 'line-prefix))))
              (should (= (length prefix)
                         (org-modern-indent--draw-block
                          body body (point) (point-max) width 0))))
            (rounded-ui-window-mode -1)
            (dolist (prop '(line-prefix wrap-prefix))
              (should (equal-including-properties
                       prefix (get-text-property body prop))))))))))

(ert-deftest rounded-ui-org-major-mode-change ()
  "Restore Org prefixes before changing the buffer's major mode."
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "* Heading\nBody\n")
      (goto-char (point-min))
      (org-mode)
      (org-indent-mode 1)
      (org-indent-indent-buffer)
      (let ((line (get-text-property 1 'line-prefix))
            (wrap (get-text-property 1 'wrap-prefix))
            (rounded-ui--inline-prefixes (make-hash-table :test 'eq))
            (rounded-ui--external-prefixes (make-hash-table :test 'eq)))
        (rounded-ui--sync-prefixes (list (cons (current-buffer) '(8 . 1))))
        (rounded-ui--org-edges (selected-window))
        (should (eq line (get-text-property 0 'rounded-ui-original
                                            (get-text-property 1 'line-prefix))))
        (should (eq wrap (get-text-property 0 'rounded-ui-original
                                            (get-text-property 1 'wrap-prefix))))
        (fundamental-mode)
        (should (eq line (get-text-property 1 'line-prefix)))
        (should (eq wrap (get-text-property 1 'wrap-prefix)))
        (should-not (gethash (current-buffer) rounded-ui--inline-prefixes))))))

(ert-deftest rounded-ui-org-shared-window-ranges ()
  "Cache each Org view across prefix edits and invalidate both on reindent."
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (org-mode)
      (dotimes (_ 200) (insert "Body\n"))
      (goto-char (point-min))
      (put-text-property (point-min) (point-max) 'line-prefix "")
      (let* ((first (selected-window))
             (second (split-window-below))
             (line-prefix (copy-sequence "|"))
             (wrap-prefix line-prefix)
             (rounded-ui--inline-prefixes (make-hash-table :test 'eq))
             (decorate (symbol-function 'rounded-ui--org-prefixes))
             (scans 0))
        (set-window-point second 501)
        (set-window-start second 501)
        (puthash (current-buffer) (list nil line-prefix) rounded-ui--inline-prefixes)
        (cl-letf (((symbol-function 'rounded-ui--org-prefixes)
                   (lambda (&rest args)
                     (cl-incf scans)
                     (apply decorate args))))
          (dotimes (_ 5)
            (rounded-ui--org-edges first)
            (rounded-ui--org-edges second))
          (should (= scans 2))
          (put-text-property 1 6 'line-prefix "")
          (rounded-ui--org-edges second)
          (rounded-ui--org-edges first)
          (should (= scans 4))
          (should (equal (get-text-property 1 'line-prefix) "|")))))))

(ert-deftest rounded-ui-org-hidden-prefixes ()
  "Skip hidden Org text and decorate it when the overlay is removed."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "* Heading\nFirst\nHidden\nLast\n")
      (org-mode)
      (org-indent-mode 1)
      (org-indent-indent-buffer)
      (goto-char (point-min))
      (forward-line 1)
      (let* ((first (point))
             (hidden (pos-bol 2))
             (last (pos-bol 3))
             (fold (make-overlay hidden last))
             (props '(line-prefix wrap-prefix))
             (original (copy-sequence (text-properties-at hidden))))
        (overlay-put fold 'invisible t)
        (rounded-ui-window-mode 1)
        (redisplay t)
        (dolist (prop props)
          (should (equal-including-properties (get-text-property hidden prop)
                                              (plist-get original prop)))
          (should-not (equal (get-text-property first prop) (plist-get original prop)))
          (should (equal-including-properties (get-text-property first prop)
                                              (get-text-property last prop))))
        (delete-overlay fold)
        (redisplay t)
        (dolist (prop props)
          (should (equal-including-properties (get-text-property first prop)
                                              (get-text-property hidden prop))))
        (move-overlay fold hidden last)
        (rounded-ui-window-mode -1)
        (dolist (prop props)
          (should (equal-including-properties (get-text-property hidden prop)
                                              (plist-get original prop))))))))

(ert-deftest rounded-ui-org-fringe-prefixes ()
  "Keep both borders alongside fringe bitmaps and hidden block markup."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (dolist (indent '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (org-mode)
        (insert "* Heading\n** Child\n#+begin_src emacs-lisp\n(message \"test\")\n#+end_src\n")
        (goto-char (point-min))
        (forward-line 2)
        (when indent
          (org-indent-mode 1)
          (org-indent-indent-buffer))
        (add-to-invisibility-spec 'hidden-markup)
        (let ((start (point))
              (end (pos-bol 3))
              (bitmap (propertize " " 'display '(left-fringe right-triangle))))
          (unless indent
            (add-text-properties start (point-max)
                                 (list 'line-prefix bitmap 'wrap-prefix bitmap)))
          (put-text-property start (+ start 8) 'invisible 'hidden-markup)
          (put-text-property end (+ end 6) 'invisible 'hidden-markup)
          (let ((original (buffer-substring start (point-max))))
            (rounded-ui-window-mode 1)
            (rounded-ui-test--wait-for-layout)
            (dolist (row '(2 3 4))
              (rounded-ui-test--side-faces (selected-window) row))
            (should (invisible-p start))
            (should (invisible-p end))
            (dolist (prop '(line-prefix wrap-prefix))
              (let* ((before (get-text-property 0 prop original))
                     (after (get-text-property start prop)))
                (should (equal-including-properties
                         before (substring after (length line-prefix))))))
            (rounded-ui-window-mode -1)
            (should (equal-including-properties
                     original (buffer-substring start (point-max))))))))))

(ert-deftest rounded-ui-truncated-line-arrows ()
  "Keep native truncation indicators at both ends of a long line."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (set-window-fringes nil 8 8)
      (setq-local truncate-lines t display-line-numbers t)
      (insert "short\n")
      (let ((start (point)))
        (insert (make-string 100000 ?x))
        (goto-char start)
        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)
        (rounded-ui-test--side-faces (selected-window) 1)
        (should (eq (cadr (fringe-bitmaps-at-pos start)) 'right-arrow))
        (goto-char (point-max))
        (rounded-ui-test--wait-for-layout)
        (should (eq (car (fringe-bitmaps-at-pos start)) 'left-arrow))
        (goto-char start)
        (set-window-hscroll nil 0)
        (delete-region start (point-max))
        (save-excursion (insert (make-string (window-max-chars-per-line) ?x)))
        (rounded-ui-test--wait-for-layout)
        (should-not (cadr (fringe-bitmaps-at-pos start)))
        (save-excursion (insert "x"))
        (rounded-ui-test--wait-for-layout)
        (should (eq (cadr (fringe-bitmaps-at-pos start)) 'right-arrow))))))

(ert-deftest rounded-ui-horizontal-scroll-arrows ()
  "Show native arrows as typing scrolls an ordinary line horizontally."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (set-window-fringes nil 8 8)
      (setq-local truncate-lines t display-line-numbers t)
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (let ((width (window-max-chars-per-line))
            (auto-hscroll-mode t))
        (insert (make-string (+ width 2) ?j))
        (rounded-ui-test--wait-for-layout)
        (should (> (window-hscroll) 0))
        (should (eq (car (fringe-bitmaps-at-pos (point))) 'left-arrow))
        (insert (make-string width ?j))
        (goto-char width)
        (set-window-hscroll nil (/ width 2))
        (rounded-ui-test--wait-for-layout)
        (should (equal (fringe-bitmaps-at-pos (point)) '(left-arrow right-arrow nil)))
        (goto-char (point-min))
        (set-window-hscroll nil 0)
        (rounded-ui-test--wait-for-layout)
        (should (equal (fringe-bitmaps-at-pos (point))
                       '(nil right-arrow nil)))))))

(ert-deftest rounded-ui-inline-prefix-ownership ()
  "Respect existing and newly installed prefixes and restore on buffer switch."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (let ((original (current-buffer)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (set-window-fringes nil 8 8)
        (setq-local line-prefix "Package " wrap-prefix "Wrap ")
        (rounded-ui-window-mode 1)
        (should (equal line-prefix "Package "))
        (setq-local line-prefix nil)
        (rounded-ui--inline-sync)
        (rounded-ui-test--wait-for-layout)
        (rounded-ui-test--side-faces (selected-window) 0)
        (should (equal wrap-prefix "Wrap "))
        (set-window-buffer nil original)
        (rounded-ui--inline-sync)
        (should-not line-prefix)
        (set-window-buffer nil (current-buffer))
        (rounded-ui--inline-sync)
        (setq-local line-prefix "New ")
        (rounded-ui-window-mode -1)
        (should (equal line-prefix "New "))
        (should (equal wrap-prefix "Wrap "))))))

(ert-deftest rounded-ui-inline-line-prefix-changes ()
  "Yield the margins to a new line prefix and reclaim them on removal."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "First\nSecond")
      (goto-char 1)
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (should (equal (window-margins) '(1 . 1)))
      (setq-local line-prefix "Package ")
      (rounded-ui-test--wait-for-layout)
      (should (equal line-prefix "Package "))
      (should (equal (window-margins) '(nil . nil)))
      (should-not wrap-prefix)
      (setq-local line-prefix nil)
      (rounded-ui-test--wait-for-layout)
      (should (equal (window-margins) '(1 . 1)))
      (rounded-ui-test--side-faces (selected-window) 1)
      (rounded-ui-window-mode -1)
      (should-not line-prefix)
      (should-not wrap-prefix))))

(ert-deftest rounded-ui-inline-released-wrap-prefix ()
  "Resume both margin rules when a package releases its wrap prefix."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local wrap-prefix "Package " truncate-lines nil)
      (insert (make-string (* 2 (window-width)) ?x))
      (goto-char 1)
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (should (equal wrap-prefix "Package "))
      (setq-local wrap-prefix nil)
      (rounded-ui-test--wait-for-layout)
      (should wrap-prefix)
      (rounded-ui-test--side-faces (selected-window) 1)
      (rounded-ui-window-mode -1)
      (should-not wrap-prefix))))

(ert-deftest rounded-ui-inactive-border-colors ()
  "Match both margin rules to the inactive top edge in a shared buffer."
  (skip-unless (rounded-ui-test--outline-display-p 65))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (set-window-fringes nil 8 8)
      (let* ((other (split-window-right))
             (frame (selected-frame))
             (face 'rounded-ui-window-border-inactive)
             (original (face-attribute face :foreground frame)))
        (unwind-protect
            (progn
              (rounded-ui-window-mode 1)
              (dolist (color '(unspecified "#306090"))
                (set-face-attribute face frame :foreground color)
                (set-frame-window-state-change frame t)
                (rounded-ui-test--wait-for-layout)
                (let* ((pos (posn-at-x-y 2 2 other t))
                       (svg (plist-get (cdr (posn-image pos)) :data)))
                  (should (string-match "stroke=\"\\(#[[:xdigit:]]+\\)\"" svg))
                  (let ((stroke (match-string 1 svg)))
                    (dolist (faces (rounded-ui-test--side-faces other 0))
                      (should (memq 'rounded-ui-window-side faces))
                      (should (zerop (color-distance
                                      (face-foreground 'rounded-ui-window-side frame t)
                                      stroke))))))))
          (set-face-attribute face frame :foreground original))))))

(ert-deftest rounded-ui-active-border-color ()
  "The selected window looks the same with matching explicit side colors."
  (skip-unless (and (rounded-ui-test--outline-display-p 65)
                    (fboundp 'x-export-frames)))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format nil cursor-type nil)
      (insert "Fringe sample\n")
      (set-window-fringes nil 8 8)
      (let* ((frame (selected-frame))
             (side 'rounded-ui-window-side)
             (original (face-attribute side :foreground frame))
             (active (face-foreground 'rounded-ui-window-border-active frame 'default))
             (remaps (copy-tree face-remapping-alist)))
        (unwind-protect
            (progn
              (set-face-attribute side frame :foreground 'unspecified)
              (rounded-ui-window-mode 1)
              (rounded-ui-test--wait-for-layout)
              (let ((drawn (x-export-frames frame 'png)))
                (set-face-foreground side active frame)
                (rounded-ui-test--wait-for-layout)
                (should (equal drawn (x-export-frames frame 'png))))
              (rounded-ui-window-mode -1)
              (should (equal remaps face-remapping-alist)))
          (set-face-attribute side frame :foreground original))))))

(ert-deftest rounded-ui-window-margin-ownership ()
  "Preserve existing margins, replacement margins and fringe placement."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (set-window-fringes nil 6 8 t t)
      (set-window-margins nil 2 3)
      (rounded-ui-window-mode 1)
      (should (equal (window-margins) '(2 . 3)))
      (should (equal (window-fringes) '(6 8 t t)))
      (should-not line-prefix)
      (set-window-margins nil nil nil)
      (rounded-ui-test--wait-for-layout)
      (should (equal (window-margins) '(1 . 1)))
      (should (equal (window-fringes) '(6 8 nil t)))
      (set-window-margins nil 3 2)
      (rounded-ui-window-mode -1)
      (should (equal (window-margins) '(3 . 2)))
      (should (equal (window-fringes) '(6 8 t t))))))

(ert-deftest rounded-ui-window-restored-margins ()
  "Keep the same border columns across repeated configuration restores."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (dolist (margins '((nil . nil) (1 . 1)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (set-window-margins nil (car margins) (cdr margins))
        (rounded-ui-window-mode 1)
        (dotimes (_ 3)
          (save-window-excursion
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (rounded-ui--inline-sync)))
          (rounded-ui--inline-sync)
          (should (equal (window-margins) (if (car margins) '(2 . 2) '(1 . 1))))
          (should line-prefix))
        (rounded-ui-window-mode -1)
        (should (equal (window-margins) margins))))))

(ert-deftest rounded-ui-window-sidebars ()
  "Outline each side window and restore its original margins and lines."
  (skip-unless (rounded-ui-test--outline-display-p 65 20))
  (rounded-ui-test--with-single-window
    (dolist (side '(left right top bottom))
      (with-temp-buffer
        (insert "First\nSecond\nThird\n")
        (goto-char (point-min))
        (setq-local header-line-format nil mode-line-format nil)
        (let ((window (display-buffer-in-side-window
                       (current-buffer) `((side . ,side) (window-width . 24)
                                          (window-height . 8)))))
          (set-window-margins window 1 nil)
          (rounded-ui-window-mode 1)
          (rounded-ui-test--wait-for-layout)
          (should (equal (window-margins window) '(2 . 1)))
          (rounded-ui-test--side-faces window 0)
          (should (> (window-header-line-height window) 0))
          (should (> (window-mode-line-height window) 0))
          (rounded-ui-window-mode -1)
          (should (equal (window-margins window) '(1 . nil)))
          (should-not (window-parameter window 'header-line-format))
          (should-not (window-parameter window 'mode-line-format))
          (delete-window window))))))

(ert-deftest rounded-ui-window-tab-margins ()
  "Keep border columns and a pre-existing margin when returning to a tab."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (let ((tabs (frame-parameter nil 'tabs))
          (tab-bar-show nil)
          (tab-bar-new-tab-choice t))
      (unwind-protect
          (with-temp-buffer
            (tab-bar-tabs-set nil)
            (switch-to-buffer (current-buffer))
            (set-window-margins nil 1 nil)
            (rounded-ui-window-mode 1)
            (tab-bar-new-tab)
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (rounded-ui-test--wait-for-layout)
              (should (equal (window-margins) '(1 . 1)))
              (tab-bar-select-tab 1))
            (rounded-ui-test--wait-for-layout)
            (should (equal (window-margins) '(2 . 1)))
            (should line-prefix)
            (rounded-ui-window-mode -1)
            (should (equal (window-margins) '(1 . nil))))
        (tab-bar-tabs-set tabs)))))

(ert-deftest rounded-ui-window-buffer-margin-ownership ()
  "Preserve the new buffer's margins even when they match reserved columns."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (let ((source (current-buffer)))
        (pcase-dolist (`(,margins ,wait)
                       '(((3 . 1) t) ((1 . 1) t) ((2 . 1) t) ((1 . 2) nil)))
          (switch-to-buffer source)
          (rounded-ui-window-mode 1)
          (should (equal (window-margins) '(1 . 1)))
          (with-temp-buffer
            (setq-local left-margin-width (car margins)
                        right-margin-width (cdr margins))
            (switch-to-buffer (current-buffer))
            (when wait (rounded-ui-test--wait-for-layout))
            (if (equal margins '(1 . 1))
                (should (equal (window-margins) '(2 . 2)))
              (should (equal (window-margins) margins))
              (should-not line-prefix))
            (rounded-ui-window-mode -1)
            (should (equal (window-margins) margins))))))))

(ert-deftest rounded-ui-window-same-buffer-margin-reset ()
  "Respect buffer-local margins when a package reapplies them."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (dolist (margins '((1 . nil) (nil . 1) (1 . 1)))
      (dolist (wait '(nil t))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (set-window-fringes nil 6 8 t t)
          (rounded-ui-window-mode 1)
          (should (equal (window-margins) '(1 . 1)))
          (setq-local left-margin-width (or (car margins) 0)
                      right-margin-width (or (cdr margins) 0))
          (set-window-buffer nil (current-buffer))
          (when wait
            (rounded-ui-test--wait-for-layout)
            (should (equal (window-margins)
                           (cons (if (car margins) 2 1) (if (cdr margins) 2 1)))))
          (rounded-ui-window-mode -1)
          (should (equal (window-margins) margins))
          (should (equal (window-fringes) '(6 8 t t))))))))

(ert-deftest rounded-ui-window-single-margin-replaces-borders ()
  "Keep a single margin explicitly set while both borders are visible."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (dolist (margins '((1 . nil) (nil . 1)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (rounded-ui-window-mode 1)
        (should (equal (window-margins) '(1 . 1)))
        (set-window-margins nil (car margins) (cdr margins))
        (should (equal (window-margins) margins))
        (rounded-ui-test--wait-for-layout)
        (should (equal (window-margins) (if (car margins) '(2 . 1) '(1 . 2))))
        (rounded-ui-window-mode -1)
        (should (equal (window-margins) margins))))))

(ert-deftest rounded-ui-window-cleared-margin-keeps-shared-border ()
  "Keep both borders when one margin is cleared opposite a shared margin."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (dolist (margins '((1 . nil) (nil . 1)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "line")
        (set-window-margins nil (car margins) (cdr margins))
        (rounded-ui-window-mode 1)
        (let ((widths (if (car margins) '(2 . 1) '(1 . 2))))
          (should (equal (window-margins) widths))
          (set-window-margins nil (and (car margins) 2) (and (cdr margins) 2))
          (rounded-ui-test--wait-for-layout)
          (should (equal (window-margins) widths))
          (rounded-ui-test--side-faces (selected-window) 0))
        (rounded-ui-window-mode -1)
        (should (equal (window-margins) margins))))))

(ert-deftest rounded-ui-window-left-margin-signs ()
  "Keep signs inside the border as one of two windows scrolls."
  (skip-unless (rounded-ui-test--outline-display-p 65 12))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (i (frame-height)) (insert (format "line %d\n" i)))
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (let ((first (make-overlay 1 1))
            (next (make-overlay (line-beginning-position 2) (line-beginning-position 2))))
        (overlay-put first 'before-string (rounded-ui--margin 'left-margin "!"))
        (overlay-put next 'before-string (rounded-ui--margin 'left-margin "+"))
        (set-window-margins nil 1 nil)
        (rounded-ui-window-mode 1)
        (let ((other (split-window-right)))
          (rounded-ui-test--wait-for-layout)
          (dolist (window (window-list))
            (should (equal (window-margins window) '(2 . 1)))
            (rounded-ui-test--side-faces window 0 "!")
            (rounded-ui-test--side-faces window 1 "+"))
          (forward-line 1)
          (set-window-start nil (point))
          (rounded-ui-test--wait-for-layout)
          (rounded-ui-test--side-faces (selected-window) 0 "+")
          (rounded-ui-test--side-faces other 0 "!"))
        (rounded-ui-window-mode -1)
        (dolist (window (window-list))
          (should (equal (window-margins window) '(1 . nil))))
        (should-not line-prefix)
        (should-not wrap-prefix)
        (let ((remaining (overlays-in 1 (point-max))))
          (should (= (length remaining) 2))
          (should (memq first remaining))
          (should (memq next remaining)))
        (should-not (buffer-modified-p))))))

(ert-deftest rounded-ui-window-right-margin-signs ()
  "Keep right signs inside the border across splits, scrolling and removal."
  (skip-unless (rounded-ui-test--outline-display-p 65 12))
  (rounded-ui-test--with-single-window
    (dolist (left '(nil 1))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (dotimes (_ (frame-height)) (insert "line\n"))
        (goto-char 1)
        (let ((first (make-overlay 1 1))
              (next (make-overlay 6 6))
              (sign (rounded-ui--margin 'right-margin "!")))
          (overlay-put first 'before-string sign)
          (overlay-put next 'before-string (rounded-ui--margin 'right-margin "+"))
          (when left
            (overlay-put (make-overlay 1 1) 'before-string (rounded-ui--margin 'left-margin "-")))
          (set-window-margins nil left 1)
          (rounded-ui-window-mode 1)
          (let ((other (split-window-right)))
            (rounded-ui-test--wait-for-layout)
            (dolist (window (window-list))
              (should (equal (window-margins window) (cons (if left 2 1) 2)))
              (rounded-ui-test--side-faces window 0 (and left "-") "!")
              (rounded-ui-test--side-faces window 1 nil "+")
              (rounded-ui-test--side-faces window 2))
            (forward-line 1)
            (set-window-start nil (point))
            (rounded-ui-test--wait-for-layout)
            (rounded-ui-test--side-faces (selected-window) 0 nil "+")
            (rounded-ui-test--side-faces other 0 (and left "-") "!")
            (delete-overlay next)
            (rounded-ui-test--wait-for-layout)
            (rounded-ui-test--side-faces (selected-window) 0 nil 'blank)
            (rounded-ui-window-mode -1)
            (should (eq sign (overlay-get first 'before-string)))
            (dolist (window (window-list))
              (should (equal (window-margins window) (cons left 1))))
            (delete-window other)))))))

(ert-deftest rounded-ui-window-cloned-margin-signs ()
  "Keep each window's border and first sign when copying a window state."
  (skip-unless (rounded-ui-test--outline-display-p 40 16))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Body\n")
      (goto-char 1)
      (let ((sign (make-overlay 1 1)))
        (overlay-put sign 'before-string (rounded-ui--margin 'right-margin "!"))
        (set-window-margins nil 1 1)
        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)
        (let* ((source (selected-window))
               (state (window-state-get source))
               (clone (split-window-below)))
          (window-state-put state clone 'safe)
          (rounded-ui-test--wait-for-layout)
          (dolist (window (list source clone))
            (rounded-ui-test--side-faces window 0 nil "!"))
          (rounded-ui-window-mode -1)
          (dolist (window (list source clone))
            (should (equal (window-margins window) '(1 . 1))))
          (should (equal (overlays-in 1 (point-max)) (list sign))))))))

(ert-deftest rounded-ui-window-right-margin-updates ()
  "Reuse unchanged prefixes and track sign changes without buffer edits."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "one\ntwo\n")
      (goto-char 1)
      (let* ((window (selected-window))
             (saved (make-rounded-ui--margin-state))
             (line-prefix " |")
             (source (make-overlay 1 1))
             (text (rounded-ui--margin 'right-margin "+")))
        (overlay-put source 'before-string text)
        (rounded-ui--align-right-margin window saved)
        (let* ((signs (rounded-ui--margin-state-signs saved))
               (mark (rounded-ui--sign-mark (gethash source signs)))
               (prefix (overlay-get mark 'line-prefix)))
          (rounded-ui--align-right-margin window saved)
          (should (eq signs (rounded-ui--margin-state-signs saved)))
          (should (eq prefix (overlay-get mark 'line-prefix)))
          (put-text-property 0 1 'display '((margin right-margin) "!") text)
          (move-overlay source 5 5)
          (rounded-ui--align-right-margin window saved)
          (should (= 5 (overlay-start mark)))
          (should (equal-including-properties (overlay-get mark 'line-prefix)
                                              (concat text "|")))
          (setq line-prefix " :")
          (delete-overlay mark)
          (rounded-ui--align-right-margin window saved)
          (should (eq (overlay-buffer mark) (current-buffer)))
          (should (equal-including-properties (overlay-get mark 'line-prefix)
                                              (concat text ":")))
          (delete-overlay source)
          (rounded-ui--align-right-margin window saved)
          (should-not (overlay-buffer mark))
          (should (zerop (hash-table-count signs))))))))

(ert-deftest rounded-ui-window-right-margin-fold ()
  "Show a right sign brought into view by folding more than a screen."
  (skip-unless (rounded-ui-test--outline-display-p 50 8))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "first")
      (let ((start (point)))
        (dotimes (_ (* 2 (frame-height))) (insert "\nhidden"))
        (let ((fold (make-overlay start (point))))
          (insert "\n")
          (overlay-put (make-overlay (point) (point)) 'before-string
                       (rounded-ui--margin 'right-margin "+"))
          (insert "last\n")
          (goto-char (point-min))
          (set-window-margins nil nil 1)
          (rounded-ui-window-mode 1)
          (rounded-ui-test--wait-for-layout)
          (overlay-put fold 'invisible t)
          (rounded-ui-test--wait-for-layout)
          (rounded-ui-test--side-faces (selected-window) 1 nil "+")
          (delete-overlay fold)
          (rounded-ui-test--wait-for-layout)
          (rounded-ui-test--side-faces (selected-window) 1 nil 'blank)
          (rounded-ui-window-mode -1))))))

(ert-deftest rounded-ui-window-signed-margin ()
  "Leave wider margins and their signs untouched."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (pcase-dolist (`(,area ,margins)
                   '((left-margin (2 . nil)) (right-margin (nil . 2))))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "line\n")
        (let ((marker (make-overlay 1 1))
              (sign (rounded-ui--margin area "!")))
          (overlay-put marker 'before-string sign)
          (set-window-margins nil (car margins) (cdr margins))
          (rounded-ui-window-mode 1)
          (rounded-ui-test--wait-for-layout)
          (should (equal (window-margins) margins))
          (should-not line-prefix)
          (should-not wrap-prefix)
          (should (eq sign (overlay-get marker 'before-string)))
          (rounded-ui-window-mode -1)
          (should (equal (window-margins) margins))
          (should (eq sign (overlay-get marker 'before-string))))))))

(ert-deftest rounded-ui-window-persistent-fringes ()
  "Restore persistent fringe placement across ordinary buffer changes."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (dolist (margins '((nil . nil) (3 . 1)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (set-window-fringes nil 6 8 t t)
        (rounded-ui-window-mode 1)
        (should (equal (window-fringes) '(6 8 nil t)))
        (with-temp-buffer
          (setq-local left-margin-width (car margins)
                      right-margin-width (cdr margins))
          (switch-to-buffer (current-buffer))
          (rounded-ui-test--wait-for-layout)
          (if (car margins)
              (should (equal (window-fringes) '(6 8 t t)))
            (should (equal (window-fringes) '(6 8 nil t))))
          (rounded-ui-window-mode -1)
          (should (equal (window-fringes) '(6 8 t t)))
          (should (equal (window-margins) margins)))))))

(ert-deftest rounded-ui-window-keep-margins ()
  "Release inherited columns after set-window-buffer with KEEP-MARGINS."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (dolist (wait '(nil t))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (set-window-fringes nil 6 8 t)
        (rounded-ui-window-mode 1)
        (should (equal (window-margins) '(1 . 1)))
        (with-temp-buffer
          (setq-local left-margin-width 1 right-margin-width 1)
          (set-window-buffer (selected-window) (current-buffer) t)
          (when wait
            (rounded-ui-test--wait-for-layout)
            (should line-prefix)
            (should (equal (window-margins) '(1 . 1))))
          (rounded-ui-window-mode -1)
          (should (equal (window-margins) '(nil . nil)))
          (should (equal (window-fringes) '(6 8 t nil))))))))

(ert-deftest rounded-ui-window-split-keep-margins ()
  "Keep independent fringe settings when only the split changes buffer."
  (skip-unless (rounded-ui-test--outline-display-p 65))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (set-window-fringes nil 6 8 t t)
      (rounded-ui-window-mode 1)
      (let ((other (split-window-right)))
        (with-temp-buffer
          (set-window-buffer other (current-buffer) t)
          (rounded-ui-window-mode -1)
          (should (equal (window-margins) '(nil . nil)))
          (should (equal (window-margins other) '(nil . nil)))
          (should (equal (window-fringes) '(6 8 t t)))
          (should (equal (window-fringes other) '(6 8 t nil))))))))

(ert-deftest rounded-ui-window-one-sided-margin-change ()
  "Release each reserved margin independently on sync and disable."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rounded-ui-window-mode 1)
      (should (equal (window-margins) '(1 . 1)))
      (set-window-margins nil 3 1)
      (rounded-ui--inline-sync)
      (should (equal (window-margins) '(3 . nil)))
      (set-window-margins nil nil nil)
      (rounded-ui--inline-sync)
      (should (equal (window-margins) '(1 . 1)))
      (set-window-margins nil 1 2)
      (rounded-ui-window-mode -1)
      (should (equal (window-margins) '(nil . 2))))))

(ert-deftest rounded-ui-inline-shared-fringes ()
  "Draw both sides independently of the fringe widths in each view."
  (skip-unless (rounded-ui-test--outline-display-p 65))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (set-window-fringes nil 8 8)
      (let ((other (split-window-right)))
        (set-window-fringes other 4 4)
        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)
        (dolist (window (list (selected-window) other))
          (rounded-ui-test--side-faces window 0))
        (should (equal (window-fringes other) '(4 4 nil nil)))
        (rounded-ui-window-mode -1)
        (should-not line-prefix)
        (should-not wrap-prefix)))))

(ert-deftest rounded-ui-window-tab-padding ()
  "Keep frame padding and split dividers when rounded tabs appear."
  (skip-unless (rounded-ui-test--outline-display-p 65 18))
  (rounded-ui-test--with-single-window
    (let ((rounded-ui-window-gap (eval (car (get 'rounded-ui-window-gap 'standard-value)) t))
          (enabled rounded-ui-mode)
          (visible tab-bar-mode))
      (unwind-protect
          (progn
            (split-window-right)
            (tab-bar-mode -1)
            (rounded-ui-mode 1)
            (rounded-ui-window-mode 1)
            (should (= 6 (frame-internal-border-width)))
            (tab-bar-mode 1)
            (rounded-ui-test--wait-for-layout)
            (should (= 6 (frame-internal-border-width)))
            (should (= 6 (window-right-divider-width)))
            (rounded-ui-mode -1)
            (should (= 6 (frame-internal-border-width)))
            (rounded-ui-mode 1)
            (should (= 6 (frame-internal-border-width)))
            (tab-bar-mode -1)
            (rounded-ui-test--wait-for-layout)
            (should (= 6 (frame-internal-border-width))))
        (tab-bar-mode (if visible 1 -1))
        (rounded-ui-mode (if enabled 1 -1))))))

(ert-deftest rounded-ui-window-gaps ()
  "Apply equal gaps, restore previous settings and preserve later edits."
  (skip-unless (rounded-ui-test--outline-display-p 65 18))
  (rounded-ui-test--with-single-window
    (let* ((frame (selected-frame))
           (border (frame-parameter frame 'internal-border-width))
           (matte (face-attribute 'internal-border :background frame))
           (right (frame-parameter frame 'right-divider-width))
           (bottom (frame-parameter frame 'bottom-divider-width))
           (face 'window-divider-first-pixel)
           (color (face-attribute face :foreground frame))
           (rounded-ui-window-gap 4))
      (unwind-protect
          (progn
            (split-window-below)
            (split-window-right)
            (rounded-ui-window-mode 1)
            (rounded-ui-window-mode 1)
            (rounded-ui-test--wait-for-layout)
            (should (= 4 (frame-parameter frame 'internal-border-width)))
            (should (zerop (color-distance (face-background 'internal-border frame)
                                          (face-background 'default frame))))
            (should (= 4 (window-right-divider-width)))
            (should (= 4 (window-bottom-divider-width)))
            (should (zerop (color-distance (face-foreground face frame)
                                          (face-background 'default frame))))
            (rounded-ui-window-mode -1)
            (should (equal border (frame-parameter frame 'internal-border-width)))
            (should (equal matte (face-attribute 'internal-border :background frame)))
            (should (equal right (frame-parameter frame 'right-divider-width)))
            (should (equal bottom (frame-parameter frame 'bottom-divider-width)))
            (should (equal color (face-attribute face :foreground frame)))
            (rounded-ui-window-mode 1)
            (set-frame-parameter frame 'internal-border-width 9)
            (set-frame-parameter frame 'right-divider-width 7)
            (set-face-foreground face "#abcdef" frame)
            (setq rounded-ui-window-gap 6)
            (rounded-ui--inline-sync)
            (should (= 6 (window-bottom-divider-width)))
            (should (equal "#abcdef" (face-attribute face :foreground frame)))
            (rounded-ui-window-mode -1)
            (should (= 9 (frame-parameter frame 'internal-border-width)))
            (should (= 7 (window-right-divider-width)))
            (should (equal "#abcdef" (face-attribute face :foreground frame))))
        (rounded-ui-window-mode -1)
        (set-frame-parameter frame 'internal-border-width border)
        (set-face-attribute 'internal-border frame :background matte)
        (set-frame-parameter frame 'right-divider-width right)
        (set-frame-parameter frame 'bottom-divider-width bottom)
        (set-face-attribute face frame :foreground color)))))

(ert-deftest rounded-ui-gap-theme-preserves-external-widths ()
  "Keep external padding through theme changes and restore our own widths."
  (skip-unless (rounded-ui-test--outline-display-p 65 18))
  (rounded-ui-test--with-single-window
    (let ((rounded-ui-window-gap 6)
          (border (frame-parameter nil 'internal-border-width))
          (right (frame-parameter nil 'right-divider-width))
          (bottom (frame-parameter nil 'bottom-divider-width)))
      (unwind-protect
          (progn
            (rounded-ui-window-mode 1)
            ;; Simulate spacious-padding taking over two of the three widths.
            (set-frame-parameter nil 'internal-border-width 15)
            (set-frame-parameter nil 'right-divider-width 30)
            (rounded-ui--theme-changed 'test)
            (should (= 15 (frame-parameter nil 'internal-border-width)))
            (should (= 30 (frame-parameter nil 'right-divider-width)))
            (should (= 6 (frame-parameter nil 'bottom-divider-width)))
            ;; The other mode resets to the widths it saw on startup.
            (set-frame-parameter nil 'internal-border-width 6)
            (set-frame-parameter nil 'right-divider-width 6)
            (rounded-ui-window-mode -1)
            (should (equal border (frame-parameter nil 'internal-border-width)))
            (should (equal right (frame-parameter nil 'right-divider-width)))
            (should (equal bottom (frame-parameter nil 'bottom-divider-width))))
        (rounded-ui-window-mode -1)
        (set-frame-parameter nil 'internal-border-width border)
        (set-frame-parameter nil 'right-divider-width right)
        (set-frame-parameter nil 'bottom-divider-width bottom)))))

(ert-deftest rounded-ui-gap-follows-theme-with-same-background ()
  "Keep dividers flush with a white background when loading Modus Operandi."
  (skip-unless (and (rounded-ui-test--outline-display-p)
                    (null custom-enabled-themes)
                    (zerop (color-distance (face-background 'default) "white"))))
  (rounded-ui-test--with-single-window
    (let ((rounded-ui-window-gap 6))
      (unwind-protect
          (progn
            (rounded-ui-window-mode 1)
            (load-theme 'modus-operandi t)
            (rounded-ui-test--wait-for-layout)
            (dolist (face '(window-divider window-divider-first-pixel
                            window-divider-last-pixel))
              (should (zerop (color-distance (face-foreground face)
                                             (face-background 'default))))))
        (disable-theme 'modus-operandi)))))

(ert-deftest rounded-ui-gap-change-keeps-mode-lines ()
  "Changing the gap should resize all three capsules on the next redisplay."
  (skip-unless (rounded-ui-test--outline-display-p 65 18))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((rounded-ui-window-gap 4))
        (rounded-ui-window-mode 1)
        (split-window-right)
        (split-window-below)
        (rounded-ui-test--wait-for-layout)
        (dolist (gap '(6 4 6))
          (setq rounded-ui-window-gap gap)
          (rounded-ui-test--wait-for-layout)
          (should (= gap (frame-parameter nil 'internal-border-width)))
          (should (= gap (window-right-divider-width)))
          (should (= gap (window-bottom-divider-width)))
          (dolist (w (window-list nil 'no-minibuf))
            (let ((y (- (window-pixel-height w) (window-bottom-divider-width w)
                        (/ (window-mode-line-height w) 2)))
                  (width (- (window-pixel-width w) (window-right-divider-width w))))
              (dolist (x (list 1 (- width 2)))
                (should (posn-image (posn-at-x-y x y w t)))))))))))

(ert-deftest rounded-ui-inline-preserves-dividers ()
  "With gaps disabled, leave an existing divider unchanged."
  (skip-unless (rounded-ui-test--outline-display-p 65))
  (rounded-ui-test--with-single-window
    (let* ((rounded-ui-window-gap nil)
           (frame (selected-frame))
           (width (frame-parameter frame 'right-divider-width))
           (bottom (frame-parameter frame 'bottom-divider-width))
           (face 'window-divider-first-pixel)
           (color (face-attribute face :foreground frame)))
      (unwind-protect
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (set-frame-parameter frame 'right-divider-width 8)
            (set-frame-parameter frame 'bottom-divider-width 0)
            (set-window-fringes nil 8 8)
            (set-window-buffer (split-window-right) (get-buffer-create "*scratch*"))
            (rounded-ui-window-mode 1)
            (should (= 8 (window-right-divider-width)))
            (should (equal color (face-attribute face :foreground frame)))
            (should (equal (window-margins) '(1 . 1))))
        (set-frame-parameter frame 'right-divider-width width)
        (set-frame-parameter frame 'bottom-divider-width bottom)))))

(ert-deftest rounded-ui-window-scroll-bar-edges ()
  "Align free edges and caps with the margins on either side of a scroll bar."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Body\n")
      (rounded-ui-window-mode 1)
      (dolist (side '(left right nil))
        (set-window-scroll-bars nil 15 side)
        (should (eq (car (window-current-scroll-bars)) side))
        (dolist (label '(nil "Label"))
          (setq-local header-line-format label mode-line-format label)
          (rounded-ui--inline-sync)
          (rounded-ui-test--wait-for-layout)
          (let ((left (if (eq side 'left) 15 0))
                (right (- (window-pixel-width) (window-right-divider-width)
                          (if (eq side 'right) 15 0))))
            (dolist (y (list (/ (window-header-line-height) 2)
                             (- (window-pixel-height) (window-bottom-divider-width)
                                (/ (window-mode-line-height) 2))))
              (dolist (x (list left (1- right)))
                (should (posn-image (posn-at-x-y x y nil t))))
              (when side
                (should-not (posn-image (posn-at-x-y
                                         (if (eq side 'left) (1- left) right)
                                         y nil t)))))))))))

(ert-deftest rounded-ui-standard-mode-line-caps ()
  "Round both ends of the standard mode line and restore it on disable."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((original (copy-tree mode-line-format))
            (window (selected-window)))
        (dolist (enabled '(1 -1))
          (rounded-ui-window-mode enabled)
          (rounded-ui-test--wait-for-layout)
          (should (equal mode-line-format original))
          (let ((y (- (window-pixel-height)
                      (window-bottom-divider-width)
                      (/ (window-mode-line-height) 2))))
            (dolist (x (list 1 (- (window-pixel-width) 2)))
              (let ((pos (posn-at-x-y x y window t)))
                (should (eq (posn-area pos) 'mode-line))
                (if (> enabled 0)
                    (let ((svg (plist-get (cdr (posn-image pos)) :data))
                          (color (face-foreground 'rounded-ui-window-border-active
                                                  nil 'default)))
                      (should (string-match "stroke=\"\\(#[[:xdigit:]]+\\)\"" svg))
                      (should (zerop (color-distance color (match-string 1 svg)))))
                  (should-not (posn-image pos)))))))
        (should-not (window-parameter window 'mode-line-format))))))

(ert-deftest rounded-ui-restored-mode-line-caps ()
  "Restore caps after a custom mode line, including a wrapped standard format."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((standard (copy-tree mode-line-format)))
        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)
        (let* ((height (window-mode-line-height))
               (bar (propertize " " 'display `(space :height (,(+ height 6))))))
          (dolist (restored (list (list standard) standard (list "Short")))
            (setq-local mode-line-format (list "" bar standard))
            (force-mode-line-update)
            (rounded-ui-test--wait-for-layout)
            (should (> (window-mode-line-height) height))
            (let* ((y (- (window-pixel-height) (window-bottom-divider-width)
                         (/ (window-mode-line-height) 2)))
                   (cap (posn-image (posn-at-x-y 1 y nil t))))
              (should (= (cdr (image-size cap t)) (window-mode-line-height))))
            (setq-local mode-line-format restored)
            (force-mode-line-update)
            (rounded-ui-test--wait-for-layout)
            (should (= (window-mode-line-height) height))
            (let ((y (- (window-pixel-height) (window-bottom-divider-width)
                        (/ (window-mode-line-height) 2))))
              (dolist (x (list 1 (- (window-pixel-width) 2)))
                (let ((image (posn-image (posn-at-x-y x y nil t))))
                  (should (eq (plist-get (cdr image) :type) 'svg)))))))))))

(ert-deftest rounded-ui-lines-after-visual-bell ()
  "Refresh both line backgrounds when a visual bell restores their faces."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format '("Mode") header-line-format '("Header"))
      (let* ((frame (selected-frame))
             (faces '(header-line-active mode-line-active))
             (saved (mapcar (lambda (face) (face-attribute face :background frame)) faces)))
        (unwind-protect
            (progn
              (dolist (face faces) (set-face-background face "#eeeeee" frame))
              (rounded-ui-window-mode 1)
              (rounded-ui-test--wait-for-layout)
              (dolist (face faces) (set-face-background face "#111111" frame))
              (rounded-ui-test--wait-for-layout)
              (dolist (param '(header-line-format mode-line-format))
                (let* ((text (format-mode-line (window-parameter nil param) t))
                       (gap (get-text-property (- (length text) 2) 'face text)))
                  (should (equal (plist-get (car gap) :background) "#111111")))))
          (cl-mapc (lambda (face bg) (set-face-attribute face frame :background bg))
                   faces saved))))))

(ert-deftest rounded-ui-multi-face-lines ()
  "Preserve distinct faces within one evaluated mode or header line field."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format
                  '((:eval (concat (propertize "A" 'face 'error)
                                   (propertize "B" 'face 'success))))
                  header-line-format mode-line-format)
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (dolist (param '(mode-line-format header-line-format))
        (let* ((text (format-mode-line (window-parameter nil param)))
               (index (string-match "AB" text))
               (first (flatten-tree (get-text-property index 'face text)))
               (second (flatten-tree (get-text-property (1+ index) 'face text))))
          (should (memq 'error first))
          (should (memq 'success second))
          (should-not (memq 'error second)))))))

(ert-deftest rounded-ui-custom-mode-line-caps ()
  "Keep live text, mouse bindings and faces between both caps."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((map (make-sparse-keymap))
             (label (propertize "Status" 'local-map map 'face 'success
                                'help-echo "Details"))
             (original (list "" label " %b")))
        (define-key map [mode-line mouse-1] #'ignore)
        (setq-local mode-line-format original)
        (rounded-ui-window-mode 1)
        (dolist (name '("first.txt" "second%b.txt" "%進捗%%80%" "third.txt"))
          (rename-buffer name t)
          (force-mode-line-update)
          (rounded-ui-test--wait-for-layout)
          (let* ((y (- (window-pixel-height) (window-bottom-divider-width)
                       (/ (window-mode-line-height) 2)))
                 (text (format-mode-line (window-parameter nil 'mode-line-format) t))
                 (index (string-match "Status" text)))
            (should (string-match-p (regexp-quote (buffer-name)) text))
            (should (memq 'success
                          (flatten-tree (get-text-property index 'face text))))
            (should (equal (get-text-property index 'help-echo text) "Details"))
            (let ((pos (posn-at-x-y (+ rounded-ui-mode-line-radius 2) y nil t)))
              (should (eq (key-binding [mode-line mouse-1] nil nil pos) #'ignore)))
            (dolist (x (list 1 (- (window-pixel-width) 2)))
              (let ((image (posn-image (posn-at-x-y x y nil t))))
                (should (eq (plist-get (cdr image) :type) 'svg))))))
        (rounded-ui-window-mode -1)
        (should (eq mode-line-format original))
        (should-not (window-parameter nil 'mode-line-format))
        (let ((rounded-ui-mode-line-radius nil))
          (rounded-ui-window-mode 1)
          (rounded-ui-test--wait-for-layout)
          (should-not (window-parameter nil 'mode-line-format)))))))

(ert-deftest rounded-ui-mode-line-live-properties ()
  "Refresh help text even when consecutive evaluations have identical labels."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format
                  '((:eval (propertize "Status" 'help-echo (buffer-name)))))
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (let ((format (window-parameter nil 'mode-line-format)))
        (dolist (name '("first" "first" "second"))
          (rename-buffer name t)
          (let* ((text (format-mode-line format t))
                 (index (string-match "Status" text)))
            (should index)
            (should (equal (get-text-property index 'help-echo text)
                           (buffer-name)))))))))

(ert-deftest rounded-ui-mode-line-scroll-fields ()
  "Keep live fields and their properties on both sides of literal percents."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (_ 200) (insert "Line\n"))
      (goto-char (point-min))
      (setq-local mode-line-format
                  (list "Left" (propertize "%%%%" 'help-echo "Percent")
                        (propertize "Right" 'help-echo "Tail")
                        '(:eval (format " start=%d" (window-start)))))
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (let ((start (window-start)))
        (dolist (command '(scroll-up scroll-down))
          (funcall command 1)
          (redisplay t)
          (let* ((text (format-mode-line (window-parameter nil 'mode-line-format) t))
                 (index (string-search "%%Right" text)))
            (should (eq (> (window-start) start) (eq command 'scroll-up)))
            (should (string-search (format "Left%%%%Right start=%d" (window-start)) text))
            (should (equal (get-text-property index 'help-echo text) "Percent"))
            (should (equal (get-text-property (+ index 2) 'help-echo text) "Tail"))))
        (should (= start (window-start)))))))

(ert-deftest rounded-ui-mode-line-changing-alignment ()
  "Reconsider the caps when a package moves its spacer in place."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (set-window-fringes nil 0 0)
      (let* ((target (list 20))
             (spacer (propertize " " 'display (list 'space :align-to target)))
             (rounded-ui-mode-line-radius 8))
        (setq-local mode-line-format (list "" spacer "ABC"))
        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)
        (let* ((format (window-parameter nil 'mode-line-format))
               (tail (string-pixel-width (propertize "ABC" 'face 'mode-line-active)))
               (tight (- (window-pixel-width) (window-right-divider-width) tail 4)))
          (dolist (x (list 20 20 tight 20))
            (setcar target x)
            (let ((line (format-mode-line format t)))
              (should (string-search "ABC" line))
              (should (eq (eq (car-safe (get-text-property 0 'display line)) 'image)
                          (= x 20))))))))))

(defun rounded-ui-test--mode-line-tail (window)
  "Return the last visible non-space character on WINDOW's mode line."
  (let ((y (- (window-pixel-height window) (window-bottom-divider-width window)
              (/ (window-mode-line-height window) 2))))
    (cl-loop for x downfrom (- (window-pixel-width window)
                              (window-right-divider-width window) 1) to 0
             for pos = (posn-string (posn-at-x-y x y window t))
             when (and pos (< (cdr pos) (length (car pos)))
                       (/= (aref (car pos) (cdr pos)) ?\s))
             return (aref (car pos) (cdr pos)))))

(ert-deftest rounded-ui-mode-line-tight-fields ()
  "Keep the final field when padding or caps would push it offscreen."
  (skip-unless (rounded-ui-test--outline-display-p 65))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rounded-ui-window-mode 1)
      (let ((window (split-window-right)))
        (rounded-ui-test--wait-for-layout)
        (let* ((width (- (window-pixel-width window)
                         (window-right-divider-width window)))
               (columns (/ (- width 2) (frame-char-width))))
          (dolist (padding '("      " "" "      "))
            (let ((original (list (make-string (- columns 7 (length padding)) ?x)
                                  padding "(Magit)")))
              (setq-local mode-line-format original)
              (force-mode-line-update t)
              (rounded-ui-test--wait-for-layout)
              (should (eq (rounded-ui-test--mode-line-tail window) ?\)))
              (should (eq mode-line-format original))
              (let ((y (- (window-pixel-height window)
                          (window-bottom-divider-width window)
                          (/ (window-mode-line-height window) 2))))
                (should (eq (and (posn-image (posn-at-x-y (- width 2) y window t)) t)
                            (not (string-empty-p padding))))))))))))

(ert-deftest rounded-ui-mode-line-aligned-tail ()
  "Inset a right-aligned field without modifying the package's spacer."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rounded-ui-window-mode 1)
      (rounded-ui-test--wait-for-layout)
      (let* ((offset (- (window-pixel-width) (window-right-divider-width)
                        (string-pixel-width "Text")))
             (target `(space :align-to (+ left-margin (,offset))))
             (spacer (propertize " " 'display (copy-tree target))))
        (setq-local mode-line-format (list "Left" spacer "Text"))
        (force-mode-line-update)
        (rounded-ui-test--wait-for-layout)
        (should (eq (rounded-ui-test--mode-line-tail (selected-window)) ?t))
        (should (equal (get-text-property 0 'display spacer) target))
        (let ((y (- (window-pixel-height) (window-bottom-divider-width)
                    (/ (window-mode-line-height) 2))))
          (should (posn-image (posn-at-x-y (- (window-pixel-width) 2) y nil t))))))))

(ert-deftest rounded-ui-custom-mode-line-window-face ()
  "Use each window's own face for unstyled text after switching windows."
  (skip-unless (rounded-ui-test--outline-display-p 65 18))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format '("Status"))
      (let ((top (selected-window))
            (bottom (split-window-below))
            (mode-line-in-non-selected-windows t))
        (rounded-ui-window-mode 1)
        (dolist (active (list top bottom))
          (select-window active)
          (rounded-ui-test--wait-for-layout)
          (dolist (window (list top bottom))
            (let* ((format (window-parameter window 'mode-line-format))
                   (text (format-mode-line format nil window))
                   (index (string-match "Status" text))
                   (expected (if (eq window active)
                                 'mode-line-active
                               'mode-line-inactive)))
              (should index)
              (should (memq expected
                            (flatten-tree (get-text-property index 'face text)))))))))))

(ert-deftest rounded-ui-inactive-mode-line-caps ()
  "Keep both caps visible when the inactive face matches the buffer."
  (skip-unless (rounded-ui-test--outline-display-p 65 18))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((face 'mode-line-inactive)
             (original (face-attribute face :background))
             (bg (face-background 'default))
             (top (selected-window))
             (bottom (split-window-below)))
        (unwind-protect
            (progn
              (set-face-background face bg (selected-frame))
              (rounded-ui-window-mode 1)
              (dolist (inactive (list bottom top))
                (select-window (if (eq inactive top) bottom top))
                (rounded-ui-test--wait-for-layout)
                (let ((y (- (window-pixel-height inactive)
                            (window-bottom-divider-width inactive)
                            (/ (window-mode-line-height inactive) 2))))
                  (dolist (x (list 1 (- (window-pixel-width inactive) 2)))
                    (let* ((pos (posn-at-x-y x y inactive t))
                           (svg (plist-get (cdr (posn-image pos)) :data)))
                      (should (string-match "fill=\"\\(#[[:xdigit:]]+\\)\"" svg))
                      (should (zerop (color-distance bg (match-string 1 svg))))
                      (should (string-match "stroke=\"\\(#[[:xdigit:]]+\\)\"" svg))
                      (should (> (color-distance bg (match-string 1 svg)) 0)))))))
          (set-face-attribute face (selected-frame) :background original))))))

(ert-deftest rounded-ui-standard-mode-line-disabled ()
  "Leave the standard mode line alone when its radius is nil."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((rounded-ui-mode-line-radius nil)
            (original (copy-tree mode-line-format)))
        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)
        (should (equal mode-line-format original))
        (should-not (window-parameter nil 'mode-line-format))))))

(ert-deftest rounded-ui-custom-header-line-caps ()
  "Round a live breadcrumb and preserve its mouse binding and face."
  (skip-unless (rounded-ui-test--outline-display-p 50))
  (rounded-ui-test--with-single-window
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((map (make-sparse-keymap))
             (label (propertize "Section" 'local-map map 'face 'success))
             (original (list "" label " > %b")))
        (define-key map [header-line mouse-1] #'ignore)
        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)
        (setq-local header-line-format original)
        (dolist (name '("first.html" "second.html"))
          (rename-buffer name t)
          (force-mode-line-update)
          (rounded-ui-test--wait-for-layout)
          (let* ((y (+ (window-tab-line-height) (/ (window-header-line-height) 2)))
                 (text (format-mode-line (window-parameter nil 'header-line-format) t))
                 (index (string-match "Section" text)))
            (should (string-match-p (regexp-quote (buffer-name)) text))
            (should (memq 'success (flatten-tree (get-text-property index 'face text))))
            (dolist (x (list 1 (- (window-pixel-width) 2)))
              (let ((pos (posn-at-x-y x y nil t)))
                (should (eq (posn-area pos) 'header-line))
                (should (eq (plist-get (cdr (posn-image pos)) :type) 'svg))))
            (let ((pos (posn-at-x-y (+ rounded-ui-header-line-radius 2) y nil t)))
              (should (eq (key-binding [header-line mouse-1] nil nil pos) #'ignore)))))
        (setq-local header-line-format nil)
        (force-mode-line-update)
        (rounded-ui-test--wait-for-layout)
        (should (posn-image (posn-at-x-y (/ (window-pixel-width) 2)
                                         (+ (window-tab-line-height)
                                            (/ (window-header-line-height) 2))
                                         nil t)))
        (setq-local header-line-format original)
        (rounded-ui-window-mode -1)
        (should (eq header-line-format original))
        (should-not (window-parameter nil 'header-line-format))
        (let ((rounded-ui-header-line-radius nil))
          (rounded-ui-window-mode 1)
          (rounded-ui-test--wait-for-layout)
          (should-not (window-parameter nil 'header-line-format))
          (should (window-parameter nil 'mode-line-format)))))))

(ert-deftest rounded-ui-inline-preserves-package-formats ()
  "Leave existing window and buffer formats intact, including late changes."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (let ((window (selected-window))
          (external (list "Package header")))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq-local mode-line-format '("My mode line")
                    header-line-format '("My header"))
        (rounded-ui-window-mode 1)
        (should (equal mode-line-format '("My mode line")))
        (should (equal header-line-format '("My header")))
        (setq-local header-line-format nil)
        (rounded-ui--inline-sync)
        (should (window-parameter window 'header-line-format))
        (set-window-parameter window 'header-line-format external)
        (set-window-parameter window 'mode-line-format external)
        (rounded-ui--inline-sync)
        (rounded-ui-window-mode -1)
        (should (eq external (window-parameter window 'header-line-format)))
        (should (eq external (window-parameter window 'mode-line-format)))
        (set-window-parameter window 'mode-line-format nil)
        (should (equal mode-line-format '("My mode line")))
        (set-window-parameter window 'header-line-format nil)))))

(ert-deftest rounded-ui-inline-no-child-frames ()
  "Split and resize with no child frames or changes to buffer decorations."
  (skip-unless (rounded-ui-test--outline-display-p 65 15))
  (rounded-ui-test--with-single-window
    (let ((window (selected-window)))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (setq-local mode-line-format nil header-line-format nil)
        (let ((fringes (window-fringes))
              (margins (window-margins))
              (frames (frame-list))
              (overlays (overlay-lists)))
          (rounded-ui-window-mode 1)
          (let ((before (window-parameter window 'header-line-format))
                (other (split-window-right)))
            (window-resize other 2 t)
            (rounded-ui-test--wait-for-layout)
            (should before)
            (should-not (eq before (window-parameter window 'header-line-format)))
            (should (window-parameter other 'header-line-format))
            (should (window-parameter other 'mode-line-format))
            (should-not (seq-difference (frame-list) frames))
            (should (equal fringes (window-fringes)))
            (should (equal '(1 . 1) (window-margins)))
            (should (equal overlays (overlay-lists)))
            (rounded-ui-window-mode -1)
            (should (equal margins (window-margins)))
            (should (equal margins (window-margins other)))
            (should-not (window-parameter window 'header-line-format))
            (should-not (window-parameter other 'mode-line-format))))))))

(ert-deftest rounded-ui-window-edit-and-split ()
  "Preserve editable rows, margins and fringes through edits and a split."
  (skip-unless (rounded-ui-test--outline-display-p 51))

  (let ((enabled rounded-ui-window-mode))
    (rounded-ui-window-mode -1)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local header-line-format " Header %b")

            (let ((margins (window-margins))
                  (fringes (window-fringes)))
              (unwind-protect
                  (progn
                    (rounded-ui-window-mode 1)
                    (rounded-ui-test--wait-for-layout)

                    ;; Count from the first editable row, below the header.
                    (let ((first (cadr (window-line-height))))
                      (dolist (text '("first" "\n" "second"))
                        (insert text)
                        (redisplay t)
                        (should (= (- (cadr (window-line-height)) first)
                                   (1- (line-number-at-pos))))))

                    (split-window-right)
                    (rounded-ui-test--wait-for-layout))
                (rounded-ui-window-mode -1))

              (dolist (window (window-list nil 'no-minibuf))
                (should (equal margins (window-margins window)))
                (should (equal fringes (window-fringes window))))
              (should-not (overlays-in (point-min) (point-max))))))
      (when enabled (rounded-ui-window-mode 1)))))

(ert-deftest rounded-ui-minibuffer-shares-frame-gap ()
  "Align the minibuffer with the windows only for automatic spacing."
  (skip-unless (rounded-ui-test--outline-display-p 50 16))
  (rounded-ui-test--with-single-window
    (let ((mini-enabled rounded-ui-mode)
          (rounded-ui-window-gap 6)
          (rounded-ui-inset nil))
      (unwind-protect
          (cl-flet ((layout ()
                      (let (result)
                        (minibuffer-with-setup-hook
                            (lambda ()
                              (run-at-time
                               0.1 nil
                               (lambda ()
                                 (let ((w (active-minibuffer-window)))
                                   (setq unread-command-events '(13)
                                         result (list (window-fringes w)
                                                      (window-margins w)
                                                      (window-pixel-height w)
                                                      (cdar (window-lines-pixel-dimensions w))))))))
                          (read-from-minibuffer "Input: "))
                        result)))
            (rounded-ui-mode 1)
            (let ((solo (layout))
                  (explicit (let ((rounded-ui-inset 5)) (layout))))
              (rounded-ui-window-mode 1)
              (pcase-let ((`(,fringes ,margins ,height ,top) (layout)))
                (should-not (nth 2 fringes))
                (should (< height (nth 2 solo)))
                (should (= top (1+ (round (* 0.35 (frame-char-height))))))
                (should (= (+ (* (car margins) (frame-char-width)) (car fringes))
                           (max (1+ (frame-char-width))
                                (round (* 0.55 (frame-char-height)))))))
              (let ((rounded-ui-inset 5))
                (should (equal explicit (layout))))
              (setq rounded-ui-window-gap nil)
              (rounded-ui-test--wait-for-layout)
              (should (equal solo (layout)))))
        (rounded-ui-mode (if mini-enabled 1 -1))))))

(ert-deftest rounded-ui-stacked-minibuffer-spacing ()
  "Keep the minibuffer prompt at the same spacing after a vertical split."
  (skip-unless (rounded-ui-test--outline-display-p nil 21))

  (let ((windows-enabled rounded-ui-window-mode)
        (mini-enabled rounded-ui-mode)
        (rounded-ui-inset 13))

    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (rounded-ui-mode 1)
          (rounded-ui-window-mode 1)

          (cl-flet ((spacing ()
                      (let (prompt-y)
                        (minibuffer-with-setup-hook
                            (lambda ()
                              (run-at-time
                               0.1 nil
                               (lambda ()
                                 (let ((pos
                                        (posn-at-point
                                         (point) (minibuffer-window))))
                                   (setq prompt-y (and pos (cdr (posn-x-y pos)))
                                         unread-command-events '(13))))))
                          (read-from-minibuffer "Input: "))
                        (+ (window-bottom-divider-width) prompt-y))))

            (let ((single (spacing)))
              (split-window-below)
              (rounded-ui-test--wait-for-layout)
              (should (= single (spacing))))))
      (rounded-ui-window-mode (if windows-enabled 1 -1))
      (rounded-ui-mode (if mini-enabled 1 -1)))))

(provide 'rounded-ui-window-test)
;;; rounded-ui-window-test.el ends here
