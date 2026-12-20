;;; rounded-ui-test.el --- GUI regression tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Run ERT in a graphical Emacs with SVG support for the full suite.
;; Some tests also need enough frame space to split windows or show popups.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rounded-ui)
(require 'icomplete)

(defun rounded-ui-test--svg-display-p ()
  "Return non-nil when the selected display is graphical and supports SVG."
  (and (display-graphic-p) (image-type-available-p 'svg)))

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

(ert-deftest rounded-ui-active-tab ()
  "Round only the active tab when SVG is available and keep its close button."
  (let ((enabled rounded-ui-mode)
        (tab-bar-format '(tab-bar-format-tabs))
        (tab-bar-auto-width-max '(100 10))
        (tab-bar-tabs-function
         (lambda (&optional _frame)
           '((current-tab (name . "Edit")) (tab (name . "Help")))))
        (tab-bar-close-button-show t)
        (tab-bar-close-button (propertize "x" 'close-tab t)))

    (unwind-protect
        (dolist (tab-bar-auto-width '(nil t))
          (rounded-ui-mode -1)
          (let ((plain (tab-bar-make-keymap)))
            (rounded-ui-mode 1)
            (let* ((map (tab-bar-make-keymap))
                   (label (nth 2 (assq 'current-tab map))))

              (should (equal-including-properties (assq 'tab-2 plain)
                                                  (assq 'tab-2 map)))

              (if (rounded-ui-test--svg-display-p)
                  (progn
                    (should (equal (substring label 1 -1)
                                   (nth 2 (assq 'current-tab plain))))
                    (should (get-text-property (- (length label) 2)
                                               'close-tab label))
                    (dolist (pos (list 0 (1- (length label))))
                      (let ((image (get-text-property pos 'display label)))
                        (should (eq 'svg (plist-get (cdr image) :type))))))
                (should (equal-including-properties map plain))))

            (rounded-ui-mode -1)
            (should (equal-including-properties (tab-bar-make-keymap) plain))))
      (rounded-ui-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-auto-width-fits-tab-bar ()
  "Fit the rounded tab and add button within the frame at automatic width."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((enabled rounded-ui-mode)
        (tab-bar-format '(tab-bar-format-tabs tab-bar-format-add-tab))
        (tab-bar-tabs-function (lambda (&optional _frame)
                                 '((current-tab (name . "Edit")))))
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

(ert-deftest rounded-ui-minibuffer-sides-use-row-backgrounds ()
  "Paint both minibuffer margins with the border color at either offset."
  (dolist (shift '(0 8))
    (let* ((side (rounded-ui--row 200 12 22 22 "#333" "#fff" "#fff"
                                  13 nil nil shift))
           (strips
            (cl-loop for i below (length side)
                     for (area glyph) = (get-text-property i 'display side)
                     when (stringp glyph)
                     collect (list area
                                   (plist-get (get-text-property 0 'face glyph)
                                              :background)))))
      (should (equal strips '(((margin left-margin) "#333")
                              ((margin right-margin) "#333")))))))

(ert-deftest rounded-ui-window-clips-around-overlapping-popups ()
  "Keep only the parts of each outline strip visible outside popups."
  (should (equal (rounded-ui--visible-strips
                  '(0 0 100 10) t '((40 0 70 20) (30 0 45 20) (10 10 20 30)))
                 '((0 0 27 10) (70 0 30 10))))
  (should (equal (rounded-ui--visible-strips '(0 0 8 80) nil '((2 30 12 60)))
                 '((0 0 8 30) (0 60 8 20))))
  (should-not (rounded-ui--visible-strips '(0 0 80 10) t '((-1 -1 100 20)))))

(ert-deftest rounded-ui-window-keeps-longest-outline-fragments ()
  "Drop the shortest fragment even when the outline is thicker than it."
  (let* ((edges '((0 0 100 12) (0 112 100 12)
                  (0 12 7 100) (93 12 7 100)))
         (cuts '((4 0 6 12) (14 0 16 12) (29 0 30 12)))
         (views (rounded-ui--clip-edges edges cuts)))
    (should (= (length views) 6))
    (should-not (member '(0 0 1 12) views))
    (should (member '(6 0 5 12) views))
    (should (member '(16 0 10 12) views))))

(ert-deftest rounded-ui-popup-edges-ignore-candidate-decoration ()
  "Keep candidate text decorations off both popup edges."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((rounded-ui-radius 8))
    (dolist (y '(0 18))
      (let* ((row (rounded-ui--row 200 10 9 y "#333" "#fff" "#eee" 0 t t))
             (face (get-text-property (1- (length row)) 'face row)))
        (dolist (attribute '(:underline :strike-through :overline))
          (should (plist-member face attribute))
          (should-not (plist-get face attribute)))))))

;;; Window outlines and frame reuse

(ert-deftest rounded-ui-window-outline-leaves-content-alone ()
  "Preserve window content and reuse outline images across edits."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let ((enabled rounded-ui-window-mode))
    (rounded-ui-window-mode -1)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq-local header-line-format "Header"
                        line-prefix "> "
                        wrap-prefix "    ")
            (insert (propertize "First\n" 'line-prefix "01: " 'face 'bold))
            (dotimes (i 100) (insert (format "Row %d\n" i)))
            (goto-char 1)
            (set-buffer-modified-p nil)
            (set-window-margins nil 2 8)
            (display-line-numbers-mode 1)
            (redisplay t)

            (let* ((w (selected-window))
                   (owner (make-overlay 1 2))
                   (original (buffer-substring (point-min) (point-max)))
                   (fringes (window-fringes))
                   (height (window-mode-line-height)))
              (overlay-put owner 'help-echo "Existing overlay")

              (rounded-ui-window-mode 1)
              (sit-for 0.2)

              (should (equal (window-fringes) fringes))
              (should (equal (window-margins) '(2 . 8)))
              (should (= (window-mode-line-height) height))
              (should-not (window-parameter w 'header-line-format))
              (should-not (window-parameter w 'mode-line-format))
              (should (equal (get-char-property 1 'line-prefix w) "01: "))
              (should (equal line-prefix "> "))
              (should (equal wrap-prefix "    "))
              (should (equal-including-properties
                       original (buffer-substring (point-min) (point-max))))
              (should-not (buffer-modified-p))
              (should (equal (overlays-in 1 (point-max)) (list owner)))

              (let* ((frames (gethash w rounded-ui--window-strips-table))
                     (images
                      (mapcar (lambda (f)
                                (frame-parameter f 'rounded-ui-image))
                              frames)))
                (should (= (length frames) 4))
                (seq-doseq (f frames)
                  (should (eq (frame-parent f) (window-frame w)))
                  (should-not (rounded-ui--popup-window f)))

                (dotimes (i 45)
                  (vertical-motion 1)
                  (redisplay t)
                  (should (= (line-number-at-pos) (+ i 2))))

                (insert "edit")
                (sit-for 0.2)
                (should (eq frames (gethash w rounded-ui--window-strips-table)))
                (cl-loop for f across frames for image in images
                         do (should
                             (eq image
                                 (frame-parameter f 'rounded-ui-image))))))))
      (rounded-ui-window-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-window-pools-and-reuses-hidden-strips ()
  "Prewarm hidden strips only when idle and reuse them across window splits."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-width) 50)))

  (let ((enabled rounded-ui-window-mode)
        (parent (selected-frame))
        (rounded-ui-window-prewarm-count 6)
        (rounded-ui-window-prewarm-delay 60))

    (rounded-ui-window-mode -1)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (rounded-ui-window-mode 1)

          (cl-flet ((tick ()
                      (rounded-ui--window-sync)
                      (cancel-timer rounded-ui--prewarm-timer)
                      (rounded-ui--prewarm-one)))
            (cl-letf (((symbol-function 'current-idle-time) (lambda () 0)))
              (tick)
              (should-not (alist-get parent rounded-ui--strip-pools)))

            (cl-letf (((symbol-function 'current-idle-time) (lambda () 61))
                      ((symbol-function 'input-pending-p) (lambda (&rest _) t)))
              (tick)
              (should-not (alist-get parent rounded-ui--strip-pools)))

            (cl-letf (((symbol-function 'current-idle-time) (lambda () 61))
                      ((symbol-function 'input-pending-p)
                       (lambda (&rest _) nil)))
              (dotimes (_ 6) (tick))))

          (should-not rounded-ui--prewarm-timer)
          (let ((spares
                 (copy-sequence (alist-get parent rounded-ui--strip-pools))))
            (should (= (length spares) 6))
            (should-not (seq-some #'frame-visible-p spares))

            (let ((other (split-window-right)))
              (rounded-ui--window-sync)
              (should (= (length (alist-get parent rounded-ui--strip-pools)) 2))
              (should
               (seq-every-p (lambda (f) (memq f spares))
                            (gethash other rounded-ui--window-strips-table)))

              (delete-window other)
              (rounded-ui--window-sync)
              (should-not rounded-ui--prewarm-timer)
              (should (= (length (alist-get parent rounded-ui--strip-pools)) 6))
              (should-not (seq-some #'frame-visible-p spares)))

            (delete-frame (car spares) t)
            (rounded-ui--window-sync)
            (should rounded-ui--prewarm-timer)

            (rounded-ui-window-mode -1)
            (should-not rounded-ui--prewarm-timer)
            (should-not rounded-ui--strip-pools)
            (should-not (seq-some #'frame-live-p spares))
            (should (zerop (hash-table-count rounded-ui--strip-buffers)))))
      (rounded-ui-window-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-window-tab-switch-reuses-outlines-before-redisplay ()
  "Reuse outline frames before redisplay when switching between tab layouts."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-width) 50)))

  (let ((enabled rounded-ui-window-mode)
        (rounded-ui-window-prewarm-count 1)
        (rounded-ui-window-tab-cache-limit 4)
        (rounded-ui-window-prewarm-delay 60)
        (tab-bar-new-tab-choice nil)
        (original (1+ (tab-bar--current-tab-index)))
        other)

    (rounded-ui-window-mode -1)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (split-window-right)
          (tab-bar-new-tab)
          (setq other (1+ (tab-bar--current-tab-index)))
          (when (<= other original) (cl-incf original))
          (delete-other-windows)

          (tab-bar-select-tab original)
          (rounded-ui-window-mode 1)
          (let ((frames (hash-table-keys rounded-ui--strip-buffers)))
            (dotimes (_ 2)
              (tab-bar-select-tab other)
              (should (= 4
                         (length (alist-get (selected-frame)
                                            rounded-ui--strip-pools))))
              (should (gethash (selected-window)
                               rounded-ui--window-strips-table))

              (tab-bar-select-tab original)
              (should (= 2 (length (window-list nil 'no-minibuf))))
              (dolist (w (window-list nil 'no-minibuf))
                (should (= 4
                           (length (gethash w
                                            rounded-ui--window-strips-table)))))
              (should (seq-every-p #'frame-live-p frames))
              (should (= (length frames)
                         (hash-table-count rounded-ui--strip-buffers))))))
      (rounded-ui-window-mode -1)
      (when other (tab-bar-close-tab other))
      (when enabled (rounded-ui-window-mode 1)))))

(ert-deftest rounded-ui-window-restores-frame-and-releases-strips ()
  "Free unused strips without pooling and restore frame style on disable."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-width) 50)))

  (let ((enabled rounded-ui-window-mode)
        (rounded-ui-window-prewarm-count 0))

    (rounded-ui-window-mode -1)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)

          (cl-flet ((style ()
                      (list (frame-parameter nil 'internal-border-width)
                            (frame-parameter nil 'bottom-divider-width)
                            (frame-parameter nil 'right-divider-width)
                            (face-attribute 'window-divider :foreground
                                            (selected-frame)))))

            (let ((original (style)))
              (rounded-ui-window-mode 1)
              (let* ((other (split-window-right))
                     (_ (rounded-ui--window-sync))
                     (frames (gethash other rounded-ui--window-strips-table))
                     (buffers
                      (mapcar (lambda (f)
                                (window-buffer (frame-root-window f)))
                              frames)))
                (should (= (length frames) 4))

                (delete-window other)
                (rounded-ui--window-sync)
                (should-not (gethash other rounded-ui--window-strips-table))
                (should-not (seq-some #'frame-live-p frames))
                (should-not (seq-some #'buffer-live-p buffers)))

              (rounded-ui-window-mode -1)
              (should (equal (style) original))
              (should (zerop (hash-table-count rounded-ui--strip-buffers)))
              (should
               (zerop (hash-table-count rounded-ui--window-strips-table)))
              (should-not rounded-ui--window-timer))))
      (rounded-ui-window-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-reused-popup-crosses-window-divider ()
  "Clip window outlines while a reused popup covers the divider."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-height) 20) (> (frame-width) 50)))

  (let ((enabled rounded-ui-window-mode)
        (parent (selected-frame))
        (rounded-ui--windows (make-hash-table :test #'eq))
        popup)
    (rounded-ui-window-mode -1)
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (split-window-below)

            ;; Like Corfu, keep a hidden popup made before the outlines.
            (setq popup (make-frame `((parent-frame . ,parent)
                                      (visibility . nil)
                                      (minibuffer . nil) (no-accept-focus . t)
                                      (width . 20) (height . 5))))
            (puthash (frame-root-window popup) (make-rounded-ui--state)
                     rounded-ui--windows)

            (let ((old (frame-list)))
              (cl-labels
                  ((strips () (seq-difference (visible-frame-list) old))
                   (crosses (f)
                     (pcase-let ((`(,x . ,y) (frame-position f))
                                 (`(,l . ,u) (frame-position popup)))
                       (and (< x (+ l (frame-pixel-width popup)))
                            (< l (+ x (frame-pixel-width f)))
                            (< y (+ u (frame-pixel-height popup)))
                            (< u (+ y (frame-pixel-height f)))))))
                (rounded-ui-window-mode 1)
                (sit-for 0.3)
                (set-frame-position popup 60
                                    (- (nth 3 (window-pixel-edges)) 40))
                (should (seq-some #'crosses (strips)))

                (dotimes (_ 2)
                  (make-frame-visible popup)
                  (sit-for 0.4)
                  (when (eq window-system 'pgtk)
                    (should (eq (frame-root-window popup)
                                (alist-get popup
                                           rounded-ui--existing-popups))))
                  (should (strips))
                  (should-not (seq-some #'crosses (strips)))

                  (make-frame-invisible popup)
                  (sit-for 0.3)
                  (should-not (alist-get popup rounded-ui--existing-popups))
                  (should (seq-some #'crosses (strips)))))))
        (when (frame-live-p popup) (delete-frame popup t))
        (rounded-ui-window-mode (if enabled 1 -1))))))

(ert-deftest rounded-ui-window-edit-and-split ()
  "Preserve editable rows, margins and fringes through edits and a split."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-width) 50)))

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
                    (sit-for 0.1)

                    ;; Count from the first editable row, below the header.
                    (let ((first (cadr (window-line-height))))
                      (dolist (text '("first" "\n" "second"))
                        (insert text)
                        (sit-for 0.1)
                        (should (= (- (cadr (window-line-height)) first)
                                   (1- (line-number-at-pos))))))

                    (split-window-right)
                    (sit-for 0.2))
                (rounded-ui-window-mode -1))

              (dolist (w (window-list nil 'no-minibuf))
                (should (equal margins (window-margins w)))
                (should (equal fringes (window-fringes w))))
              (should-not (overlays-in (point-min) (point-max))))))
      (when enabled (rounded-ui-window-mode 1)))))

;;; Minibuffer spacing and completion

(ert-deftest rounded-ui-window-minibuffer-spacing ()
  "Reserve extra divider space only while windows are stacked."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-width) 50) (> (frame-height) 20)))

  (let ((enabled rounded-ui-window-mode)
        (rounded-ui-window-prewarm-count 0)
        (rounded-ui-window-padding-y 11)
        (rounded-ui-window-gap 6))

    (rounded-ui-window-mode -1)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (skip-unless
           (<= (or (frame-parameter nil 'bottom-divider-width) 0) 18))

          (rounded-ui-window-mode 1)
          (should (= (window-bottom-divider-width) 18))

          (let ((other (split-window-right)))
            (rounded-ui--window-sync)
            (should (= (window-bottom-divider-width other) 18))

            (let ((lower (split-window-below)))
              (rounded-ui--window-sync)
              (should (= (window-bottom-divider-width) 30))

              (delete-window lower)
              (rounded-ui--window-sync)
              (should (= (window-bottom-divider-width) 18)))))
      (rounded-ui-window-mode (if enabled 1 -1)))))

(ert-deftest rounded-ui-stacked-minibuffer-spacing ()
  "Keep the minibuffer prompt at the same spacing after a vertical split."
  (skip-unless (and (rounded-ui-test--svg-display-p)
                    (> (frame-height) 20)))

  (let ((windows-enabled rounded-ui-window-mode)
        (mini-enabled rounded-ui-mode)
        (rounded-ui-window-prewarm-count 0)
        (rounded-ui-window-padding-y 11)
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
              (rounded-ui--window-sync)
              (should (= single (spacing))))))
      (rounded-ui-window-mode (if windows-enabled 1 -1))
      (rounded-ui-mode (if mini-enabled 1 -1)))))

(ert-deftest rounded-ui-minibuffer ()
  "Accept minibuffer input in place and restore margins and fringes."
  (skip-unless (rounded-ui-test--svg-display-p))

  (let* ((w (minibuffer-window))
         (m (window-margins w))
         (f (window-fringes w))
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
                                 (and (eq w (active-minibuffer-window))
                                      (equal frames (frame-list))
                                      (>= (window-body-height w) 3)
                                      (gethash w rounded-ui--windows)))
                           (setq unread-command-events
                                 (list ?b ?c 13)))))
                    (read-from-minibuffer "M-x " "a"))))

          (should seen)
          (should-not (gethash w rounded-ui--windows))
          (should (equal m (window-margins w)))
          (should (equal f (window-fringes w))))
      (rounded-ui-mode -1))))

(defun rounded-ui-test--check-row-margins (rows)
  "Check that each string in ROWS starts with both margin glyphs."
  (dolist (row rows)
    (should (equal (car (get-text-property 0 'display row))
                   '(margin left-margin)))
    (should (equal (car (get-text-property 1 'display row))
                   '(margin right-margin)))))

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
                (let ((ov (make-overlay (point-max) (point-max))))
                  (overlay-put ov 'before-string text)
                  (run-at-time
                   0.15 nil
                   (lambda ()
                     (setq displayed (overlay-get ov 'before-string))
                     (rounded-ui-mode -1)
                     (setq restored (overlay-get ov 'before-string)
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

(ert-deftest rounded-ui-restores-prospects-height ()
  "Restore the local Icomplete candidate limit when disabling the mode."
  (skip-unless (rounded-ui-test--svg-display-p))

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
                      (rounded-ui-mode -1)
                      (setq after icomplete-prospects-height)
                      (setq unread-command-events '(13))) 95)

          (read-from-minibuffer "Input: ")

          (should (= during 4))
          (should (= after 12)))
      (rounded-ui-mode -1))))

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

          (minibuffer-with-setup-hook
              (lambda ()
                (run-at-time
                 0.35 nil
                 (lambda ()
                   (let ((w (active-minibuffer-window)))
                     (setq before (overlay-get icomplete-overlay 'before-string)
                           after (overlay-get icomplete-overlay 'after-string)
                           fits (<= (cdr (window-text-pixel-size w))
                                    (window-body-height w t))
                           unread-command-events '(13))))))
            (completing-read "Choose: " choices nil t "item-"))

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
        (w (minibuffer-window))
        (choices (list "test-01"
                       (concat "test-02" (make-string (frame-width) ?x))
                       (propertize "test-03" 'face '(:height 1.5))))
        initial narrowed height full-pixels filtered-pixels)
    (unwind-protect
        (progn
          (fido-vertical-mode 1)
          (rounded-ui-mode 1)

          (minibuffer-with-setup-hook
              (lambda ()
                (run-at-time
                 0.25 nil
                 (lambda ()
                   (setq full-pixels (cdr (window-text-pixel-size w))
                         initial (window-body-height w t)
                         unread-command-events '(?0 ?1))))

                (run-at-time
                 0.55 nil
                 (lambda ()
                   (setq filtered-pixels (cdr (window-text-pixel-size w))
                         narrowed (overlay-get icomplete-overlay 'after-string)
                         height (window-body-height w t)
                         unread-command-events '(13)))))
            (completing-read "Test: " choices nil t "test-"))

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

  (let* ((max-mini-window-height 7)
         (resize-mini-windows 'grow-only)
         (w (minibuffer-window))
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
                (run-at-time
                 0.25 nil
                 (lambda ()
                   (setq initial (window-body-height w t)
                         first (overlay-get icomplete-overlay 'after-string)
                         unread-command-events '(?\C-n ?\C-n ?\C-n))))

                (run-at-time
                 0.55 nil
                 (lambda ()
                   (setq displayed (overlay-get icomplete-overlay 'after-string)
                         height (window-body-height w t)
                         pixels (cdr (window-text-pixel-size w))
                         unread-command-events '(13)))))
            (setq result (completing-read "Choose: " choices nil t)))

          (should (= initial height (* 7 (frame-char-height))))
          (should (<= pixels height))
          (should (string-match-p (car choices) first))
          (should (string-match-p "4x+…" displayed))
          (should (equal result long))
          (should (= max-mini-window-height 7)))
      (rounded-ui-mode -1)
      (fido-vertical-mode -1)
      (fido-mode -1))))

;;; Popup sizing and redisplay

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

(ert-deftest rounded-ui-popup ()
  "Grow a full popup for its borders and restore its size on disable."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame w 30 3)
    (setq-local mode-line-format nil)
    (setq-local truncate-lines t)
    (insert "First\nSecond\nThird")
    (goto-char 1)
    (set-window-buffer w (current-buffer))
    (redisplay t)

    (let ((window-min-height 1))
      (set-frame-size frame (frame-text-width frame)
                      (* 3 (frame-char-height frame)) t))

    (let ((m (window-margins w))
          (f (window-fringes w))
          (size (rounded-ui--size frame)))
      (rounded-ui-mode 1)
      (redisplay t)

      (should (= (car size) (frame-text-width frame)))
      (let ((extra (- (window-body-height w t)
                      (* 3 (frame-char-height frame)))))
        (should (= extra 8)))

      (let ((edges (window-inside-pixel-edges w))
            (frame-size (rounded-ui--size frame))
            (origin (frame-position frame)))
        (dolist (rounded-ui-child-radius '(3 6 8))
          (rounded-ui--sync)
          (redisplay t)
          (should (equal frame-size (rounded-ui--size frame)))
          (should (equal origin (frame-position frame)))
          (should (equal edges (window-inside-pixel-edges w)))))
      (should (equal (buffer-string) "First\nSecond\nThird"))
      (should (gethash w rounded-ui--windows))

      (rounded-ui-mode -1)
      (should-not (car (overlay-lists)))
      (should-not (cdr (overlay-lists)))
      (should (equal size (rounded-ui--size frame)))
      (should (equal m (window-margins w)))
      (should (equal f (window-fringes w))))))

(ert-deftest rounded-ui-reopen-popup ()
  "Redraw both sides of a reopened popup as its line prefix changes."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup
      (frame w 30 4 (vertical-scroll-bars . nil))
    (setq-local mode-line-format nil)
    (insert "First\nSecond\nThird\n")
    (goto-char 1)
    (set-window-buffer w (current-buffer))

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

      (should (cl-some (lambda (ov) (overlay-get ov 'after-string))
                       (overlays-in (point-max) (point-max))))
      (forward-line 1)
      (let* ((xy (posn-x-y (posn-at-point (point) w)))
             (y (cdr xy)))
        (should (eq (> (car xy) 0) (= i 1)))
        (should (posn-image (posn-at-x-y 1 y w t)))
        (should (posn-image
                 (posn-at-x-y
                  (1- (window-pixel-width w)) y w t)))))))

(ert-deftest rounded-ui-preserves-popup-fringes ()
  "Preserve popup width, fringe widths and the existing fringe marker."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame w 30 4)
    (setq-local mode-line-format nil)
    (insert "First\nSecond\nThird\nFourth")
    (put-text-property 1 2 'display
                       '(right-fringe right-triangle highlight))
    (goto-char 1)
    (set-window-buffer w (current-buffer))
    (set-window-fringes w 4 7 t t)
    (redisplay t)

    (let ((original (window-fringes w))
          (width (frame-pixel-width frame)))
      (rounded-ui-mode 1)
      (redisplay t)

      (should (= (car (window-fringes w)) 4))
      (should (= (cadr (window-fringes w)) 7))
      (should (nth 3 (window-fringes w)))
      (should (equal (get-char-property 1 'display w)
                     '(right-fringe right-triangle highlight)))
      (should (= (frame-pixel-width frame) width))

      (rounded-ui-mode -1)
      (should (equal original (window-fringes w))))))

(ert-deftest rounded-ui-fixed-bottom-for-exact-fit-help ()
  "Reserve a four-pixel footer when help text fills the popup exactly."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame w 56 10)
    (setq-local mode-line-format nil truncate-lines nil word-wrap t)
    (insert (make-string 9 ?\n)
            (propertize "See the manual." 'face 'link))
    (goto-char 1)
    (set-window-buffer w (current-buffer))
    (redisplay t)

    (rounded-ui-mode 1)
    (redisplay t)

    (should (= (window-mode-line-height w) 4))
    (should (= (window-body-height w t)
               (+ (* 10 (frame-char-height frame)) 4)))

    (rounded-ui-mode -1)
    (should-not (window-parameter w 'mode-line-format))))

(ert-deftest rounded-ui-fixed-popup-bottom ()
  "Keep the popup footer and window height stable while scrolling."
  (skip-unless (rounded-ui-test--svg-display-p))

  (rounded-ui-test--with-popup (frame w 32 8)
    (setq-local mode-line-format nil)
    (dotimes (n 30) (insert (format "Line %d\n" n)))
    (goto-char 1)
    (set-window-buffer w (current-buffer))
    (redisplay t)

    (let ((height (window-pixel-height w)))
      (rounded-ui-mode 1)
      (redisplay t)

      (let ((line (window-parameter w 'mode-line-format)))
        (should line)
        (should (= (window-mode-line-height w) 4))

        (forward-line 27)
        (set-window-point w (point))
        (set-window-start w (point))
        (redisplay t)

        (should (> (window-start w) 1))
        (should (eq line (window-parameter w 'mode-line-format)))
        (should (= height (window-pixel-height w)))
        (should (cl-some (lambda (ov) (overlay-get ov 'after-string))
                         (overlays-in (point-max) (point-max)))))

      (rounded-ui-mode -1)
      (should-not (window-parameter w 'mode-line-format)))))

;;; Popup placement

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
                          (f
                           (make-frame `((parent-frame . ,parent)
                                         (top . ,top)
                                         (left . ,x) (width . 20)
                                         (height . ,(if tall 6 3))
                                         (minibuffer . nil)
                                         (no-accept-focus . t))))
                          (b (generate-new-buffer " *rounded-test*")))
                     (push f frames)
                     (push b buffers)
                     (with-current-buffer b
                       (setq-local mode-line-format nil)
                       (insert "First\nSecond\nThird")
                       (when tall (insert "\nFourth\nFifth\nSixth"))
                       (goto-char 1))
                     (set-window-buffer (frame-root-window f) b)))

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
                         (mapcar (lambda (f)
                                   (+ (cdr (frame-position f))
                                      (frame-pixel-height f)))
                                 frames)))))

              (run-at-time
               0.45 nil
               (lambda ()
                 (setq gap (- (car (frame-position (cadr frames)))
                              (car (frame-position (car frames)))
                              (frame-pixel-width (car frames))))
                 (setq edges (mapcar (lambda (f)
                                       (let ((y (cdr (frame-position f))))
                                         (cons y
                                               (+ y (frame-pixel-height f)))))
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

      (let* ((w (selected-window))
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

              (setq row (+ (cadr (window-inside-pixel-edges w))
                           (cdr (posn-x-y (posn-at-point (window-point w) w)))))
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
