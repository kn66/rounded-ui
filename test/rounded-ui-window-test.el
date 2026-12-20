;;; rounded-ui-window-test.el --- Outline tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test outline clipping, strip reuse, window layouts and minibuffer spacing.
;; Run in graphical Emacs with SVG support and room to split the frame.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rounded-ui)

(defun rounded-ui-test--outline-display-p (&optional columns lines)
  "Return non-nil if the frame supports SVG and fits COLUMNS by LINES.
Omit either dimension to skip that size check."
  (and (display-graphic-p)
       (image-type-available-p 'svg)
       (or (null columns) (>= (frame-width) columns))
       (or (null lines) (>= (frame-height) lines))))

;;; Outline clipping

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

;;; Window outlines and frame reuse

(ert-deftest rounded-ui-window-outline-leaves-content-alone ()
  "Preserve window content and reuse outline images across edits."
  (skip-unless (rounded-ui-test--outline-display-p))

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
  (skip-unless (rounded-ui-test--outline-display-p 51))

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
  (skip-unless (rounded-ui-test--outline-display-p 51))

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
  (skip-unless (rounded-ui-test--outline-display-p 51))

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
  (skip-unless (rounded-ui-test--outline-display-p 51 21))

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
                            (< u (+ y (frame-pixel-height f))))))
                   (wait-for-clipping (visible)
                     ;; Pending input can interrupt `sit-for' before redisplay.
                     (cl-loop repeat 100
                              do (redisplay t)
                                 (sleep-for 0.01)
                              for frames = (strips)
                              for clipped = (not (seq-some #'crosses frames))
                              until (and frames (eq visible clipped)))))
                (rounded-ui-window-mode 1)
                (sit-for 0.3)
                (set-frame-position popup 60
                                    (- (nth 3 (window-pixel-edges)) 40))
                (should (seq-some #'crosses (strips)))

                (dotimes (_ 2)
                  (make-frame-visible popup)
                  (wait-for-clipping t)
                  (when (eq window-system 'pgtk)
                    (should (eq (frame-root-window popup)
                                (alist-get popup
                                           rounded-ui--existing-popups))))
                  (should (strips))
                  (should-not (seq-some #'crosses (strips)))

                  (make-frame-invisible popup)
                  (wait-for-clipping nil)
                  (should-not (alist-get popup rounded-ui--existing-popups))
                  (should (seq-some #'crosses (strips)))))))
        (when (frame-live-p popup) (delete-frame popup t))
        (rounded-ui-window-mode (if enabled 1 -1))))))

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

;;; Minibuffer spacing

(ert-deftest rounded-ui-window-minibuffer-spacing ()
  "Reserve extra divider space only while windows are stacked."
  (skip-unless (rounded-ui-test--outline-display-p 51 21))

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
  (skip-unless (rounded-ui-test--outline-display-p nil 21))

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

(provide 'rounded-ui-window-test)
;;; rounded-ui-window-test.el ends here
