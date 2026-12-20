;;; rounded-ui-window-test.el --- Outline tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test outline clipping, strip reuse, window layouts and minibuffer spacing.
;; Run in graphical Emacs with SVG support and room to split the frame.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'rounded-ui)

;;; Test setup

(defun rounded-ui-test--outline-display-p (&optional columns lines)
  "Return non-nil if the frame supports SVG and fits COLUMNS by LINES.
Omit either dimension to skip that size check."
  (and (display-graphic-p)
       (image-type-available-p 'svg)
       (or (null columns) (>= (frame-width) columns))
       (or (null lines) (>= (frame-height) lines))))

(defun rounded-ui-test--wait-for-layout (&optional ready)
  "Wait until window edges settle, outline updates finish and READY succeeds.
Optional READY is a function of no arguments that checks the displayed result."
  (with-timeout (3 (ert-fail "Window layout did not settle"))
    (let ((stable 0) edges)
      (while (< stable 3)
        (accept-process-output nil 0.02)
        (redisplay t)
        (let ((current (window-pixel-edges)))
          (setq stable (if (and (equal edges current)
                                (not rounded-ui--window-timer)
                                (or (not ready) (funcall ready)))
                           (1+ stable)
                         0)
                edges current))))))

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
             ,@body)
         (rounded-ui-window-mode (if ,enabled 1 -1))))))

;;; Outline clipping

(ert-deftest rounded-ui-window-clips-around-overlapping-popups ()
  "Keep the first visible piece of each edge ahead of extra fragments."
  (let ((edges '((0 0 100 10) (0 90 100 10) (0 10 8 80) (92 10 8 80)))
        (cuts '((40 0 70 20) (30 0 45 20) (15 10 20 30) (2 40 12 70))))
    (should (equal (rounded-ui--clip-edges edges cuts)
                   '((0 0 27 10) (0 90 100 10) (0 10 8 30) (92 10 8 80)
                     (70 0 30 10) (0 70 8 20))))
    (should-not (rounded-ui--clip-edges edges '((-1 -1 101 101))))))

(ert-deftest rounded-ui-window-clip-boundaries ()
  "Keep single horizontal pixels and vertical pieces at least four pixels high."
  (let ((edges '((0 0 20 8) (0 28 20 8) (0 8 7 20) (13 8 7 20))))
    (should (equal (rounded-ui--clip-edges edges '((4 0 8 8) (12 0 19 8)))
                   '((0 0 1 8) (0 28 20 8) (0 8 7 20) (13 8 7 20)
                     (8 0 1 8) (19 0 1 8))))
    (should (equal (rounded-ui--clip-edges edges '((0 11 7 16) (0 20 7 24)))
                   '((0 0 20 8) (0 28 20 8) (0 16 7 4) (13 8 7 20)
                     (0 24 7 4))))))

(ert-deftest rounded-ui-window-keeps-longest-outline-fragments ()
  "Drop the shortest fragment even when the outline is thicker than it."
  (let* ((edges '((0 0 100 12) (0 112 100 12)
                  (0 12 7 100) (93 12 7 100)))
         (cuts '((4 0 6 12) (14 0 16 12) (29 0 30 12)))
         (views (rounded-ui--clip-edges edges cuts)))
    (should (equal views
                   '((0 112 100 12) (0 12 7 100) (93 12 7 100)
                     (30 0 70 12) (16 0 10 12) (6 0 5 12))))))

;;; Window outlines and frame reuse

(ert-deftest rounded-ui-window-outline-ignores-frame-scroll-bars ()
  "Keep outline images unobstructed when frame scroll bars are enabled."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (rounded-ui-window-mode 1)
    (let ((frames (gethash (selected-window) rounded-ui--window-strips-table)))
      (should (= (length frames) 4))
      (seq-doseq (frame frames)
        (modify-frame-parameters frame '((vertical-scroll-bars . right)
                                         (horizontal-scroll-bars . bottom)))
        (let ((bars (window-scroll-bars (frame-root-window frame))))
          (should (zerop (nth 1 bars)))
          (should (zerop (nth 4 bars))))))))

;;;; Buffer content and editing

(ert-deftest rounded-ui-window-outline-leaves-content-alone ()
  "Preserve window content and reuse outline images across edits."
  (skip-unless (rounded-ui-test--outline-display-p))

  (rounded-ui-test--with-single-window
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

      (let* ((window (selected-window))
             (owner (make-overlay 1 2))
             (original (buffer-substring (point-min) (point-max)))
             (fringes (window-fringes))
             (height (window-mode-line-height)))
        (overlay-put owner 'help-echo "Existing overlay")

        (rounded-ui-window-mode 1)
        (rounded-ui-test--wait-for-layout)

        (should (equal (window-fringes) fringes))
        (should (equal (window-margins) '(2 . 8)))
        (should (= (window-mode-line-height) height))
        (should-not (window-parameter window 'header-line-format))
        (should-not (window-parameter window 'mode-line-format))
        (should (equal (get-char-property 1 'line-prefix window) "01: "))
        (should (equal line-prefix "> "))
        (should (equal wrap-prefix "    "))
        (should (equal-including-properties
                 original (buffer-substring (point-min) (point-max))))
        (should-not (buffer-modified-p))
        (should (equal (overlays-in 1 (point-max)) (list owner)))

        (let* ((frames (gethash window rounded-ui--window-strips-table))
               (images
                (mapcar (lambda (frame)
                          (frame-parameter frame 'rounded-ui-image))
                        frames)))
          (should (= (length frames) 4))
          (seq-doseq (frame frames)
            (should (eq (frame-parent frame) (window-frame window)))
            (should-not (rounded-ui--popup-window frame)))

          (dotimes (i 45)
            (vertical-motion 1)
            (redisplay t)
            (should (= (line-number-at-pos) (+ i 2))))

          (insert "edit")
          (rounded-ui-test--wait-for-layout)
          (should (eq frames (gethash window rounded-ui--window-strips-table)))
          (cl-loop for frame across frames for image in images
                   do (should
                       (eq image
                           (frame-parameter frame 'rounded-ui-image)))))))))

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

;;;; Frame reuse and cleanup

(ert-deftest rounded-ui-window-prewarms-on-idle ()
  "Fill the spare pool one frame at a time using real Emacs timers."
  (skip-unless (rounded-ui-test--outline-display-p))
  (let ((rounded-ui-window-prewarm-count 3)
        (rounded-ui-window-prewarm-delay 0.03)
        (rounded-ui-window-prewarm-interval 0.1)
        (parent (selected-frame)))
    (rounded-ui-test--with-single-window
      (rounded-ui-window-mode 1)
      (should-not (alist-get parent rounded-ui--strip-pools))
      ;; Idle timers need the command loop to wait for input.
      (let* ((start (current-time))
             (timer
              (run-at-time
               0.05 0.05
               (lambda ()
                 (when (= (length (alist-get parent rounded-ui--strip-pools))
                          rounded-ui-window-prewarm-count)
                   (exit-recursive-edit))))))
        (unwind-protect
            (with-timeout (5 (ert-fail "Spare frames did not arrive"))
              (recursive-edit))
          (cancel-timer timer))
        (should (>= (float-time (time-since start))
                    (* 2 rounded-ui-window-prewarm-interval))))
      (should-not rounded-ui--prewarm-timer)
      (let ((spares (alist-get parent rounded-ui--strip-pools)))
        (should (= (length spares) 3))
        (should (seq-every-p #'frame-live-p spares))
        (should-not (seq-some #'frame-visible-p spares))))))

(ert-deftest rounded-ui-window-pools-and-reuses-hidden-strips ()
  "Prewarm hidden strips only when idle and reuse them across window splits."
  (skip-unless (rounded-ui-test--outline-display-p 51))

  (let ((parent (selected-frame))
        (rounded-ui-window-prewarm-count 6)
        (rounded-ui-window-prewarm-delay 60))
    (rounded-ui-test--with-single-window
      (rounded-ui-window-mode 1)

      (cl-flet ((tick ()
                  (rounded-ui--window-sync)
                  (cancel-timer rounded-ui--prewarm-timer)
                  (rounded-ui--prewarm-one)))
        (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
          (tick)
          (should-not (alist-get parent rounded-ui--strip-pools)))

        (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) nil)))
          (cl-letf (((symbol-function 'active-minibuffer-window)
                     (lambda () (minibuffer-window parent))))
            (tick)
            (should-not (alist-get parent rounded-ui--strip-pools)))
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
           (seq-every-p (lambda (frame) (memq frame spares))
                        (gethash other rounded-ui--window-strips-table)))

          (delete-window other)
          (rounded-ui--window-sync)
          (should-not rounded-ui--prewarm-timer)
          (should (= (length (alist-get parent rounded-ui--strip-pools)) 6))
          (should-not (seq-some #'frame-visible-p spares)))

        (let* ((pool (alist-get parent rounded-ui--strip-pools))
               (removed (list (car pool) (nth 3 pool)))
               (kept (seq-difference pool removed))
               (buffers (cl-loop for frame in removed
                                 collect (window-buffer (frame-root-window frame)))))
          (dolist (frame removed) (delete-frame frame t))
          (rounded-ui--window-sync)
          (should (equal (alist-get parent rounded-ui--strip-pools) kept))
          (should (seq-every-p #'frame-live-p kept))
          (should-not (seq-some #'buffer-live-p buffers)))
        (should rounded-ui--prewarm-timer)

        (rounded-ui-window-mode -1)
        (should-not rounded-ui--prewarm-timer)
        (should-not rounded-ui--strip-pools)
        (should-not (seq-some #'frame-live-p spares))
        (should (zerop (hash-table-count rounded-ui--strip-buffers)))))))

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
              (dolist (window (window-list nil 'no-minibuf))
                (should (= 4
                           (length (gethash window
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

  (let ((rounded-ui-window-prewarm-count 0))
    (rounded-ui-test--with-single-window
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
                  (mapcar (lambda (frame)
                            (window-buffer (frame-root-window frame)))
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
          (should-not rounded-ui--window-timer))))))

(ert-deftest rounded-ui-window-preserves-external-style-changes ()
  "Keep external divider and face changes across updates and shutdown."
  (skip-unless (rounded-ui-test--outline-display-p))
  (rounded-ui-test--with-single-window
    (let* ((frame (selected-frame))
           (width (frame-parameter frame 'right-divider-width))
           (color (face-attribute 'window-divider :foreground frame))
           (frame-inhibit-implied-resize t))
      (unwind-protect
          (dolist (sync '(nil t))
            (rounded-ui-window-mode 1)
            (let ((new-width (if sync 2 1))
                  (new-color (if sync "#456789" "#123456")))
              (set-frame-parameter frame 'right-divider-width new-width)
              (set-face-attribute 'window-divider frame :foreground new-color)
              (when sync (rounded-ui--window-sync))
              (rounded-ui-window-mode -1)
              (should (= new-width
                         (frame-parameter frame 'right-divider-width)))
              (should (equal (face-attribute 'window-divider :foreground frame)
                             new-color))))
        (rounded-ui-window-mode -1)
        (set-frame-parameter frame 'right-divider-width width)
        (set-face-attribute 'window-divider frame :foreground color)))))

;;;; Reused popups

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

            (let ((original-frames (frame-list)))
              (cl-labels
                  ((strips ()
                     (seq-difference (visible-frame-list) original-frames))
                   (crosses (frame)
                     (pcase-let ((`(,x . ,y) (frame-position frame))
                                 (`(,left . ,top) (frame-position popup)))
                       (and (< x (+ left (frame-pixel-width popup)))
                            (< left (+ x (frame-pixel-width frame)))
                            (< y (+ top (frame-pixel-height popup)))
                            (< top (+ y (frame-pixel-height frame))))))
                   (wait-for-clipping (visible)
                     (rounded-ui-test--wait-for-layout
                      (lambda ()
                        (when-let* ((frames (strips)))
                          (eq visible (not (seq-some #'crosses frames))))))))
                (rounded-ui-window-mode 1)
                (rounded-ui-test--wait-for-layout)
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

;;; Minibuffer spacing

(ert-deftest rounded-ui-window-minibuffer-spacing ()
  "Reserve extra divider space only while windows are stacked."
  (skip-unless (rounded-ui-test--outline-display-p 51 21))

  (let ((rounded-ui-window-prewarm-count 0)
        (rounded-ui-window-padding-y 11)
        (rounded-ui-window-gap 6))
    (rounded-ui-test--with-single-window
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
          (should (= (window-bottom-divider-width) 18)))))))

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
