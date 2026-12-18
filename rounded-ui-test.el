;;; rounded-ui-test.el --- GUI regression tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'rounded-ui)
(require 'icomplete)

(ert-deftest rounded-ui-minibuffer ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'svg)))
  (let* ((w (minibuffer-window))
         (m (window-margins w)) (f (window-fringes w))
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
                           (setq seen (and (eq w (active-minibuffer-window))
                                           (equal frames (frame-list))
                                           (>= (window-body-height w) 3)
                                           (gethash w rounded-ui--windows)))
                           (setq unread-command-events (list ?b ?c 13)))))
                    (read-from-minibuffer "M-x " "a"))))
          (should seen)
          (should-not (gethash w rounded-ui--windows))
          (should (equal m (window-margins w)))
          (should (equal f (window-fringes w))))
      (rounded-ui-mode -1))))

(ert-deftest rounded-ui-popup ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'svg)))
  (let* ((frame (make-frame `((parent-frame . ,(selected-frame))
                              (no-accept-focus . t) (minibuffer . nil)
                              (width . 30) (height . 3))))
         (w (frame-root-window frame)))
    (unwind-protect
        (with-temp-buffer
          (setq-local mode-line-format nil)
          (insert "First\nSecond\nThird")
          (goto-char 1)
          (set-window-buffer w (current-buffer))
          (redisplay t)
          (let ((m (window-margins w)) (f (window-fringes w))
                (size (rounded-ui--size frame)))
            (rounded-ui-mode 1)
            (redisplay t)
            (let ((extra (- (window-body-height w t) (* 3 (frame-char-height frame)))))
              (should (= extra (* 2 (1+ rounded-ui-radius)))))
            (should (equal (buffer-string) "First\nSecond\nThird"))
            (should (gethash w rounded-ui--windows))
            (rounded-ui-mode -1)
            (should-not (car (overlay-lists)))
            (should-not (cdr (overlay-lists)))
            (should (equal size (rounded-ui--size frame)))
            (should (equal m (window-margins w)))
            (should (equal f (window-fringes w)))))
      (rounded-ui-mode -1)
      (delete-frame frame))))

(ert-deftest rounded-ui-completion-rows ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'svg)))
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
            (dolist (row (cdr rows))
              (should (equal (car (get-text-property 0 'display row))
                             '(margin left-margin)))
              (should (equal (car (get-text-property 1 'display row))
                             '(margin right-margin))))
            (should (string-suffix-p "First" (nth 1 rows)))
            (should (string-suffix-p "Second" (nth 2 rows)))
            (should (eq 'image (car (get-text-property 2 'display (nth 3 rows)))))))
      (rounded-ui-mode -1))))

(defun rounded-ui-test--popup-pair (beside)
  (let ((parent (selected-frame)) frames buffers positions edges limit restored gap)
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (run-at-time
               0.15 nil
               (lambda ()
                 (setq limit (cadr (window-pixel-edges (active-minibuffer-window))))
                 (dotimes (i 2)
                   (let* ((rows (if (or beside (= i 1)) 3 7))
                          (top (- limit (* rows (frame-char-height))))
                          (x (if (and beside (zerop i)) (+ 20 (* 20 (frame-char-width))) 20))
                          (f (make-frame `((parent-frame . ,parent) (top . ,top)
                                           (left . ,x) (width . 20) (height . 3)
                                           (minibuffer . nil) (no-accept-focus . t))))
                          (b (generate-new-buffer " *rounded-test*")))
                     (push f frames)
                     (push b buffers)
                     (with-current-buffer b
                       (setq-local mode-line-format nil)
                       (insert "First\nSecond\nThird")
                       (goto-char 1))
                     (set-window-buffer (frame-root-window f) b)))
                 (setq positions (mapcar #'frame-position frames))
                 (rounded-ui-mode 1)))
              (run-at-time
               0.45 nil
               (lambda ()
                 (setq gap (- (car (frame-position (cadr frames)))
                              (car (frame-position (car frames)))
                              (frame-pixel-width (car frames))))
                 (setq edges (mapcar (lambda (f)
                                       (let ((y (cdr (frame-position f))))
                                         (cons y (+ y (frame-pixel-height f)))))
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
          (should (>= gap 0))
          (should (= (caadr edges) (caar edges))))
      (should (<= (cdr (cadr edges)) (caar edges))))
    (should (equal positions restored))))

(ert-deftest rounded-ui-stack-above-input ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'svg)
                    (> (frame-height) 19)))
  (rounded-ui-test--popup-pair nil))

(ert-deftest rounded-ui-side-by-side ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'svg)
                    (> (frame-height) 19) (> (frame-width) 55)))
  (rounded-ui-test--popup-pair t))

(ert-deftest rounded-ui-fido-vertical ()
  (skip-unless (and (display-graphic-p) (image-type-available-p 'svg)))
  (let ((choices (mapcar (lambda (n) (format "item-%02d" n)) (number-sequence 1 40)))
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
                           fits (<= (cdr (window-text-pixel-size w)) (window-body-height w t))
                           unread-command-events '(13))))))
            (completing-read "Choose: " choices nil t "item-"))
          (should (string-match-p "\n.*1/40" before))
          (should (string-match-p "item-01" after))
          (should fits)
          (let ((rows (cdr (split-string after "\n"))))
            (should (length> rows 2))
            (dolist (row rows)
              (should (equal (car (get-text-property 0 'display row)) '(margin left-margin)))
              (should (equal (car (get-text-property 1 'display row)) '(margin right-margin))))
            (should (eq (car (get-text-property 2 'display (car (last rows)))) 'image))))
      (rounded-ui-mode -1)
      (fido-vertical-mode -1)
      (fido-mode -1))))

(provide 'rounded-ui-test)
;;; rounded-ui-test.el ends here
