;;; rounded-ui-test.el --- GUI regression tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'rounded-ui)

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
            (should (>= (window-body-height w) 5))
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

(provide 'rounded-ui-test)
;;; rounded-ui-test.el ends here
