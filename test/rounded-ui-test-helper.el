;;; rounded-ui-test-helper.el --- Shared GUI test helpers -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)

(defun rounded-ui-test--svg-display-p ()
  "Return non-nil when the selected display is graphical and supports SVG."
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun rounded-ui-test--wait-for-layout (&optional probe)
  "Wait for the window state change hook and redisplay.
With PROBE, return its first non-nil result or nil after 25 attempts."
  (redisplay t)
  (cl-loop repeat 25
           do (accept-process-output nil 0.02)
              (redisplay t)
           thereis (or (null probe) (funcall probe))))

(provide 'rounded-ui-test-helper)
;;; rounded-ui-test-helper.el ends here
