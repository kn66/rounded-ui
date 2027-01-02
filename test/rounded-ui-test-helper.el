;;; rounded-ui-test-helper.el --- Shared GUI test helpers -*- lexical-binding: t; -*-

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
