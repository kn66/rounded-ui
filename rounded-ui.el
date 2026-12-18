;;; rounded-ui.el --- SVG borders for minibuffers and child frames -*- lexical-binding: t; -*-

;; Version: 0.3.2
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:
;; Enable `rounded-ui-mode' to decorate active minibuffers and child windows.

;;; Code:
(require 'cl-lib)
(require 'svg)

(defgroup rounded-ui nil "Decorate transient windows." :group 'frames)
(defcustom rounded-ui-radius 8
  "Corner radius in pixels, limited to fit the line height."
  :type 'natnum)
(defcustom rounded-ui-padding 10
  "Minimum horizontal padding in pixels, rounded up to whole columns."
  :type 'natnum)
(defcustom rounded-ui-inset 8
  "Space outside the minibuffer border in pixels."
  :type 'natnum)
(defcustom rounded-ui-grow-child-frames t
  "Allow tightly sized single-window popups to grow to fit the border."
  :type 'boolean)
(defface rounded-ui-border '((t :inherit minibuffer-prompt))
  "Outline color.")

(cl-defstruct rounded-ui--state
  buffer margins applied fringes outside overlays key geometry rows size expanded
  faces matte origin placed edits prospects)
(defvar rounded-ui--windows (make-hash-table :test #'eq))
(defvar rounded-ui-mode)

(defun rounded-ui--tile (width height x y w h color bg outer inset cap)
  (let* ((radius (min rounded-ui-radius (- h inset 1)))
         (svg (svg-create w h :viewBox (format "%d %d %d %d" x y w h))))
    (svg-rectangle svg x y w h :fill outer)
    (svg-rectangle svg 0.5 (+ inset 0.5) (1- width)
                   (- height (* inset 2) 1)
                   :rx radius :ry radius :fill bg :stroke color :stroke-width 1)
    (svg-image svg :ascent (if (and cap (zerop inset)) 100 'center) :scale 1)))

(defun rounded-ui--margin (area image)
  (propertize " " 'display (list (list 'margin area) image)))

(defun rounded-ui--row (body pad h y color bg outer inset &optional cap)
  (let* ((width (+ body pad pad))
         (height (* 3 h))
         (tile (lambda (x w)
                 (rounded-ui--tile width height x y w h color bg outer inset cap))))
    (concat (rounded-ui--margin 'left-margin (funcall tile 0 pad))
            (rounded-ui--margin 'right-margin (funcall tile (+ pad body) pad))
            (when cap
              (propertize " " 'display (funcall tile pad body))))))

(defvar icomplete-overlay)
(defvar icomplete-prospects-height)

(defun rounded-ui--candidates ()
  "Return the completion overlay and its candidate string property."
  (if (and (bound-and-true-p icomplete-vertical-mode)
           (bound-and-true-p icomplete-overlay)
           (eq (overlay-buffer icomplete-overlay) (current-buffer))
           (stringp (overlay-get icomplete-overlay 'after-string)))
      (cons icomplete-overlay 'after-string)
    (when-let* ((ov (cl-find-if
                     (lambda (ov)
                       (let ((text (overlay-get ov 'before-string)))
                         (and (= (overlay-start ov) (point-max))
                              (stringp text)
                              (or (equal text " ") (string-prefix-p " \n" text))
                              (get-text-property 0 'cursor text))))
                     (overlays-in (point-max) (point-max)))))
      (cons ov 'before-string))))

(defun rounded-ui--edit (state ov prop text)
  (push (list ov prop (overlay-get ov prop) text) (rounded-ui--state-edits state))
  (overlay-put ov prop text))

(defun rounded-ui--restore-list (state)
  (pcase-dolist (`(,ov ,prop ,original ,decorated) (rounded-ui--state-edits state))
    (when (eq (overlay-get ov prop) decorated)
      (overlay-put ov prop original)))
  (setf (rounded-ui--state-edits state) nil))

(defun rounded-ui--decorate-list (state candidates side bottom)
  (pcase-let* ((`(,ov . ,prop) candidates)
               (text (overlay-get ov prop))
               (start 0) (parts nil))
    (while-let ((end (string-search "\n" text start)))
      (push (substring text start (1+ end)) parts)
      (setq start (1+ end))
      (when (< start (length text)) (push side parts)))
    (when (< start (length text))
      (push (substring text start) parts)
      (push "\n" parts))
    (push bottom parts)
    (rounded-ui--edit state ov prop (apply #'concat (nreverse parts)))))

(defun rounded-ui--clear (state)
  (rounded-ui--restore-list state)
  (mapc #'delete-overlay (rounded-ui--state-overlays state))
  (setf (rounded-ui--state-overlays state) nil))

(defun rounded-ui--detach (w state)
  (rounded-ui--clear state)
  (when (and (rounded-ui--state-prospects state)
             (buffer-live-p (rounded-ui--state-buffer state)))
    (with-current-buffer (rounded-ui--state-buffer state)
      (setq-local icomplete-prospects-height (rounded-ui--state-prospects state))))
  (when (and (window-live-p w)
             (eq (window-buffer w) (rounded-ui--state-buffer state))
             (equal (window-margins w) (rounded-ui--state-applied state)))
    (let ((m (rounded-ui--state-margins state)))
      (set-window-margins w (car m) (cdr m))))
  (when (window-live-p w)
    (when (equal (window-fringes w) (rounded-ui--state-outside state))
      (apply #'set-window-fringes w (rounded-ui--state-fringes state)))
    (let ((frame (window-frame w)))
      (dolist (pair (rounded-ui--state-faces state))
        (when (equal (face-background (car pair) frame)
                     (rounded-ui--state-matte state))
          (set-face-background (car pair) (cdr pair) frame)))
      (when (and (frame-parent frame)
                 (equal (rounded-ui--size frame) (rounded-ui--state-expanded state)))
        (pcase-let ((`(,width . ,height) (rounded-ui--state-size state)))
          (set-frame-size frame width height t)))
      (when (and (frame-parent frame)
                 (equal (frame-position frame) (rounded-ui--state-placed state)))
        (let ((pos (rounded-ui--state-origin state)))
          (set-frame-position frame (car pos) (cdr pos))))))
  (remhash w rounded-ui--windows))

(defun rounded-ui--put (w state pos prop str)
  (let ((ov (make-overlay pos pos)))
    (overlay-put ov 'window w)
    (overlay-put ov prop str)
    (push ov (rounded-ui--state-overlays state))))

(defun rounded-ui--size (frame)
  (cons (frame-text-width frame) (frame-text-height frame)))

(defun rounded-ui--fit (w state pad h cap)
  (let* ((frame (window-frame w))
         (size (rounded-ui--size frame))
         (rows (window-body-height w))
         (lines (and rounded-ui-grow-child-frames (frame-parent frame)
                     (not (window-minibuffer-p w))
                     (not (equal size (rounded-ui--state-expanded state)))
                     (save-excursion
                       (goto-char (point-min))
                       (forward-line rows)
                       (when (eobp) (max 1 (count-lines (point-min) (point-max))))))))
    (when (and lines (<= (1- rows) lines rows))
      (let ((width (+ (car size) (* 2 pad)))
            (height (+ (cdr size) (* h (- lines rows)) (* 2 cap)))
            (parent (frame-parent frame)))
        (when (and (< width (frame-text-width parent))
                   (< height (frame-text-height parent)))
          (setf (rounded-ui--state-size state) size)
          (let ((window-min-height 1))
            (set-frame-size frame width height t))
          (setf (rounded-ui--state-expanded state) (rounded-ui--size frame)))))))

(defun rounded-ui--draw (w state geometry candidates)
  (rounded-ui--clear state)
  (unless (equal geometry (rounded-ui--state-geometry state))
    (pcase-let* ((`(,body ,pad ,h ,color ,bg ,outer ,inset ,cap . ,_) geometry)
                 (top (rounded-ui--row body pad cap 0 color bg outer inset t))
                 (side (rounded-ui--row body pad h h color bg outer inset))
                 (bottom (rounded-ui--row body pad cap (* 2 cap) color bg outer inset t)))
      (setf (rounded-ui--state-geometry state) geometry
            (rounded-ui--state-rows state)
            (list (concat top (propertize "\n" 'line-height (list cap) 'face '(:height 1)) side)
                  side bottom))))
  (pcase-let ((`(,top ,side ,bottom) (rounded-ui--state-rows state)))
    (save-excursion
      (goto-char (window-start w))
      (if (eq (cdr candidates) 'after-string)
          (rounded-ui--edit state (car candidates) 'before-string
                            (concat top (overlay-get (car candidates) 'before-string)))
        (rounded-ui--put w state (point) 'before-string top))
      (cl-loop repeat (window-body-height w)
               while (and (not (eobp)) (zerop (forward-line 1)) (bolp))
               unless (and (eobp) (not (window-minibuffer-p w)))
               do (rounded-ui--put w state (point) 'before-string side))
      (cond
       (candidates (rounded-ui--decorate-list state candidates side bottom))
       ((eobp)
        (rounded-ui--put
         w state (point) 'after-string
         (if (and (bolp) (not (bobp)) (not (window-minibuffer-p w)))
             bottom
           (concat (propertize " " 'cursor t) "\n" bottom))))))))

(defun rounded-ui--blend (frame state outer)
  (unless (equal outer (rounded-ui--state-matte state))
    (dolist (face '(fringe child-frame-border internal-border))
      (unless (assq face (rounded-ui--state-faces state))
        (push (cons face (face-attribute face :background frame))
              (rounded-ui--state-faces state)))
      (set-face-background face outer frame))
    (setf (rounded-ui--state-matte state) outer)))

(defun rounded-ui--refresh (w)
  (let* ((frame (window-frame w))
         (cw (frame-char-width frame))
         (h (frame-char-height frame))
         (parent (frame-parent frame))
         (popup (and parent (not (window-minibuffer-p w))))
         (cap (if popup (min h (1+ rounded-ui-radius)) h))
         (inset (if popup 0 (min rounded-ui-inset (/ h 2))))
         (cols (ceiling (max 1 rounded-ui-padding (1+ rounded-ui-radius)) cw))
         (m (cons cols cols))
         (state (gethash w rounded-ui--windows))
         (bg (face-background 'default frame t))
         (outer (if parent (face-background 'default parent t) bg))
         (color (face-foreground 'rounded-ui-border frame t)))
    (when (and state (not (eq (current-buffer) (rounded-ui--state-buffer state))))
      (rounded-ui--detach w state)
      (setq state nil))
    (unless state
      (setq state (make-rounded-ui--state :buffer (current-buffer)
                                          :fringes (window-fringes w)
                                          :margins (window-margins w) :applied m))
      (puthash w state rounded-ui--windows))
    (rounded-ui--fit w state (* cols cw) h cap)
    (when parent (rounded-ui--blend frame state outer))
    (let ((edge (if parent 1 (max 1 rounded-ui-inset))))
      (unless (equal (window-fringes w) (list edge edge t nil))
        (set-window-fringes w edge edge t))
      (setf (rounded-ui--state-outside state) (window-fringes w)))
    (unless (equal m (window-margins w))
      (set-window-margins w cols cols)
      (setf (rounded-ui--state-applied state) m))
    (let* ((body (window-body-width w t))
           (geometry (list body (* cols cw) h color bg outer inset cap rounded-ui-radius))
           (candidates (and (window-minibuffer-p w) (rounded-ui--candidates)))
           (key (list (buffer-chars-modified-tick) geometry candidates
                      (window-start w) (window-body-height w) (point-min) (point-max))))
      (when (and (> body 16) (equal m (window-margins w))
                 (or (not (equal key (rounded-ui--state-key state)))
                     (cl-some (pcase-lambda (`(,ov ,prop ,_ ,value))
                                (not (eq (overlay-get ov prop) value)))
                              (rounded-ui--state-edits state))))
        (rounded-ui--draw w state geometry candidates)
        (setf (rounded-ui--state-key state) key)))))

(defun rounded-ui--place (targets mini)
  "Place expanded TARGETS above MINI, keeping adjacent popups together."
  (let ((parent (and mini (window-frame mini)))
        popups placed)
    (dolist (w targets)
      (let* ((frame (window-frame w))
             (state (gethash w rounded-ui--windows)))
        (when (and state (equal (rounded-ui--state-expanded state)
                                (rounded-ui--size frame)))
          (let ((pos (frame-position frame)))
            (unless (equal pos (rounded-ui--state-placed state))
              (setf (rounded-ui--state-origin state) pos))
            (push (list (rounded-ui--state-origin state) frame state) popups)))))
    (pcase-dolist (`((,x . ,y) ,frame ,state)
                   (sort popups :key #'car
                         :lessp (lambda (a b)
                                  (if (= (cdr a) (cdr b))
                                      (< (car a) (car b))
                                    (> (cdr a) (cdr b))))))
      (let* ((width (frame-pixel-width frame))
             (right (+ x width))
             (height (frame-pixel-height frame))
             (top y))
        (when (and parent (eq parent (frame-parent frame)))
          (setq top (min y (- (cadr (window-pixel-edges mini)) height)))
          (pcase-dolist (`(,left ,edge ,above ,origin-y) placed)
            (when (and (< x edge) (< left right))
              (if (and (= y origin-y) (< left x)
                       (<= (+ edge width) (frame-pixel-width parent)))
                  (setq x edge right (+ edge width) top (min top above))
                (when (or (= y origin-y) (< above origin-y))
                  (setq top (min top (- above height)))))))
          (setq top (max 0 top))
          (push (list x right top y) placed))
        (unless (equal (frame-position frame) (cons x top))
          (set-frame-position frame x top))
        (setf (rounded-ui--state-placed state) (cons x top))))))

(defun rounded-ui--popup-p (frame w)
  (and (frame-parent frame) (eq t (frame-visible-p frame))
       (eq w (frame-root-window frame)) (window-live-p w)
       (not (window-minibuffer-p w))))

(defun rounded-ui--sync (&rest _)
  (let (targets)
    (when rounded-ui-mode
      (let ((mini (active-minibuffer-window)))
        (when mini (push mini targets)))
      (dolist (f (frame-list))
        (when (rounded-ui--popup-p f (frame-root-window f))
          (push (frame-root-window f) targets))))
    (maphash (lambda (w s)
               (unless (memq w targets) (rounded-ui--detach w s)))
             rounded-ui--windows)
    (dolist (w targets)
      (when (and (display-graphic-p (window-frame w)) (image-type-available-p 'svg))
        (with-current-buffer (window-buffer w)
          (rounded-ui--refresh w))))
    (rounded-ui--place targets (active-minibuffer-window))))

(defun rounded-ui--pre-redisplay (w)
  "Sync a popup rewritten after the last command, before Emacs paints W."
  (when (rounded-ui--popup-p (window-frame w) w)
    (let ((state (gethash w rounded-ui--windows)))
      (unless (and state (eq (current-buffer) (rounded-ui--state-buffer state))
                   (eql (buffer-chars-modified-tick) (car (rounded-ui--state-key state))))
        (rounded-ui--sync)))))

(defun rounded-ui--exit ()
  (let* ((w (active-minibuffer-window)) (state (gethash w rounded-ui--windows)))
    (when state (rounded-ui--detach w state))))

(defun rounded-ui--reserve-rows ()
  (when (and (display-graphic-p) (image-type-available-p 'svg)
             (bound-and-true-p icomplete-vertical-mode)
             (local-variable-p 'icomplete-prospects-height))
    (when-let* ((state (gethash (active-minibuffer-window) rounded-ui--windows)))
      (setf (rounded-ui--state-prospects state) icomplete-prospects-height))
    (setq-local icomplete-prospects-height
                (min icomplete-prospects-height
                     (max 2 (- (floor (max-mini-window-lines)) 2))))))

;;;###autoload
(define-minor-mode rounded-ui-mode
  "Draw rounded SVG outlines in minibuffers and child frames."
  :global t :group 'rounded-ui
  (if rounded-ui-mode
      (add-hook 'minibuffer-setup-hook #'rounded-ui--reserve-rows 90)
    (remove-hook 'minibuffer-setup-hook #'rounded-ui--reserve-rows))
  (dolist (hook '(minibuffer-setup-hook window-state-change-functions
                  post-command-hook))
    (funcall (if rounded-ui-mode #'add-hook #'remove-hook) hook #'rounded-ui--sync))
  (funcall (if rounded-ui-mode #'add-hook #'remove-hook)
           'pre-redisplay-functions #'rounded-ui--pre-redisplay)
  (funcall (if rounded-ui-mode #'add-hook #'remove-hook)
           'minibuffer-exit-hook #'rounded-ui--exit)
  (rounded-ui--sync))

(provide 'rounded-ui)
;;; rounded-ui.el ends here
