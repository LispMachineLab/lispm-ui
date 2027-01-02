;;; lispm-ui-alert.el --- Alerts, drawn as Mac OS 9 drew them  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-ui
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; An alert is a panel popped up over the frame's upper middle, as Mac OS
;; 9's were: the caution, stop or note icon, the message, and push
;; buttons at the bottom right, the default one ringed.  It is modal:
;; Return presses the default button, Escape, C-g and Command-period
;; cancel, Tab and Shift-Tab take the keyboard from button to button and
;; Space presses the one it is on; a button held with the mouse is
;; pressed where it is let go.
;;
;; `lispm-ui-alert-default' shows one, as `lispm-ui-alert' asks it to;
;; on a text terminal it is text, see `lispm-ui-alert--text', and where
;; no popup can be shown it is asked in the minibuffer.  A look draws
;; alerts with methods of `lispm-ui-alert-style' and `lispm-ui-alert-render-svg'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'lispm-ui-base)
(require 'lispm-ui-palette)
(require 'lispm-ui-text)
(require 'lispm-ui-draw)
(require 'lispm-ui-look)
(require 'lispm-ui-window)
(require 'lispm-ui-raster)
(require 'lispm-ui-icons)
(require 'lispm-ui-controls)
(require 'lispm-ui-modal)
(require 'lispm-ui-ask)
(require 'lispm-ui-popup)
(require 'lispm-ui-alert-plan)

(defun lispm-ui-alert-wrap (text width &optional face)
  "Wrap TEXT at WIDTH pixels in FACE.
Prefer word breaks, then glyph boundaries for a word wider than WIDTH."
  (lispm-ui-alert--wrap-lines
   text (lambda (line) (<= (lispm-ui-text-width line face) width))))

(defalias 'lispm-ui-alert--wrap #'lispm-ui-alert-wrap)

(cl-defgeneric lispm-ui-alert-layout (message detail buttons)
  "Project the checked Alert plan for MESSAGE, DETAIL and BUTTONS in pixels.
Return :height, optional :width, wrapped :message and :detail, and :buttons
in logical order as (LABEL VALUE ROLE X Y WIDTH)."
  (lispm-ui-alert--legacy-layout (lispm-ui-alert--plan 'note message detail buttons nil)))

(defun lispm-ui-alert--legacy-lines (layout)
  "Compose previously wrapped lines in LAYOUT for the legacy SVG helper."
  (let* ((columns
          (cl-loop for key in '(:message :detail)
                   for kind in '(message detail)
                   for face in '(lispm-ui-title lispm-ui-list)
                   for lines = (plist-get layout key)
                   when (or lines (eq kind 'message))
                   collect `(column :id ,kind :children
                                    ,(cl-loop for line in lines
                                              collect `(text :value ,line :face ,face
                                                             :height (exact (px ,lispm-ui-alert-line-height)))))))
         (tree (lispm-ui-algebra-plan
                `(column :gap (px ,lispm-ui-alert-detail-gap) :children ,columns)
                :measure #'lispm-ui-alert--measure))
         kind result)
    (lispm-ui-algebra-walk
     tree (lambda (node x y)
            (if (eq (lispm-ui-algebra-node-tag node) 'text)
                (push (list kind (lispm-ui-algebra-node-value node)
                            x y (lispm-ui-algebra-node-height node)) result)
              (setq kind (lispm-ui-algebra-node-id node)))))
    (nreverse result)))

(defun lispm-ui-svg-alert-contents (svg layout x y palette pressed focused &optional detail-color)
  "Draw on SVG what LAYOUT places, see `lispm-ui-alert-layout':
the message from X, Y in the system font, the detail six pixels under it
in the list's, in DETAIL-COLOR, by default PALETTE's text colour, and the
buttons.  PRESSED and FOCUSED are values of buttons, held down or
holding the keyboard."
  (let ((dx (- x (or (plist-get layout :text-x) 0)))
        (dy (- y (or (plist-get layout :text-y) 0))))
    (pcase-dolist (`(,kind ,line ,left ,top ,height)
                   (if (plist-member layout :lines) (plist-get layout :lines)
                     (lispm-ui-alert--legacy-lines layout)))
      (lispm-ui-svg-content svg line (+ dx left) (+ dy top) height
                            (or (and (eq kind 'detail) detail-color) (plist-get palette :text))
                            (if (eq kind 'message) 'lispm-ui-title 'lispm-ui-list))))
  (pcase-dolist (`(,label ,value ,role ,x ,top ,width) (plist-get layout :buttons))
    (lispm-ui-svg-push-button svg x top palette label width
                              :state (and pressed (equal pressed value) 'pressed)
                              :default (eq role 'default)
                              :focused (and focused (equal focused value)))))

(defun lispm-ui-alert--input-text (text)
  "Snapshot TEXT along with the metrics of any named faces it uses."
  (when text
    (let (metrics)
      (dolist (interval (object-intervals text))
        (when-let* ((faces (plist-get (nth 2 interval) 'face)))
          (dolist (face (lispm-ui--face-list faces))
            (when-let* ((name (if (symbolp face) face (plist-get face :inherit)))
                        (font (lispm-ui-text-face-metrics name)))
              (push font metrics)))))
      (cons (lispm-ui-algebra-copy-text text) metrics))))

(defun lispm-ui-alert--inputs (message detail buttons tty &optional icon)
  "Snapshot MESSAGE, DETAIL, BUTTONS, ICON and font metrics, in cells if TTY.
Keep opaque button values by identity, separate from mutable labels."
  (cons
   (list (lispm-ui-alert--input-text message) (lispm-ui-alert--input-text detail)
         (mapcar (pcase-lambda (`(,label ,_ . ,attrs))
                   (cons (lispm-ui-alert--input-text label) (copy-sequence attrs)))
                 buttons)
         tty icon lispm-ui-look lispm-ui-palette-generation (lispm-ui-alert-style tty)
         (if tty (copy-tree lispm-ui-text-cell)
           (list (frame-terminal) (frame-parameter nil 'font)
                 (bound-and-true-p text-scale-mode-amount)
                 (mapcar #'lispm-ui-text-face-metrics '(lispm-ui-title lispm-ui-list)))))
   (mapcar #'cadr buttons)))

(defun lispm-ui-alert--same-inputs-p (before after)
  "Return non-nil if BEFORE and AFTER allow reusing the same checked plan."
  (and (equal-including-properties (car before) (car after))
       (cl-every #'eq (cdr before) (cdr after))))

(cl-defgeneric lispm-ui-draw-alert (palette icon message detail buttons pressed focused)
  "Draw ICON, MESSAGE, DETAIL and BUTTONS in PALETTE with PRESSED and FOCUSED."
  (lispm-ui-alert--paint (lispm-ui-alert--plan icon message detail buttons nil)
                         palette pressed focused))

(cl-defgeneric lispm-ui-alert-render-svg (plan palette pressed focused)
  "Paint a checked PLAN using PALETTE, PRESSED and FOCUSED."
  (let* ((layout (lispm-ui-alert-plan-layout plan))
         (w (plist-get layout :width))
         (h (plist-get layout :height))
         (svg (svg-create w h))
         (grey (lambda (level) (lispm-ui-grey palette level))))
    (lispm-ui-svg-fill svg 0 0 w h (plist-get palette :alert-dark))
    (lispm-ui-svg-fill svg 0 0 (1- w) (1- h) (plist-get palette :alert))
    (lispm-ui-svg-fill svg 1 1 (- w 2) (- h 2) (funcall grey #x99))
    (lispm-ui-svg-fill svg 1 1 (- w 3) (- h 3) (funcall grey #xFF))
    (lispm-ui-svg-fill svg 2 2 (- w 4) (- h 4) (funcall grey #xDD))
    (lispm-ui-svg-icon svg (lispm-ui-icon-file (plist-get layout :icon))
                       (plist-get layout :icon-x) (plist-get layout :icon-y)
                       (plist-get layout :icon-width))
    (lispm-ui-svg-alert-contents svg layout (plist-get layout :text-x)
                                 (plist-get layout :text-y) palette pressed focused)
    svg))

(defun lispm-ui-alert--text-button-width (label)
  "Return the width in cells of a push button reading LABEL on a text terminal."
  (string-width (lispm-ui-text-button (concat " " label " "))))

(defun lispm-ui-alert--text-layout (message detail buttons)
  "Project the checked Alert plan for MESSAGE, DETAIL and BUTTONS in cells."
  (lispm-ui-alert--legacy-layout (lispm-ui-alert--plan 'note message detail buttons t)))

(defun lispm-ui-alert-text (icon message detail buttons pressed focused)
  "Return an alert of ICON, MESSAGE, DETAIL and BUTTONS on a text terminal.
Highlight the buttons identified by PRESSED and FOCUSED."
  (lispm-ui-alert--paint (lispm-ui-alert--plan icon message detail buttons t)
                         lispm-ui-current-palette pressed focused))

(defun lispm-ui-alert--render-text (plan pressed focused)
  "Paint terminal PLAN with the given PRESSED and FOCUSED values."
  (let* ((layout (lispm-ui-alert-plan-layout plan))
         (w (plist-get layout :width))
         (icon-x (plist-get layout :icon-x))
         (icon-y (plist-get layout :icon-y))
         (rows (make-vector (plist-get layout :height) nil))
         (icon (plist-get layout :icon)))
    (cl-flet ((put (row column string)
                (aset rows row (cons (cons column string) (aref rows row)))))
      (if-let* ((picture (or (when lispm-ui-tty-image-function
                               (funcall lispm-ui-tty-image-function 'icon (symbol-name icon) nil
                                        (plist-get layout :icon-width) (plist-get layout :icon-height)))
                             (lispm-ui-icon-picture
                              (symbol-name icon) lispm-ui-alert--text-icon-size nil
                              (lispm-ui-color :chrome)))))
          (seq-do-indexed (lambda (line index) (put (+ icon-y index) icon-x line)) picture)
        (put icon-y icon-x
             (propertize (concat " " (pcase icon ('stop "×") ('note "i") (_ "!")) " ")
                         'face `(:foreground ,(lispm-ui-color :highlight-text)
                                             :background ,(lispm-ui-color :alert-dark)
                                             :weight bold))))
      (pcase-dolist (`(,kind ,line ,left ,top ,_) (plist-get layout :lines))
        (put top left (if (eq kind 'message) (propertize line 'face 'lispm-ui-title) line)))
      (pcase-dolist (`(,label ,value ,role ,left ,top ,_) (plist-get layout :buttons))
        (let ((button (lispm-ui-text-button
                       (concat " " label " ") (and pressed (equal pressed value) 'pressed) (eq role 'default))))
          (when (and focused (equal focused value))
            (add-face-text-property 0 (length button) '(:underline t) t button))
          (put top left button))))
    (mapconcat (lambda (parts)
                 (let ((line "") (column 0))
                   (pcase-dolist (`(,at . ,string) (sort parts (lambda (a b) (< (car a) (car b)))))
                     (setq line (concat line (make-string (max 0 (- at column)) ?\s) string)
                           column (+ (max at column) (string-width string))))
                   (concat line (make-string (max 0 (- w column)) ?\s))))
               rows "\n")))

(defun lispm-ui-alert--paint (plan palette pressed focused)
  "Paint a current PLAN using PALETTE, PRESSED and FOCUSED without layout."
  (if (eq (lispm-ui-alert-plan-kind plan) 'terminal)
      (let ((lispm-ui-current-palette palette))
        (lispm-ui-alert--render-text plan pressed focused))
    (lispm-ui-alert-render-svg plan palette pressed focused)))

(defun lispm-ui-alert-render (plan palette &optional pressed focused)
  "Render a saved PLAN using PALETTE as SVG or terminal text.
Check the current metrics against the saved slots before painting.
PRESSED and FOCUSED affect only paint.  Live popups already invalidate
stale plans when the inputs or effective fonts change."
  (unless (eq (lispm-ui-alert-plan-look plan) lispm-ui-look)
    (lispm-ui-algebra-reject '(alert) 'look (lispm-ui-alert-plan-look plan) lispm-ui-look))
  (unless (eq (lispm-ui-alert-plan-kind plan) 'terminal)
    (lispm-ui-algebra-walk
     (lispm-ui-alert-plan-tree plan)
     (lambda (node _x _y)
       (when (memq (lispm-ui-algebra-node-tag node) '(text button))
         (let* ((size (lispm-ui-alert--metrics
                       (lispm-ui-algebra-node-value node) (lispm-ui-algebra-node-face node)))
                (w (+ (car size) (* 2 (or (lispm-ui-algebra-node-inset node) 0))))
                (h (cdr size))
                (path (lispm-ui-algebra-node-path node)))
           (when (> h (lispm-ui-algebra-node-height node))
             (lispm-ui-algebra-reject path 'height h (lispm-ui-algebra-node-height node)))
           (when (> w (lispm-ui-algebra-node-width node))
             (lispm-ui-algebra-reject path 'width w (lispm-ui-algebra-node-width node))))))))
  (lispm-ui-alert--paint plan palette pressed focused))

(defalias 'lispm-ui-alert--text #'lispm-ui-alert-text)

(cl-defun lispm-ui-alert--layout (message detail buttons &optional (tty (lispm-ui-tty-p)))
  "Lay out MESSAGE, DETAIL and BUTTONS in pixels, or in cells if TTY."
  (if tty
      (lispm-ui-alert--text-layout message detail buttons)
    (lispm-ui-alert-layout message detail buttons)))

(defun lispm-ui-alert--draw (frame icon message detail buttons pressed focused)
  "Show the alert of ICON, MESSAGE, DETAIL and BUTTONS in popup FRAME.
PRESSED and FOCUSED are as `lispm-ui-draw-alert' takes them.
Use the plan installed on FRAME for all states of the same alert."
  (when (frame-live-p frame)
    (let* ((tty (lispm-ui-tty-p frame))
           (inputs (lispm-ui-alert--inputs message detail buttons tty icon))
           (old (frame-parameter frame 'lispm-ui-alert-plan))
           (plan (if (and (lispm-ui-alert-plan-p old)
                          (lispm-ui-alert--same-inputs-p
                           (frame-parameter frame 'lispm-ui-alert-inputs) inputs))
                     old
                   (lispm-ui-alert--plan icon message detail buttons tty))))
      (let ((result (lispm-ui-alert--paint plan lispm-ui-current-palette pressed focused)))
        (lispm-ui-popup-fill frame
                             (if tty result
                               (propertize " " 'display (lispm-ui-svg-image result)))))
      (when (and tty lispm-ui-tty-image-show-function)
        (funcall lispm-ui-tty-image-show-function (frame-root-window frame)))
      (unless (eq old plan)
        (lispm-ui-alert--install frame plan inputs)))))

(defun lispm-ui-alert--install (frame plan inputs)
  "Set FRAME's size and hit targets from the checked PLAN for INPUTS."
  (let ((layout (lispm-ui-alert-plan-layout plan)))
    (lispm-ui-popup-set-size frame (plist-get layout :width)
                             (plist-get layout :height))
    (set-frame-parameter frame 'lispm-ui-alert-plan plan)
    (set-frame-parameter frame 'lispm-ui-alert-inputs inputs)
    (set-frame-parameter frame 'lispm-ui-popup-buttons
                         (mapcar #'copy-sequence (plist-get layout :buttons)))))

(defun lispm-ui-alert--button-at (event frame)
  "Return the value of the alert button under EVENT in FRAME, or nil."
  (when-let* ((position (lispm-ui-modal-over event frame))
              (xy (posn-x-y position)))
    (let ((plan (frame-parameter frame 'lispm-ui-alert-plan)))
      (if (lispm-ui-alert-plan-p plan)
          (lispm-ui-alert-plan-hit plan (car xy) (cdr xy))
        ;; Popups opened before a live upgrade only carry button positions.
        (lispm-ui-modal-hit
         (mapcar (pcase-lambda (`(,_ ,value ,_ ,left ,top ,width))
                   (list value left top width (if (lispm-ui-tty-p frame) 1 lispm-ui-button-height)))
                 (frame-parameter frame 'lispm-ui-popup-buttons))
         (car xy) (cdr xy))))))

(defun lispm-ui-alert-open (icon message buttons &optional detail)
  "Show an alert of ICON, MESSAGE, BUTTONS and DETAIL.
See `lispm-ui-alert-default'.  It sits over the upper middle of the
selected frame, as Mac OS 9's alerts did, outlined and casting a black
shadow.  Return its frame; nothing is read from the user."
  (let* ((parent (let ((f (selected-frame)))
                   (while (and (framep f) (frame-live-p f) (frame-parent f))
                     (setq f (frame-parent f)))
                   f))
         (tty (lispm-ui-tty-p parent))
         (inputs (lispm-ui-alert--inputs message detail buttons tty icon))
         (plan (lispm-ui-alert--plan icon message detail buttons tty))
         (layout (lispm-ui-alert-plan-layout plan))
         (width (plist-get layout :width))
         (popup (lispm-ui-popup-make-frame parent width (plist-get layout :height)))
         (shown nil))
    (unwind-protect
        (progn
          (lispm-ui-alert--install popup plan inputs)
          (lispm-ui-alert--draw popup icon message detail buttons nil nil)
          (lispm-ui-popup-show popup (/ (- (frame-pixel-width parent) width) 2)
                               (/ (frame-pixel-height parent) 5) 'alert)
          (setq shown popup))
      (unless shown (lispm-ui-popup-dispose popup)))))

(cl-defstruct (lispm-ui-alert--state
               (:constructor lispm-ui-alert--make-state)
               (:copier lispm-ui-alert--copy-state))
  "Immutable interactive state of a modal alert."
  pressed held focused)

(defun lispm-ui-alert--step (state event buttons default cancel button-at-fn)
  "Pure state transition for a modal alert.
Given STATE, EVENT, BUTTONS, DEFAULT, CANCEL and BUTTON-AT-FN, return
`(NEXT-STATE . ACTIONS)' where each action is `(:redraw)',
`(:flash-press VALUE)', or `(:return VALUE)'."
  (let* ((role (lispm-ui-modal-role event))
         (step (lispm-ui-modal-step event))
         (values (mapcar #'cadr buttons))
         (key-button (seq-find (lambda (button) (memql event (nthcdr 3 button))) buttons))
         (pressed (lispm-ui-alert--state-pressed state))
         (held (lispm-ui-alert--state-held state))
         (focused (lispm-ui-alert--state-focused state)))
    (cond
     (key-button
      (cons state (list (list :flash-press (nth 1 key-button)))))
     ((and (eq event 'lispm-ui-touch-cancel) (or held pressed))
      (let ((next (lispm-ui-alert--copy-state state)))
        (setf (lispm-ui-alert--state-held next) nil
              (lispm-ui-alert--state-pressed next) nil)
        (cons next '((:redraw)))))
     ((and (eq role 'cancel) (or cancel default))
      (cons state (list (list :return (or cancel default)))))
     ((and (eq role 'confirm) default)
      (cons state (list (list :flash-press default))))
     (step
      (let ((next-focus (nth (lispm-ui-modal-cycle (seq-position values focused)
                                                   step (length values))
                             values))
            (next (lispm-ui-alert--copy-state state)))
        (setf (lispm-ui-alert--state-focused next) next-focus)
        (cons next nil)))
     ((and focused (eq role 'press))
      (cons state (list (list :flash-press focused))))
     ((lispm-ui-modal-mouse-down-p event)
      (if-let* ((target (funcall button-at-fn event)))
          (let ((next (lispm-ui-alert--copy-state state)))
            (setf (lispm-ui-alert--state-held next) target
                  (lispm-ui-alert--state-pressed next) target)
            (cons next nil))
        (cons state nil)))
     ((and held (mouse-movement-p event))
      (let ((over (equal (funcall button-at-fn event) held)))
        (if (eq over (and pressed t))
            (cons state nil)
          (let ((next (lispm-ui-alert--copy-state state)))
            (setf (lispm-ui-alert--state-pressed next) (and over held))
            (cons next nil)))))
     ((lispm-ui-modal-mouse-up-p event)
      (if (and held (equal (funcall button-at-fn event) held))
          (cons state (list (list :return held)))
        (let ((next (lispm-ui-alert--copy-state state)))
          (setf (lispm-ui-alert--state-held next) nil
                (lispm-ui-alert--state-pressed next) nil)
          (cons next '((:redraw))))))
     (t
      (cons state nil)))))

(defun lispm-ui-alert-default (icon message buttons &optional detail)
  "Show a Mac OS 9 alert and return the value of the button chosen.
ICON is `caution', `stop' or `note'; MESSAGE is the question, DETAIL a
line or two under it.  BUTTONS is a list of (LABEL VALUE ROLE KEYS...):
ROLE `default' marks the button Return presses, `cancel' the one Escape
does, and without one Escape dismisses the alert by its default; KEYS
are events pressing a button too, as Command-D pressed Don't Save.
Where no popup can be drawn, see `lispm-ui-popup-available-p', it is
asked in the minibuffer, a letter a button.  This is how
`lispm-ui-alert' shows an alert, unless `lispm-ui-alert-function' says
otherwise."
  ;; An answer may be nil or shared by several buttons.  Give each
  ;; control a distinct non-nil identity for focus, press and hit testing.
  (let* ((controls (cl-loop for button in buttons for index from 0
                            collect (cons (car button) (cons index (cddr button)))))
         (by-role (lambda (role)
                    (cadr (seq-find (lambda (button) (eq (nth 2 button) role)) controls))))
         (default (funcall by-role 'default))
         (cancel (funcall by-role 'cancel)))
    (if (lispm-ui-popup-available-p)
        (when-let* ((index (lispm-ui-alert--run icon message controls detail default cancel)))
          (cadr (nth index buttons)))
      (lispm-ui--alert-in-minibuffer message buttons detail
                                     (and cancel (cadr (nth cancel buttons)))))))

(defun lispm-ui-alert--run (icon message buttons detail default cancel)
  "Read a popup with ICON, MESSAGE, indexed BUTTONS and DETAIL.
DEFAULT and CANCEL are button indices or nil when their role is absent."
  (let ((popup (lispm-ui-alert-open icon message buttons detail)))
    (unwind-protect
        (cl-flet ((draw-state (st)
                    (lispm-ui-alert--draw
                     popup icon message detail buttons
                     (lispm-ui-alert--state-pressed st)
                     (lispm-ui-alert--state-focused st))
                    (redisplay t)))
          (lispm-ui-modal-run
           :frame popup
           :initial (lispm-ui-alert--make-state)
           :step (lambda (st event)
                   (lispm-ui-alert--step
                    st event buttons default cancel
                    (lambda (ev) (lispm-ui-alert--button-at ev popup))))
           :render #'draw-state
           :effect (lambda (st action)
                     (pcase action
                       (`(:flash-press ,value)
                        (lispm-ui-modal-flash
                         'button
                         (lambda ()
                           (let ((flashed (lispm-ui-alert--copy-state st)))
                             (setf (lispm-ui-alert--state-pressed flashed) value)
                             (draw-state flashed))))
                        (throw 'lispm-ui-modal-done value))))))
      (lispm-ui-popup-dispose popup))))

(provide 'lispm-ui-alert)
;;; lispm-ui-alert.el ends here
